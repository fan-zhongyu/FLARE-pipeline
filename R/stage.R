# The stage framework.
#
# The pipeline is ten stages in a fixed order. A run specification changes
# parameters, never the order. Every stage
#   * declares the parameters it reads and the files it reads,
#   * writes its results into its own directory,
#   * leaves a stage.json with the checksums of inputs and outputs, the
#     parameters, the status and its messages.
# Stages hand results to each other through files only.
#
# A stage is skipped when its stage.json says "done" for the same key and the
# outputs are still as they were written. The key is a checksum of the stage
# name, the pipeline version, the parameters and the checksums of the input
# files. Because the inputs of a stage are the outputs of earlier ones, a
# changed threshold reruns its own stage and whatever that stage's new output
# invalidates, and nothing before it.

STAGES <- c("intake", "ldsc", "select", "variants", "covariance", "bundle",
            "graph", "fit", "validate", "report")

stage_number <- function(name) match(name, STAGES)

stage_dir <- function(workdir, name) {
  file.path(workdir, "stages", sprintf("%02d_%s", stage_number(name), name))
}

stage_record_file <- function(workdir, name) file.path(stage_dir(workdir, name), "stage.json")

read_stage_record <- function(workdir, name) {
  path <- stage_record_file(workdir, name)
  if (!file.exists(path)) return(NULL)
  tryCatch(read_json(path), error = function(e) NULL)
}

# An input of a stage: a label that is safe to print and store (no absolute
# path of the machine) and the place of the file on this machine.
input_file <- function(label, path) list(label = label, path = path)

# Context handed to the functions of a stage.
stage_context <- function(run, name) {
  ctx <- run
  ctx$stage <- name
  ctx$dir <- stage_dir(run$workdir, name)
  # File `file` written by stage `stage`.
  ctx$from <- function(stage, file) file.path(stage_dir(run$workdir, stage), file)
  ctx$upstream <- function(stage, file) {
    input_file(file.path("stages", basename(stage_dir(run$workdir, stage)), file),
               file.path(stage_dir(run$workdir, stage), file))
  }
  ctx
}

# Key of a stage for the current specification and files, or NA when an input
# is missing (the stage then cannot be a cache hit).
stage_key <- function(def, ctx) {
  inputs <- tryCatch(def$inputs(ctx), error = function(e) NULL)
  if (is.null(inputs)) return(list(key = NA_character_, inputs = NULL))
  present <- vapply(inputs, function(f) file.exists(f$path), logical(1L))
  if (!all(present)) return(list(key = NA_character_, inputs = inputs))
  sums <- lapply(inputs, function(f) sha256_file(f$path))
  answers <- ctx$spec$answers[intersect(def$questions %||% character(), names(ctx$spec$answers))]
  material <- list(stage = def$name, pipeline = ctx$pipeline_version,
                   params = def$params(ctx$spec), inputs = sums, answers = answers)
  list(key = sha256_text(canonical_json(material)), inputs = inputs, sums = sums)
}

outputs_intact <- function(record, base) {
  outputs <- record$outputs
  if (!length(outputs)) return(TRUE)
  all(vapply(outputs, function(o) {
    path <- file.path(base, o$file)
    file.exists(path) && identical(sha256_file(path), o$sha256)
  }, logical(1L)))
}

# TRUE when the stage need not run again.
stage_is_cached <- function(def, ctx) {
  record <- read_stage_record(ctx$workdir, def$name)
  if (is.null(record) || !identical(record$status, "done")) return(FALSE)
  current <- stage_key(def, ctx)
  if (is.na(current$key) || !identical(record$key, current$key)) return(FALSE)
  outputs_intact(record, def$output_base(ctx))
}

# Run one stage and write its stage.json. Never raises: whatever happens
# inside the stage ends up in the record, with status "done", "failed" or
# "question".
execute_stage <- function(def, ctx) {
  remove_path(ctx$dir)
  ensure_dir(ctx$dir)
  started <- Sys.time()
  messages <- list()
  note <- function(level, code, text, data = NULL) {
    messages[[length(messages) + 1L]] <<- message_record(level, code, text, data)
    cat(sprintf("[%s] %s: %s\n", level, code, text))
    invisible(NULL)
  }
  ctx$note <- note

  record <- list(stage = def$name, number = stage_number(def$name), status = "failed",
                 key = NA_character_, pipeline_version = ctx$pipeline_version,
                 started = now_utc(), params = def$params(ctx$spec))
  outcome <- list(outputs = list(), data = list(), questions = list(),
                  diagnostics = character())
  inputs <- NULL

  status <- tryCatch(
    withCallingHandlers({
      set.seed(ctx$spec$run$seed)
      inputs <- def$inputs(ctx)
      absent <- !vapply(inputs, function(f) file.exists(f$path), logical(1L))
      if (any(absent)) {
        stage_failure("input_missing", paste0(
          "Input of stage ", def$name, " not found: ",
          paste(vapply(inputs[absent], function(f) f$label, ""), collapse = ", "), "."))
      }
      key <- stage_key(def, ctx)
      record$key <- key$key
      record$inputs <- Map(function(f, s) list(file = f$label, sha256 = s), inputs, key$sums)
      result <- def$run(ctx)
      outcome$outputs <- result$outputs %||% list()
      outcome$data <- result$data %||% list()
      "done"
    }, warning = function(w) {
      # A warning of R or of a package is kept as a message of the stage.
      note("warning", "r_warning", conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    flare_stage_question = function(q) {
      outcome$questions <<- q$questions
      for (item in q$questions) note("info", item$code, item$text, item$data)
      "question"
    },
    flare_stage_failure = function(f) {
      outcome$diagnostics <<- f$diagnostics
      note("error", f$code, conditionMessage(f), f$data)
      "failed"
    },
    error = function(e) {
      note("error", "stage_error", conditionMessage(e))
      "failed"
    }
  )

  base <- def$output_base(ctx)
  if (identical(status, "done")) {
    written <- vapply(outcome$outputs, function(file) file.exists(file.path(base, file)), logical(1L))
    if (!all(written)) {
      note("error", "output_missing", paste0(
        "Stage ", def$name, " ended without writing: ",
        paste(unlist(outcome$outputs[!written]), collapse = ", "), "."))
      status <- "failed"
    }
  }
  record$status <- status
  record$finished <- now_utc()
  record$seconds <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 1)
  record$outputs <- if (identical(status, "done")) {
    lapply(outcome$outputs, function(file) {
      list(file = file, sha256 = sha256_file(file.path(base, file)))
    })
  } else {
    structure(list(), names = character())
  }
  record$data <- outcome$data
  record$messages <- messages
  record$questions <- outcome$questions
  record$diagnostics <- as.list(outcome$diagnostics)
  write_json(record, file.path(ctx$dir, "stage.json"))
  record
}

# A record for a stage that could not even be started (not written yet, or
# its process died before it could write one).
write_failed_record <- function(ctx, name, code, text, data = NULL) {
  dir <- stage_dir(ctx$workdir, name)
  ensure_dir(dir)
  record <- list(stage = name, number = stage_number(name), status = "failed",
                 key = NA_character_, pipeline_version = ctx$pipeline_version,
                 started = now_utc(), finished = now_utc(), seconds = 0,
                 params = structure(list(), names = character()),
                 outputs = structure(list(), names = character()),
                 data = structure(list(), names = character()),
                 messages = list(message_record("error", code, text, data)),
                 questions = list(), diagnostics = list())
  write_json(record, file.path(dir, "stage.json"))
  record
}

# Stages whose code does not exist yet. They are part of the fixed sequence,
# so they are listed and planned like the others, and a run that reaches one
# stops there and says so.
unwritten_stage <- function(name, what) {
  list(
    name = name,
    available = function(spec) paste0(
      "Stage ", name, " (", what, ") is not implemented in this version of the pipeline."),
    questions = character(),
    params = function(spec) structure(list(), names = character()),
    inputs = function(ctx) list(),
    output_base = function(ctx) ctx$dir,
    run = function(ctx) stage_failure("not_implemented", paste0("Stage ", name, " is not implemented."))
  )
}

# The ten stages, in order. `available(spec)` is TRUE or the reason the stage
# cannot run for this specification.
pipeline_stages <- function() {
  stages <- list(
    intake = intake_stage(),
    ldsc = ldsc_stage(),
    select = select_stage(),
    variants = variants_stage(),
    covariance = covariance_stage(),
    bundle = bundle_stage(),
    graph = graph_stage(),
    fit = fit_stage(),
    validate = validate_stage(),
    report = report_stage()
  )
  stopifnot(identical(names(stages), STAGES))
  stages
}
