# The tool layer: the fourteen things an agent (or the website backend) can
# ask the pipeline to do. All but one are thin wrappers around stages of
# flare-run; the one that is not looks rows up in the trait catalogue the
# pipeline ships (catalogue.R).
#
# Arguments and returns are JSON. Whatever calls a tool gets one object back:
#
#   {"tool": ..., "ok": true,  "run": ..., "state": ..., ...}
#   {"tool": ..., "ok": false, "error": {"code": ..., "text": ..., "data": ...}, ...}
#
# Rules the layer keeps, whoever calls it:
#   * Provenance. Every block of values names where it came from: the run,
#     the stage, the file or table, and for rows of a table the key columns.
#   * No back door. No tool runs code or reads and writes files of its own
#     choosing. The only files a tool reads are those the user put into the
#     `files/` directory of the session, the run specifications, what the
#     pipeline itself wrote, and the trait catalogue. No tool downloads
#     anything.
#   * Checks cannot be skipped. No tool has an argument that turns a check
#     off. Thresholds are changed in the run specification, where the report
#     records them.
#   * A fit always has a graph: there is no call that fits without one.
#   * Failure is a return, not a crash. A failed stage comes back as
#     "ok": false with the code and the text of the stage's message. A fit
#     that did not converge comes back with its convergence record and
#     without factors.
#   * Long tasks. In a session opened with long_tasks = "background" the
#     tools that can take long return at once with "state": "running"; the
#     caller asks get_status once, later. With long_tasks = "script" they
#     write the command as a script for the user to start (the way to work
#     on a cluster where jobs are submitted by the user). The default,
#     "wait", runs to the end and returns the result.
#
# A session is one directory:
#
#   <session>/files/            what the user handed in; nothing else is read
#   <session>/<run>.yaml        the run specification of a run
#   <session>/<run>.run/        its run directory, as flare-run writes it
#   <session>/<run>.launch.json which tool last started stages, and how it ended
#   <session>/<run>.tools.log   what flare-run printed
#   <session>/projections/      one directory per projection of a new trait,
#                               as flare-run project writes it, and its log
#
# which is the layout flare-run itself uses for a specification and its run
# directory, so a session can also be driven by hand with flare-run.

TOOL_FORMAT <- 1L

# Tools that may take long; see "Long tasks" above.
LONG_TOOLS <- c("select_traits", "build_panel", "fit")

# Last stage each stage-running tool brings the run to.
TOOL_UNTIL <- c(check_inputs = "intake", select_traits = "select", build_panel = "bundle",
                get_graph = "graph", fit = "fit", validate_factors = "validate",
                make_report = "report")

# Session ------------------------------------------------------------------------

# `stages`, `runner` and `check_flare` exist for the tests, which replace the
# real stages by stand-ins.
open_session <- function(dir, home, atlas = NULL, reference = NULL,
                         long_tasks = c("wait", "background", "script"),
                         script_header = character(), stages = NULL, runner = NULL,
                         check_flare = TRUE, catalogue = NULL) {
  long_tasks <- match.arg(long_tasks)
  ensure_dir(dir)
  dir <- normalizePath(dir)
  ensure_dir(file.path(dir, "files"))
  # The trait catalogue: the one of the repository unless another is named.
  if (is.null(catalogue)) {
    named <- Sys.getenv("FLARE_TOOLS_CATALOGUE", "")
    catalogue <- if (nzchar(named)) named else file.path(home, "catalogue")
  }
  list(dir = dir, files = file.path(dir, "files"), home = home,
       catalogue = normalizePath(catalogue, mustWork = FALSE),
       atlas = if (is.null(atlas)) NULL else normalizePath(atlas, mustWork = FALSE),
       reference = reference, long_tasks = long_tasks, script_header = script_header,
       stages = stages %||% pipeline_stages(), runner = runner %||% run_stage_subprocess,
       check_flare = check_flare)
}

# A failure of a tool call itself (as opposed to a failed stage).
tool_error <- function(code, text, data = NULL) {
  stop(structure(class = c("flare_tool_error", "error", "condition"),
                 list(message = text, call = NULL, code = code, data = data)))
}

# TRUE when `path` lies inside directory `root`. Links are followed first, so
# a link inside the session that points outside it counts as outside.
path_inside <- function(path, root) {
  startsWith(normalizePath(path, mustWork = FALSE),
             paste0(normalizePath(root, mustWork = FALSE), "/"))
}

# A file the user handed in, named the way a run specification names it:
# relative to the session, inside files/.
session_file <- function(session, name) {
  if (!is_string(name)) tool_error("file_unknown", "A file name is needed.")
  path <- file.path(session$dir, name)
  if (grepl("^/", name) || !path_inside(path, session$files)) {
    tool_error("file_outside_session", paste0(
      "Only files in the files/ directory of this session can be read; `", name,
      "` is not one of them. Name a file as files/<name>."))
  }
  if (!file.exists(path) || dir.exists(path)) {
    tool_error("file_unknown", paste0("There is no file `", name, "` in this session."),
               list(files = as.list(list.files(session$files))))
  }
  path
}

run_paths <- function(session, run) {
  if (!is_string(run) || !grepl(NAME_PATTERN, run)) {
    tool_error("run_unknown", "A run is named by the run.name of its run specification.")
  }
  list(id = run, spec_file = file.path(session$dir, paste0(run, ".yaml")),
       work = file.path(session$dir, paste0(run, ".run")),
       launch = file.path(session$dir, paste0(run, ".launch.json")),
       log = file.path(session$dir, paste0(run, ".tools.log")))
}

session_runs <- function(session) {
  sub("\\.yaml$", "", list.files(session$dir, pattern = "\\.yaml$"))
}

# A run of the session with its specification loaded.
load_run <- function(session, run) {
  r <- run_paths(session, run)
  if (!file.exists(r$spec_file)) {
    tool_error("run_unknown", paste0(
      "There is no run named `", run, "` in this session. A run starts with check_inputs."),
      list(runs = as.list(session_runs(session))))
  }
  loaded <- load_spec(r$spec_file)
  if (length(loaded$problems)) {
    tool_error("spec_invalid", "The run specification of this run has problems.",
               list(problems = as.list(loaded$problems)))
  }
  r$spec <- loaded$spec
  r$run <- new_run(loaded, r$work, session$reference, session$home)
  r
}

# Launch record -------------------------------------------------------------------

read_launch <- function(r) {
  if (!file.exists(r$launch)) return(NULL)
  tryCatch(read_json(r$launch), error = function(e) NULL)
}

write_launch <- function(r, tool, until, state, started = now_utc(), exit_code = NULL) {
  write_json(list(tool = tool, until = until, state = state, started = started,
                  finished = if (identical(state, "ended")) now_utc() else NULL,
                  exit_code = exit_code, pid = Sys.getpid(),
                  host = Sys.info()[["nodename"]]), r$launch)
}

# "running", "ended", "script" (written, to be started by the user), "lost"
# (marked as running by a process of this machine that no longer exists) or
# "none".
launch_state <- function(launch) {
  if (is.null(launch)) return("none")
  if (!identical(launch$state, "running")) return(launch$state)
  same_host <- identical(launch$host, Sys.info()[["nodename"]])
  if (same_host && dir.exists("/proc") && !is.null(launch$pid) &&
      !file.exists(file.path("/proc", launch$pid))) return("lost")
  "running"
}

# Running stages ------------------------------------------------------------------

# Run flare-run up to stage `until` inside this process and record how it
# ended. What flare-run prints goes to the log of the run.
finish_until <- function(session, r, until, tool, started = now_utc()) {
  code <- EXIT_FAILED
  printed <- utils::capture.output(code <- tryCatch(
    run_command(r$spec_file, workdir = r$work, reference = session$reference, until = until,
                home = session$home, stages = session$stages, runner = session$runner,
                check_flare = session$check_flare),
    error = function(e) {
      say("flare-run stopped on an internal error: ", conditionMessage(e))
      EXIT_FAILED
    }))
  cat(c(paste0("== ", tool, " (until ", until, ") ", now_utc()), printed), sep = "\n",
      file = r$log, append = TRUE)
  write_launch(r, tool, until, "ended", started = started, exit_code = code)
  list(exit_code = code, printed = printed)
}

# The command that brings a run to stage `until`, for a script or a
# background process.
until_command <- function(session, r, until) {
  parts <- c(shQuote(file.path(session$home, "bin", "flare-run")), "run", shQuote(r$spec_file),
             "--until", until, "--workdir", shQuote(r$work))
  if (!is.null(session$reference)) parts <- c(parts, "--reference", shQuote(session$reference))
  paste(parts, collapse = " ")
}

# Start stages for a tool. Returns "nothing" (the run enters the pipeline
# after `until`), "started" (running in the background), "script" (written
# for the user to start) or the result of finish_until().
run_until <- function(session, r, tool) {
  until <- TOOL_UNTIL[[tool]]
  if (!until %in% active_stages(r$spec)) return("nothing")
  if (identical(launch_state(read_launch(r)), "running")) {
    tool_error("run_busy", paste0(
      "Stages of run `", r$id, "` are still running. Ask for its status with get_status."))
  }
  mode <- if (tool %in% LONG_TOOLS) session$long_tasks else "wait"
  if (identical(mode, "wait")) return(finish_until(session, r, until, tool))
  if (identical(mode, "script")) {
    script <- file.path(session$dir, paste0(r$id, ".", until, ".sh"))
    con <- file(script, open = "wb")
    writeLines(c("#!/bin/bash", session$script_header,
                 paste0("# Brings run ", r$id, " to stage ", until, "; written by tool ", tool, "."),
                 until_command(session, r, until)), con, sep = "\n")
    close(con)
    write_launch(r, tool, until, "script")
    return("script")
  }
  write_launch(r, tool, until, "running")
  system2(file.path(R.home("bin"), "Rscript"),
          c("--vanilla", shQuote(file.path(session$home, "R", "tools_job.R")),
            shQuote(session$dir), shQuote(r$id), shQuote(tool),
            shQuote(session$reference %||% "")),
          stdout = FALSE, stderr = FALSE, wait = FALSE)
  "started"
}

# State of a run -------------------------------------------------------------------

# Status of every stage for the specification as it is now: "done" (finished
# with the current inputs and parameters), "failed" or "question" (how the
# next stage to run ended last time, for the same inputs, parameters and
# answers), "not run", "skipped" (before the entry point of the run) or
# "not implemented".
stage_view <- function(session, r) {
  states <- stage_states(r$run, session$stages)
  lapply(stats::setNames(STAGES, STAGES), function(name) {
    state <- states[[name]]
    record <- read_stage_record(r$work, name)
    status <- if (identical(state, "cached")) "done"
      else if (state %in% c("skipped", "not requested")) "skipped"
      else if (identical(state, "not implemented")) "not implemented"
      else "not run"
    if (identical(state, "to run") && !is.null(record) && record$status %in% c("failed", "question")) {
      key <- stage_key(session$stages[[name]], stage_context(r$run, name))$key
      if (identical(record$key %||% NA_character_, key)) status <- record$status
    }
    current <- status %in% c("done", "failed", "question")
    list(stage = name, number = stage_number(name), status = status,
         seconds = if (current) record$seconds else NULL,
         record = if (current) record else NULL)
  })
}

run_view <- function(session, r) {
  stages <- stage_view(session, r)
  status <- vapply(stages, function(s) s$status, "")
  launch <- read_launch(r)
  running <- launch_state(launch)
  state <- if (identical(running, "running")) "running"
    else if ("question" %in% status) "question"
    else if ("failed" %in% status) "failed"
    else if (identical(status[["report"]], "done")) "complete"
    else "ready"
  messages <- list()
  for (s in stages) for (m in s$record$messages) {
    if (m$level %in% c("warning", "error")) {
      messages[[length(messages) + 1L]] <- list(stage = s$stage, level = m$level, code = m$code,
                                                text = m$text, data = m$data)
    }
  }
  asked <- if ("question" %in% status) stages[[match("question", status)]] else NULL
  open <- names(status)[status %in% c("not run", "not implemented")]
  list(
    state = state,
    stages = unname(lapply(stages, function(s) s[c("stage", "number", "status", "seconds")])),
    next_stage = if (length(open)) open[[1L]] else NULL,
    questions = if (identical(state, "question")) {
      lapply(asked$record$questions, function(q) c(list(stage = asked$stage), q))
    } else list(),
    messages = messages,
    last_call = if (is.null(launch)) NULL else list(
      tool = launch$tool, until = launch$until, state = running, started = launch$started,
      finished = launch$finished),
    status = status, records = lapply(stages, function(s) s$record)
  )
}

# The part of a view that is returned to the caller.
view_fields <- function(view) view[c("state", "stages", "next_stage", "questions", "messages", "last_call")]

source_of <- function(run, stage, file, key = NULL) {
  out <- list(run = run, stage = stage, file = file)
  if (!is.null(key)) out$key <- as.list(key)
  out
}

# Tables ---------------------------------------------------------------------------

# Columns that are numbers in every row become numbers, columns of TRUE and
# FALSE become logical, the rest stays text. An allele column of "T" is text.
typed_column <- function(x) {
  known <- !is.na(x)
  if (all(x[known] %in% c("TRUE", "FALSE"))) return(x == "TRUE")
  number <- suppressWarnings(as.numeric(x))
  if (!any(is.na(number) & known)) return(number)
  x
}

read_text_table <- function(path) {
  read_tsv(path, colClasses = "character")
}

# Rows of a table as a list of records; a missing value is null.
table_rows <- function(table) {
  lapply(seq_len(nrow(table)), function(i) {
    lapply(table, function(column) if (is.na(column[[i]])) NULL else column[[i]])
  })
}

typed_table <- function(table, text_columns = character()) {
  for (name in setdiff(names(table), text_columns)) table[[name]] <- typed_column(table[[name]])
  table
}

# Report tables an agent can read, their key columns and the stage whose
# result each one holds.
TABLE_KEYS <- list(
  traits = "trait", trait_pairs = c("trait_1", "trait_2"), variants = "variant",
  loadings = "trait", scores = "variant", factors = "factor",
  top_loci = c("factor", "variant"), enrichment = c("factor", "collection", "gene_set"),
  convergence = "stage", neighbours = c("variant", "neighbour"), graph_check = character())
TABLE_STAGE <- c(traits = "select", trait_pairs = "ldsc", variants = "variants",
                 loadings = "fit", scores = "fit", factors = "validate", top_loci = "validate",
                 enrichment = "validate", convergence = "fit", neighbours = "graph",
                 graph_check = "graph")
TABLE_ROWS_DEFAULT <- 50L
TABLE_ROWS_MAX <- 200L

report_table_file <- function(report, table) {
  file <- REPORT_TABLES[sub("\\..*$", "", REPORT_TABLES) == table]
  file.path(report, "tables", file)
}

# Fits ------------------------------------------------------------------------------

# Report bundles that can be read: those of the atlas ("atlas/<name>") and
# the finished runs of this session ("run/<name>").
fit_report <- function(session, fit) {
  if (!is_string(fit) || !grepl("^(atlas|run)/[A-Za-z0-9][A-Za-z0-9._-]*$", fit)) {
    tool_error("fit_unknown", "A fit is named atlas/<name> or run/<name>; list_fits lists them.")
  }
  name <- sub("^[a-z]+/", "", fit)
  if (startsWith(fit, "atlas/")) {
    report <- if (is.null(session$atlas)) "" else file.path(session$atlas, name)
    if (!nzchar(report) || !file.exists(file.path(report, "manifest.json"))) {
      tool_error("fit_unknown", paste0("There is no fit `", fit, "`; list_fits lists the fits."))
    }
    return(list(fit = fit, run = name, report = report))
  }
  r <- load_run(session, name)
  view <- run_view(session, r)
  if (!identical(view$state, "complete")) {
    tool_error("report_unavailable", paste0(
      "Run `", name, "` has no report for its current run specification (state: ", view$state,
      "). Only a finished run can be read; get_status says where it stands."),
      list(state = view$state))
  }
  list(fit = fit, run = name, report = file.path(r$work, "report"))
}

fit_summary <- function(fit, report) {
  manifest <- read_json(file.path(report, "manifest.json"))
  status <- tryCatch(read_json(file.path(report, "status.json")), error = function(e) list())
  spec <- tryCatch(read_yaml_file(file.path(report, "run_spec.yaml")), error = function(e) list())
  graph <- tryCatch(read_json(file.path(report, "tables", "graph_check.json")), error = function(e) list())
  list(fit = fit, run = manifest$run, ancestry = spec$panel$ancestry, cohort = spec$panel$cohort,
       traits = length(manifest$fit$units), variants = graph$variants,
       graph = graph$type, graph_coverage = graph$coverage,
       K = manifest$fit$K, factors_passing_screen = status$factors$passing_screen,
       converged = status$converged, FLARE = manifest$software$FLARE,
       pipeline = manifest$software$pipeline,
       source = list(fit = fit, files = list("manifest.json", "status.json", "run_spec.yaml",
                                             "tables/graph_check.json")))
}

# Values a stage-running tool reports -------------------------------------------------

stage_file <- function(r, stage, file) file.path(stage_dir(r$work, stage), file)

tool_values <- function(tool, r, view) {
  done <- function(stage) identical(view$status[[stage]], "done")
  data <- function(stage) view$records[[stage]]$data
  out <- list()
  if (tool == "check_inputs") {
    out$entry <- spec_entry(r$spec)
    root <- normalizePath(dirname(r$spec_file))
    out$files <- lapply(spec_files(r$spec, root), function(f) substring(normalizePath(f), nchar(root) + 2L))
    if (done("intake")) {
      out$traits <- list(rows = table_rows(typed_table(read_text_table(stage_file(r, "intake", "intake.tsv")), "trait")),
                         source = source_of(r$id, "intake", "intake.tsv", "trait"))
    }
  }
  if (tool == "select_traits" && done("select")) {
    out$traits <- list(rows = table_rows(typed_table(read_text_table(stage_file(r, "select", "traits.tsv")), "trait")),
                       source = source_of(r$id, "select", "traits.tsv", "trait"))
  }
  if (tool == "build_panel" && done("bundle")) {
    check <- read_json(stage_file(r, "bundle", "bundle_check.json"))
    out$panel <- list(variants = check$variants, traits = check$traits,
                      largest_se_ratio = check$largest_se_ratio, se_ratio = check$se_ratio,
                      bundle_sha256 = view$records$bundle$outputs$bundle$sha256,
                      source = source_of(r$id, "bundle", "bundle_check.json"))
    # the variants of the panel as a table the user can open, for a graph from
    # annotations of their own
    if (file.exists(stage_file(r, "bundle", "variants.tsv"))) {
      out$panel$variants_table <- file.path(basename(r$work), "stages",
                                            basename(stage_dir(r$work, "bundle")), "variants.tsv")
    }
    # how the variants were chosen, for a run that starts from summary statistics files
    if (done("variants")) {
      out$variant_selection <- c(
        data("variants")[c("reference_variants", "in_every_trait", "candidates", "not_in_genotypes", "variants",
                           "min_p", "clump_r2", "clump_kb")],
        list(source = source_of(r$id, "variants", "stage.json")))
    }
  }
  if (tool == "get_graph" && done("graph")) {
    check <- read_json(stage_file(r, "graph", "graph_check.json"))
    out$graph <- c(check[intersect(c("type", "k", "features", "variants", "in_graph", "coverage",
                                     "without_edges", "edges", "neighbours"), names(check))],
                   list(source = source_of(r$id, "graph", "graph_check.json")))
    # a graph from a file of the user: which file, and for an annotation table
    # how many variants and columns it lists
    if (check$type %in% GRAPH_FILE_TYPES) {
      out$graph$file <- check$source[intersect(c("file", "variants_listed", "columns"), names(check$source))]
    }
  }
  if (tool == "fit" && done("fit")) {
    out$fit <- c(data("fit")[intersect(c("K", "K_source", "converged"), names(data("fit")))],
                 list(source = source_of(r$id, "fit", "stage.json")))
    out$convergence <- list(
      rows = table_rows(typed_table(read_text_table(stage_file(r, "fit", "convergence.tsv")))),
      source = source_of(r$id, "fit", "convergence.tsv", "stage"))
  }
  if (tool == "validate_factors" && done("validate")) {
    out$summary <- c(data("validate")[intersect(c("factors_fitted", "factors_passing", "factors_enriched"),
                                                names(data("validate")))],
                     list(source = source_of(r$id, "validate", "stage.json")))
    out$factors <- list(
      rows = table_rows(typed_table(read_text_table(stage_file(r, "validate", "factors.tsv")),
                                    c("factor", "top_traits", "label", "label_basis"))),
      source = source_of(r$id, "validate", "factors.tsv", "factor"))
  }
  if (tool == "make_report" && done("report")) {
    manifest <- read_json(file.path(r$work, "report", "manifest.json"))
    out$report <- list(
      fit = paste0("run/", r$id),
      location = file.path(basename(r$work), "report"),
      tables = manifest$tables, software = manifest$software[c("pipeline", "R", "FLARE")],
      always_shown = list(graph_and_coverage = "tables/graph_check.json",
                          convergence_record = "tables/convergence.tsv",
                          package_versions = "manifest.json",
                          run_specification = "run_spec.yaml"),
      source = source_of(r$id, "report", "report/manifest.json"))
    # The figures of the report and its front page, a file the user opens in a
    # browser. Paths are inside the report, as those of the tables are.
    if (report_has_figures(file.path(r$work, "report"))) {
      index <- read_json(file.path(r$work, "report", "figures", "figures.json"))
      out$report$front_page <- "index.html"
      out$report$figures <- lapply(index$figures, function(figure) {
        list(name = figure$name, title = figure$title, file = file.path("figures", figure$files$png),
             pdf = file.path("figures", figure$files$pdf), drawn_from = figure$tables)
      })
      if (length(index$not_drawn)) out$report$figures_not_drawn <- index$not_drawn
    }
  }
  out
}

# What a stage-running tool returns once its stages have been started (or
# found finished).
stage_tool_result <- function(session, tool, run, started = NULL) {
  r <- load_run(session, run)
  until <- TOOL_UNTIL[[tool]]
  outcome <- started %||% run_until(session, r, tool)
  if (is.list(outcome) && identical(outcome$exit_code, EXIT_SPEC)) {
    problems <- sub("^  - ", "", grep("^  - ", outcome$printed, value = TRUE))
    tool_error("spec_invalid", "The run could not start: the run specification was refused.",
               list(problems = as.list(problems)))
  }
  view <- run_view(session, r)
  base <- list(run = r$id, until = until)
  if (identical(outcome, "started") || identical(view$state, "running")) {
    return(c(base, list(state = "running", note = paste0(
      "The stages were started. Ask get_status for run `", r$id, "` once, later; do not ask in a loop."))))
  }
  if (identical(outcome, "script")) {
    return(c(base, list(state = "script_written", script = paste0(r$id, ".", until, ".sh"), note = paste0(
      "Nothing was run. The command is in the script, in the session directory, for the user to ",
      "start (on a cluster, as a job). When it has ended, get_status shows the result."))))
  }
  wanted <- if (identical(outcome, "nothing")) character() else {
    active <- active_stages(r$spec)
    active[seq_len(match(until, active))]
  }
  if (identical(outcome, "nothing") && tool != "check_inputs") {
    base$note <- paste0("This run starts from a bundle, which enters the pipeline after stage ", until,
                        "; there was nothing for this tool to do.")
  }
  status <- view$status[wanted]
  base$stages <- Filter(function(s) s$stage %in% wanted, view$stages)
  base$messages <- Filter(function(m) m$stage %in% wanted, view$messages)
  if ("question" %in% status) {
    return(c(base, list(state = "question", questions = view$questions, note = paste0(
      "The pipeline needs the user's answer. Put the question to the user; record the answer ",
      "with answer_question and call this tool again."))))
  }
  bad <- wanted[!status %in% "done"]
  if (length(bad)) {
    stage <- bad[[1L]]
    record <- view$records[[stage]] %||% read_stage_record(r$work, stage)
    errors <- Filter(function(m) identical(m$level, "error"), record$messages)
    first <- if (length(errors)) errors[[1L]] else list(
      code = if (identical(view$status[[stage]], "not implemented")) "not_implemented" else "stage_not_run",
      text = if (identical(view$status[[stage]], "not implemented")) {
        session$stages[[stage]]$available(r$spec)
      } else paste0("Stage ", stage, " did not run."))
    extra <- list()
    record_file <- file.path(r$work, "diagnostics", "convergence.tsv")
    if (identical(first$code, "fit_not_converged") && file.exists(record_file)) {
      extra$convergence <- list(rows = table_rows(typed_table(read_text_table(record_file))),
                                source = source_of(r$id, "fit", "diagnostics/convergence.tsv", "stage"))
      extra$note <- "The fit did not converge. There are no factors to report for this run."
    }
    return(structure(c(base, list(state = "failed"), extra),
                     error = list(code = first$code, text = first$text, data = first$data, stage = stage)))
  }
  c(base, list(state = "done"), tool_values(tool, r, view))
}

# The tools ----------------------------------------------------------------------------

string_arg <- function(description) list(type = "string", description = description)
run_arg <- string_arg("Name of the run: the run.name of its run specification.")
schema <- function(properties = structure(list(), names = character()), required = character()) {
  list(type = "object", properties = properties, required = as.list(required),
       additionalProperties = FALSE)
}
stage_tool <- function(name, description) {
  list(name = name, description = description, input = schema(list(run = run_arg), "run"),
       handler = function(session, args) stage_tool_result(session, name, args$run))
}

tool_check_inputs <- function(session, args) {
  incoming <- tempfile("incoming-", tmpdir = session$dir, fileext = ".yaml")
  on.exit(remove_path(incoming))
  con <- file(incoming, open = "wb")
  writeLines(enc2utf8(args$spec), con, sep = "\n", useBytes = TRUE)
  close(con)
  loaded <- load_spec(incoming)
  problems <- loaded$problems
  if (!length(problems)) {
    files <- spec_files(loaded$spec, session$dir)
    outside <- !vapply(files, path_inside, logical(1L), root = session$files)
    problems <- missing_files(loaded$spec, session$dir)
    if (any(outside)) {
      problems <- c(paste0(names(files)[outside], ": only files in files/ of this session can be used; ",
                           "name it files/<name>."), problems)
    }
  }
  if (length(problems)) {
    tool_error("spec_invalid", paste0(
      "The run specification has ", length(problems), " problem", if (length(problems) > 1L) "s" else "",
      ". Nothing was stored."), list(problems = as.list(problems)))
  }
  r <- run_paths(session, loaded$spec$run$name)
  if (identical(launch_state(read_launch(r)), "running")) {
    tool_error("run_busy", paste0("Stages of run `", r$id, "` are still running."))
  }
  replaced <- file.exists(r$spec_file)
  file.copy(incoming, r$spec_file, overwrite = TRUE)
  out <- stage_tool_result(session, "check_inputs", r$id)
  out$specification <- list(stored_as = basename(r$spec_file), replaced_an_earlier_one = replaced)
  out
}

tool_inspect_file <- function(session, args) {
  path <- session_file(session, args$file)
  # Without a reference package for the ancestry the columns are still read;
  # only the genome build is left unjudged, and the return says so.
  reference <- if (is.null(args$ancestry)) NULL else {
    tryCatch(open_reference(session$reference, args$ancestry), error = function(e) NULL)
  }
  if (!is.null(reference) && is.null(reference_entry(reference, "hm3"))) reference <- NULL
  c(list(file = args$file), inspect_summary_file(path, reference),
    list(source = list(file = args$file)))
}

# The answers to the questions of a projection as options of flare-run
# project. The command checks them again; here a wrong one becomes an error
# of the call instead of a line in a log.
projection_options <- function(answers) {
  unknown <- setdiff(names(answers), PROJECTION_QUESTIONS)
  if (length(unknown) || (length(answers) && is.null(names(answers)))) {
    tool_error("answer_invalid", paste0(
      "`answers` is keyed by the code of a question of the projection: ", paste(PROJECTION_QUESTIONS, collapse = ", "), "."),
      list(codes = as.list(PROJECTION_QUESTIONS)))
  }
  options <- character()
  columns <- answers$columns_ambiguous
  if (!is.null(columns)) {
    fine <- is.list(columns) && length(columns) && !is.null(names(columns)) &&
      all(names(columns) %in% names(COLUMN_NAMES)) && all(vapply(columns, is_string, NA)) &&
      !any(grepl(",", unlist(columns), fixed = TRUE))
    if (!fine) {
      tool_error("answer_invalid", paste0(
        "The answer to columns_ambiguous is an object, role -> column of the file; the roles are ",
        paste(names(COLUMN_NAMES), collapse = ", "), ". A column whose name holds a comma cannot be named."))
    }
    options <- c(options, "--columns", paste0(names(columns), "=", unlist(columns), collapse = ","))
  }
  choice <- function(code, option, values) {
    value <- answers[[code]]
    if (is.null(value)) return(character())
    if (!is_string(value) || !value %in% values) {
      tool_error("answer_invalid", paste0("The answer to ", code, " is one of: ", paste(values, collapse = ", "), "."))
    }
    c(option, value)
  }
  c(options, choice("build_unknown", "--build", c("GRCh37", "GRCh38")),
    choice("allele_direction", "--allele-direction", c("keep", "swap")))
}

# The projection runs as flare-run project in a process of its own: it may
# need another FLARE library than the one this process holds (see
# project.R), and the command writes everything the return is made of.
tool_project_trait <- function(session, args) {
  found <- fit_report(session, args$fit)
  path <- session_file(session, args$file)
  options <- projection_options(args$answers %||% list())
  name <- paste0(sub("/", "-", found$fit, fixed = TRUE), "--", gsub("[^A-Za-z0-9._-]", "_", basename(path)))
  dir <- file.path(session$dir, "projections")
  ensure_dir(dir)
  out <- file.path(dir, name)
  log <- file.path(dir, paste0(name, ".log"))
  command <- c("project", "--report", found$report, "--trait", path, "--out", out,
               if (!is.null(session$reference)) c("--reference", session$reference), options)
  status <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(file.path(session$home, "R", "main.R")), shQuote(command)),
    stdout = log, stderr = log,
    # one thread, as bin/flare-run sets it
    env = c("OMP_NUM_THREADS=1", "OPENBLAS_NUM_THREADS=1", "MKL_NUM_THREADS=1")))
  record_file <- file.path(out, "projection.json")
  if (!file.exists(record_file)) {
    tail <- if (file.exists(log)) utils::tail(readLines(log, warn = FALSE), 15L) else character()
    tool_error("projection_failed", paste0(
      "flare-run project ended with exit code ", status, " and wrote no result. The end of its log: ",
      paste(tail, collapse = " | ")), list(exit_code = as.integer(status)))
  }
  record <- read_json(record_file)
  where <- file.path("projections", name)
  out_list <- list(fit = found$fit, file = args$file, state = record$state, trait = record$trait,
                   software = record$software, messages = record$messages)
  source <- list(fit = found$fit, file = args$file, projection = where, files = list("projection.json"))
  if (identical(record$state, "failed")) {
    out_list$source <- source
    failure <- record$failure
    if (!length(failure$data)) failure$data <- structure(list(), names = character())   # {} and not [] in JSON
    attr(out_list, "error") <- failure
    return(out_list)
  }
  if (identical(record$state, "question")) {
    return(c(out_list, list(questions = record$questions, how_to_answer = paste0(
      "Ask the user, then call project_trait again with the argument `answers`: the code of each question ",
      "-> the user's answer."), source = source)))
  }
  loadings <- typed_table(read_text_table(file.path(out, "loadings.tsv")), text_columns = c("factor", "label"))
  similar <- typed_table(read_text_table(file.path(out, "similar_traits.tsv")), text_columns = c("trait", "name"))
  source$files <- as.list(c("projection.json", "loadings.tsv", "similar_traits.tsv"))
  c(out_list, list(settings = record$settings, result = record$result, loadings = table_rows(loadings),
                   similar_traits = table_rows(similar), source = source))
}

tool_list_fits <- function(session, args) {
  fits <- list()
  if (!is.null(session$atlas) && dir.exists(session$atlas)) {
    for (name in list.files(session$atlas)) {
      report <- file.path(session$atlas, name)
      if (file.exists(file.path(report, "manifest.json"))) {
        fits[[length(fits) + 1L]] <- fit_summary(paste0("atlas/", name), report)
      }
    }
  }
  unfinished <- list()
  for (name in session_runs(session)) {
    found <- tryCatch(fit_report(session, paste0("run/", name)), flare_tool_error = function(e) e)
    if (inherits(found, "flare_tool_error")) {
      unfinished[[length(unfinished) + 1L]] <- list(run = name, state = found$data$state %||% found$code)
    } else {
      fits[[length(fits) + 1L]] <- fit_summary(found$fit, found$report)
    }
  }
  list(fits = fits, runs_without_a_report = unfinished)
}

tool_get_table <- function(session, args) {
  found <- fit_report(session, args$fit)
  table <- args$table
  if (!table %in% names(TABLE_KEYS)) {
    tool_error("table_unknown", paste0("There is no table `", table, "`."),
               list(tables = as.list(names(TABLE_KEYS))))
  }
  path <- report_table_file(found$report, table)
  if (!file.exists(path)) tool_error("table_unknown", paste0("The report of ", found$fit, " has no table `", table, "`."))
  source <- list(fit = found$fit, run = found$run, stage = TABLE_STAGE[[table]],
                 table = file.path("tables", basename(path)), sha256 = sha256_file(path))
  if (table == "graph_check") return(list(source = source, content = read_json(path)))

  keys <- TABLE_KEYS[[table]]
  text <- read_text_table(path)
  for (column in names(args$keys)) {
    if (!column %in% names(text)) {
      tool_error("column_unknown", paste0("Table `", table, "` has no column `", column, "`."),
                 list(columns = as.list(names(text))))
    }
    text <- text[text[[column]] %in% as.character(unlist(args$keys[[column]])), , drop = FALSE]
  }
  typed <- typed_table(text, keys)
  if (!is.null(args$sort_by)) {
    if (!args$sort_by %in% names(typed)) {
      tool_error("column_unknown", paste0("Table `", table, "` has no column `", args$sort_by, "`."),
                 list(columns = as.list(names(typed))))
    }
    by <- typed[[args$sort_by]]
    if (isTRUE(args$absolute) && is.numeric(by)) by <- abs(by)
    typed <- typed[order(by, decreasing = isTRUE(args$descending), method = "radix", na.last = TRUE), , drop = FALSE]
  }
  columns <- unlist(args$columns)
  if (length(columns)) {
    unknown <- setdiff(columns, names(typed))
    if (length(unknown)) {
      tool_error("column_unknown", paste0("Table `", table, "` has no column `", unknown[[1L]], "`."),
                 list(columns = as.list(names(typed))))
    }
    typed <- typed[, union(keys, columns), drop = FALSE]
  }
  total <- nrow(typed)
  limit <- max(0, min(args$limit %||% TABLE_ROWS_DEFAULT, TABLE_ROWS_MAX))
  offset <- max(0, args$offset %||% 0L)
  shown <- typed[seq_len(total) > offset & seq_len(total) <= offset + limit, , drop = FALSE]
  list(source = c(source, list(key = as.list(keys))), columns = as.list(names(typed)),
       rows_matching = total, rows_returned = nrow(shown), offset = offset,
       rows = table_rows(shown))
}

tool_get_status <- function(session, args) {
  r <- load_run(session, args$run)
  view <- run_view(session, r)
  out <- c(list(run = r$id), view_fields(view))
  if (identical(view$last_call$state, "lost")) {
    out$note <- "The process that was running the stages has ended without a record; call the tool again."
  }
  out$source <- list(run = r$id, files = list("stages/*/stage.json", paste0(r$id, ".launch.json")))
  out
}

tool_answer_question <- function(session, args) {
  r <- load_run(session, args$run)
  view <- run_view(session, r)
  same <- function(q) identical(q$code, args$code) && identical(q$subject %||% NULL, args$subject %||% NULL)
  asked <- Filter(same, view$questions)
  if (!length(asked)) {
    tool_error("question_unknown", paste0(
      "Run `", r$id, "` is not waiting for an answer to `", args$code, "`."),
      list(waiting_for = lapply(view$questions, function(q) q[c("code", "subject")])))
  }
  options <- unlist(asked[[1L]]$options)
  if (!length(options)) {
    # Questions without options: the columns of a file are named in an
    # object; anything else is answered by changing the run specification.
    if (!identical(args$code, "columns_ambiguous")) {
      tool_error("answer_in_specification", paste0(
        "`", args$code, "` is not answered here: the user changes the run specification, and ",
        "check_inputs takes the new one."))
    }
    if (!is.list(args$value) || is.null(names(args$value)) || !all(vapply(args$value, is_string, NA))) {
      tool_error("answer_invalid", "The answer to `columns_ambiguous` is an object: role -> column of the file.")
    }
  } else if (is.list(args$value) || !as.character(args$value) %in% as.character(options)) {
    tool_error("answer_invalid", paste0(
      "The answer to `", args$code, "` must be one of: ", paste(options, collapse = ", "), "."),
      list(options = as.list(options)))
  }
  record_answer(r$spec_file, args$code, args$value, args$subject)
  cat(paste0("== answer_question ", args$code, " = ", paste(unlist(args$value), collapse = ", "), " ", now_utc()), "\n",
      sep = "", file = r$log, append = TRUE)
  after <- run_view(session, load_run(session, r$id))
  list(run = r$id, recorded = list(code = args$code, subject = args$subject, value = args$value),
       state = after$state, still_waiting_for = lapply(after$questions, function(q) q[c("code", "subject")]),
       specification = paste(readLines(r$spec_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
       source = list(run = r$id, file = basename(r$spec_file)),
       note = "The answer is in the run specification. Call the tool that asked again to go on.")
}

fit_arg <- string_arg("A fit, as list_fits names it: atlas/<name> or run/<name>.")

pipeline_tools <- function() {
  tools <- list(
    list(name = "search_catalogue",
         description = paste(
           "Look traits up in the catalogue of public GWAS summary statistics that comes with the pipeline:",
           "per trait the cohort, the ancestry, the sample sizes, where its file is and how a run",
           "specification names the columns of that file. Called without arguments it says what the",
           "catalogue holds. Nothing is downloaded and no file is read; which traits go together is",
           "decided later, on the files, by select_traits."),
         input = schema(list(
           text = string_arg(paste(
             "Words to look for in the trait name, category, cohort and id. A row is returned when it has",
             "at least one of the words; rows with more of them come first.")),
           ancestry = string_arg("Rows of this ancestry group only, for example EUR or EAS."),
           source = string_arg("Rows of this source only, as the catalogue names its sources."),
           type = list(type = "string", enum = list("binary", "quantitative"), description = "Rows of this kind of trait only."),
           min_n_eff = list(type = "number", description = paste(
             "Rows with at least this effective sample size (n_eff: the sample size of a quantitative trait;",
             "2 x cases x controls / (cases + controls) of a binary one).")),
           ids = list(type = "array", description = "Rows with these ids; every column is returned for them."),
           columns = list(type = "array", description = paste(
             "Columns to return besides id. Left out: the columns to choose by; the file, its address and",
             "the column names for the run specification come with `ids` or when named here.")),
           sort_by = string_arg("Column to sort by."),
           descending = list(type = "boolean", description = "Largest first."),
           limit = list(type = "integer", description = paste0("Rows to return, at most ", CATALOGUE_ROWS_MAX, "; default ", CATALOGUE_ROWS_DEFAULT, ".")),
           offset = list(type = "integer", description = "Rows to leave out at the start."))),
         handler = tool_search_catalogue),
    list(name = "inspect_file",
         description = paste(
           "Read the header and the first rows of one summary statistics file the user handed in,",
           "and say what each column seems to be and which genome build the positions fit.",
           "Reads nothing else and changes nothing."),
         input = schema(list(file = string_arg("The file, as files/<name>."),
                             ancestry = list(type = "string", enum = list("EUR", "EAS"),
                                             description = "Ancestry of the reference to compare with.")),
                        "file"),
         handler = tool_inspect_file),
    list(name = "check_inputs",
         description = paste(
           "Take the run specification the user confirmed (the whole YAML text), check it, store it as",
           "the specification of the run it names, and check every file it lists. Returns the result",
           "per trait, or the questions the user has to answer."),
         input = schema(list(spec = string_arg("The run specification, as YAML text.")), "spec"),
         handler = tool_check_inputs),
    stage_tool("select_traits", paste(
      "Estimate the heritability of every candidate trait and the genetic correlation of every pair,",
      "and select traits by the thresholds of the run specification. Returns the trait table: selected",
      "or not, the reason code, the flags.")),
    stage_tool("build_panel", paste(
      "Choose the variants of the panel, estimate the sampling correlation and assemble and check the",
      "bundle. For a run that starts from a bundle this is the check of that bundle. Returns the number",
      "of variants, the checksum of the bundle and where the variants of the panel are listed",
      "(variants_table).")),
    stage_tool("get_graph", paste(
      "Build the graph named in the run specification for the variants of the panel and check it.",
      "Returns the coverage, the number of variants without edges and the number of edges, and for a",
      "graph from a file of the user which file was read.")),
    stage_tool("fit", paste(
      "Fit FLARE with the graph. There is no fit without a graph. Returns the number of factors and the",
      "convergence record; a fit that did not converge returns the record and no factors.")),
    stage_tool("validate_factors", paste(
      "Screen the factors against noise and test them for gene set enrichment. Returns the factor",
      "table: which factors pass the screen, and what their labels rest on.")),
    stage_tool("make_report", "Write the report bundle of the run. Returns where it is and its manifest."),
    list(name = "project_trait",
         description = paste(
           "Project one new trait onto a fit that stays as it is. Returns the loadings, their stability,",
           "whether the trait falls on the factors, the traits of the fit it resembles and the extra variance",
           "estimated for the trait (result.extra_variance: by how much its standard errors were multiplied);",
           "or the questions the user has to answer first (columns, genome build, effect allele)."),
         input = schema(list(
           fit = fit_arg, file = string_arg("The summary statistics file of the trait, as files/<name>."),
           answers = list(type = "object", description = paste(
             "The user's answers to questions an earlier call returned: question code -> answer.",
             "columns_ambiguous: an object, role -> column of the file; build_unknown: GRCh37 or GRCh38;",
             "allele_direction: keep or swap. The answers must be the user's."))),
           c("fit", "file")),
         handler = tool_project_trait),
    list(name = "list_fits",
         description = "List the fits that can be read: those of the atlas and the finished runs of this session.",
         input = schema(), handler = tool_list_fits),
    list(name = "get_table",
         description = paste(
           "Read rows of one table of a report: traits, trait_pairs, variants, loadings, scores, factors,",
           "top_loci, enrichment, convergence, neighbours or graph_check. Rows can be chosen by the values",
           "of columns and sorted; every return names the fit, the table and the key columns."),
         input = schema(list(
           fit = fit_arg, table = list(type = "string", enum = as.list(names(TABLE_KEYS)), description = "The table."),
           keys = list(type = "object", description = "Rows to keep: column name -> value, or list of values."),
           columns = list(type = "array", description = "Columns to return besides the key columns; all when left out."),
           sort_by = string_arg("Column to sort by."),
           descending = list(type = "boolean", description = "Largest first."),
           absolute = list(type = "boolean", description = "Sort a numeric column by absolute value."),
           limit = list(type = "integer", description = paste0("Rows to return, at most ", TABLE_ROWS_MAX, "; default ", TABLE_ROWS_DEFAULT, ".")),
           offset = list(type = "integer", description = "Rows to leave out at the start.")),
           c("fit", "table")),
         handler = tool_get_table),
    list(name = "get_status",
         description = "Say once where a run stands: the status of every stage, open questions, warnings and errors.",
         input = schema(list(run = run_arg), "run"), handler = tool_get_status),
    list(name = "answer_question",
         description = paste(
           "Write the user's answer to a question of the pipeline into the run specification. The answer",
           "must be the user's; the tool only records it. Returns the specification as it now is."),
         input = schema(list(run = run_arg, code = string_arg("The code of the question."),
                             value = list(type = list("string", "number", "boolean", "object"),
                                          description = "The user's answer: one of the options of the question; for columns_ambiguous an object, role -> column of the file."),
                             subject = string_arg("The subject, for a question about one trait or file.")),
                        c("run", "code", "value")),
         handler = tool_answer_question)
  )
  stats::setNames(tools, vapply(tools, function(t) t$name, ""))
}

# Calling a tool -----------------------------------------------------------------------

json_type_ok <- function(value, type) {
  any(vapply(unlist(type), function(t) switch(t,
    string = is.character(value) && length(value) == 1L,
    number = is.numeric(value) && length(value) == 1L,
    integer = is.numeric(value) && length(value) == 1L && value == round(value),
    boolean = is.logical(value) && length(value) == 1L,
    object = is.list(value) && (length(value) == 0L || !is.null(names(value))),
    array = is.null(names(value)), FALSE), logical(1L)))
}

# Problems of the arguments of a call, as text; none when they fit the schema.
argument_problems <- function(input, args) {
  problems <- character()
  if (length(args) && is.null(names(args))) return("The arguments must be an object.")
  for (name in setdiff(names(args), names(input$properties))) {
    problems <- c(problems, paste0("`", name, "` is not an argument of this tool."))
  }
  for (name in setdiff(unlist(input$required), names(args))) {
    problems <- c(problems, paste0("`", name, "` is required."))
  }
  for (name in intersect(names(args), names(input$properties))) {
    property <- input$properties[[name]]
    if (!json_type_ok(args[[name]], property$type)) {
      problems <- c(problems, paste0("`", name, "` must be of type ", paste(unlist(property$type), collapse = " or "), "."))
    } else if (!is.null(property$enum) && !args[[name]] %in% unlist(property$enum)) {
      problems <- c(problems, paste0("`", name, "` must be one of: ", paste(unlist(property$enum), collapse = ", "), "."))
    }
  }
  problems
}

# Call a tool. Always returns the envelope; nothing a tool does raises.
call_tool <- function(session, name, args = list(), tools = pipeline_tools()) {
  envelope <- function(ok, body = list(), error = NULL) {
    c(list(tool = name, ok = ok, format = TOOL_FORMAT), body, if (!is.null(error)) list(error = error))
  }
  failure <- function(code, text, data = NULL) {
    envelope(FALSE, error = list(code = code, text = text, data = data %||% structure(list(), names = character())))
  }
  if (!is_string(name) || !name %in% names(tools)) {
    return(failure("tool_unknown", paste0("There is no tool `", format(name), "`."), list(tools = as.list(names(tools)))))
  }
  tool <- tools[[name]]
  args <- args %||% list()
  problems <- argument_problems(tool$input, args)
  if (length(problems)) return(failure("arguments_invalid", paste(problems, collapse = " "), list(problems = as.list(problems))))
  tryCatch({
    result <- tool$handler(session, args)
    failed <- attr(result, "error")
    attr(result, "error") <- NULL
    if (is.null(failed)) envelope(TRUE, result) else envelope(FALSE, result, failed)
  },
  flare_tool_error = function(e) failure(e$code, conditionMessage(e), e$data),
  error = function(e) failure("internal_error", paste0("The tool stopped on an internal error: ", conditionMessage(e))))
}

# JSON text of a return. Numbers are written in full, as the tables have them.
tool_json <- function(x, pretty = FALSE) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA,
                                force = TRUE, pretty = pretty))
}

# The definitions of the tools, as the model and the website see them.
tool_definitions <- function(tools = pipeline_tools()) {
  unname(lapply(tools, function(t) list(name = t$name, description = t$description, inputSchema = t$input)))
}
