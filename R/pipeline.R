# The driver: plan a run, run it stage by stage, and turn what happened into
# one of four exit codes.
#
#   0  finished; the report bundle was written (or, with --until, the stages
#      asked for are done)
#   1  the run specification itself is wrong
#   2  the pipeline needs an answer from the user; see questions.json
#   3  a stage failed, which includes a fit that did not converge; there is no
#      report bundle, only a diagnostics bundle

EXIT_OK <- 0L
EXIT_SPEC <- 1L
EXIT_QUESTION <- 2L
EXIT_FAILED <- 3L

say <- function(...) cat(..., "\n", sep = "")

pipeline_version <- function(home) trimws(readLines(file.path(home, "VERSION"), warn = FALSE)[[1L]])

default_workdir <- function(loaded) {
  file.path(loaded$dir, paste0(loaded$spec$run$name, ".run"))
}

# Everything a stage needs to know about the run, as a plain list. It is
# written to run_context.json so that a stage started as its own process can
# rebuild it.
new_run <- function(loaded, workdir, reference, home) {
  list(spec = loaded$spec, spec_file = loaded$file, spec_dir = loaded$dir,
       workdir = workdir, reference_root = reference, home = home,
       pipeline_version = pipeline_version(home))
}

write_run_files <- function(run) {
  ensure_dir(run$workdir)
  ensure_dir(file.path(run$workdir, "logs"))
  con <- file(file.path(run$workdir, "run_spec.yaml"), open = "wb")
  writeLines(enc2utf8(spec_text(run$spec)), con, sep = "", useBytes = TRUE)
  close(con)
  write_json(list(spec_file = run$spec_file, spec_dir = run$spec_dir,
                  reference_root = run$reference_root, home = run$home),
             file.path(run$workdir, "run_context.json"))
}

# Rebuild the run inside a stage process.
read_run <- function(workdir, home) {
  context <- read_json(file.path(workdir, "run_context.json"))
  spec <- resolve_spec(read_yaml_file(file.path(workdir, "run_spec.yaml")))$spec
  list(spec = spec, spec_file = context$spec_file, spec_dir = context$spec_dir,
       workdir = workdir, reference_root = context$reference_root, home = home,
       pipeline_version = pipeline_version(home))
}

# Stages of this run: from the entry point to the last stage asked for.
active_stages <- function(spec, until = NULL) {
  first <- if (identical(spec_entry(spec), "bundle")) "bundle" else STAGES[[1L]]
  last <- until %||% STAGES[[length(STAGES)]]
  STAGES[seq(stage_number(first), stage_number(last))]
}

report_specification_problems <- function(problems) {
  say("The run specification has ", length(problems), " problem",
      if (length(problems) > 1L) "s" else "", ":")
  for (p in problems) say("  - ", p)
}

# Read and check the specification; print what is wrong. Returns the loaded
# specification, or NULL after printing.
checked_spec <- function(spec_file) {
  loaded <- load_spec(spec_file)
  problems <- loaded$problems
  if (!length(problems)) problems <- missing_files(loaded$spec, loaded$dir)
  if (length(problems)) {
    report_specification_problems(problems)
    return(NULL)
  }
  loaded
}

# check ------------------------------------------------------------------------

check_command <- function(spec_file) {
  loaded <- checked_spec(spec_file)
  if (is.null(loaded)) return(EXIT_SPEC)
  spec <- loaded$spec
  say("Run specification is valid: ", loaded$file)
  say("  run: ", spec$run$name, "   ancestry: ", spec$panel$ancestry,
      "   entry: ", if (spec_entry(spec) == "bundle") "bundle" else
        paste0(length(spec$traits), " summary statistics files"))
  say("  graph: ", spec$graph$type, "   K: ", spec$fit$K,
      "   FLARE ", spec$fit$flare_version)
  changes <- spec_changes(spec)
  if (length(changes)) {
    say("  fields that differ from the defaults:")
    for (name in names(changes)) {
      say("    ", name, " = ", paste(unlist(changes[[name]]$value), collapse = ", "),
          "   (default ", paste(unlist(changes[[name]]$default) %||% "none", collapse = ", "), ")")
    }
  }
  EXIT_OK
}

# plan -------------------------------------------------------------------------

# State of every stage for the current specification and files:
#   skipped         before the entry point of this run
#   not implemented the code of the stage does not exist yet
#   cached          finished earlier with the same inputs and parameters
#   to run          will run
#   after <stage>   will be decided once <stage> has run, since its inputs are
#                   that stage's outputs
stage_states <- function(run, stages, until = NULL) {
  active <- active_stages(run$spec, until)
  states <- list()
  waiting_for <- NULL
  for (name in STAGES) {
    def <- stages[[name]]
    state <- if (!name %in% active) {
      if (stage_number(name) < stage_number(active[[1L]])) "skipped" else "not requested"
    } else if (!isTRUE(def$available(run$spec))) {
      "not implemented"
    } else if (!is.null(waiting_for)) {
      paste0("after ", waiting_for)
    } else if (stage_is_cached(def, stage_context(run, name))) {
      "cached"
    } else {
      "to run"
    }
    if (name %in% active && is.null(waiting_for) && !identical(state, "cached")) waiting_for <- name
    states[[name]] <- state
  }
  states
}

plan_command <- function(spec_file, workdir = NULL, reference = NULL, until = NULL,
                         home, stages = pipeline_stages()) {
  loaded <- checked_spec(spec_file)
  if (is.null(loaded)) return(EXIT_SPEC)
  run <- new_run(loaded, workdir %||% default_workdir(loaded), reference, home)
  states <- stage_states(run, stages, until)
  say("Plan for run ", run$spec$run$name, " (entry: ", spec_entry(run$spec), ")")
  say("  run directory: ", run$workdir)
  for (name in STAGES) {
    note <- if (identical(states[[name]], "not implemented")) {
      paste0("   ", stages[[name]]$available(run$spec))
    } else ""
    say(sprintf("  %2d %-11s %s%s", stage_number(name), name, states[[name]], note))
  }
  EXIT_OK
}

# run --------------------------------------------------------------------------

# Start one stage as its own R process. Its standard output and error go to
# the log of the stage; the result comes back through stage.json.
run_stage_subprocess <- function(run, name) {
  log <- file.path(run$workdir, "logs", sprintf("%02d_%s.log", stage_number(name), name))
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(file.path(run$home, "R", "run_stage.R")), shQuote(name),
      shQuote(run$workdir)),
    stdout = log, stderr = log
  )
  record <- read_stage_record(run$workdir, name)
  if (is.null(record) || !identical(record$stage, name)) {
    record <- write_failed_record(run, name, "stage_crashed", paste0(
      "Stage ", name, " ended without a record (exit status ", status,
      "); see the log of the stage."))
  }
  record
}

# The same stage inside the current process; used by tests.
run_stage_inprocess <- function(stages) {
  function(run, name) execute_stage(stages[[name]], stage_context(run, name))
}

# Results of a stage and of everything after it are removed before the stage
# runs again, so that a report never sits next to newer upstream results.
clear_from <- function(run, name) {
  for (later in STAGES[stage_number(name):length(STAGES)]) {
    remove_path(stage_dir(run$workdir, later))
  }
  remove_path(file.path(run$workdir, "report"))
  remove_path(file.path(run$workdir, "diagnostics"))
}

preflight_flare <- function(spec, active) {
  if (!any(c("graph", "fit", "validate") %in% active)) return(NULL)
  installed <- tryCatch(as.character(utils::packageVersion("FLARE")), error = function(e) NA_character_)
  if (is.na(installed)) {
    return("fit.flare_version: the FLARE package is not installed in this R library.")
  }
  if (!identical(installed, spec$fit$flare_version)) {
    return(paste0("fit.flare_version: the run specification asks for FLARE ",
                  spec$fit$flare_version, " but this environment has FLARE ", installed, "."))
  }
  NULL
}

run_command <- function(spec_file, workdir = NULL, reference = NULL, until = NULL,
                        from = NULL, home, stages = pipeline_stages(),
                        runner = run_stage_subprocess, check_flare = TRUE) {
  loaded <- checked_spec(spec_file)
  if (is.null(loaded)) return(EXIT_SPEC)
  spec <- loaded$spec
  if (!is.null(from) && identical(spec_entry(spec), "files")) {
    report_specification_problems(paste0(
      "bundle: --from bundle needs a run specification with a `bundle:` line in place ",
      "of traits, selection and variants."))
    return(EXIT_SPEC)
  }
  active <- active_stages(spec, until)
  wrong_version <- if (check_flare) preflight_flare(spec, active) else NULL
  if (!is.null(wrong_version)) {
    report_specification_problems(wrong_version)
    return(EXIT_SPEC)
  }

  run <- new_run(loaded, workdir %||% default_workdir(loaded), reference, home)
  write_run_files(run)
  remove_path(file.path(run$workdir, "questions.json"))
  say("Run ", spec$run$name, " (entry: ", spec_entry(spec), "); run directory: ", run$workdir)

  records <- list()
  for (name in active) {
    def <- stages[[name]]
    label <- sprintf("  %2d %-9s", stage_number(name), name)
    available <- def$available(spec)
    if (!isTRUE(available)) {
      clear_from(run, name)
      records[[name]] <- write_failed_record(run, name, "not_implemented", available)
      say(label, " not implemented: ", available)
      write_diagnostics(run, records, name)
      return(EXIT_FAILED)
    }
    ctx <- stage_context(run, name)
    if (stage_is_cached(def, ctx)) {
      record <- read_stage_record(run$workdir, name)
      record$cached <- TRUE
      records[[name]] <- record
      say(label, " cached")
      next
    }
    clear_from(run, name)
    record <- runner(run, name)
    record$cached <- FALSE
    records[[name]] <- record
    say(label, " ", record$status, sprintf(" (%.1f s)", record$seconds %||% 0))
    for (m in record$messages) {
      if (m$level %in% c("warning", "error")) say("       ", m$level, " [", m$code, "] ", m$text)
    }
    if (identical(record$status, "question")) {
      write_questions(run, name, record$questions)
      say("The pipeline needs ", length(record$questions), " answer",
          if (length(record$questions) > 1L) "s" else "", "; see ",
          file.path(run$workdir, "questions.json"))
      return(EXIT_QUESTION)
    }
    if (!identical(record$status, "done")) {
      write_diagnostics(run, records, name)
      say("Stage ", name, " failed. No report bundle was written; diagnostics are in ",
          file.path(run$workdir, "diagnostics"))
      return(EXIT_FAILED)
    }
  }

  if ("report" %in% active) {
    finish_report(run, records)
    for (m in records$validate$messages) {
      if (identical(m$code, "no_factors_found")) say("  ", m$text)
    }
    say("Report bundle: ", file.path(run$workdir, "report"))
    if (report_has_figures(file.path(run$workdir, "report"))) {
      say("Front page with the figures: ", file.path(run$workdir, "report", "index.html"))
    }
  } else {
    say("Stopped after stage ", active[[length(active)]], " as requested.")
  }
  EXIT_OK
}

# Status of the whole run, for status.json of the report or of the
# diagnostics bundle.
run_status <- function(run, records, verdict, failed_stage = NULL) {
  stages <- lapply(names(records), function(name) {
    r <- records[[name]]
    list(stage = name, number = stage_number(name), status = r$status,
         cached = isTRUE(r$cached), seconds = r$seconds %||% 0)
  })
  messages <- list()
  for (name in names(records)) {
    for (m in records[[name]]$messages) messages[[length(messages) + 1L]] <- c(list(stage = name), m)
  }
  fit <- records$fit$data
  validate <- records$validate$data
  list(
    run = run$spec$run$name,
    verdict = verdict,
    failed_stage = failed_stage,
    converged = if (is.null(fit$converged)) NULL else isTRUE(fit$converged),
    factors = list(fitted = fit$K, passing_screen = validate$factors_passing),
    stages = stages,
    messages = messages,
    pipeline_version = run$pipeline_version,
    finished = now_utc()
  )
}

copy_logs <- function(run, to) {
  ensure_dir(to)
  logs <- list.files(file.path(run$workdir, "logs"), full.names = TRUE)
  if (length(logs)) file.copy(logs, to, overwrite = TRUE)
  invisible(NULL)
}

# The last step of a successful run. The tables and the manifest were written
# by the report stage; the status of the run and the logs are added here,
# after every stage has ended, so that they describe the whole run. The
# figures and the front page are drawn here as well, from the tables alone,
# when the report does not have them yet: a report that has just been written,
# or one that was written before the pipeline drew figures and is found
# cached. A figure that cannot be drawn does not undo a report whose tables
# are complete; it is said, with the command that draws the figures again.
finish_report <- function(run, records) {
  report <- file.path(run$workdir, "report")
  write_json(run_status(run, records, "complete"), file.path(report, "status.json"))
  copy_logs(run, file.path(report, "logs"))
  remove_path(file.path(run$workdir, "diagnostics"))
  if (!report_has_figures(report)) {
    drawn <- tryCatch(draw_report_figures(report), error = function(e) e)
    if (inherits(drawn, "error")) {
      say("The figures of the report could not be drawn: ", conditionMessage(drawn))
      say("The tables of the report are complete. To draw the figures again: flare-run figures --report ", report)
    }
  }
}

# What is left when a run fails: the status, the specification, the records
# and logs of the stages, and whatever the failed stage set aside for
# diagnosis. For a fit that did not converge that is the convergence record
# and the trace of the objective. No factor is written here.
write_diagnostics <- function(run, records, failed_stage) {
  out <- file.path(run$workdir, "diagnostics")
  remove_path(out)
  remove_path(file.path(run$workdir, "report"))
  ensure_dir(file.path(out, "stages"))
  write_json(run_status(run, records, "failed", failed_stage), file.path(out, "status.json"))
  file.copy(file.path(run$workdir, "run_spec.yaml"), file.path(out, "run_spec.yaml"), overwrite = TRUE)
  for (name in names(records)) {
    record_file <- stage_record_file(run$workdir, name)
    if (file.exists(record_file)) {
      file.copy(record_file, file.path(out, "stages", paste0(basename(stage_dir(run$workdir, name)), ".json")),
                overwrite = TRUE)
    }
  }
  kept <- unlist(records[[failed_stage]]$diagnostics)
  for (file in kept) {
    from <- file.path(stage_dir(run$workdir, failed_stage), file)
    if (file.exists(from)) file.copy(from, file.path(out, file), overwrite = TRUE)
  }
  graph_check <- file.path(stage_dir(run$workdir, "graph"), "graph_check.json")
  if (file.exists(graph_check)) file.copy(graph_check, file.path(out, "graph_check.json"), overwrite = TRUE)
  copy_logs(run, file.path(out, "logs"))
  invisible(out)
}
