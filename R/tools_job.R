# The stages of one tool call as a process of their own:
#   Rscript tools_job.R <session directory> <run> <tool> <reference or "">
#
# Started by a session opened with long_tasks = "background". The tool has
# already returned "running" to its caller; this process runs flare-run up to
# the stage the tool stands for and leaves the outcome in the launch record
# of the run, where get_status reads it.
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]]))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  args <- commandArgs(TRUE)
  stopifnot(length(args) == 4L, args[[3L]] %in% names(TOOL_UNTIL))
  session <- open_session(args[[1L]], home, reference = if (nzchar(args[[4L]])) args[[4L]] else NULL)
  tool <- args[[3L]]
  until <- TOOL_UNTIL[[tool]]
  r <- run_paths(session, args[[2L]])
  started <- read_launch(r)$started %||% now_utc()
  # From here on the record names this process, so that a caller can tell a
  # run that is still going from one whose process has gone.
  write_launch(r, tool, until, "running", started = started)
  ended <- tryCatch({
    finish_until(session, load_run(session, args[[2L]]), until, tool, started = started)
    TRUE
  }, error = function(e) {
    cat("== ", tool, " stopped: ", conditionMessage(e), "\n", sep = "", file = r$log, append = TRUE)
    FALSE
  })
  if (!ended) write_launch(r, tool, until, "ended", started = started, exit_code = EXIT_FAILED)
  quit(save = "no", status = 0L)
})
