# One stage as its own process: Rscript run_stage.R <stage> <run directory>.
#
# The driver starts every stage this way, so that stages share nothing but
# files and the memory of one stage is released before the next begins. The
# outcome is the stage.json the stage leaves behind; the exit status of this
# process only tells the driver whether that record could be written.
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]]))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  args <- commandArgs(TRUE)
  stopifnot(length(args) == 2L, args[[1L]] %in% STAGES)
  run <- read_run(args[[2L]], home)
  record <- execute_stage(pipeline_stages()[[args[[1L]]]], stage_context(run, args[[1L]]))
  quit(save = "no", status = if (identical(record$status, "done")) 0L else 1L)
})
