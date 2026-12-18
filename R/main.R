# Entry point of the command line: find the repository from the path of this
# file, load the code, hand the arguments to flare_run_main() and leave with
# its exit code.
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]]))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  code <- tryCatch(flare_run_main(commandArgs(TRUE), home), error = function(e) {
    # Anything that reaches this point is a fault of the pipeline itself.
    cat("flare-run stopped on an internal error: ", conditionMessage(e), "\n", sep = "")
    EXIT_FAILED
  })
  quit(save = "no", status = code)
})
