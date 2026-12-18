# Entry point of flare-tools: find the repository from the path of this
# file, load the code and hand the arguments to flare_tools_main().
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]]))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  code <- tryCatch(flare_tools_main(commandArgs(TRUE), home), error = function(e) {
    cat("flare-tools stopped on an internal error: ", conditionMessage(e), "\n", sep = "", file = stderr())
    EXIT_FAILED
  })
  quit(save = "no", status = code)
})
