# Run the unit tests: Rscript tests/unit/run.R
#
# These tests fit nothing. They cover the run specification, the writers,
# the stage framework and the driver with stand-in stages, and the code of
# the real stages around the fit (the fit itself is replaced by a stand-in).
# They take seconds. The benchmark cases, which do fit, are run by
# tests/benchmark/run_benchmark.R on a compute node.
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]])))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  assign("PIPELINE_HOME", home, envir = globalenv())
  results <- testthat::test_dir(file.path(home, "tests", "unit"), reporter = "summary",
                                env = globalenv(), stop_on_failure = FALSE,
                                load_package = "none")
  table <- as.data.frame(results)
  failed <- sum(table$failed) + sum(table$error)
  cat(sprintf("\nUNIT_TESTS %d expectations, %d failed, %d skipped\n",
              sum(table$nb), failed, sum(table$skipped)))
  quit(save = "no", status = if (failed > 0) 1L else 0L)
})
