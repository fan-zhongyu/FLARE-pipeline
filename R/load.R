# Load the pipeline code. `home` is the root of the repository.
#
# The pipeline is a set of R files rather than an installed package, so that
# a checkout can be run as it is. The order matters only in that util.R comes
# first.
load_pipeline <- function(home) {
  # A library that holds FLARE, placed in front of the default ones.
  library_path <- Sys.getenv("FLARE_RUN_RLIB", "")
  if (nzchar(library_path)) .libPaths(c(strsplit(library_path, ":", fixed = TRUE)[[1L]], .libPaths()))
  # Sorting of text must not depend on the locale of the machine.
  invisible(Sys.setlocale("LC_COLLATE", "C"))
  options(stringsAsFactors = FALSE, warn = 1, scipen = 0, digits = 7)
  files <- c("util.R", "spec.R", "reference.R", "questions.R", "stage.R", "intake.R", "external.R",
             "stage_intake.R", "stage_ldsc.R", "stage_select.R", "stage_variants.R", "stage_covariance.R",
             "stage_bundle.R", "stage_graph.R", "stage_fit.R", "stage_validate.R",
             "stage_report.R", "figures.R", "pipeline.R", "project.R", "cli.R", "tools.R", "catalogue.R", "agent_texts.R", "tools_mcp.R",
             "tools_cli.R")
  for (file in files) source(file.path(home, "R", file), local = FALSE, encoding = "UTF-8")
  invisible(home)
}
