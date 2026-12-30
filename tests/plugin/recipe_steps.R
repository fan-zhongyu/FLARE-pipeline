# The steps of the recipe by which a build service makes the image of the hosted server:
#   Rscript recipe_steps.R <workflow file> <new folder>
#
# Writes the script of every step of the workflow's one job to <new folder>/NN_step.sh, the
# name of the step as a comment in its first line, and prints one line per step. The scripts
# are what the build service would run, word for word; run_checks.sh then looks whether each
# parses and runs the ones that need no container program.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage: Rscript recipe_steps.R <workflow file> <new folder>")
workflow <- yaml::read_yaml(args[[1]])
jobs <- workflow$jobs
if (length(jobs) != 1L) stop("The workflow is expected to have one job; it has ", length(jobs))
steps <- jobs[[1]]$steps
dir.create(args[[2]], recursive = TRUE, showWarnings = FALSE)
for (i in seq_along(steps)) {
  step <- steps[[i]]
  if (is.null(step$run)) stop("Step ", i, " runs no script: an action from elsewhere?")
  if (!is.null(step$uses)) stop("Step ", i, " uses an action from elsewhere: ", step$uses)
  file <- file.path(args[[2]], sprintf("%02d_step.sh", i))
  writeLines(c(paste("#", step$name), step$run), file)
  cat(sprintf("%02d  %s\n", i, step$name))
}
cat(sprintf("RECIPE_STEPS %d steps, none uses an action from elsewhere; runs on %s\n",
            length(steps), jobs[[1]][["runs-on"]]))
