# How does a fit end on a planted panel with tiny standard errors?
#
#   Rscript tests/benchmark/explore_B11.R [--work <dir>] [--limit <seconds>]
#                                         [--flare-version <version>]
#
# Case B11 of the benchmark needs a panel on which FLARE does not converge,
# made that way by tiny standard errors. The first construction (40 cells,
# standard error divided by 1000) did not do it: FLARE 3.3.0 ended as
# converged and the pipeline wrote a report. Whether a harsher construction
# ends differently cannot be told without fitting, so this script runs a
# list of constructions, each through the command line a user would type,
# and writes down how each one ends.
#
# The runs use the FLARE library that the pipeline is pointed at
# (FLARE_RUN_RLIB), whatever its version, and the table says which version
# that was and the name of the library directory it came from (one version
# number can be installed in more than one place while a release is being
# prepared). With --flare-version the script first checks that the library
# holds that version and stops if it does not, so that a table meant for one
# version cannot be filled by another.
#
# All constructions start from the same planted panel (the one of B11) and
# differ only in which cells are made precise and by how much:
#
#   cells<n>   n cells, one in each of n different variants
#   trait1     the whole column of the first trait
#   x1e3       the standard error of those cells is divided by 1000
#
# For every construction the table records the exit code, whether the fit
# stage reported non-convergence, the convergence record, and, where a fit
# was returned, how close its factors are to the planted ones: for each
# planted factor the largest absolute cosine with any fitted factor, and of
# those three numbers the smallest (1 means every planted factor was found).
# On the same panel without tiny standard errors (case B1 is of that kind)
# both numbers are above 0.95.
#
# A construction can serve as B11 if its run ends with exit code 3 because
# the fit did not converge, and does so quickly enough for a test (two
# minutes). The table marks those; choosing among them is left to a person,
# and B11_construction.yaml is not touched here.
#
# The fits are real. Run this on a compute node.

args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grep("^--file=", args)][[1L]])
bench <- normalizePath(dirname(script))
home <- normalizePath(file.path(bench, "..", ".."))
setwd(home)                                   # world.R is written to be sourced from here
source(file.path(home, "R", "load.R"))
load_pipeline(home)
source(file.path(bench, "world.R"))

given <- parse_arguments(commandArgs(trailingOnly = TRUE),
                         c("work", "limit", "flare-version"))$options
work <- given$work %||% file.path(bench, "work", "B11_explore")
limit <- as.integer(given$limit %||% 600L)    # seconds one run may take before it is stopped
quick <- 120                                  # seconds a benchmark case may take
reference <- file.path(home, "tests", "reference")
launcher <- file.path(home, "bin", "flare-run")

# The FLARE version the runs will meet. load_pipeline() has put the library
# named in FLARE_RUN_RLIB in front of the others, exactly as the stages of a
# run do, so the package found here is the one they will load.
flare_version <- tryCatch(as.character(utils::packageVersion("FLARE")),
                          error = function(e) NA_character_)
if (is.na(flare_version)) stop("FLARE is not installed in any R library of this session.")
flare_library <- dirname(find.package("FLARE"))
wanted <- given[["flare-version"]]
if (!is.null(wanted) && !identical(wanted, flare_version)) {
  stop("This exploration was asked to run on FLARE ", wanted, " but the first library with FLARE (",
       flare_library, ") holds FLARE ", flare_version, ". Nothing was run.")
}
ensure_dir(work)
work <- normalizePath(work)
say("FLARE ", flare_version, " from ", flare_library)

candidates <- data.frame(
  kind   = c(rep("cells", 10L), rep("trait", 3L)),
  count  = c(40L, 40L, 40L, 40L, 40L, 200L, 200L, 1000L, 1000L, 1000L, 1L, 1L, 1L),
  shrink = c(10, 100, 1e3, 1e4, 1e6, 1e3, 1e6, 10, 1e3, 1e6, 10, 100, 1e3),
  stringsAsFactors = FALSE
)
candidates$name <- sprintf(
  "%s%d_x%s", candidates$kind, candidates$count,
  sub("e\\+0*", "e", sprintf("%.0e", candidates$shrink))
)

# The planted factors, the same for every construction.
planted <- draw_panel(301L, signal = TRUE)
best_cosine <- function(fitted, truth) {
  # For each planted factor the largest absolute cosine with a fitted factor;
  # the smallest of those is returned. Empty fitted factors are left out.
  fitted <- fitted[, colSums(fitted != 0) > 0, drop = FALSE]
  if (!ncol(fitted)) return(0)
  cosines <- abs(crossprod(fitted, truth)) /
    outer(sqrt(colSums(fitted^2)), sqrt(colSums(truth^2)))
  min(apply(cosines, 2L, max))
}

run_one <- function(candidate) {
  name <- candidate$name
  dir <- file.path(work, name)
  remove_path(dir)
  ensure_dir(dir)
  bundle_file <- file.path(dir, "bundle.rds")
  saveRDS(as_bundle(tiny_se_panel(candidate$kind, candidate$count, candidate$shrink)), bundle_file)
  spec_file <- file.path(dir, "spec.yaml")
  write_lines(spec_lines(paste0("B11_", name), "bundle.rds", flare_version), spec_file)
  rundir <- file.path(dir, "run")
  log <- file.path(dir, "console.log")

  # `timeout` stops the launcher and the R processes it started when a run
  # goes on for longer than the limit; its own exit code is then 124.
  started <- proc.time()[["elapsed"]]
  code <- suppressWarnings(system2(
    "timeout", c(limit, shQuote(launcher), "run", shQuote(spec_file), "--from", "bundle",
                 "--workdir", shQuote(rundir), "--reference", shQuote(reference)),
    stdout = log, stderr = log))
  seconds <- round(proc.time()[["elapsed"]] - started, 1)

  row <- data.frame(
    flare_version = flare_version, flare_library = basename(flare_library),
    construction = name, kind = candidate$kind, count = candidate$count, shrink = candidate$shrink,
    bundle_sha256 = substr(sha256_file(bundle_file), 1L, 12L),
    exit_code = as.integer(code), seconds = seconds, outcome = NA_character_,
    K = NA_integer_, passing = NA_integer_,
    stage2_reason = NA_character_, stage2_sweeps = NA_integer_,
    u_stop = NA_character_, u_steps = NA_integer_, u_residual = NA_real_,
    last_improvement = NA_real_, loading_cosine = NA_real_, score_cosine = NA_real_,
    usable_as_B11 = FALSE, failure_text = NA_character_, stringsAsFactors = FALSE
  )

  where <- if (dir.exists(file.path(rundir, "report"))) "report" else "diagnostics"
  status_file <- file.path(rundir, where, "status.json")
  status <- if (file.exists(status_file)) read_json(status_file) else NULL
  errors <- Filter(function(m) identical(m$level, "error"), status$messages %||% list())
  failure_code <- if (length(errors)) errors[[1L]]$code else NA_character_
  # What the stage said when it failed, shortened: a package version that
  # refuses such input outright says so here.
  if (length(errors)) row$failure_text <- substr(errors[[1L]]$text, 1L, 300L)

  convergence_file <- file.path(rundir, "stages", "08_fit", "convergence.tsv")
  if (file.exists(convergence_file)) {
    record <- read_tsv(convergence_file)
    stage2 <- record[record$stage == 2L, ]
    row$stage2_reason <- stage2$reason
    row$stage2_sweeps <- stage2$sweeps
    row$u_stop <- stage2$u_stop
    row$u_steps <- stage2$u_steps
    row$u_residual <- stage2$u_residual
  }

  if (code == 124L) {
    row$outcome <- paste0("no end within ", limit, " s")
  } else if (code == 0L) {
    row$outcome <- "converged, report written"
    fit <- readRDS(file.path(rundir, "stages", "08_fit", "fit.rds"))
    trace <- fit$trace[fit$trace$stage == 2L, ]
    row$K <- as.integer(fit$K)
    row$last_improvement <- trace$improvement[[nrow(trace)]]
    row$loading_cosine <- best_cosine(fit$V, planted$V_true)
    row$score_cosine <- best_cosine(fit$U, planted$U_true)
    factors <- read_tsv(file.path(rundir, "report", "tables", "factors.tsv"))
    row$passing <- sum(as.logical(factors$pass_screen))
  } else if (code == 3L && identical(failure_code, "fit_not_converged")) {
    row$outcome <- "not converged, no report"
    row$usable_as_B11 <- seconds <= quick && !dir.exists(file.path(rundir, "report"))
  } else {
    row$outcome <- paste0("failed (", failure_code, ")")
  }
  say(sprintf("%-14s exit %3d after %6.1f s: %s", name, row$exit_code, seconds, row$outcome))
  row
}

rows <- list()
for (i in seq_len(nrow(candidates))) {
  rows[[i]] <- run_one(candidates[i, ])
  # Written after every run, so that what has been learned survives if the
  # job is stopped.
  write_tsv(do.call(rbind, rows), file.path(work, "explore.tsv"))
}
table <- do.call(rbind, rows)

# The construction that is committed as B11 must be one of the runs above;
# its bundle is then the very file in data/.
committed <- substr(sha256_file(file.path(bench, "data", "B11.rds")), 1L, 12L)
same <- table$construction[table$bundle_sha256 == committed]
say("")
say("Committed data/B11.rds is construction: ", if (length(same)) same else "none of these")
say("")
shown <- table[, c("construction", "exit_code", "seconds", "outcome", "K", "passing", "stage2_reason",
                   "stage2_sweeps", "u_stop", "last_improvement", "loading_cosine", "score_cosine",
                   "usable_as_B11")]
shown$last_improvement <- signif(shown$last_improvement, 3)
shown$loading_cosine <- round(shown$loading_cosine, 3)
shown$score_cosine <- round(shown$score_cosine, 3)
print(shown, row.names = FALSE)
say("")
failed <- table[!is.na(table$failure_text), c("construction", "failure_text")]
if (nrow(failed)) {
  say("What the failed runs said:")
  for (i in seq_len(nrow(failed))) say("  ", failed$construction[[i]], ": ", failed$failure_text[[i]])
  say("")
}
say("EXPLORE_B11 on FLARE ", flare_version, ": ", nrow(table), " constructions, ",
    sum(table$usable_as_B11), " usable as B11; table in ",
    file.path(work, "explore.tsv"))
