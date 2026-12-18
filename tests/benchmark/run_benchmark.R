# Pipeline-layer benchmark, cases that enter from a bundle: B1, B2, B11, and
# the acceptance criterion R1.
#
#   Rscript tests/benchmark/run_benchmark.R [--work <dir>] [--cases B1,B2,B11,R1]
#
# Every case is run through the command line a user would type
# (bin/flare-run run <spec> --from bundle), so what is tested is the pipeline
# as it is used and not its functions one by one. The fits are real; run this
# on a compute node, not on a login node.
#
# Acceptance criterion R6 (a fit that does not converge leaves no report) is
# not among the cases. It needs a panel on which FLARE does not converge, and
# none is known: thirteen constructions of tiny standard errors all
# converged (README.md). The rule itself is tested in tests/unit with a
# stand-in for the fit.
#
# What a case must show is read from expected/expected.yaml. The script
# writes results.tsv (one row per criterion, with the expected and the
# observed value) and details.json into the work directory, prints the same
# table, and ends with status 1 when any criterion is not met.

args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grep("^--file=", args)][[1L]])
bench <- normalizePath(dirname(script))
home <- normalizePath(file.path(bench, "..", ".."))
source(file.path(home, "R", "load.R"))
load_pipeline(home)

given <- parse_arguments(commandArgs(trailingOnly = TRUE), c("work", "cases"))$options
work <- given$work %||% file.path(bench, "work")
cases <- strsplit(given$cases %||% "B1,B2,B11,R1", ",", fixed = TRUE)[[1L]]
unknown <- setdiff(cases, c("B1", "B2", "B11", "R1"))
if (length(unknown)) stop("Not a case of this benchmark: ", paste(unknown, collapse = ", "))
ensure_dir(work)
work <- normalizePath(work)
expected <- read_yaml_file(file.path(bench, "expected", "expected.yaml"))
reference <- file.path(home, "tests", "reference")
launcher <- file.path(home, "bin", "flare-run")

results <- list()
details <- list()
record <- function(case, criterion, expected, observed, pass) {
  results[[length(results) + 1L]] <<- data.frame(
    case = case, criterion = criterion, expected = as.character(expected),
    observed = as.character(observed), pass = isTRUE(pass), stringsAsFactors = FALSE)
  say(sprintf("  %-4s %-44s expected %-18s observed %-22s %s", case, criterion,
              as.character(expected), as.character(observed), if (isTRUE(pass)) "ok" else "NOT MET"))
}

# The data must be the data that was committed.
checksums <- read_tsv(file.path(bench, "data", "checksums.tsv"))
current <- vapply(file.path(home, "tests", checksums$file), sha256_file, "")
if (any(current != checksums$sha256)) {
  stop("Benchmark data differ from data/checksums.tsv: ",
       paste(checksums$file[current != checksums$sha256], collapse = ", "))
}
say("Benchmark data match data/checksums.tsv (", nrow(checksums), " files).")

# One run through the command line. Returns the exit code, the run directory
# and the seconds it took; the console output goes to <name>.log.
run_case <- function(spec, name, fresh = TRUE) {
  workdir <- file.path(work, name)
  if (fresh) remove_path(workdir)
  log <- file.path(work, paste0(name, ".log"))
  started <- proc.time()[["elapsed"]]
  code <- suppressWarnings(system2(
    launcher, c("run", shQuote(file.path(bench, spec)), "--from", "bundle",
                "--workdir", shQuote(workdir), "--reference", shQuote(reference)),
    stdout = log, stderr = log))
  seconds <- round(proc.time()[["elapsed"]] - started, 1)
  say(sprintf("%s: exit code %d after %.1f s", name, code, seconds))
  list(name = name, code = as.integer(code), workdir = workdir, seconds = seconds, log = log)
}

status_of <- function(run, where = "report") {
  file <- file.path(run$workdir, where, "status.json")
  if (file.exists(file)) read_json(file) else NULL
}

cosine <- function(a, b) {
  denominator <- sqrt(sum(a^2) * sum(b^2))
  if (denominator > 0) sum(a * b) / denominator else 0
}

# All orderings of 1..n; n is the number of planted factors, three here.
orderings <- function(n) {
  if (n <= 1L) return(list(seq_len(n)))
  out <- list()
  for (first in seq_len(n)) {
    for (rest in orderings(n - 1L)) out[[length(out) + 1L]] <- c(first, setdiff(seq_len(n), first)[rest])
  }
  out
}

# ---- B1: planted factors ---------------------------------------------------

b1 <- NULL
if (any(c("B1", "R1") %in% cases)) b1 <- run_case(expected$B1$spec, "B1")

if ("B1" %in% cases) {
  want <- expected$B1
  record("B1", "exit code", want$exit_code, b1$code, b1$code == want$exit_code)
  factors_file <- file.path(b1$workdir, "report", "tables", "factors.tsv")
  if (file.exists(factors_file)) {
    factors <- read_tsv(factors_file)
    passing <- factors$factor[factors$pass_screen]
    record("B1", "factors passing the screen", want$planted_factors, length(passing),
           length(passing) == want$planted_factors)
    truth <- readRDS(file.path(bench, want$truth))
    loadings <- read_tsv(file.path(b1$workdir, "report", "tables", "loadings.tsv"))
    scores <- read_tsv(file.path(b1$workdir, "report", "tables", "scores.tsv.gz"))
    stopifnot(identical(loadings$trait, rownames(truth$V)), identical(scores$variant, rownames(truth$U)))
    V <- as.matrix(loadings[, passing, drop = FALSE])
    U <- as.matrix(scores[, passing, drop = FALSE])
    planted <- ncol(truth$V)
    if (length(passing) == planted) {
      # Factors come out in no particular order and with either sign, so each
      # fitted factor is paired with one planted factor (the pairing with the
      # largest total loading cosine) and the cosine is taken in absolute value.
      loading_cosine <- abs(outer(seq_len(planted), seq_len(planted),
                                  Vectorize(function(i, j) cosine(V[, i], truth$V[, j]))))
      best <- NULL
      for (order in orderings(planted)) {
        total <- sum(loading_cosine[cbind(seq_len(planted), order)])
        if (is.null(best) || total > best$total) best <- list(total = total, order = order)
      }
      pairs <- data.frame(
        factor = passing, planted = colnames(truth$V)[best$order],
        loading_cosine = loading_cosine[cbind(seq_len(planted), best$order)],
        score_cosine = vapply(seq_len(planted), function(i) abs(cosine(U[, i], truth$U[, best$order[[i]]])), 0),
        # a factor is the product of scores and loadings, so the two cosines
        # must have the same sign
        same_sign = vapply(seq_len(planted), function(i) {
          sign(cosine(U[, i], truth$U[, best$order[[i]]])) == sign(cosine(V[, i], truth$V[, best$order[[i]]]))
        }, TRUE),
        stringsAsFactors = FALSE)
      details$B1 <- list(pairs = pairs, seconds = b1$seconds)
      record("B1", "smallest loading cosine with the truth", paste0(">= ", want$min_cosine),
             format_number(min(pairs$loading_cosine)), min(pairs$loading_cosine) >= want$min_cosine)
      record("B1", "smallest score cosine with the truth", paste0(">= ", want$min_cosine),
             format_number(min(pairs$score_cosine)), min(pairs$score_cosine) >= want$min_cosine)
      record("B1", "scores and loadings agree in sign", "TRUE", all(pairs$same_sign), all(pairs$same_sign))
    } else {
      record("B1", "smallest loading cosine with the truth", paste0(">= ", want$min_cosine),
             "not computed", FALSE)
      record("B1", "smallest score cosine with the truth", paste0(">= ", want$min_cosine),
             "not computed", FALSE)
    }
  } else {
    record("B1", "factors passing the screen", want$planted_factors, "no report bundle", FALSE)
  }
}

# ---- B2: pure noise ---------------------------------------------------------

if ("B2" %in% cases) {
  want <- expected$B2
  panels <- lapply(seq_len(want$panels), function(i) {
    run <- run_case(sprintf(want$specs, i), sprintf("B2_%02d", i))
    status <- status_of(run)
    factors_file <- file.path(run$workdir, "report", "tables", "factors.tsv")
    factors <- if (file.exists(factors_file)) read_tsv(factors_file) else NULL
    messages <- status$messages %||% list()
    said <- any(vapply(messages, function(m) {
      identical(m$code, want$message_code) && grepl(want$message_text, m$text, fixed = TRUE)
    }, TRUE))
    data.frame(panel = run$name, exit_code = run$code, seconds = run$seconds,
               fitted = if (is.null(factors)) NA_integer_ else nrow(factors),
               passing = if (is.null(factors)) NA_integer_ else sum(factors$pass_screen),
               largest_ratio = if (is.null(factors) || !nrow(factors)) NA_real_ else
                 max(factors$screen_statistic / factors$screen_threshold),
               says_no_factors = said, stringsAsFactors = FALSE)
  })
  panels <- do.call(rbind, panels)
  details$B2 <- list(panels = panels)
  ok_exit <- sum(panels$exit_code == want$exit_code)
  ok_zero <- sum(!is.na(panels$passing) & panels$passing == want$factors_passing)
  record("B2", "panels with exit code 0", want$panels, ok_exit, ok_exit == want$panels)
  record("B2", "panels with no factor passing the screen", want$panels, ok_zero, ok_zero == want$panels)
  record("B2", "reports that say no factors were found", want$panels, sum(panels$says_no_factors),
         sum(panels$says_no_factors) == want$panels)
}

# ---- B11: a few standard errors made tiny -------------------------------------

# The panel must be stopped by the bundle check, with a question, before
# anything is fitted. (Until 2026-12-03 this case expected the fit not to
# converge. FLARE converges on such panels and returns factors that are not
# those of the data, so the input is now checked instead; see README.md.)
if ("B11" %in% cases) {
  want <- expected$B11
  b11 <- run_case(want$spec, "B11")
  has_report <- dir.exists(file.path(b11$workdir, "report"))
  questions_file <- file.path(b11$workdir, "questions.json")
  questions <- if (file.exists(questions_file)) read_json(questions_file) else NULL
  asked <- vapply(questions$questions %||% list(), function(q) q$code, "")
  later <- STAGES[seq(stage_number("bundle") + 1L, length(STAGES))]
  reached <- later[vapply(later, function(s) dir.exists(stage_dir(b11$workdir, s)), TRUE)]
  left <- list.files(b11$workdir, recursive = TRUE)
  factor_output <- grep("(^|/)(fit\\.rds|loadings\\.tsv|scores\\.tsv\\.gz|factors\\.tsv|top_loci\\.tsv)$",
                        left, value = TRUE)
  first <- if (length(questions$questions)) questions$questions[[1L]] else list()
  details$B11 <- list(
    exit_code = b11$code, seconds = b11$seconds, report_directory = has_report,
    asked = I(asked), question_stage = questions$stage, question_text = first$text,
    options = first$options, cells = first$data$cells, traits = length(first$data$traits),
    stages_after_bundle = I(reached), factor_output = I(factor_output))
  record("B11", "exit code", want$exit_code, b11$code, b11$code == want$exit_code)
  record("B11", "question asked", want$question,
         if (length(asked)) paste(asked, collapse = ",") else "none", identical(asked, want$question))
  record("B11", "stages run after the bundle check", "none",
         if (length(reached)) paste(reached, collapse = ",") else "none", !length(reached))
  record("B11", "report bundle", "absent", if (has_report) "present" else "absent", !has_report)
  record("B11", "factor output left in the run directory", 0L, length(factor_output),
         !length(factor_output))
}

# ---- R1: the same specification twice ----------------------------------------

if ("R1" %in% cases) {
  second <- run_case(expected$B1$spec, "B1_second")
  manifests <- lapply(list(b1, second), function(run) {
    file <- file.path(run$workdir, "report", "manifest.json")
    if (file.exists(file)) read_json(file) else NULL
  })
  if (is.null(manifests[[1L]]) || is.null(manifests[[2L]])) {
    record("R1", "tables with the same checksum in two runs", "all", "a run has no report bundle", FALSE)
  } else {
    first <- unlist(manifests[[1L]]$tables)
    again <- unlist(manifests[[2L]]$tables)
    same <- identical(names(first), names(again)) && all(first == again)
    differing <- if (identical(names(first), names(again))) names(first)[first != again] else "table lists differ"
    details$R1 <- list(tables = length(first), differing = I(differing), checksums = as.list(first))
    record("R1", "tables with the same checksum in two runs", paste(length(first), "of", length(first)),
           paste(sum(first == again), "of", length(first)), same)
    # Not part of R1 as written, but the same property seen from the other
    # side: the checksums in the manifest are those of the files on disk.
    on_disk <- vapply(names(again), function(f) sha256_file(file.path(second$workdir, "report", f)), "")
    record("R1", "manifest checksums equal the files on disk", "TRUE", all(on_disk == again),
           all(on_disk == again))
  }
  # Extra check, outside the acceptance criteria: a third call in the first
  # run directory does no work.
  third <- run_case(expected$B1$spec, "B1", fresh = FALSE)
  status <- status_of(third)
  cached <- !is.null(status) && all(vapply(status$stages, function(s) isTRUE(s$cached), TRUE))
  record("extra", "rerun in the same directory is all cache", "TRUE", cached, third$code == 0L && cached)
}

# ---- Results -----------------------------------------------------------------

table <- do.call(rbind, results)
write_tsv(table, file.path(work, "results.tsv"))
details$software <- list(
  pipeline = pipeline_version(home), R = as.character(getRversion()),
  FLARE = as.character(utils::packageVersion("FLARE")))
write_json(details, file.path(work, "details.json"))
say("")
say("Results written to ", file.path(work, "results.tsv"))
unmet <- table[!table$pass, , drop = FALSE]
say(sprintf("BENCHMARK %d criteria, %d not met", nrow(table), nrow(unmet)))
quit(status = if (nrow(unmet)) 1L else 0L)
