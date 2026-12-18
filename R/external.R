# Programs outside R: LD score regression (Python, the pinned LDSC code) and
# PLINK 2. Where they are is a matter of the machine, not of a run, so it is
# read from the environment:
#
#   FLARE_RUN_LDSC_PYTHON   the Python of the environment LDSC runs in
#   FLARE_RUN_LDSC_HOME     the directory of the pinned LDSC code (ldsc.py, ldscore/)
#   FLARE_RUN_LDSC_PROGRAM  optional: a program run in place of python/ldsc_job.py;
#                           it gets the job description as its only argument
#   FLARE_RUN_PLINK2        the PLINK 2 program
#   FLARE_RUN_THREADS       worker processes for the pairwise regressions; without
#                           it the count Slurm gave the job, and 1 outside a job

LDSC_BLOCKS <- 200L     # jackknife blocks, as in the earlier panels
LDSC_TWO_STEP <- 30L    # cut-off of the two-step estimator in the pairwise regressions

run_threads <- function() {
  for (name in c("FLARE_RUN_THREADS", "SLURM_CPUS_PER_TASK")) {
    value <- suppressWarnings(as.integer(Sys.getenv(name, "")))
    if (!is.na(value) && value >= 1L) return(value)
  }
  1L
}

# Run a program; its output goes to `log`. A non-zero exit code fails the
# stage with the end of the log.
run_program <- function(program, args, log, what, diagnostics = character()) {
  status <- suppressWarnings(system2(program, shQuote(args), stdout = log, stderr = log))
  if (!identical(as.integer(status), 0L)) {
    tail <- if (file.exists(log)) utils::tail(readLines(log, warn = FALSE), 15L) else character()
    stage_failure("program_failed", paste0(
      what, " ended with exit code ", status, ". The end of its log: ", paste(tail, collapse = " | ")),
      data = list(program = basename(program), exit_code = as.integer(status)),
      diagnostics = diagnostics)
  }
  invisible(TRUE)
}

# The command that runs an LDSC job, and what is recorded about the code behind it.
ldsc_program <- function(home) {
  stand_in <- Sys.getenv("FLARE_RUN_LDSC_PROGRAM", "")
  if (nzchar(stand_in)) {
    return(list(program = stand_in, args = character(), ldsc_home = Sys.getenv("FLARE_RUN_LDSC_HOME", ""),
                record = list(program = basename(stand_in))))
  }
  python <- Sys.getenv("FLARE_RUN_LDSC_PYTHON", "")
  code <- Sys.getenv("FLARE_RUN_LDSC_HOME", "")
  if (!nzchar(python) || !nzchar(code)) {
    stage_failure("ldsc_missing", paste0(
      "LD score regression is not set up: set FLARE_RUN_LDSC_PYTHON to the Python of the LDSC environment ",
      "and FLARE_RUN_LDSC_HOME to the directory of the LDSC code."))
  }
  files <- file.path(code, c("ldsc.py", file.path("ldscore", c("sumstats.py", "regressions.py", "jackknife.py",
                                                                  "irwls.py", "parse.py"))))
  if (!file.exists(python) || !all(file.exists(files))) {
    stage_failure("ldsc_missing", paste0(
      "LD score regression was not found where FLARE_RUN_LDSC_PYTHON and FLARE_RUN_LDSC_HOME point."))
  }
  # one checksum over the files the regressions run through, so that a report
  # can say which LDSC code its numbers come from
  code_sum <- sha256_text(paste(vapply(files, sha256_file, ""), collapse = ""))
  list(program = python, args = file.path(home, "python", "ldsc_job.py"), ldsc_home = code,
       record = list(program = "ldsc_job.py", ldsc_code_sha256 = code_sum))
}

# Summary statistics of one trait in the form LDSC reads: SNP, A1, A2, N, Z,
# the alleles being those of the reference, to which stage 1 aligned the effect.
write_ldsc_sumstats <- function(harmonized, hm3, path) {
  table <- read_harmonized(harmonized)
  at <- match(table$variant, hm3$variant)
  keep <- is.finite(table$z) & is.finite(table$n) & !is.na(at)
  out <- data.frame(SNP = table$variant[keep], A1 = hm3$a1[at[keep]], A2 = hm3$a2[at[keep]],
                    N = table$n[keep], Z = table$z[keep], stringsAsFactors = FALSE)
  data.table::fwrite(out, path, sep = "\t", quote = FALSE, na = "NA", compress = "gzip")
  invisible(path)
}

read_harmonized <- function(path) {
  as.data.frame(data.table::fread(cmd = paste("gzip -dc", shQuote(path)), sep = "\t", header = TRUE,
                                  na.strings = "NA", showProgress = FALSE,
                                  colClasses = list(character = "variant")),
                stringsAsFactors = FALSE)
}

# Run LD score regression for a list of traits. `traits` is a data frame with
# trait, type, n_cases, n_controls and the harmonized file of each. Returns the
# tables the program wrote (h2 and pairs, whichever were asked for).
run_ldsc <- function(ctx, reference, hm3, traits, tasks, exclude = NULL) {
  program <- ldsc_program(ctx$home)
  work <- file.path(ctx$dir, "work")
  ensure_dir(work)
  on.exit(remove_path(work), add = TRUE)
  out <- file.path(ctx$dir, "ldsc")
  ensure_dir(out)
  items <- lapply(seq_len(nrow(traits)), function(i) {
    file <- file.path(work, paste0(traits$trait[[i]], ".sumstats.gz"))
    write_ldsc_sumstats(traits$harmonized[[i]], hm3, file)
    binary <- identical(traits$type[[i]], "binary")
    list(id = traits$trait[[i]], sumstats = file,
         prevalence = if (binary) traits$n_cases[[i]] / (traits$n_cases[[i]] + traits$n_controls[[i]]) else NULL)
  })
  exclude_file <- NULL
  if (length(exclude)) {
    exclude_file <- file.path(work, "exclude.txt")
    writeLines(exclude, exclude_file)
  }
  job <- list(ldsc_home = program$ldsc_home,
              ref_ld_chr = reference_prefix(reference, "ld_scores"),
              w_ld_chr = reference_prefix(reference, "ld_weights"),
              n_blocks = LDSC_BLOCKS, two_step = LDSC_TWO_STEP, traits = items, tasks = I(tasks),
              exclude = exclude_file, threads = run_threads(), out = out)
  job_file <- file.path(work, "job.json")
  writeLines(jsonlite::toJSON(job, auto_unbox = TRUE, null = "null", digits = NA), job_file)
  run_program(program$program, c(program$args, job_file), file.path(ctx$dir, "ldsc.log"), "LD score regression",
              diagnostics = "ldsc.log")
  result <- list(record = program$record)
  for (task in tasks) {
    file <- file.path(out, paste0(task, ".tsv"))
    if (!file.exists(file)) {
      stage_failure("program_failed", paste0("LD score regression ended without writing ", task, ".tsv."),
                    diagnostics = "ldsc.log")
    }
    result[[task]] <- read_tsv(file)
  }
  result
}

# A symmetric traits x traits matrix from the rows of a pair table.
pair_matrix <- function(pairs, traits, column, diagonal) {
  m <- matrix(NA_real_, length(traits), length(traits), dimnames = list(traits, traits))
  diag(m) <- diagonal
  i <- match(pairs$trait_1, traits)
  j <- match(pairs$trait_2, traits)
  use <- !is.na(i) & !is.na(j)
  value <- suppressWarnings(as.numeric(pairs[[column]]))
  m[cbind(i[use], j[use])] <- value[use]
  m[cbind(j[use], i[use])] <- value[use]
  m
}

# PLINK 2: lead variants of one chromosome. `p` is named by variant; `dir` is
# a directory inside the stage's own, where PLINK's files and logs stay.
# Returns the variants PLINK kept as index variants of their clump.
plink_clump <- function(plink, bfile, p, r2, kb, dir, tag) {
  input <- file.path(dir, paste0(tag, ".tsv"))
  ids <- file.path(dir, paste0(tag, ".ids"))
  out <- file.path(dir, tag)
  # a P of exactly zero cannot be ranked by PLINK; the floor keeps the order
  data.table::fwrite(data.frame(SNP = names(p), P = pmax(p, 1e-300)), input, sep = "\t", quote = FALSE)
  writeLines(names(p), ids)
  logs <- file.path(basename(dir), paste0(tag, c(".stdout", ".log")))
  run_program(plink, c("--bfile", bfile, "--extract", ids, "--clump", input, "--clump-id-field", "SNP",
                       "--clump-p-field", "P", "--clump-p1", "1", "--clump-p2", "1",
                       "--clump-r2", format(r2), "--clump-kb", format(kb), "--clump-unphased",
                       "--threads", "1", "--memory", "4096", "--out", out),
              paste0(out, ".stdout"), paste0("PLINK 2 (", tag, ")"), diagnostics = logs)
  result <- paste0(out, ".clumps")
  if (!file.exists(result)) {
    stage_failure("program_failed", paste0("PLINK 2 wrote no clump file for ", tag, "."), diagnostics = logs)
  }
  leads <- as.data.frame(data.table::fread(result, header = TRUE, showProgress = FALSE), stringsAsFactors = FALSE)
  unlink(c(input, ids))
  as.character(leads[["ID"]])
}

plink_program <- function() {
  plink <- Sys.getenv("FLARE_RUN_PLINK2", "")
  if (!nzchar(plink) || !file.exists(plink)) {
    stage_failure("plink_missing", "PLINK 2 is not set up: set FLARE_RUN_PLINK2 to the program.")
  }
  plink
}
