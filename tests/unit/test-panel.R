# Stages 2 to 6 of a run that starts from summary statistics files, on ten
# small made-up traits, each with one known property. LD score regression and
# PLINK are replaced by stand-ins whose results follow from the Z scores by
# simple rules (tests/unit/stubs), so that the tests know what to expect; the
# two real programs are each run once on a small example at the end, where
# they are installed.

panel_hm3 <- function() make_hm3(3000L)

# Z scores of the ten traits. Every trait with signal has 30 strong variants.
panel_z <- function(n) {
  set.seed(5)
  g <- function() stats::rnorm(n)
  hits <- function(z, at, size = 6) {
    z[at] <- size * ifelse(seq_along(at) %% 2L == 0L, -1, 1)
    z
  }
  shared_noise <- g()
  g_height <- g()
  g_bmi <- g()
  height <- hits(g_height + g(), 1:30 * 90L)
  bmi <- hits(g_bmi + 0.6 * shared_noise + 0.8 * g(), 1:30 * 90L + 31L)
  whr <- hits(0.95 * g_bmi + 0.31 * g() + 0.6 * shared_noise + 0.8 * g(), 1:30 * 90L + 31L)
  list(height = height, height_copy = 0.9 * height, bmi = bmi, whr = whr, weak = g(),
       small = hits(g() + g(), 1:30 * 90L + 7L), sparse = hits(g() + g(), 1:30 * 90L + 13L),
       asthma = hits(g() + g(), 1:30 * 90L + 61L), ldl = hits(g() + g(), 1:30 * 90L + 17L), broken = g() + g())
}

# The reference package: the HapMap3 table, placeholder LD score files, and a
# variant list per chromosome for the stand-in of PLINK. `absent` are variants
# the genotype reference does not have.
panel_reference <- function(hm3, absent = character()) {
  root <- new_dir()
  dir <- file.path(root, "EUR")
  dir.create(dir)
  write_tsv(hm3, file.path(dir, "hm3.tsv.gz"))
  for (sub in c("ldscores", "weights", "plink")) dir.create(file.path(dir, sub))
  for (chr in 1:22) {
    here <- hm3[hm3$chr == chr & !hm3$variant %in% absent, ]
    here <- here[order(here$pos_grch37), ]
    write_lines(paste(here$chr, here$variant, 0, here$pos_grch37, here$a1, here$a2, sep = "\t"),
                file.path(dir, "plink", paste0("unit.", chr, ".bim")))
    write_lines("placeholder", file.path(dir, "ldscores", paste0("base.", chr, ".l2.ldscore.gz")))
    write_lines("placeholder", file.path(dir, "weights", paste0("weights.", chr, ".l2.ldscore.gz")))
  }
  expect_identical(write_reference_record(dir, "unit-reference", "1", "EUR"),
                   c("hm3", "ld_scores", "ld_weights", "genotypes"))
  root
}

PANEL_TRAITS <- c("height", "height_copy", "bmi", "whr", "weak", "small", "sparse", "asthma", "ldl", "broken")

panel_run <- function(more = c("selection: {min_hm3_snps: 2500}", "variants: {min_variants: 20}")) {
  hm3 <- panel_hm3()
  z <- panel_z(nrow(hm3))
  dir <- new_dir()
  written <- list()
  for (id in PANEL_TRAITS) {
    written[[id]] <- write_panel_file(hm3, z[[id]], file.path(dir, paste0(id, ".txt.gz")),
                                      n = if (id == "small") 2000L else if (id == "asthma") 30000L else 50000L,
                                      rows = if (id == "sparse") seq(1L, nrow(hm3), by = 2L) else seq_len(nrow(hm3)))
  }
  lines <- vapply(PANEL_TRAITS, function(id) {
    if (id == "asthma") return(paste0("  - {id: asthma, file: asthma.txt.gz, type: binary, n_cases: 3000, n_controls: 27000}"))
    paste0("  - {id: ", id, ", file: ", id, ".txt.gz, type: quantitative", if (id == "ldl") ", include: force_drop" else "", "}")
  }, "")
  write_lines(c("run: {name: unit}", "panel: {ancestry: EUR}", "traits:", lines, more), file.path(dir, "spec.yaml"))
  loaded <- load_spec(file.path(dir, "spec.yaml"))
  stopifnot(!length(loaded$problems))
  # the genotype reference lacks three of the strong variants of height
  absent <- hm3$variant[c(90L, 180L, 270L)]
  run <- new_run(loaded, file.path(dir, "unit.run"), panel_reference(hm3, absent), PIPELINE_HOME)
  write_run_files(run)
  programs <- c(FLARE_RUN_LDSC_PROGRAM = stand_in(dir, "ldsc_stub"), FLARE_RUN_PLINK2 = stand_in(dir, "plink_stub"),
                FLARE_RUN_THREADS = "1")
  list(run = run, dir = dir, hm3 = hm3, z = z, written = written, absent = absent, programs = programs)
}

do_stage <- function(made, name) {
  with_programs(made$programs, quiet(execute_stage(pipeline_stages()[[name]], stage_context(made$run, name))))
}
stage_table <- function(made, stage, file, ...) read_tsv(file.path(stage_dir(made$run$workdir, stage), file), ...)
change_spec <- function(made, from, to) {
  lines <- readLines(file.path(made$dir, "spec.yaml"))
  stopifnot(any(lines == from))
  lines[lines == from] <- to
  write_lines(lines, file.path(made$dir, "spec.yaml"))
  made$run$spec <- load_spec(file.path(made$dir, "spec.yaml"))$spec
  made
}
codes <- function(record) vapply(record$messages, function(m) m$code, "")

test_that("the selection follows its rules on plain tables", {
  s <- spec_defaults()$selection
  candidates <- data.frame(
    trait = c("a", "b", "c", "d", "e", "f", "g"), status = c("ok", "ok", "ok", "ok", "dropped", "ok", "ok"),
    neff = c(9000, 9000, 9000, 4000, 9000, 9000, 9000), hm3_snps = c(9e5, 9e5, 9e5, 9e5, 9e5, 1e5, 9e5),
    include = c("auto", "auto", "auto", "auto", "auto", "auto", "auto"), h2 = 0.2,
    h2_z = c(10, 12, 3, 20, 20, 20, NA), h2_status = c("ok", "ok", "ok", "ok", "not_run", "ok", "failed"),
    stringsAsFactors = FALSE)
  rg <- diag(7)
  dimnames(rg) <- list(candidates$trait, candidates$trait)
  rg["a", "b"] <- rg["b", "a"] <- -0.97    # a duplicate by its size, whatever the sign
  rg["b", "c"] <- rg["c", "b"] <- 0.8
  rg["a", "c"] <- rg["c", "a"] <- NA       # not estimated: used for nothing
  out <- select_traits(candidates, rg, s)
  expect_identical(out$reason, c("duplicate", "selected", "selected", "low_neff", "dropped_at_intake", "few_variants",
                                 "h2_not_estimated"))
  expect_identical(out$detail[[1L]], "rg -0.97 with b")     # the lower z value of the two goes
  expect_identical(out$flags, c("", "high_rg", "weak_h2;high_rg", "", "", "", ""))
  expect_identical(out$high_rg_with[2:3], c("c (0.8)", "b (0.8)"))

  # a forced trait is kept against every threshold and takes precedence over its duplicate
  candidates$include[c(1L, 4L, 7L)] <- "force_keep"
  out <- select_traits(candidates, rg, s)
  expect_identical(out$reason[c(1L, 2L, 4L, 7L)], c("forced_keep", "duplicate", "forced_keep", "forced_keep"))
  expect_identical(out$flags[[7L]], "h2_not_estimated")
  candidates$include[[2L]] <- "force_keep"
  out <- select_traits(candidates, rg, s)
  expect_identical(out$flags[1:2], c("duplicate_kept", "high_rg;duplicate_kept"))
  candidates$include[[2L]] <- "force_drop"
  expect_identical(select_traits(candidates, rg, s)$reason[1:2], c("forced_keep", "forced_drop"))
  # thresholds are those of the run specification
  s$duplicate_rg <- 0.99
  s$flag_rg <- 0.99
  candidates$include <- "auto"
  out <- select_traits(candidates, rg, s)
  expect_identical(out$reason[1:3], c("selected", "selected", "selected"))
  expect_identical(out$flags[1:2], c("", ""))
})

test_that("stages 2 to 6 build the bundle of a panel from summary statistics files", {
  made <- panel_run()
  expect_identical(do_stage(made, "intake")$status, "done")

  # stage 2: every trait that passed intake is estimated; a failure is marked and reported, not fatal
  record <- do_stage(made, "ldsc")
  expect_identical(record$status, "done")
  h2 <- stage_table(made, "ldsc", "h2.tsv")
  expect_identical(h2$trait, PANEL_TRAITS)
  expect_identical(h2$status[h2$trait == "broken"], "failed")
  expect_true("h2_not_estimated" %in% codes(record))
  expect_identical(h2$scale[h2$trait == "asthma"], "liability")
  expect_equal(h2$h2[h2$trait == "asthma"], 2 * h2$h2_observed[h2$trait == "asthma"], tolerance = 1e-5)
  expect_equal(h2$h2_z[h2$trait == "height"], 10 * (mean(made$z$height^2) - 1), tolerance = 1e-4)
  pairs <- stage_table(made, "ldsc", "pairs.tsv")
  expect_identical(nrow(pairs), 45L)
  expect_false(dir.exists(file.path(stage_dir(made$run$workdir, "ldsc"), "work")))   # the copies for LDSC are removed

  # stage 3
  record <- do_stage(made, "select")
  expect_identical(record$status, "done")
  traits <- stage_table(made, "select", "traits.tsv", colClasses = c(detail = "character", flags = "character"))
  reason <- stats::setNames(traits$reason, traits$trait)
  expect_identical(unname(reason[PANEL_TRAITS]),
                   c("selected", "duplicate", "selected", "selected", "selected", "low_neff", "few_variants",
                     "selected", "forced_drop", "h2_not_estimated"))
  expect_match(traits$detail[traits$trait == "height_copy"], "^rg 1 with height$")
  expect_identical(traits$flags[traits$trait %in% c("bmi", "whr")], c("high_rg", "high_rg"))
  expect_match(traits$flags[traits$trait == "weak"], "weak_h2")
  expect_equal(traits$neff[traits$trait == "asthma"], 2 * 3000 * 27000 / 30000)
  selected <- traits$trait[traits$selected]
  expect_identical(selected, c("height", "bmi", "whr", "weak", "asthma"))

  # stage 4: candidates have an estimate in every selected trait and a small P in one of them;
  # the stand-in keeps the smallest P within 250 kb
  record <- do_stage(made, "variants")
  expect_identical(record$status, "done")
  panel <- stage_table(made, "variants", "variants.tsv", colClasses = c(effect_allele = "character", other_allele = "character"))
  p <- 2 * stats::pnorm(-abs(do.call(cbind, made$z[selected])))
  min_p <- apply(p, 1L, min)
  candidate <- min_p < 1e-5
  expect_gt(sum(candidate), 80L)
  expect_true(all(panel$variant %in% made$hm3$variant[candidate]))
  expect_false(any(panel$variant %in% made$absent))
  expect_identical(record$data$not_in_genotypes, 3L)
  expect_true("candidates_not_in_genotypes" %in% codes(record))
  expect_equal(panel$min_p, min_p[match(panel$variant, made$hm3$variant)], tolerance = 1e-12)
  expect_identical(panel$effect_allele, made$hm3$a1[match(panel$variant, made$hm3$variant)])
  expect_false(is.unsorted(order(panel$chr, panel$pos_grch37)))
  for (i in which(candidate & !made$hm3$variant %in% made$absent)) {
    near <- panel$chr == made$hm3$chr[[i]] & abs(panel$pos_grch37 - made$hm3$pos_grch37[[i]]) <= 250000
    if (made$hm3$variant[[i]] %in% panel$variant) expect_identical(sum(near), 1L)   # no second lead inside its window
    else expect_true(any(near & panel$min_p <= min_p[[i]]))                         # removed for a lead with a smaller P
  }
  audit <- stage_table(made, "variants", "clumping.tsv")
  expect_identical(sum(audit$leads), nrow(panel))
  expect_identical(sum(audit$candidates), sum(candidate))

  # stage 5: intercepts with the panel left out, and the spread of all Z
  record <- do_stage(made, "covariance")
  expect_identical(record$status, "done")
  C <- stage_table(made, "covariance", "C.tsv")
  expect_identical(C$trait, selected)
  Cm <- as.matrix(C[, -1L])
  expect_equal(unname(diag(Cm)), rep(1, 5L))
  expect_equal(unname(Cm), unname(t(Cm)))
  cov_pairs <- stage_table(made, "covariance", "pairs.tsv")
  expect_identical(nrow(cov_pairs), 10L)
  expect_true(all(cov_pairs$snps == nrow(made$hm3) - nrow(panel)))
  rest <- !made$hm3$variant %in% panel$variant
  quiet_cells <- rest & abs(made$z$bmi) < 1.5 & abs(made$z$whr) < 1.5
  expect_equal(unname(Cm[selected == "bmi", selected == "whr"]),
               stats::cor(made$z$bmi[quiet_cells], made$z$whr[quiet_cells]), tolerance = 1e-8)
  expect_gt(unname(Cm[selected == "bmi", selected == "whr"]), 0.2)
  spread <- stage_table(made, "covariance", "sample_sd.tsv")
  expect_equal(spread$sample_sd, unname(vapply(made$z[selected], stats::sd, 0)), tolerance = 1e-10)

  # stage 6: the matrices are those of the files, to the last digit
  record <- do_stage(made, "bundle")
  expect_identical(record$status, "done")
  bundle <- readRDS(file.path(stage_dir(made$run$workdir, "bundle"), "bundle.rds"))
  expect_identical(dimnames(bundle$B), list(panel$variant, selected))
  at <- match(panel$variant, made$hm3$variant)
  for (id in selected) {
    expect_lt(max(abs(bundle$B[, id] - made$written[[id]]$beta[at])), 1e-12)
    expect_lt(max(abs(bundle$SE[, id] - made$written[[id]]$se[at])), 1e-12)
  }
  expect_equal(unname(bundle$C), unname(Cm), tolerance = 1e-12)
  expect_equal(unname(bundle$sample_sd), spread$sample_sd, tolerance = 1e-12)
  expect_identical(names(bundle$variants), c("variant", "chr", "pos_grch37", "pos_grch38", "effect_allele",
                                             "other_allele", "min_p"))
  expect_identical(bundle$traits$type, c("quantitative", "quantitative", "quantitative", "quantitative", "binary"))
  expect_equal(bundle$rg["bmi", "whr"], pairs$rg[pairs$trait_1 == "bmi" & pairs$trait_2 == "whr"], tolerance = 1e-5)
  expect_identical(nrow(bundle$candidates), 10L)
  check <- read_json(file.path(stage_dir(made$run$workdir, "bundle"), "bundle_check.json"))
  expect_identical(c(check$variants, check$traits), c(nrow(panel), 5L))

  # a changed threshold reruns the selection and not the regressions before it
  stages <- pipeline_stages()
  made <- change_spec(made, "selection: {min_hm3_snps: 2500}", "selection: {min_hm3_snps: 2500, flag_rg: 0.9}")
  expect_true(stage_is_cached(stages$ldsc, stage_context(made$run, "ldsc")))
  expect_false(stage_is_cached(stages$select, stage_context(made$run, "select")))
  do_stage(made, "select")
  traits <- stage_table(made, "select", "traits.tsv", colClasses = c(flags = "character"))
  expect_false(any(grepl("high_rg", traits$flags)))
})

test_that("too few traits or too few variants stop the run with a question", {
  made <- panel_run()
  for (name in c("intake", "ldsc")) do_stage(made, name)
  few <- change_spec(made, "selection: {min_hm3_snps: 2500}", "selection: {min_hm3_snps: 2500, min_traits: 6}")
  record <- do_stage(few, "select")
  expect_identical(record$status, "question")
  expect_identical(record$questions[[1L]]$code, "too_few_traits")
  expect_length(record$questions[[1L]]$options, 0L)
  expect_identical(record$questions[[1L]]$data$selected, 5L)
  expect_match(record$questions[[1L]]$text, "5 of 10 candidate traits")
  # forcing a trait is one way on
  more <- change_spec(few, "  - {id: small, file: small.txt.gz, type: quantitative}",
                      "  - {id: small, file: small.txt.gz, type: quantitative, include: force_keep}")
  expect_identical(do_stage(more, "select")$status, "done")

  do_stage(made, "select")
  few <- change_spec(made, "variants: {min_variants: 20}", "variants: {min_variants: 2000}")
  record <- do_stage(few, "variants")
  expect_identical(record$status, "question")
  expect_identical(record$questions[[1L]]$code, "too_few_variants")
  expect_gt(record$questions[[1L]]$data$candidates, 80L)
  # without a candidate the stage asks as well, and never calls PLINK
  none <- change_spec(few, "variants: {min_variants: 2000}", "variants: {min_variants: 20, min_p: 1.0e-40}")
  record <- with_programs(c(FLARE_RUN_PLINK2 = "/nonexistent/plink2"),
                          quiet(execute_stage(pipeline_stages()$variants, stage_context(none$run, "variants"))))
  expect_identical(record$status, "question")
  expect_identical(record$questions[[1L]]$data$variants, 0L)
})

test_that("missing programs and a damaged reference are told apart from results", {
  made <- panel_run()
  do_stage(made, "intake")
  record <- with_programs(c(FLARE_RUN_LDSC_PROGRAM = "", FLARE_RUN_LDSC_PYTHON = "", FLARE_RUN_LDSC_HOME = ""),
                          quiet(execute_stage(pipeline_stages()$ldsc, stage_context(made$run, "ldsc"))))
  expect_identical(record$status, "failed")
  expect_identical(codes(record), "ldsc_missing")
  # a reference file that no longer has its recorded checksum
  write_lines("edited", file.path(made$run$reference_root, "EUR", "ldscores", "base.7.l2.ldscore.gz"))
  record <- do_stage(made, "ldsc")
  expect_identical(codes(record), "reference_checksum")
})

# The two real programs, each on a small example where they are installed
# (FLARE_RUN_LDSC_PYTHON, FLARE_RUN_LDSC_HOME, FLARE_RUN_PLINK2 set, see
# environment/README.md). The Z scores follow the model of LD score
# regression: a variance that grows with the LD score, two traits (a, b) that
# share part of their genetic effects and part of their samples, and a third
# (c) on its own. Genotypes are random, except that one strong variant is an
# exact copy of its stronger neighbour 10 kb away.
real_programs <- function() {
  c(FLARE_RUN_LDSC_PYTHON = Sys.getenv("FLARE_RUN_LDSC_PYTHON"), FLARE_RUN_LDSC_HOME = Sys.getenv("FLARE_RUN_LDSC_HOME"),
    FLARE_RUN_PLINK2 = Sys.getenv("FLARE_RUN_PLINK2"), FLARE_RUN_LDSC_PROGRAM = "", FLARE_RUN_THREADS = "2")
}

real_world <- function() {
  hm3 <- make_hm3(3000L)
  lead <- 1500L
  copy <- 1501L
  hm3$chr[copy] <- hm3$chr[lead]
  hm3$pos_grch37[copy] <- hm3$pos_grch37[lead] + 10000L
  hm3$pos_grch38[copy] <- hm3$pos_grch38[lead] + 10000L
  set.seed(77)
  n <- nrow(hm3)
  ld <- stats::runif(n, 1, 30)
  g1 <- stats::rnorm(n)
  e1 <- stats::rnorm(n)
  z <- list(a = sqrt(0.3 * ld) * g1 + e1,
            b = sqrt(0.3 * ld) * (0.6 * g1 + 0.8 * stats::rnorm(n)) + 0.4 * e1 + sqrt(1 - 0.16) * stats::rnorm(n),
            c = sqrt(0.3 * ld) * stats::rnorm(n) + stats::rnorm(n))
  z$a[c(lead, copy)] <- c(12, 10)
  z$b[c(lead, copy)] <- z$c[c(lead, copy)] <- 0.5

  root <- new_dir()
  dir <- file.path(root, "EUR")
  for (sub in c("ldscores", "weights", "plink", "vcf")) dir.create(file.path(dir, sub), recursive = TRUE)
  write_tsv(hm3, file.path(dir, "hm3.tsv.gz"))
  set.seed(78)
  genotypes <- matrix(sample(c("0/0", "0/1", "1/1"), n * 200L, replace = TRUE, prob = c(0.36, 0.48, 0.16)), n, 200L)
  genotypes[copy, ] <- genotypes[lead, ]
  for (chr in 1:22) {
    here <- which(hm3$chr == chr)
    here <- here[order(hm3$pos_grch37[here])]
    scores <- data.frame(CHR = chr, SNP = hm3$variant[here], BP = hm3$pos_grch37[here], L2 = ld[here])
    write_tsv(scores, file.path(dir, "ldscores", paste0("base.", chr, ".l2.ldscore.gz")), digits = 17L)
    write_tsv(scores, file.path(dir, "weights", paste0("weights.", chr, ".l2.ldscore.gz")), digits = 17L)
    write_lines(as.character(length(here)), file.path(dir, "ldscores", paste0("base.", chr, ".l2.M_5_50")))
    vcf <- file.path(dir, "vcf", paste0(chr, ".vcf"))
    write_lines(c("##fileformat=VCFv4.2", "##FORMAT=<ID=GT,Number=1,Type=String,Description=\"Genotype\">",
                  paste(c("#CHROM", "POS", "ID", "REF", "ALT", "QUAL", "FILTER", "INFO", "FORMAT", paste0("s", 1:200)), collapse = "\t"),
                  paste(chr, hm3$pos_grch37[here], hm3$variant[here], hm3$a2[here], hm3$a1[here], ".", ".", ".", "GT",
                        apply(genotypes[here, , drop = FALSE], 1L, paste, collapse = "\t"), sep = "\t")), vcf)
    status <- system2(Sys.getenv("FLARE_RUN_PLINK2"), c("--vcf", shQuote(vcf), "--make-bed", "--out",
                                                        shQuote(file.path(dir, "plink", paste0("unit.", chr)))),
                      stdout = FALSE, stderr = FALSE)
    stopifnot(status == 0L)
  }
  unlink(file.path(dir, "vcf"), recursive = TRUE)
  unlink(list.files(file.path(dir, "plink"), pattern = "\\.log$", full.names = TRUE))
  write_reference_record(dir, "unit-reference", "1", "EUR")
  record <- read_json(file.path(dir, "reference.json"))
  stopifnot(identical(record$files$ld_scores$prefix, "ldscores/base."), length(record$files$ld_scores$files) == 44L,
            identical(record$files$genotypes$prefix, "plink/unit."), length(record$files$genotypes$files) == 66L)

  work <- new_dir()
  for (id in names(z)) write_panel_file(hm3, z[[id]], file.path(work, paste0(id, ".txt.gz")), n = 3000L)
  write_lines(c("run: {name: unit}", "panel: {ancestry: EUR}", "traits:",
                paste0("  - {id: ", names(z), ", file: ", names(z), ".txt.gz, type: quantitative}"),
                "selection: {min_neff: 1000, min_hm3_snps: 2500}", "variants: {min_variants: 20}"),
              file.path(work, "spec.yaml"))
  loaded <- load_spec(file.path(work, "spec.yaml"))
  stopifnot(!length(loaded$problems))
  run <- new_run(loaded, file.path(work, "unit.run"), root, PIPELINE_HOME)
  write_run_files(run)
  list(run = run, dir = work, hm3 = hm3, z = z, lead = hm3$variant[lead], copy = hm3$variant[copy], programs = real_programs())
}

test_that("the pinned LDSC code and PLINK 2 run through the pipeline on a small example", {
  programs <- real_programs()
  skip_if_not(all(nzchar(programs[1:3])) && all(file.exists(programs[1:3])), "LDSC or PLINK 2 is not set up here")
  made <- real_world()
  expect_identical(do_stage(made, "intake")$status, "done")

  record <- do_stage(made, "ldsc")
  expect_identical(record$status, "done")
  expect_match(record$data$ldsc_code_sha256, "^[0-9a-f]{64}$")
  h2 <- stage_table(made, "ldsc", "h2.tsv")
  expect_identical(h2$status, c("ok", "ok", "ok"))
  expect_true(all(h2$snps == 3000L))
  expect_true(all(h2$h2 > 0.1 & h2$h2 < 0.6))            # 0.3 by construction
  expect_true(all(h2$h2_z > 4))
  pairs <- stage_table(made, "ldsc", "pairs.tsv")
  expect_identical(paste(pairs$trait_1, pairs$trait_2), c("a b", "a c", "b c"))
  expect_identical(pairs$rg_status, c("ok", "ok", "ok"))
  expect_true(pairs$rg[[1L]] > 0.3 && pairs$rg[[1L]] < 0.9)          # 0.6 by construction
  expect_true(pairs$intercept[[1L]] > 0.15 && pairs$intercept[[1L]] < 0.65)   # 0.4 by construction
  expect_true(all(abs(pairs$intercept[2:3]) < 0.25))

  expect_identical(do_stage(made, "select")$status, "done")
  record <- do_stage(made, "variants")
  expect_identical(record$status, "done")
  panel <- stage_table(made, "variants", "variants.tsv")
  min_p <- apply(2 * stats::pnorm(-abs(do.call(cbind, made$z))), 1L, min)
  candidates <- made$hm3$variant[min_p < 1e-5]
  expect_true(made$lead %in% panel$variant)
  expect_false(made$copy %in% panel$variant)              # in complete linkage disequilibrium with the lead
  expect_setequal(panel$variant, setdiff(candidates, made$copy))

  record <- do_stage(made, "covariance")
  expect_identical(record$status, "done")
  cov_pairs <- stage_table(made, "covariance", "pairs.tsv")
  expect_true(all(cov_pairs$snps == 3000L - nrow(panel)))
  expect_true(all(is.finite(cov_pairs$intercept) & cov_pairs$intercept_se > 0))
  expect_identical(do_stage(made, "bundle")$status, "done")
})

test_that("the tools take a session from summary statistics files to a checked bundle", {
  made <- panel_run()
  stages <- pipeline_stages()
  session <- open_session(new_dir(), PIPELINE_HOME, reference = made$run$reference_root, stages = stages,
                          runner = run_stage_inprocess(stages), check_flare = FALSE)
  file.copy(list.files(made$dir, pattern = "\\.txt\\.gz$", full.names = TRUE), session$files)
  spec <- function(selection) {
    lines <- readLines(file.path(made$dir, "spec.yaml"))
    lines <- sub("file: ", "file: files/", lines, fixed = TRUE)
    lines[lines == "run: {name: unit}"] <- "run: {name: lipids}"
    lines[lines == "selection: {min_hm3_snps: 2500}"] <- selection
    paste(lines, collapse = "\n")
  }
  with_programs(made$programs, {
    checked <- call_tool(session, "check_inputs", list(spec = spec("selection: {min_hm3_snps: 2500, min_traits: 6}")))
    expect_true(checked$ok)
    expect_identical(checked$entry, "files")
    expect_length(checked$traits$rows, 10L)
    expect_identical(checked$traits$rows[[1L]]$status, "ok")
    expect_identical(checked$traits$source$stage, "intake")

    asked <- call_tool(session, "select_traits", list(run = "lipids"))
    expect_identical(asked$state, "question")
    expect_identical(asked$questions[[1L]]$code, "too_few_traits")
    # nothing to store for this question: the run specification is what changes
    refused <- call_tool(session, "answer_question", list(run = "lipids", code = "too_few_traits", value = "go on"))
    expect_false(refused$ok)
    expect_identical(refused$error$code, "answer_in_specification")

    expect_true(call_tool(session, "check_inputs", list(spec = spec("selection: {min_hm3_snps: 2500}")))$ok)
    selected <- call_tool(session, "select_traits", list(run = "lipids"))
    expect_identical(selected$state, "done")
    rows <- selected$traits$rows
    expect_length(rows, 10L)
    expect_identical(sum(vapply(rows, function(r) isTRUE(r$selected), NA)), 5L)
    expect_identical(Filter(function(r) r$trait == "height_copy", rows)[[1L]]$reason, "duplicate")

    built <- call_tool(session, "build_panel", list(run = "lipids"))
    expect_identical(built$state, "done")
    expect_identical(built$panel$traits, 5L)
    expect_identical(built$variant_selection$variants, built$panel$variants)
    expect_identical(built$variant_selection$not_in_genotypes, 3L)
    expect_identical(built$variant_selection$source$stage, "variants")
    status <- call_tool(session, "get_status", list(run = "lipids"))
    expect_true(status$ok)
  })
})
