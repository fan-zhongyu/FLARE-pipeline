# Stage 2, ldsc: heritability of every candidate trait and genetic correlation
# of every pair, by LD score regression.
#
#   h2.tsv     one row per trait that passed intake: heritability with its
#              standard error and z value (observed scale for a quantitative
#              trait, liability scale with the population prevalence set to the
#              sample prevalence for a binary trait), intercept, mean chi-square
#   pairs.tsv  one row per pair: genetic correlation, the intercept of the
#              genetic covariance regression, their standard errors
#
# A trait or a pair whose regression fails is marked in its row and reported
# in a message; the stage goes on. What to do with such a trait is decided in
# stage 3.
#
# All traits that passed intake are estimated, whatever `include` says: a
# change of `include` or of a threshold then reruns stage 3 and not these
# regressions, which for a hundred traits take hours.

# A table written by an earlier stage; the stage fails when it is not there.
upstream_table <- function(ctx, stage, file) {
  path <- ctx$from(stage, file)
  if (!file.exists(path)) {
    stage_failure("input_missing", paste0("Stage ", stage, " has not written ", file, "."))
  }
  read_tsv(path, colClasses = c(trait = "character"))
}

harmonized_file <- function(id) file.path("harmonized", paste0(id, ".tsv.gz"))

# Inputs shared by the stages that run LD score regression or read the
# harmonized files: the record of the reference package, its HapMap3 table,
# and the harmonized file of each of `traits`.
panel_inputs <- function(ctx, traits) {
  reference <- open_reference(ctx$reference_root, ctx$spec$panel$ancestry)
  inputs <- list(reference = reference_record_input(reference), hm3 = reference_input(reference, "hm3"))
  if (is.null(inputs$hm3)) reference_file(reference, "hm3")   # raises
  for (id in traits) inputs[[paste0("harmonized_", id)]] <- ctx$upstream("intake", harmonized_file(id))
  inputs
}

ldsc_stage <- function() {
  list(
    name = "ldsc",
    available = function(spec) {
      if (identical(spec_entry(spec), "files")) TRUE else "A run that starts from a bundle has no stage ldsc."
    },
    questions = character(),
    params = function(spec) list(n_blocks = LDSC_BLOCKS, two_step = LDSC_TWO_STEP),
    inputs = function(ctx) {
      intake <- upstream_table(ctx, "intake", "intake.tsv")
      c(list(intake = ctx$upstream("intake", "intake.tsv")),
        panel_inputs(ctx, intake$trait[intake$status == "ok"]))
    },
    output_base = function(ctx) ctx$dir,
    run = run_ldsc_stage
  )
}

# Rows of intake.tsv for the traits to run, with the place of their harmonized file.
ldsc_traits <- function(ctx, intake, ids) {
  rows <- intake[match(ids, intake$trait), c("trait", "type", "n_cases", "n_controls"), drop = FALSE]
  rows$harmonized <- ctx$from("intake", harmonized_file(rows$trait))
  rows
}

run_ldsc_stage <- function(ctx) {
  reference <- open_reference(ctx$reference_root, ctx$spec$panel$ancestry)
  hm3 <- read_hm3(reference)
  intake <- upstream_table(ctx, "intake", "intake.tsv")
  ids <- intake$trait[intake$status == "ok"]
  if (!length(ids)) stage_failure("no_traits", "No file passed stage 1, so there is nothing to estimate.")
  traits <- ldsc_traits(ctx, intake, ids)
  result <- run_ldsc(ctx, reference, hm3, traits, tasks = if (length(ids) > 1L) c("h2", "pairs") else "h2")

  h2 <- result$h2[match(ids, result$h2$trait), , drop = FALSE]
  binary <- traits$type == "binary"
  h2$scale <- ifelse(binary, "liability", "observed")
  h2$h2 <- ifelse(binary, h2$h2_liability, h2$h2_observed)
  h2$h2_se <- ifelse(binary, h2$h2_liability_se, h2$h2_observed_se)
  h2$h2_z <- h2$h2 / h2$h2_se
  h2$status[h2$status == "ok" & !is.finite(h2$h2_z)] <- "not_finite"
  h2 <- h2[, c("trait", "status", "scale", "h2", "h2_se", "h2_z", "h2_observed", "h2_observed_se", "intercept",
               "intercept_se", "mean_chisq", "lambda_gc", "ratio", "ratio_se", "snps", "error")]
  write_tsv(h2, file.path(ctx$dir, "h2.tsv"))
  failed <- h2$trait[h2$status != "ok"]
  if (length(failed)) {
    ctx$note("warning", "h2_not_estimated", paste0(
      "Heritability could not be estimated for: ", paste(failed, collapse = ", "), "."),
      list(traits = as.list(failed)))
  }

  pairs <- result$pairs %||% data.frame(trait_1 = character(), trait_2 = character(), status = character(),
                                         rg = numeric(), rg_se = numeric(), rg_status = character(),
                                         intercept = numeric(), intercept_se = numeric(), snps = integer(),
                                         error = character(), stringsAsFactors = FALSE)
  write_tsv(pairs, file.path(ctx$dir, "pairs.tsv"))
  no_rg <- sum(pairs$rg_status != "ok")
  if (no_rg) {
    ctx$note("warning", "rg_not_estimated", paste0(
      no_rg, " of ", nrow(pairs), " genetic correlations could not be estimated or lie far outside [-1, 1]; ",
      "their pairs are marked in pairs.tsv."), list(pairs = no_rg, of = nrow(pairs)))
  }
  ctx$note("info", "ldsc_done", paste0(
    "Heritability of ", sum(h2$status == "ok"), " of ", nrow(h2), " traits and ", nrow(pairs), " pairs estimated."),
    list(traits = nrow(h2), pairs = nrow(pairs)))
  list(outputs = list(h2 = "h2.tsv", pairs = "pairs.tsv"),
       data = c(list(traits = nrow(h2), pairs = nrow(pairs), reference = reference_label(reference)), result$record))
}
