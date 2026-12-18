# Stage 5, covariance: the sampling correlation between the selected traits.
#
#   C.tsv, C_se.tsv  traits x traits: the intercept of the bivariate LD score
#                    regression of each pair and its jackknife standard error,
#                    estimated with the variants of the panel left out; the
#                    diagonal of C is 1. No repair towards a positive definite
#                    matrix is made here; the package deals with that.
#   sample_sd.tsv    per trait the standard deviation of all its genome-wide Z
#   pairs.tsv        the regressions behind C, one row per pair
#
# The stage does not stop on an intercept that could not be estimated: the
# cell stays empty, a message names the pair, and stage 6 refuses a C with
# empty cells.

covariance_stage <- function() {
  list(
    name = "covariance",
    available = function(spec) {
      if (identical(spec_entry(spec), "files")) TRUE else "A run that starts from a bundle has no stage covariance."
    },
    questions = character(),
    params = function(spec) list(n_blocks = LDSC_BLOCKS, two_step = LDSC_TWO_STEP),
    inputs = function(ctx) {
      traits <- upstream_table(ctx, "select", "traits.tsv")
      c(list(traits = ctx$upstream("select", "traits.tsv"), variants = ctx$upstream("variants", "variants.tsv")),
        panel_inputs(ctx, traits$trait[traits$selected]))
    },
    output_base = function(ctx) ctx$dir,
    run = run_covariance_stage
  )
}

run_covariance_stage <- function(ctx) {
  reference <- open_reference(ctx$reference_root, ctx$spec$panel$ancestry)
  hm3 <- read_hm3(reference)
  table <- upstream_table(ctx, "select", "traits.tsv")
  ids <- table$trait[table$selected]
  panel <- read_tsv(ctx$from("variants", "variants.tsv"), colClasses = c(variant = "character"))$variant
  traits <- ldsc_traits(ctx, table, ids)

  # the spread of the genome-wide Z of each trait, panel variants included
  spread <- do.call(rbind, lapply(seq_along(ids), function(i) {
    z <- read_harmonized(traits$harmonized[[i]])$z
    z <- z[is.finite(z)]
    data.frame(trait = ids[[i]], sample_sd = stats::sd(z), n_z = length(z), stringsAsFactors = FALSE)
  }))
  write_tsv(spread, file.path(ctx$dir, "sample_sd.tsv"), digits = 17L)

  result <- run_ldsc(ctx, reference, hm3, traits, tasks = "pairs", exclude = panel)
  pairs <- result$pairs
  write_tsv(pairs, file.path(ctx$dir, "pairs.tsv"), digits = 17L)
  C <- pair_matrix(pairs, ids, "intercept", 1)
  C_se <- pair_matrix(pairs, ids, "intercept_se", 0)
  write_tsv(matrix_table(C, "trait"), file.path(ctx$dir, "C.tsv"), digits = 17L)
  write_tsv(matrix_table(C_se, "trait"), file.path(ctx$dir, "C_se.tsv"), digits = 17L)

  empty <- which(upper.tri(C) & (!is.finite(C) | !is.finite(C_se)), arr.ind = TRUE)
  if (nrow(empty)) {
    named <- paste0(ids[empty[, 1L]], " x ", ids[empty[, 2L]])
    ctx$note("warning", "intercept_not_estimated", paste0(
      "The sampling correlation of ", nrow(empty), if (nrow(empty) == 1L) " pair" else " pairs",
      " could not be estimated: ", paste(utils::head(named, 10L), collapse = ", "),
      if (nrow(empty) > 10L) ", ..." else "", "."), list(pairs = as.list(named)))
  }
  largest <- if (length(ids) > 1L) max(abs(C[upper.tri(C)]), na.rm = TRUE) else 0
  ctx$note("info", "covariance_done", paste0(
    "Sampling correlation of ", length(ids), " traits estimated without the ", length(panel),
    " variants of the panel; the largest off-diagonal value is ", format_number(largest), "."),
    list(traits = length(ids), excluded_variants = length(panel), largest_off_diagonal = largest))
  list(outputs = list(C = "C.tsv", C_se = "C_se.tsv", sample_sd = "sample_sd.tsv", pairs = "pairs.tsv"),
       data = c(list(traits = length(ids), pairs = nrow(pairs), not_estimated = nrow(empty),
                     reference = reference_label(reference)), result$record))
}
