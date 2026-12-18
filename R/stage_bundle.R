# Stage 6, bundle: the matrices of a panel, checked.
#
# A run that starts from summary statistics files assembles the bundle here
# from the results of stages 1 to 5. A run that starts from a prepared bundle
# enters here: the file is read. Either way the bundle then goes through the
# same checks and is written in one fixed layout for the later stages.
#
# A bundle file is an R list saved with saveRDS():
#   B, SE       variants x traits, with variant and trait names; required
#   C           traits x traits sampling correlation, named, unit diagonal;
#               required (give an identity matrix for traits measured in
#               samples that do not overlap, so that this is a statement and
#               not an omission)
#   C_se, sample_sd   standard errors of C and the per-trait standard
#               deviation of Z-scores; both or neither
#   mask        optional logical variants x traits matrix, TRUE = observed
#   variants    optional table, one row per variant: variant, chr,
#               pos_grch37, pos_grch38, effect_allele, other_allele,
#               nearest_gene, min_p (any subset of the columns after the first)
#   traits      optional table, one row per trait: trait, name, type, n,
#               n_cases, n_controls, neff, h2, h2_z
#   rg, rg_se   optional traits x traits genetic correlation
#   build       "GRCh37" or "GRCh38": the build of the columns CHR and BP of
#               bundles in the layout of the earlier cohort bundles
# The tables `selected_snps` and `trait_metadata` of the earlier cohort
# bundles are read as well.
#
# Two kinds of checks are made. A bundle that is malformed (dimensions, names,
# missing values, C) fails the stage. A bundle that is well formed but holds
# standard errors far smaller than their trait and their variant account for
# is asked about (question se_outliers): the pipeline cannot tell a mistake
# in a file from an unusual but correct study, and it does not fit such a
# bundle on a guess.

bundle_stage <- function() {
  list(
    name = "bundle",
    available = function(spec) TRUE,
    questions = "se_outliers",
    params = function(spec) list(entry = spec_entry(spec), se_ratio = spec$checks$se_ratio),
    inputs = function(ctx) {
      if (identical(spec_entry(ctx$spec), "bundle")) {
        return(list(bundle = input_file(paste0("spec:", ctx$spec$bundle),
                                        resolve_path(ctx$spec$bundle, ctx$spec_dir))))
      }
      traits <- upstream_table(ctx, "select", "traits.tsv")
      inputs <- list(traits = ctx$upstream("select", "traits.tsv"),
                     variants = ctx$upstream("variants", "variants.tsv"),
                     C = ctx$upstream("covariance", "C.tsv"), C_se = ctx$upstream("covariance", "C_se.tsv"),
                     sample_sd = ctx$upstream("covariance", "sample_sd.tsv"),
                     pairs = ctx$upstream("ldsc", "pairs.tsv"))
      for (id in traits$trait[traits$selected]) {
        inputs[[paste0("harmonized_", id)]] <- ctx$upstream("intake", harmonized_file(id))
      }
      inputs
    },
    output_base = function(ctx) ctx$dir,
    run = run_bundle_stage
  )
}

# Rename the columns of a table given under one of several names.
rename_columns <- function(table, map) {
  for (new in names(map)) {
    old <- intersect(map[[new]], names(table))
    if (!new %in% names(table) && length(old)) names(table)[names(table) == old[[1L]]] <- new
  }
  table
}

# The variant table in the layout of the pipeline, in the row order of B.
normalize_variant_table <- function(bundle, ids, fail) {
  table <- bundle[["variants"]] %||% bundle[["selected_snps"]]
  empty <- data.frame(variant = ids, stringsAsFactors = FALSE)
  if (is.null(table)) return(empty)
  table <- as.data.frame(table, stringsAsFactors = FALSE)
  table <- rename_columns(table, list(variant = c("SNP", "rsid", "id")))
  if (!"variant" %in% names(table)) {
    fail("variants", "the variant table has no column `variant` (or SNP).")
    return(empty)
  }
  table$variant <- as.character(table$variant)
  if (anyDuplicated(table$variant) || !setequal(table$variant, ids)) {
    fail("variants", "the variant table does not list exactly the variants of B, once each.")
    return(empty)
  }
  table <- table[match(ids, table$variant), , drop = FALSE]
  # Earlier bundles carry CHR and BP without saying which build; they are
  # used only when the bundle states it.
  build <- bundle[["build"]]
  if ("BP" %in% names(table) && !any(c("pos_grch37", "pos_grch38") %in% names(table)) &&
      is_string(build) && build %in% c("GRCh37", "GRCh38")) {
    names(table)[names(table) == "BP"] <- if (build == "GRCh37") "pos_grch37" else "pos_grch38"
  }
  table <- rename_columns(table, list(chr = "CHR", effect_allele = "A1", other_allele = "A2",
                                      min_p = "min_P"))
  keep <- intersect(c("variant", "chr", "pos_grch37", "pos_grch38", "effect_allele",
                      "other_allele", "nearest_gene", "min_p"), names(table))
  table <- table[, keep, drop = FALSE]
  if ("chr" %in% names(table)) table$chr <- sub("^chr", "", as.character(table$chr))
  for (name in intersect(c("pos_grch37", "pos_grch38"), names(table))) {
    table[[name]] <- as.integer(table[[name]])
  }
  for (name in intersect(c("effect_allele", "other_allele", "nearest_gene"), names(table))) {
    table[[name]] <- as.character(table[[name]])
  }
  if ("min_p" %in% names(table)) table$min_p <- as.numeric(table$min_p)
  rownames(table) <- NULL
  table
}

normalize_trait_table <- function(bundle, traits, fail) {
  table <- bundle[["traits"]] %||% bundle[["trait_metadata"]]
  empty <- data.frame(trait = traits, stringsAsFactors = FALSE)
  if (is.null(table)) return(empty)
  table <- as.data.frame(table, stringsAsFactors = FALSE)
  table <- rename_columns(table, list(trait = "id"))
  if (!"trait" %in% names(table)) {
    fail("traits", "the trait table has no column `trait`.")
    return(empty)
  }
  table$trait <- as.character(table$trait)
  if (anyDuplicated(table$trait) || !setequal(table$trait, traits)) {
    fail("traits", "the trait table does not list exactly the traits of B, once each.")
    return(empty)
  }
  table <- table[match(traits, table$trait), , drop = FALSE]
  table <- rename_columns(table, list(type = "official_trait_type", n = "median_N",
                                      n_cases = "cases", n_controls = "controls",
                                      neff = "Neff_harmonic", h2 = "h2_selection", h2_z = "h2_Z"))
  keep <- intersect(c("trait", "name", "type", "n", "n_cases", "n_controls", "neff", "h2",
                      "h2_z"), names(table))
  table <- table[, keep, drop = FALSE]
  for (name in intersect(c("name", "type"), names(table))) table[[name]] <- as.character(table[[name]])
  for (name in intersect(c("n", "n_cases", "n_controls", "neff", "h2", "h2_z"), names(table))) {
    table[[name]] <- as.numeric(table[[name]])
  }
  rownames(table) <- NULL
  table
}

named_square <- function(x, traits) {
  is.matrix(x) && is.numeric(x) && identical(dim(x), c(length(traits), length(traits))) &&
    !is.null(rownames(x)) && !is.null(colnames(x)) &&
    !anyDuplicated(rownames(x)) && !anyDuplicated(colnames(x)) &&
    all(traits %in% rownames(x)) && all(traits %in% colnames(x))
}

# Cells whose standard error stands far below both their trait and their
# variant.
#
# Two comparisons are made for every observed cell. The first is with its
# trait: the median standard error of the trait divided by that of the cell.
# The second is with its variant: every trait is first put on its own scale
# (divided by its median), the usual level of the variant is the median of
# its row on that scale, and the cell is compared with it. A cell is counted
# when it is more than `ratio` times more precise in both comparisons, that
# is, when neither its trait nor its variant accounts for its precision.
#
# This is the mark a mistake in one input file leaves: a truncated number,
# rows on another scale, a p-value read as a standard error. Each trait comes
# from its own file, so the cells that go wrong are precise against the rest
# of their column and against the same variants in the other traits. What is
# usual in real data is left alone by one comparison or the other:
#   * a trait that is precise throughout (a far larger study) has a small
#     median as well;
#   * a variant that is precise in all its traits (a common variant; in
#     expression data a highly expressed gene) has a low usual level;
# and within one trait of a GWAS panel standard errors differ with allele
# frequency and sample size by a factor of a few only.
#
# Such cells matter because the fit weights every cell by the inverse of its
# squared standard error. A few dozen of them outweigh everything else in
# their rows; FLARE still converges, and the factors it returns are no longer
# those of the data (tests/benchmark/README.md has the numbers for forty
# cells among twelve thousand). Nothing in the fit or in the report would
# show it, so the question is put before anything is fitted.
#
# Returns the number of such cells, how many each trait has, the largest
# value of the smaller of the two ratios met in the bundle (also when no cell
# is counted, so that a threshold can be judged against real bundles), and
# the cells themselves, the most extreme first.
se_outliers <- function(SE, mask, ratio) {
  values <- SE
  if (!is.null(mask)) values[!mask] <- NA_real_
  typical <- apply(values, 2L, stats::median, na.rm = TRUE)
  scaled <- sweep(values, 2L, typical, `/`)               # every trait on its own scale
  usual <- apply(scaled, 1L, stats::median, na.rm = TRUE) # the level of a variant across its traits
  below_trait <- 1 / scaled
  below_variant <- usual / scaled
  times <- pmin(below_trait, below_variant)
  largest <- if (any(is.finite(times))) max(times[is.finite(times)]) else NA_real_
  found <- which(is.finite(times) & times > ratio, arr.ind = TRUE)
  cells <- data.frame(
    variant = rownames(SE)[found[, 1L]], trait = colnames(SE)[found[, 2L]],
    se = SE[found], trait_median = typical[found[, 2L]],
    times_below_trait = below_trait[found], times_below_variant = below_variant[found],
    times_smaller = times[found], stringsAsFactors = FALSE)
  cells <- cells[order(-cells$times_smaller, cells$trait, cells$variant), , drop = FALSE]
  rownames(cells) <- NULL
  per_trait <- table(factor(cells$trait, levels = colnames(SE)))
  per_trait <- per_trait[per_trait > 0L]
  list(count = nrow(cells), largest = largest, cells = cells,
       traits = stats::setNames(as.integer(per_trait), names(per_trait)))
}

# The bundle of a run that starts from summary statistics files: effects and
# standard errors of the selected traits at the variants of the panel, in the
# units of the files; the sampling correlation of stage 5; the genetic
# correlations of stage 2; and the table of all candidate traits, which the
# report shows with the reason each one was or was not selected.
assemble_bundle <- function(ctx) {
  candidates <- upstream_table(ctx, "select", "traits.tsv")
  chosen <- candidates[candidates$selected, , drop = FALSE]
  ids <- chosen$trait
  variants <- read_tsv(ctx$from("variants", "variants.tsv"),
                       colClasses = c(variant = "character", chr = "character", effect_allele = "character",
                                      other_allele = "character"))
  B <- matrix(NA_real_, nrow(variants), length(ids), dimnames = list(variants$variant, ids))
  SE <- B
  for (id in ids) {
    table <- read_harmonized(ctx$from("intake", harmonized_file(id)))
    at <- match(variants$variant, table$variant)
    B[, id] <- table$beta[at]
    SE[, id] <- table$se[at]
  }
  square <- function(file) {
    table <- read_tsv(ctx$from("covariance", file), colClasses = c(trait = "character"))
    m <- as.matrix(table[, -1L, drop = FALSE])
    storage.mode(m) <- "double"
    dimnames(m) <- list(table$trait, names(table)[-1L])
    m
  }
  spread <- read_tsv(ctx$from("covariance", "sample_sd.tsv"), colClasses = c(trait = "character"))
  pairs <- read_tsv(ctx$from("ldsc", "pairs.tsv"), colClasses = c(trait_1 = "character", trait_2 = "character"))
  pairs <- pairs[pairs$rg_status %in% c("ok", "out_of_bounds"), , drop = FALSE]
  list(B = B, SE = SE, C = square("C.tsv"), C_se = square("C_se.tsv"),
       sample_sd = stats::setNames(as.numeric(spread$sample_sd), spread$trait),
       rg = pair_matrix(pairs, ids, "rg", 1), rg_se = pair_matrix(pairs, ids, "rg_se", 0),
       variants = variants,
       traits = chosen[, c("trait", "name", "type", "n", "n_cases", "n_controls", "neff", "h2", "h2_z")],
       candidates = candidates)
}

run_bundle_stage <- function(ctx) {
  from_file <- identical(spec_entry(ctx$spec), "bundle")
  if (from_file) {
    path <- resolve_path(ctx$spec$bundle, ctx$spec_dir)
    bundle <- tryCatch(readRDS(path), error = function(e) e)
    if (inherits(bundle, "error") || !is.list(bundle)) {
      stage_failure("bundle_unreadable", paste0(
        "The bundle file is not an R list saved with saveRDS(): ", ctx$spec$bundle, "."))
    }
    bundle[["candidates"]] <- NULL   # written by the pipeline only
  } else {
    bundle <- assemble_bundle(ctx)
  }

  failed <- list()
  fail <- function(check, text) {
    failed[[length(failed) + 1L]] <<- list(check = check, text = text)
    invisible(NULL)
  }
  # Elements are taken with [[ ]] throughout: `bundle$C` on a bundle without C
  # would quietly return C_se, and `bundle$rg` would return rg_se, because $
  # completes partial names on a list.
  B <- bundle[["B"]]
  SE <- bundle[["SE"]]
  as_matrix <- function(x) if (is.data.frame(x)) as.matrix(x) else x
  B <- as_matrix(B)
  SE <- as_matrix(SE)

  # Dimensions and names. Everything downstream addresses variants and
  # traits by name, so names are required here rather than invented.
  shape_ok <- is.matrix(B) && is.numeric(B) && is.matrix(SE) && is.numeric(SE) &&
    identical(dim(B), dim(SE)) && nrow(B) >= 1L && ncol(B) >= 1L
  if (!shape_ok) {
    fail("dimensions", "B and SE must be numeric matrices of the same, non-empty dimensions.")
  }
  names_ok <- FALSE
  if (shape_ok) {
    good <- function(x) !is.null(x) && !anyNA(x) && all(nzchar(x)) && !anyDuplicated(x)
    names_ok <- good(rownames(B)) && good(colnames(B)) &&
      identical(dimnames(B), dimnames(SE))
    if (!names_ok) {
      fail("names", paste0("B and SE need the same row names (variants) and column names ",
                           "(traits), complete and unique."))
    }
  }
  if (shape_ok) {
    storage.mode(B) <- "double"
    storage.mode(SE) <- "double"
    if (any(!is.finite(B))) {
      fail("missing", paste0("B has ", sum(!is.finite(B)), " missing or non-finite entries; ",
                             "remove variants that lack an estimate in any trait."))
    }
    if (any(!is.finite(SE) | SE <= 0)) {
      fail("missing", paste0("SE has ", sum(!is.finite(SE) | SE <= 0),
                             " entries that are missing, non-finite or not positive."))
    }
  }

  if (!shape_ok || !names_ok) {
    stage_failure("bundle_check_failed", paste0(
      "The bundle did not pass its checks: ",
      paste(vapply(failed, function(f) f$text, ""), collapse = " ")),
      data = list(failed = failed))
  }
  ids <- rownames(B)
  traits <- colnames(B)
  N <- length(ids)
  M <- length(traits)

  # Sampling correlation.
  C <- as_matrix(bundle[["C"]])
  if (is.null(C)) {
    fail("C", paste0("the bundle has no C. Give the sampling correlation between traits; ",
                     "for traits from non-overlapping samples give an identity matrix."))
  } else if (!named_square(C, traits)) {
    fail("C", paste0("C must be a ", M, " x ", M, " numeric matrix whose row and column ",
                     "names cover the traits of B."))
    C <- NULL
  } else {
    C <- C[traits, traits, drop = FALSE]
    storage.mode(C) <- "double"
    if (any(!is.finite(C))) {
      fail("C", "C has missing or non-finite entries.")
    } else {
      asymmetry <- max(abs(C - t(C)))
      if (asymmetry > 1e-8) {
        fail("C_symmetry", paste0("C is not symmetric (largest difference ",
                                  signif(asymmetry, 3), ")."))
      }
      off_diagonal <- max(abs(diag(C) - 1))
      if (off_diagonal > 1e-8) {
        fail("C_diagonal", paste0("the diagonal of C is not 1 (largest deviation ",
                                  signif(off_diagonal, 3), ")."))
      }
    }
  }

  C_se <- as_matrix(bundle[["C_se"]])
  sample_sd <- bundle[["sample_sd"]]
  if (xor(is.null(C_se), is.null(sample_sd))) {
    fail("C_se", "C_se and sample_sd must be given together, or both left out.")
  }
  if (!is.null(C_se)) {
    if (!named_square(C_se, traits)) {
      fail("C_se", paste0("C_se must be a ", M, " x ", M, " numeric matrix named like C."))
      C_se <- NULL
    } else {
      C_se <- C_se[traits, traits, drop = FALSE]
      storage.mode(C_se) <- "double"
      if (any(!is.finite(C_se)) || any(C_se < 0)) {
        fail("C_se", "C_se must hold finite, non-negative standard errors.")
      }
    }
  }
  if (!is.null(sample_sd)) {
    ok <- is.numeric(sample_sd) && length(sample_sd) == M && !is.null(names(sample_sd)) &&
      setequal(names(sample_sd), traits)
    if (!ok) {
      fail("sample_sd", "sample_sd must be a numeric vector with one named value per trait.")
      sample_sd <- NULL
    } else {
      sample_sd <- sample_sd[traits]
      storage.mode(sample_sd) <- "double"
      if (any(!is.finite(sample_sd)) || any(sample_sd <= 0)) {
        fail("sample_sd", "sample_sd must hold finite, positive values.")
      }
    }
  }

  mask <- bundle[["mask"]]
  if (!is.null(mask)) {
    ok <- is.matrix(mask) && is.logical(mask) && identical(dim(mask), dim(B)) &&
      !anyNA(mask) && (is.null(dimnames(mask)) || identical(dimnames(mask), dimnames(B)))
    if (!ok) {
      fail("mask", "mask must be a logical matrix with the dimensions and names of B, without missing values.")
      mask <- NULL
    } else {
      dimnames(mask) <- dimnames(B)
    }
  }

  rg <- as_matrix(bundle[["rg"]])
  rg_se <- as_matrix(bundle[["rg_se"]])
  if (!is.null(rg) && !named_square(rg, traits)) {
    fail("rg", "rg must be a traits x traits numeric matrix named like C.")
    rg <- NULL
  }
  if (!is.null(rg)) rg <- rg[traits, traits, drop = FALSE]
  if (!is.null(rg_se) && is.null(bundle[["rg"]])) {
    fail("rg", "rg_se is given without rg.")
    rg_se <- NULL
  } else if (!is.null(rg_se) && !named_square(rg_se, traits)) {
    fail("rg", "rg_se must be a traits x traits numeric matrix named like C.")
    rg_se <- NULL
  } else if (!is.null(rg_se)) {
    rg_se <- rg_se[traits, traits, drop = FALSE]
  }

  variants <- normalize_variant_table(bundle, ids, fail)
  trait_table <- normalize_trait_table(bundle, traits, fail)

  if (length(failed)) {
    stage_failure("bundle_check_failed", paste0(
      "The bundle did not pass its checks: ",
      paste(vapply(failed, function(f) f$text, ""), collapse = " ")),
      data = list(failed = failed))
  }

  # Standard errors far below both their trait and their variant. The bundle
  # is well formed at this point; whether it should be fitted is the user's
  # call.
  ratio <- ctx$spec$checks$se_ratio
  outliers <- se_outliers(SE, mask, ratio)
  if (outliers$count) {
    worst <- outliers$cells[1L, ]
    found <- paste0(
      outliers$count, if (outliers$count == 1L) " cell" else " cells", " in ",
      length(outliers$traits), if (length(outliers$traits) == 1L) " trait" else " traits",
      if (outliers$count == 1L) " has" else " have",
      " a standard error more than ", format(ratio), " times smaller than both the median of ",
      if (outliers$count == 1L) "its" else "their", " trait and the level of the same variant in ",
      "its other traits (the most extreme: variant ", worst$variant, ", trait ", worst$trait, ", ",
      signif(worst$se, 3), " against a trait median of ", signif(worst$trait_median, 3), ")")
    shown <- utils::head(outliers$cells, 20L)
    data <- list(
      cells = outliers$count, se_ratio = ratio, traits = as.list(outliers$traits),
      most_extreme = lapply(seq_len(nrow(shown)), function(i) as.list(shown[i, ])))
    answer <- spec_answer(ctx$spec, "se_outliers")
    if (is.null(answer)) {
      stage_question(question_record(
        "se_outliers",
        paste0(found, ". Standard errors like these usually come from a mistake in an input ",
               "file, and a few such cells are enough to distort the factors without any ",
               "sign of it in the fit. Answer `stop` and correct the file, or `keep` if the ",
               "standard errors are right as they are."),
        options = c("keep", "stop"), data = data))
    }
    if (identical(answer, "stop")) {
      stage_failure("se_outliers", paste0(
        found, ". The run was stopped as answered (answers.se_outliers: stop)."), data = data)
    }
    if (!identical(answer, "keep")) {
      stage_failure("answer_invalid", paste0(
        "answers.se_outliers must be keep or stop."), data = data)
    }
    ctx$note("warning", "se_outliers_kept", paste0(
      found, ". They are kept as they are because the run specification says so ",
      "(answers.se_outliers: keep)."), data)
  }

  checked <- list(B = B, SE = SE, C = C, C_se = C_se, sample_sd = sample_sd, mask = mask,
                  rg = rg, rg_se = rg_se, variants = variants, traits = trait_table,
                  candidates = bundle[["candidates"]])
  saveRDS(checked, file.path(ctx$dir, "bundle.rds"))
  # The variants of the panel as a plain table, in the order of the panel.
  # It is what someone needs who annotates the variants themselves before the
  # graph is built (graph.type: annotation): the identifiers in its first
  # column are the ones an annotation table has to use.
  write_tsv(variants, file.path(ctx$dir, "variants.tsv"))
  summary <- list(
    variants = N, traits = M,
    has_C_se = !is.null(C_se), has_mask = !is.null(mask), has_rg = !is.null(rg),
    variant_columns = I(names(variants)), trait_columns = I(names(trait_table)),
    checks = I(c("dimensions", "names", "missing", "C", "C_symmetry", "C_diagonal",
                 "C_se", "sample_sd", "mask", "variants", "traits", "se_outliers")),
    # How far the cell that stands out most is below both its trait and its
    # variant, and how many cells are beyond the threshold (kept on the
    # user's answer when the number is not zero).
    se_ratio = ratio, largest_se_ratio = signif(outliers$largest, 6),
    se_outliers = outliers$count
  )
  write_json(summary, file.path(ctx$dir, "bundle_check.json"))
  ctx$note("info", "bundle_checked",
           paste0("Bundle of ", N, " variants and ", M, " traits passed its checks."),
           list(variants = N, traits = M))
  list(outputs = list(bundle = "bundle.rds", check = "bundle_check.json", variants = "variants.tsv"),
       data = list(variants = N, traits = M, se_outliers = outliers$count))
}
