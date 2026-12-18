# Projection of one new trait onto a fit that stays as it is.
#
#   flare-run project --report <report> --trait <file> [options]
#
# The scores U of the fit are kept and one column of loadings is solved for
# a trait that was not in the fit. The solving is FLARE::flare_project();
# the pipeline's part is what comes before and after it: reading the file
# with the checks of stage 1, pairing it with the variants of the fit, and
# writing the result.
#
# The FLARE a run was fitted with need not have flare_project(): the
# function came into the package after the first runs of this pipeline were
# fitted, and the fit stage loads exactly the version the run specification
# names. So the projection takes its FLARE from the R library the
# environment variable FLARE_RUN_PROJECT_RLIB names, and from the library of
# the process where the variable is empty. Fits are never made with that
# library. Which FLARE it has to be is decided by what the function can do,
# not by a version number: it must give the new trait an extra variance of
# its own (see below). The version used is written into every projection
# (software.FLARE). A build between two releases can be named there as
# well; a projection made with one says so, in
# software.FLARE_development_build and in a warning.
#
# Since 4.0.0 a fit describes the Z-scores of a trait as shared factors plus
# effects of a variant on this trait alone plus sampling noise: it estimates
# an extra variance d for every trait from the whole panel and multiplies
# the standard errors of the trait by sqrt(1 + d). A trait that is projected
# was not in the panel, and flare_project() gives it a d of its own: the
# Z-scores of the trait are regressed, without a penalty, on the scores of
# the factors that passed the screen, d is what the regression leaves beyond
# the sampling noise, and the standard errors of the trait are multiplied by
# sqrt(1 + d) before anything else is computed. The command hands over the
# standard errors as they are in the file and writes down what the function
# reports (result.extra_variance). The rule applies to fits made with the
# extra variance; on a fit made without it, or by a FLARE before 4.0.0, the
# standard errors are used as they are in the file. It is the rule of the
# projection page of the site. While flare_project() was older than 4.0.0
# the pipeline applied it itself; the cases of the site that held the two to
# the same answers are kept as a test of what the command returns
# (tests/unit/fixtures).
#
# What is read
#   <report>/fit/fit.rds          the fit; FLARE::flare_projection_basis()
#                                 takes from it the scores, the penalty and
#                                 the rule for the unit of a trait
#   <report>/tables/variants.tsv  the variants of the fit with positions and
#                                 alleles; the effects of the fit count
#                                 effect_allele
#   <report>/tables/traits.tsv, factors.tsv   names and labels for the output
#   <report>/run_spec.yaml        the ancestry of the fit
#   the HapMap3 table of the reference package of that ancestry, where there
#   is one: allele frequencies, by which the effect allele and the ancestry
#   of the file are verified
#
# The file goes through the reading of stage 1 (intake.R) with the variants
# of the fit in the place of the HapMap3 table. As in stage 1 three things
# are asked rather than decided; here an option of the command carries the
# answer:
#   columns_ambiguous   --columns role=column,...
#   build_unknown       --build GRCh37|GRCh38
#   allele_direction    --allele-direction keep|swap
# Two things end the projection:
#   ancestry_mismatch   the allele frequencies of the file do not look like
#                       the ancestry of the fit; a trait is projected only
#                       onto a fit of its own ancestry
#   low_overlap         fewer than 80% of the usable variants of the fit
#                       (see below) have a usable estimate in the file;
#                       missing variants are not imputed
# No sample size is asked for: the projection uses the effects and their
# standard errors and nothing else.
#
# The variants of the fit a file can be paired with. A variant is usable
# when the report names both its alleles, the two are not complementary
# (A/T and C/G: the strand of such a variant cannot be read from its
# alleles), no other variant of the fit has its name, and no other variant
# has its position in either build. The projection is made on the usable
# variants only, whatever the file looks like, and the overlap of a file is
# the share of the usable variants at which it has an estimate. This is the
# rule of the projection page of the site, so that the page and the command
# use the same variants for the same file. The HapMap3 table of stage 1
# holds no palindromic variant; a fit that started from a prepared bundle
# can, and then projects on fewer variants than it was fitted on.
#
# What is written, into --out (default: <trait file>.projection)
#   projection.json        state (done, question or failed), what was read,
#                          the settings, the result, messages
#   loadings.tsv           one row per factor projected on: the loading on
#                          the scale of the file's effects and in the fitting
#                          unit, its jackknife standard error and the share
#                          of jackknife repeats with the same sign
#   similar_traits.tsv     traits of the fit by the cosine between their
#                          loadings and those of the new trait
#   trait_on_panel.tsv.gz  the trait at the variants of the fit: the effect
#                          counted for the effect allele of the fit, and its
#                          standard error as the file gives it. The projection
#                          multiplied these standard errors by
#                          result.extra_variance.se_factor of projection.json.
# Nothing in these files depends on the date or on where the files lie, so
# the same file projected twice gives the same files.

PROJECTION_FORMAT <- 1L
PROJECTION_MIN_OVERLAP <- 0.8      # share of the variants of the fit the file must cover
PROJECTION_BLOCKS <- 200L          # jackknife blocks along the genome
PROJECTION_PERMUTATIONS <- 1000L   # row permutations of U behind "falls on the factors"
PROJECTION_SIMILAR <- 10L          # traits of the fit listed as similar
PROJECTION_SEED <- 1L              # seed of the permutations
PROJECTION_DIGITS <- 10L           # significant digits of the loadings written

PROJECTION_QUESTIONS <- c("columns_ambiguous", "build_unknown", "allele_direction")
PROJECTION_TABLES <- c("loadings.tsv", "similar_traits.tsv", "trait_on_panel.tsv.gz")

# The FLARE this process projects with. The library of the projection is put
# in front of the others, which has an effect only as long as FLARE is not
# loaded; the command line calls this before anything else touches FLARE.
projection_flare <- function() {
  library_path <- Sys.getenv("FLARE_RUN_PROJECT_RLIB", "")
  if (nzchar(library_path) && !isNamespaceLoaded("FLARE")) {
    .libPaths(c(strsplit(library_path, ":", fixed = TRUE)[[1L]], .libPaths()))
  }
  if (!requireNamespace("FLARE", quietly = TRUE)) {
    stage_failure("flare_missing", "The FLARE package is not installed in this R library.")
  }
  version <- utils::packageVersion("FLARE")
  projects <- all(c("flare_project", "flare_projection_basis") %in% getNamespaceExports("FLARE"))
  list(version = as.character(version),
       development = is_development_version(version),
       projects = projects,
       # builds of flare_project() from before 4.0.0 took the standard errors
       # as given and had no argument for the extra variance of the new trait
       extra_variance = projects && "extra_variance" %in% names(formals(FLARE::flare_project)))
}

# A fourth component from 9000 on is how R packages mark a build between
# two releases.
is_development_version <- function(version) {
  parts <- unlist(package_version(version))
  length(parts) >= 4L && parts[[4L]] >= 9000L
}

# The variants of a fit in the form the reading of stage 1 pairs a file
# with: variant, chr, pos_grch37, pos_grch38, a1 (the effect allele of the
# fit), a2, freq (not known from the report).
fit_panel <- function(report) {
  table <- read_tsv(file.path(report, "tables", "variants.tsv"), colClasses = "character")
  needed <- c("variant", "chr", "pos_grch37", "pos_grch38", "effect_allele", "other_allele")
  if (!all(needed %in% names(table))) {
    stage_failure("report_incomplete", paste0(
      "tables/variants.tsv of the report lacks: ", paste(setdiff(needed, names(table)), collapse = ", "), "."))
  }
  number <- function(x) suppressWarnings(as.numeric(x))
  panel <- data.frame(
    variant = table$variant,
    chr = suppressWarnings(as.integer(sub("^chr", "", table$chr, ignore.case = TRUE))),
    pos_grch37 = number(table$pos_grch37), pos_grch38 = number(table$pos_grch38),
    a1 = toupper(table$effect_allele), a2 = toupper(table$other_allele), freq = NA_real_,
    stringsAsFactors = FALSE)
  if (!any(!is.na(panel$a1) & !is.na(panel$a2))) {
    stage_failure("panel_without_alleles", paste0(
      "The report names no alleles for the variants of its fit, so the effects of a new trait cannot be ",
      "given the direction of the fit. A fit that started from a bundle carries alleles when the variant ",
      "table of the bundle has the columns effect_allele and other_allele."))
  }
  panel
}

# Allele frequencies of the variants of the fit, for the effect allele of
# the fit, from the HapMap3 table of the reference package. Without such a
# package the frequencies stay unknown, and what rests on them is asked.
panel_frequency <- function(panel, reference_root, ancestry) {
  unknown <- list(freq = rep(NA_real_, nrow(panel)), reference = NULL, known = 0L)
  if (is.null(reference_root) || !is_string(ancestry)) return(unknown)
  reference <- tryCatch(open_reference(reference_root, ancestry), flare_stage_failure = function(e) NULL)
  if (is.null(reference) || is.null(reference_entry(reference, "hm3"))) return(unknown)
  hm3 <- read_hm3(reference)
  pairing <- pair_with_reference(panel, list(snp = "variant", effect_allele = "a1", other_allele = "a2"), hm3, NULL)
  freq <- ifelse(pairing$direction == 1L, hm3$freq[pairing$at], 1 - hm3$freq[pairing$at])
  list(freq = freq, reference = reference_label(reference), known = sum(!is.na(freq)))
}

# A block label for every variant of the fit: `count` runs of equal length
# along the genome. NULL when the report does not place every variant.
position_blocks <- function(panel, count) {
  pos <- if (any(!is.na(panel$pos_grch37))) panel$pos_grch37 else panel$pos_grch38
  if (anyNA(panel$chr) || anyNA(pos)) return(NULL)
  n <- nrow(panel)
  labels <- integer(n)
  labels[order(panel$chr, pos)] <- as.integer(ceiling(seq_len(n) * min(count, n) / n))
  labels
}

# Which variants of the fit a file can be paired with (see the head of this
# file). `panel` is the table of fit_panel(). Returns one flag per variant
# and how many variants are left out for each reason; a variant with more
# than one reason is counted under the first in the order of the list.
usable_variants <- function(panel) {
  twice <- function(x) !is.na(x) & (duplicated(x) | duplicated(x, fromLast = TRUE))
  place <- function(pos) ifelse(is.na(panel$chr) | is.na(pos), NA_character_, paste(panel$chr, pos))
  named <- !is.na(panel$a1) & !is.na(panel$a2) & nzchar(panel$a1) & nzchar(panel$a2)
  why <- rep("usable", nrow(panel))
  # later lines overwrite earlier ones, so the order here is the reverse of the order of the list
  why[twice(place(panel$pos_grch37)) | twice(place(panel$pos_grch38))] <- "position_twice"
  why[twice(panel$variant)] <- "named_twice"
  why[named & is_palindromic(panel$a1, panel$a2)] <- "palindromic"
  why[!named] <- "without_alleles"
  reasons <- c("without_alleles", "palindromic", "named_twice", "position_twice")
  list(usable = why == "usable", left_out = lapply(stats::setNames(reasons, reasons), function(r) sum(why == r)))
}

# The work of one projection. `rec` is an environment that collects what
# was read and found; it is written out whether the projection ends with a
# result, a question or a failure.
projection_work <- function(rec, report, file, out, options, reference_root) {
  note <- function(level, code, text, data = NULL) {
    rec$messages[[length(rec$messages) + 1L]] <- message_record(level, code, text, data)
  }

  # The fit.
  for (needed in c("manifest.json", "run_spec.yaml", file.path("tables", c("variants.tsv", "traits.tsv", "factors.tsv")))) {
    if (!file.exists(file.path(report, needed))) {
      stage_failure("report_incomplete", paste0(
        "The directory given as the report is not a report bundle of flare-run: it has no ", needed, "."))
    }
  }
  manifest <- read_json(file.path(report, "manifest.json"))
  ancestry <- read_yaml_file(file.path(report, "run_spec.yaml"))$panel$ancestry
  rec$fit <- list(run = manifest$run, manifest_sha256 = sha256_file(file.path(report, "manifest.json")),
                  FLARE = manifest$software$FLARE, pipeline = manifest$software$pipeline, ancestry = ancestry)

  flare <- projection_flare()
  rec$software$FLARE <- flare$version
  rec$software$FLARE_development_build <- flare$development
  if (!flare$projects) {
    stage_failure("projection_unavailable", paste0(
      "The FLARE of this environment (", flare$version, ") has no flare_project(). Set ",
      "FLARE_RUN_PROJECT_RLIB to an R library that holds a FLARE with this function."),
      list(FLARE = flare$version))
  }
  if (!flare$extra_variance) {
    stage_failure("projection_unavailable", paste0(
      "The FLARE of this environment (", flare$version, ") has an early flare_project() that does not give ",
      "the new trait an extra variance of its own, as a fit made with an extra variance needs. Set ",
      "FLARE_RUN_PROJECT_RLIB to an R library that holds a FLARE whose flare_project() does."),
      list(FLARE = flare$version))
  }
  if (flare$development) {
    note("warning", "unreleased_flare", paste0(
      "This projection was computed with a development build of FLARE (", flare$version, "), not with a ",
      "release. The interface of flare_project() and the numbers may change before it is released."),
      list(FLARE = flare$version))
  }
  fit_file <- file.path(report, "fit", "fit.rds")
  if (!file.exists(fit_file)) {
    stage_failure("report_incomplete", paste0(
      "The report bundle holds no fit/fit.rds. The projection takes the scores of the fit and its penalty ",
      "from that file."))
  }
  fitted <- readRDS(fit_file)
  basis <- tryCatch(FLARE::flare_projection_basis(fitted), error = function(e) {
    stage_failure("fit_unusable", paste0("The fit of the report cannot be projected on: ", conditionMessage(e)))
  })
  # How the fit treated the noise beyond the sampling noise (FLARE 4.0.0 and
  # later; "none" for a fit made without it or by an earlier FLARE). On a
  # fit made with it flare_project() gives the new trait an extra variance
  # of its own further down.
  se_factor <- as.numeric(fitted[["extra_variance"]][["se_factor"]])
  rec$fit$extra_variance <- list(
    source = basis$extra_variance %||% "none",
    traits_widened = sum(se_factor > 1),
    se_factor_max = if (length(se_factor)) max(se_factor) else 1)
  rm(fitted)
  factor_names <- colnames(basis$U) %||% paste0("F", seq_len(ncol(basis$U)))
  panel <- fit_panel(report)
  at <- match(rownames(basis$U), panel$variant)
  if (anyNA(at)) {
    stage_failure("report_inconsistent", "tables/variants.tsv of the report does not name every variant of the fit.")
  }
  panel <- panel[at, , drop = FALSE]
  rec$fit$variants <- nrow(panel)
  # Only the variants a file can be paired with take part from here on.
  usable <- usable_variants(panel)
  rec$fit$variants_usable <- sum(usable$usable)
  rec$fit$variants_left_out <- usable$left_out
  if (!any(usable$usable)) {
    stage_failure("no_usable_variants", paste0(
      "No variant of this fit can be paired with a file: every one of them lacks alleles, is palindromic ",
      "(A/T or C/G), or shares its name or position with another."), usable$left_out)
  }
  if (!all(usable$usable)) {
    counts <- unlist(usable$left_out)
    counts <- counts[counts > 0]
    words <- c(without_alleles = "without alleles in the report", palindromic = "palindromic (A/T or C/G)",
               named_twice = "with a name another variant has", position_twice = "at a position another variant has")
    note("info", "variants_not_used", paste0(
      "The projection uses ", sum(usable$usable), " of the ", nrow(panel), " variants of the fit. Left out: ",
      paste0(counts, " ", words[names(counts)], collapse = ", "), ". Such a variant cannot be paired with a ",
      "file reliably, so it takes no part in a projection, and the overlap of the file is counted among the ",
      "variants that are used."),
      c(list(variants = nrow(panel), usable = sum(usable$usable)), usable$left_out))
    panel <- panel[usable$usable, , drop = FALSE]
    basis$U <- basis$U[usable$usable, , drop = FALSE]
  }
  rec$fit$factors <- length(factor_names)
  rec$fit$factors_passing_screen <- as.list(factor_names[basis$keep])
  if (!length(basis$keep)) {
    stage_failure("no_factors", "No factor of this fit passed the noise screen, so there is nothing to project on.")
  }
  frequency <- panel_frequency(panel, reference_root, ancestry)
  # The table the file is paired with. A position the report does not know
  # must not pair with a position the file does not know.
  pairing_panel <- panel
  pairing_panel$freq <- frequency$freq
  for (name in c("chr", "pos_grch37", "pos_grch38")) pairing_panel[[name]][is.na(pairing_panel[[name]])] <- -1

  # The file: columns.
  top <- tryCatch(read_delimited(file, nrows = 5L, text = TRUE), error = function(e) e)
  if (inherits(top, "error") || !ncol(top)) {
    stage_failure("file_unreadable", paste0(
      "The file could not be read as a table: ", if (inherits(top, "error")) conditionMessage(top) else "no columns", "."))
  }
  given <- options$columns %||% list()
  absent <- setdiff(unlist(given), names(top))
  if (length(absent)) {
    stage_failure("column_unknown", paste0(
      "The file has no column ", paste(absent, collapse = ", "), ". Its columns: ", paste(names(top), collapse = ", "), "."),
      list(columns = as.list(names(top))))
  }
  map <- map_columns(names(top), given)
  rec$trait$format <- map$format
  rec$trait$columns <- map$columns
  open <- blocking_roles(map)
  if (length(open)) {
    detail <- vapply(open, function(role) {
      found <- map$unresolved[[role]]
      if (length(found)) paste0(role, " (could be: ", paste(found, collapse = ", "), ")") else paste0(role, " (no column recognised)")
    }, "")
    stage_question(question_record("columns_ambiguous", paste0(
      "These columns of the file could not be settled: ", paste(detail, collapse = "; "),
      ". Which column of the file is each of them?"), list(),
      data = list(columns = as.list(names(top)), first_rows = table_rows(top), unsettled = as.list(open),
                  recognised = map$columns)))
  }
  columns <- map$columns
  converged <- names(top)[tolower(names(top)) == "is.spa.converge"]
  table <- read_delimited(file, select = unique(c(unlist(columns), converged)), text = TRUE)
  rec$trait$rows <- nrow(table)
  if (length(converged)) table <- table[!table[[converged]] %in% c("0", "FALSE", "false", "False"), , drop = FALSE]

  # Genome build.
  build <- NA_character_
  rec$trait$paired_by <- "rsID"
  if (!is.null(columns$chr) && !is.null(columns$pos)) {
    evidence <- build_evidence(table, columns, pairing_panel)
    detected <- detect_build(evidence)
    seen <- paste0("of ", evidence$compared, " variants compared by ", evidence$paired_by, ", ",
                   percent(evidence$GRCh37), " sit at the GRCh37 position of a variant of the fit and ",
                   percent(evidence$GRCh38), " at a GRCh38 position")
    if (is.null(options$build)) {
      if (is.na(detected)) {
        stage_question(question_record("build_unknown", paste0(
          "The positions of the file do not clearly fit one genome build: ", seen, ". Which build is the file in?"),
          c("GRCh37", "GRCh38"), data = evidence))
      }
      build <- detected
    } else {
      if (!is.na(detected) && !identical(detected, options$build)) {
        stage_failure("build_contradicted", paste0(
          "The file was said to be in ", options$build, ", but its positions are those of ", detected, ": ", seen, "."),
          c(list(stated = options$build), evidence))
      }
      build <- options$build
    }
    rec$trait$paired_by <- "position"
  }
  rec$trait$build <- if (is.na(build)) NULL else build

  # Effect allele and ancestry, by the allele frequencies where they are known.
  told <- options$allele_direction
  if (identical(told, "swap")) columns[c("effect_allele", "other_allele")] <- columns[c("other_allele", "effect_allele")]
  pairing <- pair_with_reference(table, columns, pairing_panel, build)
  agreement <- frequency_agreement(table, columns, pairing_panel, pairing)
  checked <- !is.na(agreement$correlation)
  rec$trait$allele_direction <- told
  rec$trait$frequency_correlation <- if (checked) agreement$correlation else NULL
  rec$trait$frequency_reference <- frequency$reference
  alleles <- list(effect_allele = columns$effect_allele, other_allele = columns$other_allele)
  taken <- paste0("the effect allele is taken to be column ", columns$effect_allele)
  if (is.null(told) && !checked) {
    why <- if (is.null(columns$eaf)) "The file has no allele frequency column"
      else if (!frequency$known) "No reference allele frequencies are at hand for the variants of this fit"
      else "Too few variants have an allele frequency both in the file and in the reference"
    stage_question(question_record("allele_direction", paste0(
      why, ", so the direction of the effects cannot be checked; ", taken,
      ". Keep this, or swap the two allele columns?"), c("keep", "swap"), data = alleles))
  }
  if (is.null(told) && agreement$correlation < 0) {
    stage_question(question_record("allele_direction", paste0(
      "In this file ", taken, ", but its frequencies run against the reference (correlation ",
      format_number(agreement$correlation), " over ", agreement$compared, " variants), as they do when the ",
      "other allele column is the effect allele. Swap the two allele columns, or keep them as they are?"),
      c("swap", "keep"), data = c(alleles, agreement)))
  }
  if (checked && agreement$correlation >= 0 && agreement$correlation < ANCESTRY_MIN_CORRELATION) {
    stage_failure("ancestry_mismatch", paste0(
      "The allele frequencies of the file do not look like ", ancestry, ", the ancestry of the fit (correlation ",
      "with the reference ", format_number(agreement$correlation), " over ", agreement$compared,
      " variants; files of that ancestry are above ", ANCESTRY_MIN_CORRELATION, "). A trait is projected only ",
      "onto a fit of its own ancestry."), c(list(ancestry = ancestry), agreement))
  }
  if (checked && agreement$correlation >= ANCESTRY_MIN_CORRELATION) {
    note("info", "frequencies_agree", paste0(
      "The allele frequencies of the file agree with the ", ancestry, " reference (correlation ",
      format_number(agreement$correlation), " over ", agreement$compared, " variants): the effect allele and ",
      "the ancestry are as expected."), agreement)
  } else {
    note("warning", "ancestry_not_checked", paste0(
      "The ancestry of the file was not compared with that of the fit (", ancestry, "): ",
      if (checked) "its allele frequencies run against the reference with the allele columns as the user's answer has them"
      else "there were no allele frequencies to compare", ". The effect allele rests on the user's answer."))
  }

  # The trait at the variants of the fit.
  min_info <- options$min_info %||% 0.9
  result <- harmonize_table(table, columns, pairing_panel, build, "quantitative", min_info = min_info)
  rec$trait$counts <- result$counts
  rec$trait$info_filter <- result$info_filter
  on_panel <- result$table[, c("variant", "beta", "se"), drop = FALSE]
  b <- stats::setNames(on_panel$beta, on_panel$variant)
  se <- stats::setNames(on_panel$se, on_panel$variant)

  # The projection.
  blocks <- position_blocks(panel, PROJECTION_BLOCKS)
  if (is.null(blocks)) {
    note("warning", "blocks_in_table_order", paste0(
      "The report does not place every variant of the fit on the genome, so the jackknife blocks are runs ",
      "of variants in the order of the fit and not along the genome."))
  }
  rec$settings <- list(min_overlap = PROJECTION_MIN_OVERLAP, blocks = PROJECTION_BLOCKS,
                       blocks_along = if (is.null(blocks)) "order of the fit" else "genome",
                       permutations = PROJECTION_PERMUTATIONS, similar = PROJECTION_SIMILAR,
                       seed = PROJECTION_SEED, min_info = min_info)
  # The standard errors go in as the file gives them. On a fit made with an
  # extra variance flare_project() estimates the extra variance of the trait
  # itself, from the variants of the fit at which the trait has an estimate
  # and all factors that passed the screen, and widens the standard errors
  # before it computes anything else.
  warned <- character()
  projected <- withCallingHandlers(
    tryCatch(
      FLARE::flare_project(basis, b, se, min_overlap = PROJECTION_MIN_OVERLAP,
                           blocks = blocks %||% PROJECTION_BLOCKS, permutations = PROJECTION_PERMUTATIONS,
                           similar = PROJECTION_SIMILAR, seed = PROJECTION_SEED),
      flare_overlap = function(e) {
        overlap <- e$overlap
        stage_failure("low_overlap", paste0(
          "The file has a usable estimate at ", overlap$matched, " of the ", overlap$panel,
          if (all(usable$usable)) " variants of the fit (" else " variants of the fit that a file can be paired with (",
          format_number(100 * overlap$share, 3L), "%); at least ",
          100 * PROJECTION_MIN_OVERLAP, "% are needed, and missing variants are not imputed. Of the ",
          rec$trait$rows, " rows of the file, ", result$counts$in_reference, " are at such a variant and ",
          result$counts$alleles_match, " of them name its alleles."),
          c(overlap, result$counts))
      }),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  for (text in warned) note("warning", "projection_warning", text)
  # what the function did about the extra variance of the trait, with the
  # number of variants the estimate rests on
  extra <- c(projected$extra_variance[c("d", "se_factor", "source")], list(variants = projected$overlap$matched))

  # Tables.
  factors <- read_tsv(file.path(report, "tables", "factors.tsv"), colClasses = "character")
  traits <- read_tsv(file.path(report, "tables", "traits.tsv"), colClasses = "character")
  projected_on <- names(projected$loadings)
  stability <- projected$stability
  loadings <- data.frame(
    factor = projected_on, label = factors$label[match(projected_on, factors$factor)],
    loading = unname(projected$loadings), loading_unit = unname(projected$loadings_unit),
    jackknife_se = if (is.null(stability)) NA_real_ else stability$se[match(projected_on, stability$factor)],
    sign_agreement = if (is.null(stability)) NA_real_ else stability$sign_agreement[match(projected_on, stability$factor)],
    stringsAsFactors = FALSE)
  similar <- projected$similar
  similar <- data.frame(trait = similar$trait, name = traits$name[match(similar$trait, traits$trait)],
                        cosine = similar$cosine, stringsAsFactors = FALSE)
  write_tsv(loadings, file.path(out, "loadings.tsv"), digits = PROJECTION_DIGITS)
  write_tsv(similar, file.path(out, "similar_traits.tsv"), digits = PROJECTION_DIGITS)
  # full precision: this is the input of the projection, kept so that the
  # result can be computed again from it
  write_tsv(on_panel, file.path(out, "trait_on_panel.tsv.gz"), digits = 17L)

  null <- projected$permutation$explained
  rec$result <- list(
    overlap = projected$overlap, factors_projected_on = as.list(projected_on),
    extra_variance = extra,
    nonzero_loadings = sum(projected$loadings != 0),
    unit = projected$unit, tau = projected$tau, sweeps = projected$sweeps, converged = projected$converged,
    explained = projected$explained, on_factors = projected$on_factors,
    permutation = list(count = length(null), p = projected$permutation$p,
                       reaching_observed = sum(null >= projected$explained),
                       largest = if (length(null)) max(null) else NULL))
  if (identical(extra$source, "residual")) {
    note("info", "extra_variance_of_trait", paste0(
      "Extra variance of the trait, for effects of a variant on this trait alone: ",
      if (extra$d > 0) paste0(
        format_number(extra$d), " times its sampling variance, so its standard errors were multiplied by ",
        format_number(extra$se_factor), " before the projection.")
      else "none was found, so its standard errors went into the projection as they are in the file.",
      " It is estimated from what the ", length(basis$keep), " factors that passed the screen leave of the ",
      "Z-scores of the trait at ", extra$variants, " variants. This is the rule of flare_project() for a ",
      "trait that was not in the panel of the fit."),
      c(extra, list(factors = length(basis$keep))))
  } else if (identical(extra$source, "too few variants")) {
    note("warning", "extra_variance_not_estimated", paste0(
      "The trait has an estimate at too few variants of the fit to estimate an extra variance for it; its ",
      "standard errors went into the projection as they are in the file."), list(variants = extra$variants))
  }
  if (!isTRUE(projected$converged)) {
    note("warning", "projection_not_converged", "The solver of the projection did not settle; the loadings are not final.")
  }
  if (!isTRUE(projected$on_factors)) {
    note("warning", "not_on_factors", paste0(
      "The trait does not fall on the factors of this fit: the factors account for a share of ",
      format_number(projected$explained), " of its signal at the variants of the fit, and ",
      rec$result$permutation$reaching_observed, " of ", length(null), " permutations of the scores reach that. ",
      "A trait with little signal at these variants ends here too; this is a lack of power, not evidence that ",
      "the trait has nothing to do with the factors."), rec$result$permutation)
  }
  note("info", "shared_samples", paste0(
    "If the trait was measured in the same people as traits of the fit, its sampling noise is correlated with ",
    "theirs and the loadings come out too large. By how much has not been measured."))
  note("info", "jackknife_is_not_a_test", paste0(
    "The jackknife standard error of a loading shows how stable the loading is along the genome. It is not ",
    "a test, and no P value is given for a loading."))
  invisible(NULL)
}

# One projection from the file to the files of the result. Returns the
# record that is also written as projection.json.
run_projection <- function(report, file, out, options = list(), reference_root = NULL, home) {
  ensure_dir(out)
  for (name in c(PROJECTION_TABLES, "projection.json")) remove_path(file.path(out, name))
  rec <- new.env()
  rec$messages <- list()
  rec$trait <- list(file = basename(file), sha256 = sha256_file(file))
  rec$software <- list(pipeline = pipeline_version(home), R = as.character(getRversion()))
  outcome <- tryCatch({
    projection_work(rec, report, file, out, options, reference_root)
    list(state = "done")
  },
  flare_stage_question = function(e) list(state = "question", questions = e$questions),
  flare_stage_failure = function(e) {
    list(state = "failed", failure = list(code = e$code, text = conditionMessage(e),
                                          data = e$data %||% structure(list(), names = character())))
  })
  if (!identical(outcome$state, "done")) for (name in PROJECTION_TABLES) remove_path(file.path(out, name))
  record <- list(projection_format = PROJECTION_FORMAT, state = outcome$state, fit = rec$fit, trait = rec$trait,
                 software = rec$software, settings = rec$settings, result = rec$result,
                 questions = outcome$questions, failure = outcome$failure, messages = rec$messages,
                 files = if (identical(outcome$state, "done")) as.list(PROJECTION_TABLES) else list())
  if (identical(outcome$state, "question")) {
    record$how_to_answer <- paste0(
      "At the command line the answer is an option of the same command: --columns role=column,... for ",
      "columns_ambiguous, --build for build_unknown, --allele-direction for allele_direction. Through the tool ",
      "project_trait it is the argument `answers`, keyed by the code of the question.")
  }
  write_json(record, file.path(out, "projection.json"))
  record
}

# Command line -------------------------------------------------------------------

usage_project <- function() {
  say("Usage:")
  say("  flare-run project --report <report> --trait <file> [--out <dir>] [--reference <dir>]")
  say("                    [--columns role=column,...] [--build GRCh37|GRCh38]")
  say("                    [--allele-direction keep|swap] [--min-info <number>]")
  say("  --report            report bundle of a finished run (the directory with manifest.json)")
  say("  --trait             summary statistics file of the new trait")
  say("  --out               where the result goes (default: <trait file>.projection)")
  say("  --reference         reference data packages (default: FLARE_RUN_REFERENCE); used to verify the")
  say("                      effect allele and the ancestry by the allele frequencies")
  say("  --columns           columns of the file by role: ", paste(names(COLUMN_NAMES), collapse = ", "))
  say("  --build             genome build of the positions of the file")
  say("  --allele-direction  keep the allele columns as recognised, or swap them")
  say("  --min-info          imputation quality above which a variant is kept (default 0.9)")
  say("Exit codes: 0 projected; 1 the arguments are wrong; 2 an answer is needed; 3 the projection failed.")
}

# "beta=BETA,se=SE" as a list role -> column; problems are returned as text.
parse_columns <- function(text) {
  parts <- strsplit(text, ",", fixed = TRUE)[[1L]]
  columns <- list()
  for (part in parts) {
    role <- sub("=.*$", "", part)
    column <- sub("^[^=]*=?", "", part)
    if (!grepl("=", part, fixed = TRUE) || !nzchar(column) || !role %in% names(COLUMN_NAMES)) {
      return(paste0("--columns takes role=column pairs separated by commas; the roles are ",
                    paste(names(COLUMN_NAMES), collapse = ", "), "."))
    }
    columns[[role]] <- column
  }
  columns
}

project_command <- function(args, home) {
  parsed <- tryCatch(parse_arguments(args, c("report", "trait", "out", "reference", "columns", "build",
                                             "allele-direction", "min-info")), error = function(e) e)
  problems <- character()
  options <- list()
  opt <- list()
  if (inherits(parsed, "error")) {
    problems <- conditionMessage(parsed)
  } else {
    opt <- parsed$options
    if (length(parsed$positional)) problems <- c(problems, paste0("Not understood: ", paste(parsed$positional, collapse = " "), "."))
    if (is.null(opt$report) || is.null(opt$trait)) {
      problems <- c(problems, "Give --report <report bundle> and --trait <summary statistics file>.")
    } else {
      if (!dir.exists(opt$report)) problems <- c(problems, paste0("--report: there is no directory ", opt$report, "."))
      if (!file.exists(opt$trait) || dir.exists(opt$trait)) problems <- c(problems, paste0("--trait: there is no file ", opt$trait, "."))
    }
    if (!is.null(opt$columns)) {
      columns <- parse_columns(opt$columns)
      if (is.character(columns)) problems <- c(problems, columns) else options$columns <- columns
    }
    if (!is.null(opt$build)) {
      if (!opt$build %in% c("GRCh37", "GRCh38")) problems <- c(problems, "--build takes GRCh37 or GRCh38.")
      options$build <- opt$build
    }
    direction <- opt[["allele-direction"]]
    if (!is.null(direction)) {
      if (!direction %in% c("keep", "swap")) problems <- c(problems, "--allele-direction takes keep or swap.")
      options$allele_direction <- direction
    }
    if (!is.null(opt[["min-info"]])) {
      value <- suppressWarnings(as.numeric(opt[["min-info"]]))
      if (is.na(value) || value < 0 || value >= 1) problems <- c(problems, "--min-info takes a number from 0 to below 1.")
      options$min_info <- value
    }
  }
  if (length(problems)) {
    for (problem in problems) say(problem)
    usage_project()
    return(EXIT_SPEC)
  }
  report <- normalizePath(opt$report)
  trait <- normalizePath(opt$trait)
  out <- normalizePath(opt$out %||% paste0(trait, ".projection"), mustWork = FALSE)
  reference <- opt$reference %||% Sys.getenv("FLARE_RUN_REFERENCE", "")
  reference <- if (nzchar(reference)) normalizePath(reference, mustWork = FALSE) else NULL
  record <- run_projection(report, trait, out, options, reference, home)
  print_projection(record, out)
  switch(record$state, done = EXIT_OK, question = EXIT_QUESTION, EXIT_FAILED)
}

print_projection <- function(record, out) {
  flare <- record$software$FLARE
  if (identical(record$state, "failed")) {
    say("The projection failed (", record$failure$code, "): ", record$failure$text)
  } else if (identical(record$state, "question")) {
    say("The projection needs an answer:")
    for (q in record$questions) {
      say("  ", q$code, ": ", q$text, if (length(q$options)) paste0(" [", paste(unlist(q$options), collapse = " | "), "]") else "")
    }
    say(record$how_to_answer)
  } else {
    result <- record$result
    loadings <- read_tsv(file.path(out, "loadings.tsv"), colClasses = c(factor = "character", label = "character"))
    nonzero <- loadings[loadings$loading != 0, , drop = FALSE]
    say("Projection of ", record$trait$file, " on the fit of run ", record$fit$run, " (FLARE ", flare,
        if (isTRUE(record$software$FLARE_development_build)) ", a development build" else "", "):")
    say("  variants of the fit with an estimate: ", result$overlap$matched, " of ", result$overlap$panel,
        " (", format_number(100 * result$overlap$share, 3L), "%)")
    if (identical(result$extra_variance$source, "residual")) {
      say("  extra variance of the trait: standard errors multiplied by ", format_number(result$extra_variance$se_factor, 4L))
    }
    say("  share of the trait's signal at these variants that the factors account for: ", format_number(result$explained, 3L))
    say("  falls on the factors: ", if (isTRUE(result$on_factors)) "yes" else "no", " (", result$permutation$reaching_observed,
        " of ", result$permutation$count, " permutations reach the observed share)")
    say("  loadings: ", if (nrow(nonzero)) paste0(nonzero$factor, " = ", format_number(nonzero$loading, 4L), collapse = ", ") else "all zero",
        "; ", nrow(loadings) - nrow(nonzero), " of ", nrow(loadings), " factors have loading 0")
  }
  for (m in record$messages) if (identical(m$level, "warning")) say("Warning (", m$code, "): ", m$text)
  say("Written to ", out, ".")
  invisible(NULL)
}
