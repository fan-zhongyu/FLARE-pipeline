# Stage 1, intake: every summary statistics file is read, checked against
# the HapMap3 table of the reference package and brought to one form.
#
#   intake.tsv              one row per candidate trait: what was recognised,
#                           the count of variants after every filter, the
#                           sample size, and whether the trait goes on
#   harmonized/<id>.tsv.gz  variant, beta, se, z, p, n of the trait on the
#                           HapMap3 variants, the effect counted for the
#                           reference's a1; beta and se in the units of the file
#
# Four things are not decided here but asked, one question per trait:
#   columns_ambiguous  a column that is needed was not recognised, or two
#                      columns could be it; the answer names the columns
#   build_unknown      the positions fit neither build clearly, or not the
#                      build the run specification states
#   allele_direction   the allele frequencies run against the reference, or
#                      there is no frequency column to verify the direction with
#   ancestry_mismatch  the allele frequencies do not look like the stated ancestry
# and a missing sample size (sample_size_missing) is to be filled in the run
# specification. All files are examined before the stage stops, so that the
# user gets every question at once.
#
# One thing stops the stage as a failure: a file in GRCh38 without variant
# names when the reference package has no GRCh38 positions
# (reference_without_grch38). With names such a file is paired by them, and
# the stage says so in a warning of the same code.

intake_stage <- function() {
  list(
    name = "intake",
    available = function(spec) TRUE,
    questions = c("columns_ambiguous", "build_unknown", "allele_direction", "ancestry_mismatch"),
    params = function(spec) {
      list(ancestry = spec$panel$ancestry,
           traits = lapply(spec$traits, function(t) t[c("id", "type", "n", "n_cases", "n_controls", "build", "columns", "min_info")]))
    },
    inputs = function(ctx) {
      reference <- open_reference(ctx$reference_root, ctx$spec$panel$ancestry)
      inputs <- list(hm3 = reference_input(reference, "hm3"))
      if (is.null(inputs$hm3)) reference_file(reference, "hm3")   # raises
      for (t in ctx$spec$traits) {
        inputs[[paste0("trait_", t$id)]] <- input_file(paste0("spec:", t$file), resolve_path(t$file, ctx$spec_dir))
      }
      inputs
    },
    output_base = function(ctx) ctx$dir,
    run = run_intake_stage
  )
}

INTAKE_COLUMNS <- c("trait", "name", "type", "status", "reason", "format", "build", "paired_by", "rows",
                    "finite_effect_and_se", "frequency_between_1_and_99_percent", "info_above_minimum",
                    "in_reference", "alleles_match", "hm3_snps", "info_filter", "frequency_correlation",
                    "n", "n_cases", "n_controls", "neff", "columns")

# Effective sample size: of a binary trait 2 x cases x controls / (cases + controls).
effective_n <- function(type, n, n_cases, n_controls) {
  if (identical(type, "binary")) 2 * n_cases * n_controls / (n_cases + n_controls) else n
}

percent <- function(x) if (is.na(x)) "an unknown share" else paste0(format_number(100 * x), "%")

# One trait. Returns its row of intake.tsv, the questions it raises, and the
# harmonized table when the trait goes on.
intake_trait <- function(ctx, t, hm3) {
  answer <- function(code) spec_answer(ctx$spec, code, t$id)
  ask <- function(code, text, options, data = NULL) {
    list(row = row, questions = list(question_record(code, paste0("Trait ", t$id, " (", t$file, "): ", text),
                                                     options, subject = t$id, data = data)))
  }
  row <- as.list(stats::setNames(rep(NA, length(INTAKE_COLUMNS)), INTAKE_COLUMNS))
  row[c("trait", "name", "type", "status", "reason")] <- list(t$id, t$name, t$type, "asked", "")
  row[c("n", "n_cases", "n_controls")] <- list(t[["n"]] %||% NA, t$n_cases %||% NA, t$n_controls %||% NA)
  dropped <- function(reason) {
    row$status <- "dropped"
    row$reason <- reason
    list(row = row)
  }
  path <- resolve_path(t$file, ctx$spec_dir)

  # columns
  top <- read_delimited(path, nrows = 5L, text = TRUE)
  given <- if (identical(t$columns, "auto")) list() else t$columns
  told <- answer("columns_ambiguous")
  if (is.list(told)) given[names(told)] <- told
  map <- map_columns(names(top), given)
  row$format <- map$format %||% NA
  row$columns <- paste0(names(map$columns), "=", unlist(map$columns), collapse = "; ")
  open <- blocking_roles(map)
  if (length(open)) {
    detail <- vapply(open, function(role) {
      found <- map$unresolved[[role]]
      if (length(found)) paste0(role, " (could be: ", paste(found, collapse = ", "), ")") else paste0(role, " (no column recognised)")
    }, "")
    return(ask("columns_ambiguous", paste0(
      "these columns could not be settled: ", paste(detail, collapse = "; "),
      ". Answer with the column of the file for each of them."), list(),
      list(columns = as.list(names(top)), first_rows = table_rows(top), unsettled = as.list(open),
           recognised = map$columns)))
  }
  columns <- map$columns
  converged <- names(top)[tolower(names(top)) == "is.spa.converge"]
  table <- read_delimited(path, select = unique(c(unlist(columns), converged)), text = TRUE)
  row$rows <- nrow(table)
  if (length(converged)) table <- table[!table[[converged]] %in% c("0", "FALSE", "false", "False"), , drop = FALSE]

  # genome build
  build <- NA_character_
  if (!is.null(columns$chr) && !is.null(columns$pos)) {
    evidence <- build_evidence(table, columns, hm3)
    detected <- detect_build(evidence)
    row$paired_by <- evidence$paired_by
    told <- answer("build_unknown")
    if (identical(told, "drop")) return(dropped("build_unknown"))
    build <- if (!is.null(told)) as.character(told) else if (identical(t$build, "auto")) detected
      else if (identical(detected, t$build)) detected else NA_character_
    if (is.na(build)) {
      stated <- if (identical(t$build, "auto")) "no build is stated" else paste0("the run specification states ", t$build)
      return(ask("build_unknown", paste0(
        stated, "; of ", evidence$compared, " variants compared by ", evidence$paired_by, ", ",
        percent(evidence$GRCh37), " sit at their GRCh37 position and ", percent(evidence$GRCh38),
        " at their GRCh38 position. Which build is the file in?"),
        c("GRCh37", "GRCh38", "drop"), c(list(stated = t$build), evidence)))
    }
  } else row$paired_by <- "rsID"
  row$build <- build
  # A reference package without GRCh38 positions: a file in GRCh38 is paired
  # by its variant names where it has them, and cannot be read where it has
  # not. Nothing the user could answer changes that, so it is a failure of
  # the run and not a question.
  pairing_build <- build
  if (identical(build, "GRCh38") && !any(!is.na(hm3$pos_grch38))) {
    if (is.null(columns$snp)) {
      stage_failure("reference_without_grch38", paste0(
        "Trait ", t$id, " (", t$file, ") is in GRCh38 and has no column of variant names, and the reference ",
        "package of ancestry ", ctx$spec$panel$ancestry, " holds GRCh37 positions only, so its variants cannot ",
        "be found. Give the file rsIDs, give its positions in GRCh37, or use a reference package with GRCh38 ",
        "positions."), data = list(trait = t$id))
    }
    pairing_build <- NA_character_
    row$paired_by <- "rsID"
    ctx$note("warning", "reference_without_grch38", paste0(
      "Trait ", t$id, " is in GRCh38, and the reference package holds GRCh37 positions only: its variants ",
      "were paired by name, not by position."), list(trait = t$id))
  }

  # effect allele and ancestry, by the allele frequencies
  told <- answer("allele_direction")
  if (identical(told, "drop")) return(dropped("allele_direction"))
  if (identical(told, "swap")) columns[c("effect_allele", "other_allele")] <- columns[c("other_allele", "effect_allele")]
  pairing <- pair_with_reference(table, columns, hm3, pairing_build)
  agreement <- frequency_agreement(table, columns, hm3, pairing)
  row$frequency_correlation <- agreement$correlation
  if (is.null(told)) {
    taken <- paste0("the effect allele is taken to be column ", columns$effect_allele)
    if (is.null(columns$eaf)) {
      return(ask("allele_direction", paste0(
        "the file has no allele frequency column, so the direction of the effect cannot be checked against the ",
        "reference; ", taken, ". Keep this, swap the two allele columns, or drop the file?"),
        c("keep", "swap", "drop"), list(effect_allele = columns$effect_allele, other_allele = columns$other_allele)))
    }
    if (!is.na(agreement$correlation) && agreement$correlation < 0) {
      return(ask("allele_direction", paste0(
        taken, ", but its frequencies run against the reference (correlation ", format_number(agreement$correlation),
        " over ", agreement$compared, " variants), as they do when the other allele column is the effect allele. ",
        "Swap the two allele columns, keep them as they are, or drop the file?"),
        c("swap", "keep", "drop"), c(list(effect_allele = columns$effect_allele, other_allele = columns$other_allele), agreement)))
    }
  }
  if (!is.na(agreement$correlation) && agreement$correlation >= 0 && agreement$correlation < ANCESTRY_MIN_CORRELATION) {
    told <- answer("ancestry_mismatch")
    if (identical(told, "drop")) return(dropped("ancestry_mismatch"))
    if (is.null(told)) {
      return(ask("ancestry_mismatch", paste0(
        "its allele frequencies do not look like ", ctx$spec$panel$ancestry, " (correlation with the reference ",
        format_number(agreement$correlation), " over ", agreement$compared, " variants; files of the stated ancestry ",
        "are above ", ANCESTRY_MIN_CORRELATION, "). Drop the file, or keep it if the ancestry is right; if the whole ",
        "panel is of another ancestry, change panel.ancestry in the run specification instead."),
        c("drop", "keep"), c(list(ancestry = ctx$spec$panel$ancestry), agreement)))
    }
    ctx$note("warning", "ancestry_mismatch_kept", paste0(
      "Trait ", t$id, " was kept on the user's answer although its allele frequencies correlate only ",
      format_number(agreement$correlation), " with the ", ctx$spec$panel$ancestry, " reference."),
      list(trait = t$id, correlation = agreement$correlation))
  }

  # sample size
  missing_size <- if (identical(t$type, "binary")) is.null(t$n_cases) || is.null(t$n_controls)
    else is.null(t[["n"]]) && is.null(columns$n)
  if (missing_size) {
    return(ask("sample_size_missing", if (identical(t$type, "binary")) {
      "a binary trait needs n_cases and n_controls in the run specification."
    } else "the file has no sample size column; give n for this trait in the run specification.", list()))
  }

  result <- harmonize_table(table, columns, hm3, pairing_build, t$type, n = t[["n"]], min_info = t$min_info)
  row[names(result$counts)] <- result$counts
  row$hm3_snps <- nrow(result$table)
  row$info_filter <- result$info_filter
  if (identical(t$type, "quantitative") && is.null(t[["n"]])) row$n <- stats::median(result$table$n, na.rm = TRUE)
  row$neff <- effective_n(t$type, row$n, t$n_cases, t$n_controls)
  row$status <- "ok"
  if (!result$info_filter) {
    ctx$note("warning", "no_info_column", paste0(
      "Trait ", t$id, " has no imputation quality column; the filter on it was not applied."), list(trait = t$id))
  } else if (!isTRUE(all.equal(t$min_info, 0.9))) {
    ctx$note("info", "min_info_changed", paste0(
      "Trait ", t$id, ": variants are kept above an imputation quality of ", format(t$min_info),
      " (traits[", t$id, "].min_info) in place of 0.9."), list(trait = t$id, min_info = t$min_info))
  }
  list(row = row, table = result$table)
}

run_intake_stage <- function(ctx) {
  reference <- open_reference(ctx$reference_root, ctx$spec$panel$ancestry)
  hm3 <- read_hm3(reference)
  ensure_dir(file.path(ctx$dir, "harmonized"))
  rows <- list()
  questions <- list()
  outputs <- list(intake = "intake.tsv")
  for (t in ctx$spec$traits) {
    result <- intake_trait(ctx, t, hm3)
    rows[[length(rows) + 1L]] <- result$row
    questions <- c(questions, result$questions)
    if (!is.null(result$table)) {
      file <- file.path("harmonized", paste0(t$id, ".tsv.gz"))
      # full precision: the matrices of the bundle are cut from these files
      write_tsv(result$table, file.path(ctx$dir, file), digits = 17L)
      outputs[[paste0("harmonized_", t$id)]] <- file
    }
  }
  if (length(questions)) stage_question(questions)
  table <- do.call(rbind, lapply(rows, function(row) as.data.frame(row[INTAKE_COLUMNS], stringsAsFactors = FALSE, check.names = FALSE)))
  write_tsv(table, file.path(ctx$dir, "intake.tsv"))
  ok <- sum(table$status == "ok")
  ctx$note("info", "intake_done", paste0(ok, " of ", nrow(table), " files were read and harmonized."),
           list(read = ok, dropped = nrow(table) - ok))
  list(outputs = outputs, data = list(traits = nrow(table), harmonized = ok, reference = reference_label(reference)))
}
