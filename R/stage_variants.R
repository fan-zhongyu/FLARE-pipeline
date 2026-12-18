# Stage 4, variants: the variants of the factorization panel.
#
#   variants.tsv  the panel: variant, positions in both builds, the two
#                 alleles (the effect is counted for effect_allele), and the
#                 smallest P across the selected traits
#   clumping.tsv  per chromosome: candidates, how many of them the genotype
#                 reference has, and how many lead variants were kept
#
# Candidates are the HapMap3 variants of the reference (autosomes, outside
# the MHC, not palindromic) that have an estimate in every selected trait and
# whose smallest P across the traits is below variants.min_p. They are
# thinned by linkage disequilibrium with PLINK 2 and the 1000 Genomes
# genotypes of the ancestry: the variant with the smallest P leads, and
# variants with r2 >= clump_r2 within clump_kb of a lead are removed. A
# candidate that the genotype reference does not have cannot be placed and is
# left out; the count is reported.
#
# With fewer than variants.min_variants variants the stage asks
# (too_few_variants); as for too_few_traits the way on is a change of the run
# specification.

variants_stage <- function() {
  list(
    name = "variants",
    available = function(spec) {
      if (identical(spec_entry(spec), "files")) TRUE else "A run that starts from a bundle has no stage variants."
    },
    questions = "too_few_variants",
    params = function(spec) spec$variants,
    inputs = function(ctx) {
      traits <- upstream_table(ctx, "select", "traits.tsv")
      c(list(traits = ctx$upstream("select", "traits.tsv")), panel_inputs(ctx, traits$trait[traits$selected]))
    },
    output_base = function(ctx) ctx$dir,
    run = run_variants_stage
  )
}

# The P of a variant in a trait: the one of the file; where the file has
# none, the two-sided P of its Z.
harmonized_p <- function(table) ifelse(is.na(table$p), 2 * stats::pnorm(-abs(table$z)), table$p)

run_variants_stage <- function(ctx) {
  v <- ctx$spec$variants
  reference <- open_reference(ctx$reference_root, ctx$spec$panel$ancestry)
  hm3 <- read_hm3(reference)
  traits <- upstream_table(ctx, "select", "traits.tsv")
  ids <- traits$trait[traits$selected]

  estimated <- integer(nrow(hm3))
  min_p <- rep(1, nrow(hm3))
  for (id in ids) {
    table <- read_harmonized(ctx$from("intake", harmonized_file(id)))
    p <- harmonized_p(table)
    at <- match(table$variant, hm3$variant)
    ok <- !is.na(at) & is.finite(table$beta) & is.finite(table$se) & table$se > 0 & is.finite(p) & p >= 0 & p <= 1
    estimated[at[ok]] <- estimated[at[ok]] + 1L
    min_p[at[ok]] <- pmin(min_p[at[ok]], p[ok])
  }
  complete <- estimated == length(ids)
  candidate <- complete & min_p < v$min_p

  plink <- NULL
  prefix <- NULL
  clump_dir <- file.path(ctx$dir, "clump")
  ensure_dir(clump_dir)
  leads <- character()
  audit <- list()
  for (chr in sort(unique(hm3$chr[candidate]))) {
    here <- which(candidate & hm3$chr == chr)
    if (is.null(plink)) {
      plink <- plink_program()
      prefix <- reference_prefix(reference, "genotypes")
    }
    bfile <- paste0(prefix, chr)
    known <- data.table::fread(paste0(bfile, ".bim"), header = FALSE, select = 2L, showProgress = FALSE,
                               colClasses = list(character = 2L))[[1L]]
    placed <- here[hm3$variant[here] %in% known]
    kept <- character()
    if (length(placed)) {
      kept <- plink_clump(plink, bfile, stats::setNames(min_p[placed], hm3$variant[placed]),
                          v$clump_r2, v$clump_kb, clump_dir, paste0("chr", chr))
      if (anyDuplicated(kept) || !all(kept %in% hm3$variant[placed])) {
        stage_failure("clump_unexpected", paste0(
          "PLINK 2 returned lead variants on chromosome ", chr, " that were not among the candidates."),
          diagnostics = file.path("clump", paste0("chr", chr, ".log")))
      }
    }
    leads <- c(leads, kept)
    audit[[length(audit) + 1L]] <- data.frame(chr = chr, candidates = length(here), in_genotypes = length(placed),
                                              leads = length(kept))
  }
  audit <- if (length(audit)) do.call(rbind, audit) else data.frame(chr = integer(), candidates = integer(),
                                                                    in_genotypes = integer(), leads = integer())
  write_tsv(audit, file.path(ctx$dir, "clumping.tsv"))

  chosen <- which(hm3$variant %in% leads)
  chosen <- chosen[order(hm3$chr[chosen], hm3$pos_grch37[chosen])]
  panel <- data.frame(variant = hm3$variant[chosen], chr = hm3$chr[chosen], pos_grch37 = hm3$pos_grch37[chosen],
                      pos_grch38 = hm3$pos_grch38[chosen], effect_allele = hm3$a1[chosen],
                      other_allele = hm3$a2[chosen], min_p = min_p[chosen], stringsAsFactors = FALSE)
  write_tsv(panel, file.path(ctx$dir, "variants.tsv"), digits = 17L)

  summary <- list(traits = length(ids), reference_variants = nrow(hm3), in_every_trait = sum(complete),
                  candidates = sum(candidate), not_in_genotypes = sum(audit$candidates) - sum(audit$in_genotypes),
                  variants = nrow(panel), min_p = v$min_p, clump_r2 = v$clump_r2, clump_kb = v$clump_kb)
  if (nrow(panel) < v$min_variants) {
    stage_question(question_record(
      "too_few_variants",
      paste0("The panel has ", nrow(panel), " variants, fewer than the ", v$min_variants,
             " it needs (variants.min_variants): of ", nrow(hm3), " reference variants ", sum(complete),
             " have an estimate in all ", length(ids), " selected traits, ", sum(candidate),
             " of those have a P below ", format(v$min_p), " in some trait, and ", nrow(panel),
             " remain after thinning by linkage disequilibrium. To go on, change the run specification: ",
             "raise variants.min_p, drop a trait that covers few variants, or lower variants.min_variants."),
      options = list(), data = summary))
  }
  if (summary$not_in_genotypes > 0) {
    ctx$note("warning", "candidates_not_in_genotypes", paste0(
      summary$not_in_genotypes, " of ", summary$candidates, " candidate variants are not in the genotype ",
      "reference and were left out."), list(variants = summary$not_in_genotypes))
  }
  ctx$note("info", "panel_chosen", paste0(
    "Panel of ", nrow(panel), " variants: ", sum(candidate), " candidates with P below ", format(v$min_p),
    " in some trait, thinned at r2 ", format(v$clump_r2), " within ", format(v$clump_kb), " kb."), summary)
  list(outputs = list(variants = "variants.tsv", clumping = "clumping.tsv"),
       data = c(summary, list(reference = reference_label(reference))))
}
