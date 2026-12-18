# Stage 3, select: which candidate traits go into the panel.
#
#   traits.tsv  one row per candidate: sample size, heritability, whether it is
#               selected, the reason code, and flags
#
# Rules, in this order (thresholds from `selection` of the run specification):
#   dropped_at_intake  the file was dropped in stage 1
#   forced_drop        the run specification says include: force_drop
#   forced_keep        include: force_keep; kept whatever the thresholds say
#   low_neff           effective sample size below min_neff
#   few_variants       fewer than min_hm3_snps HapMap3 variants after stage 1
#   h2_not_estimated   LD score regression gave no heritability
#   duplicate          |rg| >= duplicate_rg with a trait that is kept; of two
#                      such traits the one with the lower heritability z value
#                      goes (traits are taken in decreasing z value, forced
#                      ones first)
#   selected           everything else
# Flags mark, without dropping: weak_h2 (heritability z value below
# flag_h2_z), high_rg (flag_rg <= |rg| < duplicate_rg with another selected
# trait) and duplicate_kept (two selected traits at or above duplicate_rg,
# which happens only when one of them is forced).
#
# A genetic correlation that could not be estimated, or that lies far outside
# [-1, 1], is not used for either rule.
#
# With fewer than min_traits selected traits the stage asks (too_few_traits).
# There is no answer to store: the way on is a change of the run
# specification (a threshold, more traits, a forced trait).

select_stage <- function() {
  list(
    name = "select",
    available = function(spec) {
      if (identical(spec_entry(spec), "files")) TRUE else "A run that starts from a bundle has no stage select."
    },
    questions = "too_few_traits",
    params = function(spec) {
      list(selection = spec$selection, include = lapply(spec$traits, function(t) t[c("id", "include")]))
    },
    inputs = function(ctx) {
      list(intake = ctx$upstream("intake", "intake.tsv"), h2 = ctx$upstream("ldsc", "h2.tsv"),
           pairs = ctx$upstream("ldsc", "pairs.tsv"))
    },
    output_base = function(ctx) ctx$dir,
    run = run_select_stage
  )
}

# The selection itself, on plain tables, so that it can be tested apart from
# the files. `candidates` has trait, status (of intake), neff, hm3_snps,
# include, h2, h2_z and h2_status; `rg` is a named symmetric matrix with NA
# where a genetic correlation cannot be used.
select_traits <- function(candidates, rg, s) {
  n <- nrow(candidates)
  reason <- rep(NA_character_, n)
  detail <- rep("", n)
  forced <- candidates$include == "force_keep"
  reason[candidates$status != "ok"] <- "dropped_at_intake"
  set <- function(rule, code) reason[is.na(reason) & rule] <<- code
  set(candidates$include == "force_drop", "forced_drop")
  set(!forced & !is.na(candidates$neff) & candidates$neff < s$min_neff, "low_neff")
  set(!forced & !is.na(candidates$hm3_snps) & candidates$hm3_snps < s$min_hm3_snps, "few_variants")
  set(!forced & (candidates$h2_status != "ok" | !is.finite(candidates$h2_z)), "h2_not_estimated")

  # in decreasing heritability z value, forced traits first, ties by name
  open <- which(is.na(reason))
  open <- open[order(!forced[open], -ifelse(is.finite(candidates$h2_z[open]), candidates$h2_z[open], -Inf),
                     candidates$trait[open])]
  kept <- integer()
  for (i in open) {
    hit <- integer()
    if (!forced[[i]] && length(kept)) {
      r <- rg[candidates$trait[[i]], candidates$trait[kept]]
      hit <- kept[!is.na(r) & abs(r) >= s$duplicate_rg]
    }
    if (length(hit)) {
      reason[[i]] <- "duplicate"
      detail[[i]] <- paste0("rg ", format_number(rg[candidates$trait[[i]], candidates$trait[[hit[[1L]]]]]),
                            " with ", candidates$trait[[hit[[1L]]]])
    } else {
      reason[[i]] <- if (forced[[i]]) "forced_keep" else "selected"
      kept <- c(kept, i)
    }
  }
  selected <- reason %in% c("selected", "forced_keep")

  flags <- vector("list", n)
  weak <- candidates$h2_status == "ok" & is.finite(candidates$h2_z) & candidates$h2_z < s$flag_h2_z
  for (i in which(weak)) flags[[i]] <- c(flags[[i]], "weak_h2")
  for (i in which(forced & selected & (candidates$h2_status != "ok" | !is.finite(candidates$h2_z)))) {
    flags[[i]] <- c(flags[[i]], "h2_not_estimated")
  }
  high_with <- rep("", n)
  chosen <- which(selected)
  for (i in chosen) {
    others <- setdiff(chosen, i)
    if (!length(others)) next
    r <- rg[candidates$trait[[i]], candidates$trait[others]]
    high <- !is.na(r) & abs(r) >= s$flag_rg
    if (!any(high)) next
    if (any(abs(r[high]) < s$duplicate_rg)) flags[[i]] <- c(flags[[i]], "high_rg")
    if (any(abs(r[high]) >= s$duplicate_rg)) flags[[i]] <- c(flags[[i]], "duplicate_kept")
    by_size <- order(-abs(r[high]))
    high_with[[i]] <- paste0(candidates$trait[others[high]][by_size], " (", format_number(r[high][by_size]), ")",
                             collapse = "; ")
  }
  list(selected = selected, reason = reason, detail = detail,
       flags = vapply(flags, paste, "", collapse = ";"), high_rg_with = high_with)
}

run_select_stage <- function(ctx) {
  s <- ctx$spec$selection
  intake <- upstream_table(ctx, "intake", "intake.tsv")
  h2 <- upstream_table(ctx, "ldsc", "h2.tsv")
  pairs <- read_tsv(ctx$from("ldsc", "pairs.tsv"), colClasses = c(trait_1 = "character", trait_2 = "character"))
  spec_ids <- vapply(ctx$spec$traits, function(t) t$id, "")
  include <- vapply(ctx$spec$traits, function(t) t$include, "")[match(intake$trait, spec_ids)]
  at <- match(intake$trait, h2$trait)
  candidates <- data.frame(
    trait = intake$trait, name = intake$name, type = intake$type, status = intake$status,
    n = intake$n, n_cases = intake$n_cases, n_controls = intake$n_controls, neff = intake$neff,
    hm3_snps = intake$hm3_snps, include = include,
    h2 = h2$h2[at], h2_se = h2$h2_se[at], h2_z = h2$h2_z[at], h2_scale = h2$scale[at],
    ldsc_intercept = h2$intercept[at], h2_status = ifelse(is.na(at), "not_run", h2$status[at]),
    stringsAsFactors = FALSE)
  usable <- pairs[pairs$rg_status == "ok", , drop = FALSE]
  rg <- pair_matrix(usable, candidates$trait, "rg", 1)
  result <- select_traits(candidates, rg, s)

  table <- cbind(candidates[, c("trait", "name", "type", "n", "n_cases", "n_controls", "neff", "hm3_snps", "h2",
                                "h2_se", "h2_z", "h2_scale", "ldsc_intercept", "include")],
                 selected = result$selected, reason = result$reason, detail = result$detail,
                 flags = result$flags, high_rg_with = result$high_rg_with, stringsAsFactors = FALSE)
  table$detail[table$reason == "dropped_at_intake"] <- intake$reason[table$reason == "dropped_at_intake"]
  write_tsv(table, file.path(ctx$dir, "traits.tsv"))

  count <- sum(table$selected)
  reasons <- table(factor(table$reason, levels = unique(table$reason)))
  summary <- list(candidates = nrow(table), selected = count, reasons = as.list(stats::setNames(as.integer(reasons), names(reasons))))
  if (count < s$min_traits) {
    lost <- reasons[!names(reasons) %in% c("selected", "forced_keep")]
    stage_question(question_record(
      "too_few_traits",
      paste0(count, " of ", nrow(table), " candidate traits passed the selection, fewer than the ", s$min_traits,
             " a panel needs (selection.min_traits). Not selected: ",
             paste0(as.integer(lost), " ", names(lost), collapse = ", "),
             ". To go on, change the run specification: add traits, relax a threshold under `selection`, ",
             "or mark a trait `include: force_keep`."),
      options = list(),
      data = c(summary, list(thresholds = s, traits = table_rows(table[, c("trait", "selected", "reason", "detail", "neff",
                                                                           "hm3_snps", "h2_z")])))))
  }
  flagged <- sum(table$selected & nzchar(table$flags))
  ctx$note("info", "traits_selected", paste0(
    count, " of ", nrow(table), " candidate traits selected", if (flagged) paste0(", ", flagged, " of them flagged") else "", "."),
    summary)
  kept_duplicates <- table$trait[table$selected & grepl("duplicate_kept", table$flags, fixed = TRUE)]
  if (length(kept_duplicates)) {
    ctx$note("warning", "duplicate_kept", paste0(
      "These selected traits are at or above the duplicate threshold with another selected trait and are kept ",
      "because the run specification forces one of them: ", paste(kept_duplicates, collapse = ", "), "."),
      list(traits = as.list(kept_duplicates)))
  }
  list(outputs = list(traits = "traits.tsv"), data = summary)
}
