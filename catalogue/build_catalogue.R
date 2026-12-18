# Write catalogue/traits.tsv from the lists in catalogue/sources/.
#
#   Rscript catalogue/build_catalogue.R            (from the root of the repository)
#
# A list has one row per trait of a source in one ancestry group, with the
# columns source, ancestry, code, trait, category, type, sex, n, n_cases,
# n_controls, qc, build, file, bytes, md5, url, url_checked and columns.
# `code` is what the source calls the trait. This script adds three things:
# the id of the row (source.ancestry.code), the cohort of the source (from
# sources.json) and the effective sample size, computed the way stage 1 of
# the pipeline computes it. Rows are written in the order of the sources in
# sources.json and, within a source, in the order of its list. The result is
# checked by the same code the tool layer checks it with before every
# search, and nothing is written when a check fails.
#
# To add a source: write its list into catalogue/sources/, describe it in
# sources.json (the release, its site, what is listed, what its files are
# and how one is made ready for the pipeline, and `list`, the file of the
# list), and run this script.
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  here <- dirname(normalizePath(sub("^--file=", "", file_argument[[1L]])))
  home <- dirname(here)
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)

  sources <- read_json(file.path(here, "sources.json"))
  lists <- list()
  parts <- lapply(names(sources$sources), function(name) {
    file <- sources$sources[[name]]$list
    if (is.null(lists[[file]])) lists[[file]] <<- read_text_table(file.path(here, file))
    rows <- lists[[file]][lists[[file]]$source == name, , drop = FALSE]
    if (!nrow(rows)) stop("No rows of source ", name, " in ", file, ".")
    rows$cohort <- sources$sources[[name]]$cohort
    rows
  })
  used <- unique(unlist(lapply(parts, function(p) p$source)))
  for (file in names(lists)) {
    stray <- setdiff(lists[[file]]$source, used)
    if (length(stray)) stop(file, " has rows of a source that sources.json does not describe: ", stray[[1L]], ".")
  }
  table <- do.call(rbind, parts)
  number <- function(x) suppressWarnings(as.numeric(x))
  table$id <- paste(table$source, table$ancestry, table$code, sep = ".")
  n_eff <- mapply(effective_n, table$type, number(table$n), number(table$n_cases), number(table$n_controls))
  table$n_eff <- ifelse(is.na(n_eff), "", format(round(n_eff), scientific = FALSE, trim = TRUE))
  table <- table[, CATALOGUE_COLUMNS, drop = FALSE]

  problems <- catalogue_problems(table, sources)
  if (length(problems)) {
    cat("The catalogue was not written:\n", paste0("  - ", problems, "\n"), sep = "")
    quit(save = "no", status = 1L)
  }
  out <- file.path(here, "traits.tsv")
  utils::write.table(table, out, sep = "\t", quote = FALSE, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  counts <- table(paste(table$source, table$ancestry))
  cat(sprintf("CATALOGUE_BUILT %d rows (%s), sha256 %s\n", nrow(table),
              paste(names(counts), counts, collapse = "; "), sha256_file(out)))
})
