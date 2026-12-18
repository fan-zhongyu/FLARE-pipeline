# The catalogue of public GWAS summary statistics.
#
# A table the pipeline ships, one row per trait of a public release in one
# ancestry group, with what a run needs to know about the trait before any
# file is downloaded: who measured it in how many people, where its file is,
# and how a run specification names the columns of that file. It is a list to
# choose from. Nothing here reads a summary statistics file and nothing
# downloads one, and the catalogue does not say which traits go together in a
# panel: that is decided on the files themselves, by stages 2 and 3.
#
#   <catalogue>/traits.tsv     the rows; written by catalogue/build_catalogue.R
#   <catalogue>/sources.json   per source: the release, its site, what of it
#                              is listed and how one of its files is made
#                              ready for the pipeline
#
# The catalogue of a session is the one in the repository unless the session
# was opened with another directory (flare-tools --catalogue, or
# FLARE_TOOLS_CATALOGUE).

CATALOGUE_FORMAT <- 1L

# The columns of traits.tsv, in their order. `id` is what a row is called;
# it is also a valid trait id for a run specification.
CATALOGUE_COLUMNS <- c("id", "source", "cohort", "ancestry", "trait", "category", "type", "sex",
                       "n", "n_cases", "n_controls", "n_eff", "qc", "build", "file", "bytes", "md5",
                       "url", "url_checked", "columns")
CATALOGUE_NUMBERS <- c("n", "n_cases", "n_controls", "n_eff", "bytes")
# What a search returns when the caller names no columns: enough to choose by.
CATALOGUE_CHOOSING <- c("id", "source", "cohort", "ancestry", "trait", "category", "type", "sex",
                        "n", "n_cases", "n_controls", "n_eff", "qc")
CATALOGUE_ROWS_DEFAULT <- 25L
CATALOGUE_ROWS_MAX <- 200L

# The rows as a data frame: numbers where the column is one, text elsewhere.
# An identifier such as 30620 or a checksum of digits stays text.
catalogue_table <- function(text) {
  for (name in intersect(CATALOGUE_NUMBERS, names(text))) {
    text[[name]] <- suppressWarnings(as.numeric(text[[name]]))
  }
  text
}

# What is wrong with a catalogue, as text; nothing when it can be used.
# `text` is traits.tsv read with every column as text, `sources` the content
# of sources.json.
catalogue_problems <- function(text, sources) {
  problems <- character()
  absent <- setdiff(CATALOGUE_COLUMNS, names(text))
  if (length(absent)) return(paste0("traits.tsv lacks the column", if (length(absent) > 1L) "s" else "", " ",
                                    paste(absent, collapse = ", "), "."))
  if (!identical(as.integer(sources$format), CATALOGUE_FORMAT)) {
    problems <- c(problems, paste0("sources.json is not of format ", CATALOGUE_FORMAT, "."))
  }
  if (!nrow(text)) return(c(problems, "traits.tsv has no rows."))
  rows <- catalogue_table(text)
  empty <- function(x) is.na(x) | !nzchar(x)
  first <- function(bad) text$id[bad][[1L]]
  add <- function(bad, what) {
    if (any(bad)) problems <<- c(problems, paste0(sum(bad), " row", if (sum(bad) > 1L) "s" else "", " ", what,
                                                   " (the first: ", first(bad), ")."))
  }
  add(empty(text$id) | !grepl(NAME_PATTERN, text$id), "with an id that is empty or has other characters than letters, digits, dot, dash and underscore")
  add(duplicated(text$id), "with an id that an earlier row has")
  add(!text$source %in% names(sources$sources), "from a source that sources.json does not describe")
  for (name in c("cohort", "ancestry", "trait", "file")) add(empty(text[[name]]), paste0("without ", name))
  add(!text$type %in% c("binary", "quantitative"), "whose type is neither binary nor quantitative")
  add(!text$build %in% c("GRCh37", "GRCh38"), "whose build is neither GRCh37 nor GRCh38")
  add(!grepl("^https://[^[:space:]]+$", text$url), "whose address is not an https address")
  add(!text$url_checked %in% c("yes", "no"), "whose url_checked is neither yes nor no")
  for (name in CATALOGUE_NUMBERS) {
    add(!empty(text[[name]]) & (is.na(rows[[name]]) | rows[[name]] <= 0), paste0("whose ", name, " is not a positive number"))
  }
  add(is.na(rows$n), "without a sample size")
  binary <- text$type == "binary"
  add(binary & (is.na(rows$n_cases) | is.na(rows$n_controls)), "of a binary trait without cases and controls")
  expected <- ifelse(binary, 2 * rows$n_cases * rows$n_controls / (rows$n_cases + rows$n_controls), rows$n)
  add(!is.na(expected) & (is.na(rows$n_eff) | abs(rows$n_eff - round(expected)) > 0.5),
      "whose n_eff is not the effective sample size of its sample sizes")
  add(!empty(text$columns) & !grepl("^\\{.+\\}$", text$columns), "whose columns are not written as {role: column, ...}")
  problems
}

# The catalogue of a session, checked. A failure is a tool error.
read_catalogue <- function(dir) {
  table_file <- file.path(dir %||% "", "traits.tsv")
  sources_file <- file.path(dir %||% "", "sources.json")
  if (!file.exists(table_file) || !file.exists(sources_file)) {
    tool_error("catalogue_missing", "This installation has no trait catalogue (catalogue/traits.tsv and catalogue/sources.json).")
  }
  text <- tryCatch(read_text_table(table_file), error = function(e) NULL)
  sources <- tryCatch(read_json(sources_file), error = function(e) NULL)
  if (is.null(text) || is.null(sources)) tool_error("catalogue_invalid", "The trait catalogue cannot be read.")
  problems <- catalogue_problems(text, sources)
  if (length(problems)) {
    tool_error("catalogue_invalid", "The trait catalogue has problems and was not searched.",
               list(problems = as.list(problems)))
  }
  list(rows = catalogue_table(text)[, CATALOGUE_COLUMNS, drop = FALSE], sources = sources$sources,
       built = sources$built, sha256 = sha256_file(table_file))
}

# Rows per source and ancestry, with the release of the source.
catalogue_contents <- function(catalogue) {
  rows <- catalogue$rows
  groups <- unique(rows[, c("source", "cohort", "ancestry")])
  lapply(seq_len(nrow(groups)), function(i) {
    g <- groups[i, ]
    list(source = g$source, cohort = g$cohort, ancestry = g$ancestry,
         release = catalogue$sources[[g$source]]$release,
         rows = sum(rows$source == g$source & rows$ancestry == g$ancestry))
  })
}

tool_search_catalogue <- function(session, args) {
  catalogue <- read_catalogue(session$catalogue)
  rows <- catalogue$rows
  keep <- rep(TRUE, nrow(rows))
  filtered <- FALSE
  out <- list()

  ids <- as.character(unlist(args$ids))
  if (length(ids)) {
    filtered <- TRUE
    keep <- keep & rows$id %in% ids
    if (length(setdiff(ids, rows$id))) out$not_in_catalogue <- as.list(setdiff(ids, rows$id))
  }
  for (name in c("source", "ancestry", "type")) {
    if (!is.null(args[[name]])) {
      filtered <- TRUE
      keep <- keep & rows[[name]] == args[[name]]
    }
  }
  if (!is.null(args$min_n_eff)) {
    filtered <- TRUE
    keep <- keep & rows$n_eff >= args$min_n_eff
  }
  # Words: a row is kept when it has at least one of them, in its trait name,
  # category, cohort or id; rows with more of the words come first. A word is
  # taken without the punctuation around it and without a possessive ending,
  # so that "Alzheimer's" finds "Alzheimer disease" too. The return says for
  # every word how many rows have it, because with several words a row that
  # has only the general one ("disease") is returned as well.
  words <- if (is.null(args$text)) character() else {
    w <- tolower(strsplit(trimws(args$text), "[[:space:]]+")[[1L]])
    w <- sub("['\u2019]s$", "", gsub("^[[:punct:]]+|[[:punct:]]+$", "", w))
    unique(w[nzchar(w)])
  }
  matched <- NULL
  if (length(words)) {
    filtered <- TRUE
    hay <- tolower(paste(rows$id, rows$trait, rows$category, rows$cohort, sep = "\n"))
    has <- vapply(words, function(w) grepl(w, hay, fixed = TRUE), logical(nrow(rows)))
    out$words <- lapply(seq_along(words), function(i) list(word = words[[i]], rows = sum(has[, i] & keep)))
    matched <- rowSums(has + 0L)
    keep <- keep & matched > 0L
  }
  found <- rows[keep, , drop = FALSE]
  if (!is.null(matched)) found$words_matched <- as.integer(matched[keep])

  if (!is.null(args$sort_by)) {
    if (!args$sort_by %in% names(found)) {
      tool_error("column_unknown", paste0("The catalogue has no column `", args$sort_by, "`."),
                 list(columns = as.list(CATALOGUE_COLUMNS)))
    }
    found <- found[order(found[[args$sort_by]], decreasing = isTRUE(args$descending), method = "radix",
                         na.last = TRUE), , drop = FALSE]
  } else if (!is.null(matched)) {
    found <- found[order(-found$words_matched, method = "radix"), , drop = FALSE]
  }

  # Columns: all of them for rows asked for by id, else those to choose by.
  columns <- as.character(unlist(args$columns))
  if (length(columns)) {
    unknown <- setdiff(columns, CATALOGUE_COLUMNS)
    if (length(unknown)) {
      tool_error("column_unknown", paste0("The catalogue has no column `", unknown[[1L]], "`."),
                 list(columns = as.list(CATALOGUE_COLUMNS)))
    }
    columns <- union("id", columns)
  } else {
    columns <- if (length(ids)) CATALOGUE_COLUMNS else CATALOGUE_CHOOSING
  }
  if (!is.null(matched)) columns <- c(columns, "words_matched")

  total <- nrow(found)
  limit <- max(0, min(args$limit %||% CATALOGUE_ROWS_DEFAULT, CATALOGUE_ROWS_MAX))
  offset <- max(0, args$offset %||% 0L)
  shown <- found[seq_len(total) > offset & seq_len(total) <= offset + limit, columns, drop = FALSE]
  # A field the source does not give is null in the return, not an empty text.
  shown[] <- lapply(shown, function(x) {
    if (is.character(x)) x[!nzchar(x)] <- NA
    x
  })

  out$catalogue <- list(rows = nrow(rows), built = catalogue$built, contents = catalogue_contents(catalogue))
  if (!filtered) {
    # Asked what the catalogue holds: the categories of every source as well.
    groups <- unique(rows[, c("source", "ancestry", "category")])
    out$catalogue$categories <- lapply(seq_len(nrow(groups)), function(i) {
      g <- groups[i, ]
      list(source = g$source, ancestry = g$ancestry, category = g$category,
           rows = sum(rows$source == g$source & rows$ancestry == g$ancestry & rows$category == g$category))
    })
  }
  out$columns <- as.list(columns)
  out$rows_matching <- total
  out$rows_returned <- nrow(shown)
  out$offset <- offset
  out$rows <- table_rows(shown)
  # What the sources of the returned rows are, and how their files are made ready.
  out$sources <- lapply(stats::setNames(nm = unique(found$source[found$id %in% shown$id])),
                        function(name) catalogue$sources[[name]])
  out$source <- list(file = "catalogue/traits.tsv", sha256 = catalogue$sha256, key = list("id"))
  out$note <- paste0(
    "The catalogue lists what the sources publish. No file was downloaded or read, and nothing here ",
    "says which traits go together: after the user has put the files into files/, inspect_file and ",
    "select_traits decide on the data.")
  out
}
