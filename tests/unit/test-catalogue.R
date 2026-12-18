# The trait catalogue and the tool that searches it. Nothing here needs a
# reference package or a fit.

catalogue_dir <- function(rows = NULL, sources = NULL) {
  dir <- new_dir()
  row <- function(id, source, cohort, ancestry, trait, category, type, n, cases = NA, controls = NA, ...) {
    n_eff <- if (type == "binary") round(2 * cases * controls / (cases + controls)) else n
    more <- list(...)
    data.frame(id = id, source = source, cohort = cohort, ancestry = ancestry, trait = trait,
               category = category, type = type, sex = more$sex %||% "", n = n, n_cases = cases,
               n_controls = controls, n_eff = n_eff, qc = more$qc %||% "", build = "GRCh37",
               file = paste0(id, ".tsv.gz"), bytes = more$bytes %||% NA, md5 = more$md5 %||% "",
               url = paste0("https://example.org/", id, ".tsv.gz"), url_checked = more$checked %||% "no",
               columns = more$columns %||% "{beta: BETA, se: SE}", stringsAsFactors = FALSE)
  }
  rows <- rows %||% rbind(
    row("one.EUR.ldl", "one", "Cohort One", "EUR", "LDL cholesterol", "lipids", "quantitative", 400000,
        qc = "PASS", bytes = 1234, md5 = "0123456789", checked = "yes"),
    row("one.EUR.hdl", "one", "Cohort One", "EUR", "HDL cholesterol", "lipids", "quantitative", 390000),
    row("one.EUR.cad", "one", "Cohort One", "EUR", "Coronary artery disease", "heart", "binary", 400000, 20000, 380000),
    row("two.EAS.ldl", "two", "Cohort Two", "EAS", "LDL-cholesterol (LDL-C)", "Metabolic", "quantitative", 70000),
    row("two.EAS.t2d", "two", "Cohort Two", "EAS", "Type 2 diabetes", "Metabolic", "binary", 180000, 40000, 140000),
    row("two.EAS.30620", "two", "Cohort Two", "EAS", "Height", "Anthropometric", "quantitative", 160000))
  sources <- sources %||% list(format = 1L, built = "2026-01-01", sources = list(
    one = list(cohort = "Cohort One", release = "Release of One", preparation = "Take the EUR columns."),
    two = list(cohort = "Cohort Two", release = "Release of Two", preparation = "Unpack the archive.")))
  utils::write.table(rows, file.path(dir, "traits.tsv"), sep = "\t", quote = FALSE, row.names = FALSE, na = "")
  write_json(sources, file.path(dir, "sources.json"))
  dir
}

search <- function(dir, ...) {
  session <- open_session(new_dir(), PIPELINE_HOME, catalogue = dir)
  jsonlite::fromJSON(tool_json(call_tool(session, "search_catalogue", list(...))), simplifyVector = FALSE)
}
ids_of <- function(found) vapply(found$rows, function(r) r$id, "")

test_that("the catalogue of the repository can be used and is what its lists give", {
  dir <- file.path(PIPELINE_HOME, "catalogue")
  text <- read_text_table(file.path(dir, "traits.tsv"))
  sources <- read_json(file.path(dir, "sources.json"))
  expect_identical(catalogue_problems(text, sources), character())
  expect_identical(names(text), CATALOGUE_COLUMNS)
  # every row comes from the list of its source, and its id is made of the
  # source, the ancestry and what the source calls the trait
  listed <- do.call(rbind, lapply(unique(vapply(sources$sources, function(s) s$list, "")), function(file) {
    read_text_table(file.path(dir, file))
  }))
  expect_identical(nrow(text), nrow(listed))
  expect_true(setequal(text$id, paste(listed$source, listed$ancestry, listed$code, sep = ".")))
  for (name in c("trait", "n", "url", "columns")) {
    expect_identical(text[[name]][match(paste(listed$source, listed$ancestry, listed$code, sep = "."), text$id)],
                     listed[[name]], info = name)
  }
  # every source says what is listed of it and how a file is made ready
  for (name in names(sources$sources)) {
    expect_true(all(c("cohort", "release", "site", "terms", "listed", "files", "preparation") %in%
                      names(sources$sources[[name]])), info = name)
  }
  found <- search(dir)
  expect_true(found$ok)
  expect_identical(found$catalogue$rows, nrow(text))
})

test_that("a search without arguments says what the catalogue holds", {
  found <- search(catalogue_dir())
  expect_true(found$ok)
  expect_identical(found$catalogue$rows, 6L)
  expect_identical(found$catalogue$built, "2026-01-01")
  contents <- found$catalogue$contents
  expect_identical(vapply(contents, function(c) paste(c$source, c$ancestry, c$rows), ""), c("one EUR 3", "two EAS 3"))
  expect_identical(contents[[1]]$release, "Release of One")
  expect_identical(vapply(found$catalogue$categories, function(c) paste(c$source, c$category, c$rows), ""),
                   c("one lipids 2", "one heart 1", "two Metabolic 2", "two Anthropometric 1"))
  expect_identical(found$rows_matching, 6L)
  expect_identical(unlist(found$columns), CATALOGUE_CHOOSING)
  expect_null(found$rows[[1]]$url)
  expect_identical(found$source$file, "catalogue/traits.tsv")
  expect_identical(unlist(found$source$key), "id")
  expect_match(found$note, "No file was downloaded")
})

test_that("rows are found by words, by filters and by id", {
  dir <- catalogue_dir()
  # at least one of the words; more of them first; case does not matter
  found <- search(dir, text = "ldl CHOLESTEROL")
  expect_identical(ids_of(found), c("one.EUR.ldl", "two.EAS.ldl", "one.EUR.hdl"))
  expect_identical(vapply(found$rows, function(r) r$words_matched, 1L), c(2L, 2L, 1L))
  expect_identical(vapply(found$words, function(w) paste(w$word, w$rows), ""), c("ldl 2", "cholesterol 3"))
  expect_null(found$catalogue$categories)
  # a word is read without the punctuation around it and without a possessive
  # ending; with a general word beside it, the return shows which word found nothing
  none <- search(dir, text = "Alzheimer's disease,")
  expect_identical(vapply(none$words, function(w) paste(w$word, w$rows), ""), c("alzheimer 0", "disease 1"))
  expect_identical(ids_of(none), "one.EUR.cad")
  expect_identical(vapply(search(dir, text = "disease", ancestry = "EAS")$words, function(w) w$rows, 1L), 0L)
  expect_null(search(dir, ancestry = "EAS")$words)
  # a word is also looked for in the category, the cohort and the id
  expect_identical(ids_of(search(dir, text = "metabolic")), c("two.EAS.ldl", "two.EAS.t2d"))
  expect_identical(ids_of(search(dir, text = "30620")), "two.EAS.30620")
  expect_identical(search(dir, text = "asthma")$rows_matching, 0L)
  # filters
  expect_identical(ids_of(search(dir, ancestry = "EAS", type = "binary")), "two.EAS.t2d")
  expect_identical(ids_of(search(dir, source = "one", min_n_eff = 100000)), c("one.EUR.ldl", "one.EUR.hdl"))
  # the effective sample size of a binary trait is 2 x cases x controls / (cases + controls)
  cad <- search(dir, ids = list("one.EUR.cad"))$rows[[1]]
  expect_identical(cad$n_eff, 38000L)
  # sorted and in pages
  by_size <- search(dir, sort_by = "n_eff", descending = TRUE, limit = 2L)
  expect_identical(ids_of(by_size), c("one.EUR.ldl", "one.EUR.hdl"))
  expect_identical(by_size$rows_matching, 6L)
  expect_identical(ids_of(search(dir, sort_by = "n_eff", descending = TRUE, limit = 2L, offset = 2L)),
                   c("two.EAS.30620", "two.EAS.ldl"))
  # by id: every column, the sources of the rows, and the ids that are not there
  rows <- search(dir, ids = list("one.EUR.ldl", "two.EAS.30620", "three.EUR.x"))
  expect_identical(unlist(rows$columns), CATALOGUE_COLUMNS)
  expect_identical(unlist(rows$not_in_catalogue), "three.EUR.x")
  first <- rows$rows[[1]]
  expect_identical(first$url, "https://example.org/one.EUR.ldl.tsv.gz")
  expect_identical(first$columns, "{beta: BETA, se: SE}")
  expect_identical(first$md5, "0123456789")          # digits, and still text
  expect_identical(first$bytes, 1234L)
  expect_null(rows$rows[[2]]$md5)                     # not given by the source: null
  expect_null(rows$rows[[2]]$qc)
  expect_identical(names(rows$sources), c("one", "two"))
  expect_identical(rows$sources$two$preparation, "Unpack the archive.")
  # chosen columns
  some <- search(dir, text = "height", columns = list("trait", "url"))
  expect_identical(names(some$rows[[1]]), c("id", "trait", "url", "words_matched"))
  expect_identical(search(dir, columns = list("p_value"))$error$code, "column_unknown")
  expect_identical(search(dir, sort_by = "p_value")$error$code, "column_unknown")
  expect_identical(search(dir, type = "ordinal")$error$code, "arguments_invalid")
  expect_identical(search(dir, download = TRUE)$error$code, "arguments_invalid")
})

test_that("a catalogue that is missing or wrong is refused, and the return says why", {
  expect_identical(search(new_dir())$error$code, "catalogue_missing")
  good <- read_text_table(file.path(catalogue_dir(), "traits.tsv"))
  sources <- read_json(file.path(catalogue_dir(), "sources.json"))
  expect_identical(catalogue_problems(good, sources), character())
  problem <- function(change, pattern) {
    bad <- change(good)
    found <- catalogue_problems(bad, sources)
    expect_true(any(grepl(pattern, found)), info = pattern)
  }
  problem(function(t) { t$id[2] <- t$id[1]; t }, "an id that an earlier row has")
  problem(function(t) { t$id[2] <- "two words"; t }, "other characters")
  problem(function(t) { t$source[3] <- "three"; t }, "sources.json does not describe")
  problem(function(t) { t$type[1] <- "ordinal"; t }, "neither binary nor quantitative")
  problem(function(t) { t$n[1] <- ""; t }, "without a sample size")
  problem(function(t) { t$n_cases[3] <- ""; t }, "without cases and controls")
  problem(function(t) { t$n_eff[3] <- "400000"; t }, "not the effective sample size")
  problem(function(t) { t$url[1] <- "ftp://example.org/x"; t }, "not an https address")
  problem(function(t) { t$url_checked[1] <- "maybe"; t }, "neither yes nor no")
  problem(function(t) { t$build[1] <- "hg19"; t }, "neither GRCh37 nor GRCh38")
  problem(function(t) { t$columns[1] <- "beta: BETA"; t }, "not written as")
  problem(function(t) { t$trait[1] <- ""; t }, "without trait")
  problem(function(t) t[, setdiff(names(t), "url")], "lacks the column url")
  problem(function(t) t[0, ], "has no rows")
  # through the tool
  bad <- good
  bad$id[2] <- bad$id[1]
  dir <- catalogue_dir(rows = bad)
  refused <- search(dir)
  expect_identical(refused$error$code, "catalogue_invalid")
  expect_match(unlist(refused$error$data$problems), "an id that an earlier row has", all = FALSE)
})

test_that("a session takes the catalogue it is given, else the one named in the environment, else that of the repository", {
  expect_identical(open_session(new_dir(), PIPELINE_HOME)$catalogue, file.path(normalizePath(PIPELINE_HOME), "catalogue"))
  dir <- catalogue_dir()
  old <- Sys.getenv("FLARE_TOOLS_CATALOGUE", NA)
  Sys.setenv(FLARE_TOOLS_CATALOGUE = dir)
  on.exit(if (is.na(old)) Sys.unsetenv("FLARE_TOOLS_CATALOGUE") else Sys.setenv(FLARE_TOOLS_CATALOGUE = old))
  expect_identical(open_session(new_dir(), PIPELINE_HOME)$catalogue, normalizePath(dir))
  expect_identical(open_session(new_dir(), PIPELINE_HOME, catalogue = file.path(PIPELINE_HOME, "catalogue"))$catalogue,
                   file.path(normalizePath(PIPELINE_HOME), "catalogue"))
})
