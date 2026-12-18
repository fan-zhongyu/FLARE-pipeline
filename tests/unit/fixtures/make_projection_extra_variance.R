# Makes tests/unit/fixtures/projection_extra_variance.rds: the cases the
# projection page of the site is tested against, cut down to what the rule
# for the extra variance of a projected trait needs. The page and
# flare-run project follow one definition of that rule; this file is how the
# pipeline is held to the answers the site records. The example trait the
# page offers is copied next to it (site_example_trait.tsv.gz), so that the
# command can be run on the very file the first case was made from.
#
#   Rscript tests/unit/fixtures/make_projection_extra_variance.R <FLARE-site>
#
# Read from the site repository:
#   tests/fixtures/projection/vectors.json          the cases: estimates and standard
#                                                   errors of a trait, how the fit treated
#                                                   extra variance, and the answers of R
#   tests/fixtures/projection/basis_B1.json         the factors that passed the screen
#   tests/fixtures/report_B1/tables/scores.tsv.gz   the scores the answers were computed
#                                                   with (the report's, six significant digits)
#   tests/fixtures/projection/fit_B1.rds            the fit itself; only its checksum is kept
#   data/example/new_trait.tsv.gz                   the example trait of the page; copied
#
# Left out are the case that is refused for its overlap and the case in which
# the multiplier is given instead of estimated: neither has an estimate to
# compare. Cases that share a trait share one copy of its numbers.
#
# The file written holds
#   source   the files read, with their SHA-256
#   fit_sha256, U, keep   the fit (benchmark case B1 fitted with FLARE 4.0.0)
#   example  where the example trait came from and its SHA-256
#   inputs   variant, b, se of every trait used, by a short name; panel where
#            the case was computed on a part of the variants of the fit
#   cases    name, fit_source, scale of the fit, input, the options factors
#            and min_overlap where the case sets them, and the expected extra
#            variance (d, se_factor, source), loadings and unit
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("usage: make_projection_extra_variance.R <FLARE-site>")
site <- args[[1L]]
file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", file_argument[[1L]])))
sha256 <- function(path) digest::digest(file = path, algo = "sha256")

read <- c(vectors = "tests/fixtures/projection/vectors.json",
          basis = "tests/fixtures/projection/basis_B1.json",
          scores = "tests/fixtures/report_B1/tables/scores.tsv.gz",
          fit = "tests/fixtures/projection/fit_B1.rds")
paths <- file.path(site, read)
stopifnot(all(file.exists(paths)))
vectors <- jsonlite::fromJSON(paths[[1L]], simplifyVector = FALSE)
basis <- jsonlite::fromJSON(paths[[2L]], simplifyVector = FALSE)
scores <- utils::read.delim(gzfile(paths[[3L]]), check.names = FALSE)
U <- as.matrix(scores[, -1L])
rownames(U) <- scores[[1L]]

number <- function(x) vapply(x, function(v) if (is.null(v)) NA_real_ else as.numeric(v), 0)
inputs <- list()
cases <- list()
for (case in vectors$cases) {
  expected <- case$expected
  if (is.null(expected$extra_variance) || !is.null(case$se_factor)) next
  input <- list(panel = unlist(case$panel), variant = unlist(case$variant), b = number(case$b), se = number(case$se))
  known <- which(vapply(inputs, identical, NA, input))
  if (!length(known)) {
    inputs[[paste0("trait", length(inputs) + 1L)]] <- input
    known <- length(inputs)
  }
  cases[[length(cases) + 1L]] <- list(
    name = case$name, fit_source = case$fit_source, scale = case$scale, input = names(inputs)[[known]],
    factors = if (is.null(case$options$factors)) NULL else unlist(case$options$factors),
    min_overlap = case$options$min_overlap,
    expected = list(extra_variance = list(d = as.numeric(expected$extra_variance$d),
                                          se_factor = as.numeric(expected$extra_variance$se_factor),
                                          source = expected$extra_variance$source),
                    factors = unlist(expected$factors), loadings = number(expected$loadings),
                    unit = as.numeric(expected$unit)))
}
# A panel that is all the variants of the fit is not written out again.
inputs <- lapply(inputs, function(input) {
  if (identical(input$panel, rownames(U))) input$panel <- NULL
  input
})

example <- "data/example/new_trait.tsv.gz"
stopifnot(file.copy(file.path(site, example), file.path(here, "site_example_trait.tsv.gz"), overwrite = TRUE))

fixture <- list(
  source = lapply(stats::setNames(paths, read), sha256),
  example = list(file = example, sha256 = sha256(file.path(here, "site_example_trait.tsv.gz"))),
  made_with = vectors$made_with,
  fit_sha256 = sha256(paths[[4L]]),
  U = U, keep = unlist(basis$keep),
  inputs = inputs, cases = cases)
saveRDS(fixture, file.path(here, "projection_extra_variance.rds"), version = 2L, compress = "xz")
cat(length(cases), "cases on", length(inputs), "traits written\n")
