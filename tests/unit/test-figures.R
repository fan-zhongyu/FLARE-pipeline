# The figures and the front page of a report bundle. They are drawn from the
# tables of the bundle alone, so the tests write small bundles by hand: a
# few tables with known content and a manifest. Nothing is fitted.

# A report bundle of `M` traits and `K` factors, of which `passing` pass the
# screen. Factor k loads on traits k, k + 1 and k + 2 with signs + - +.
written_report <- function(M = 6L, K = 3L, passing = seq_len(K), enriched = 1L, names = NULL) {
  report <- file.path(new_dir(), "report")
  tables <- file.path(report, "tables")
  dir.create(tables, recursive = TRUE)
  traits <- sprintf("trait%02d", seq_len(M))
  factors <- paste0("F", seq_len(K))
  V <- matrix(0, M, K, dimnames = list(traits, factors))
  for (k in seq_len(K)) V[((k - 1L + 0:2) %% M) + 1L, k] <- c(0.4, -0.2, 0.004) * k
  unit <- rep(c(1, 2), length.out = M)
  write_tsv(data.frame(trait = traits, V * unit, check.names = FALSE), file.path(tables, "loadings.tsv"))
  write_tsv(data.frame(trait = traits, name = names %||% paste("Trait", seq_len(M)), fit_unit = unit),
            file.path(tables, "traits.tsv"))
  pass <- seq_len(K) %in% passing
  statistic <- ifelse(pass, 5000 * seq_len(K), 0)
  has_set <- seq_len(K) %in% enriched & pass
  write_tsv(data.frame(
    factor = factors, n_traits = 3L, n_variants = 100L, top_traits = "trait01, trait02", screen_statistic = statistic,
    screen_marginal = statistic, screen_threshold = 1000, pass_screen = pass,
    verdict = ifelse(pass, "pass", "empty"), gene_sets_tested = 10L, gene_sets_enriched = as.integer(has_set),
    label = ifelse(has_set, "GO_SET_ONE", "trait01, trait02"),
    label_basis = ifelse(has_set, "enrichment: GO GO_SET_ONE (5 of 20 factor genes, q = 1e-06)",
                         "top_traits: no gene set is enriched at the threshold")),
    file.path(tables, "factors.tsv"))
  sets <- do.call(rbind, lapply(factors, function(f) data.frame(
    factor = f, collection = "GO", gene_set = c("GO_SET_ONE", "GO_SET_TWO"), set_genes = 30L, factor_genes = 20L,
    background_genes = 200L, overlap = c(5L, 2L), p = c(1e-8, 0.2), q = c(1e-6, 0.6), genes = "G1;G2")))
  write_tsv(sets, file.path(tables, "enrichment.tsv"))
  write_tsv(data.frame(stage = 1:2, converged = TRUE, reason = "fixed_point", sweeps = c(10L, 2L)),
            file.path(tables, "convergence.tsv"))
  write_json(list(type = "baselineLD", variants = 1000L, coverage = 0.96), file.path(tables, "graph_check.json"))
  write_json(list(manifest_version = 1L, run = "written",
                  software = list(pipeline = "0.0.0", R = "4.5.2", FLARE = "4.0.0")), file.path(report, "manifest.json"))
  report
}
figure_names <- function(index) vapply(index$figures, function(figure) figure$name, "")
png_size <- function(file) {
  header <- readBin(file, "raw", n = 24L)
  stopifnot(identical(header[2:4], charToRaw("PNG")))
  number <- function(bytes) sum(as.integer(bytes) * 256^(3:0))
  c(width = number(header[17:20]), height = number(header[21:24]))
}

test_that("a report gets its four figures, their list and a front page, and its tables stay as they were", {
  report <- written_report()
  before <- vapply(list.files(file.path(report, "tables"), full.names = TRUE), sha256_file, "")
  expect_false(report_has_figures(report))
  index <- draw_report_figures(report)
  expect_true(report_has_figures(report))
  expect_identical(figure_names(index), c("loadings", "factor_screen", "factor_traits", "enrichment"))
  expect_identical(read_json(file.path(report, "figures", "figures.json"))$figures_version, FIGURES_VERSION)
  for (figure in index$figures) {
    png <- file.path(report, "figures", figure$files$png)
    expect_true(file.exists(file.path(report, "figures", figure$files$pdf)), info = figure$name)
    # the picture has the size the list gives, at the resolution of the figures
    expect_identical(figure$dpi, FIGURE_DPI, info = figure$name)
    expect_true(all(abs(png_size(png) - c(figure$width_in, figure$height_in) * figure$dpi) <= 1), info = figure$name)
    expect_gt(file.size(png), 3000)
    expect_true(nzchar(figure$caption) && length(figure$tables) >= 1L, info = figure$name)
    expect_true(all(file.exists(file.path(report, unlist(figure$tables)))), info = figure$name)
  }
  expect_identical(vapply(list.files(file.path(report, "tables"), full.names = TRUE), sha256_file, ""), before)

  page <- paste(readLines(file.path(report, "index.html"), encoding = "UTF-8"), collapse = "\n")
  expect_match(page, "<h1>FLARE report: run written</h1>", fixed = TRUE)
  expect_match(page, "3 of 3 fitted factors passed the noise screen, and 1 of them has at least one enriched gene set", fixed = TRUE)
  for (figure in index$figures) expect_match(page, paste0("src=\"figures/", figure$files$png, "\""), fixed = TRUE)
  expect_match(page, "<td>GO_SET_ONE</td>", fixed = TRUE)
  # the page names no file that is not there, and says nothing of this machine or of today
  linked <- regmatches(page, gregexpr("href=\"[^\"]+\"", page))[[1]]
  expect_true(all(file.exists(file.path(report, sub("^href=\"(.*)\"$", "\\1", linked)))))
  expect_false(grepl(dirname(report), page, fixed = TRUE))
  expect_false(grepl(format(Sys.Date(), "%Y-%m"), page, fixed = TRUE))
  expect_false(grepl("<script", page, fixed = TRUE))

  # drawn a second time, the pictures and the page are the same bytes
  pictures <- function() vapply(c(file.path(report, "index.html"), list.files(file.path(report, "figures"), "\\.(png|json)$", full.names = TRUE)),
                                sha256_file, "")
  first <- pictures()
  draw_report_figures(report)
  expect_identical(pictures(), first)
})

test_that("a figure too large for a device at the usual resolution is drawn coarser", {
  dir <- new_dir()
  blank <- function() {
    graphics::par(mai = rep(0, 4))
    graphics::plot.new()
  }
  made <- draw_figure(dir, "wide", 200, 1, blank)
  expect_identical(made$dpi, 150L)
  expect_identical(unname(png_size(file.path(dir, "wide.png"))), c(30000, 150))
  expect_identical(draw_figure(dir, "usual", 4, 3, blank)$dpi, FIGURE_DPI)
})

test_that("only factors that passed the screen are shown as factors, on the scale of the fit", {
  report <- written_report(K = 4L, passing = c(1L, 3L), enriched = c(1L, 2L))
  tables <- read_report_tables(report)
  expect_identical(tables$passing, c("F1", "F3"))
  # loadings in units of the fit: the table holds them in the units of each trait
  expect_equal(unname(tables$V["trait02", "F1"]), -0.2)
  expect_equal(unname(tables$V["trait03", "F3"]), 0.4 * 3)
  # traits stand with the factor they load on most strongly; those without a loading come last
  order <- rownames(tables$V)[loading_order(tables$V[, tables$passing, drop = FALSE])]
  expect_identical(order, c("trait01", "trait02", "trait03", "trait05", "trait04", "trait06"))
  expect_identical(loading_order(cbind(c(0, 0.5, -0.9), c(0.7, 0, 0.1))), c(2L, 3L, 1L))

  index <- draw_report_figures(report)
  loadings <- index$figures[[which(figure_names(index) == "loadings")]]
  expect_match(loadings$caption, "columns the 2 factors that passed the noise screen", fixed = TRUE)
  screen <- index$figures[[which(figure_names(index) == "factor_screen")]]
  expect_match(screen$caption, "passed the screen (2 of 4)", fixed = TRUE)
  expect_match(screen$caption, "a factor that the fit left empty has no dot", fixed = TRUE)
  # gene sets: of the factors that passed, the ones the validation counted as enriched, most significant first
  sets <- enriched_sets(tables)
  expect_identical(sets$factor, "F1")
  expect_identical(sets$gene_set, "GO_SET_ONE")
  page <- paste(readLines(file.path(report, "index.html"), encoding = "UTF-8"), collapse = "\n")
  expect_match(page, "2 of 4 fitted factors passed the noise screen", fixed = TRUE)
  expect_false(grepl("<strong>F2</strong>", page, fixed = TRUE))
  expect_false(grepl("<strong>F4</strong>", page, fixed = TRUE))
})

test_that("a report without a passing factor gets the screen figure and says why the others are not drawn", {
  report <- written_report(K = 1L, passing = integer())
  index <- draw_report_figures(report)
  expect_identical(figure_names(index), "factor_screen")
  expect_setequal(names(index$not_drawn), c("loadings", "factor_traits", "enrichment"))
  expect_setequal(list.files(file.path(report, "figures")), c("figures.json", "factor_screen.png", "factor_screen.pdf"))
  page <- paste(readLines(file.path(report, "index.html"), encoding = "UTF-8"), collapse = "\n")
  expect_match(page, "its one factor did not pass the noise screen. This run found no factor to interpret.", fixed = TRUE)
  expect_false(grepl("Factors that passed the noise screen</h2>", page, fixed = TRUE))

  # factors that pass and none with a gene set: three figures
  plain <- written_report(enriched = integer())
  index <- draw_report_figures(plain)
  expect_identical(figure_names(index), c("loadings", "factor_screen", "factor_traits"))
  expect_identical(names(index$not_drawn), "enrichment")
})

test_that("names from the user's files are written into the page as text", {
  names <- c("<script>alert(1)</script>", "Lipids & \"more\"", paste(rep("long name", 12), collapse = " "), "d", "e", "f")
  report <- written_report(names = names)
  draw_report_figures(report)
  page <- paste(readLines(file.path(report, "index.html"), encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("<script", page, fixed = TRUE))
  expect_identical(html_escape("<a href='x'>R&D \"1\"</a>"), "&lt;a href=&#39;x&#39;&gt;R&amp;D &quot;1&quot;&lt;/a&gt;")
  expect_identical(short_label(c("short", "a label that is too long"), 10L), c("short", "a label t\u2026"))
  expect_equal(scale_limit(c(0, 0.123, -0.456)), 0.46)
  expect_identical(scale_limit(numeric()), 1)
})

test_that("flare-run figures draws the figures of a report again and says what is wrong with its arguments", {
  report <- written_report()
  drawn <- capture.output(code <- flare_run_main(c("figures", "--report", report), PIPELINE_HOME))
  expect_identical(code, EXIT_OK)
  expect_match(drawn, "figures/loadings.png", all = FALSE, fixed = TRUE)
  expect_match(drawn, "Front page: ", all = FALSE, fixed = TRUE)
  expect_true(report_has_figures(report))
  # a list of figures from another version, or a missing picture, is not "has figures"
  unlink(file.path(report, "figures", "loadings.png"))
  expect_false(report_has_figures(report))
  quiet(flare_run_main(c("figures", "--report", report), PIPELINE_HOME))
  index <- read_json(file.path(report, "figures", "figures.json"))
  index$figures_version <- 0L
  write_json(index, file.path(report, "figures", "figures.json"))
  expect_false(report_has_figures(report))

  nowhere <- capture.output(code <- flare_run_main(c("figures", "--report", file.path(dirname(report), "nowhere")), PIPELINE_HOME))
  expect_identical(code, EXIT_SPEC)
  expect_match(nowhere, "there is no report bundle", all = FALSE, fixed = TRUE)
  expect_identical(quiet(flare_run_main("figures", PIPELINE_HOME)), EXIT_SPEC)
  expect_identical(quiet(flare_run_main(c("figures", "--help"), PIPELINE_HOME)), EXIT_OK)
  # tables that cannot be read: said, with the exit code of a failure
  broken <- written_report()
  unlink(file.path(broken, "tables", "loadings.tsv"))
  failed <- suppressWarnings(capture.output(code <- flare_run_main(c("figures", "--report", broken), PIPELINE_HOME)))
  expect_identical(code, EXIT_FAILED)
  expect_match(failed, "The figures could not be drawn", all = FALSE, fixed = TRUE)
})
