test_that("numbers are written at six significant digits, whatever the session options", {
  x <- c(0, -0, 1, 0.1, 123456.789, 1.23456789e-5, 1.23456789e12, -2.5, NA, Inf)
  expected <- c("0", "0", "1", "0.1", "123457", "1.23457e-05", "1.23457e+12", "-2.5", "NA", "Inf")
  expect_identical(format_number(x), expected)
  old <- options(digits = 3, scipen = 100)
  on.exit(options(old))
  expect_identical(format_number(x), expected)
})

test_that("whole numbers, logicals and text keep their exact value", {
  expect_identical(format_column(c(248956422L, NA, 5L)), c("248956422", "NA", "5"))
  expect_identical(format_column(c(TRUE, FALSE, NA)), c("TRUE", "FALSE", "NA"))
  expect_identical(format_column(c("a\tb", NA, "c\nd")), c("a b", "NA", "c d"))
})

test_that("a table written twice has the same checksum, compressed or not", {
  dir <- new_dir()
  set.seed(1)
  table <- data.frame(variant = sprintf("v%03d", 1:200), position = 1:200 * 1000003L,
                      score = rnorm(200), keep = rep(c(TRUE, FALSE), 100),
                      stringsAsFactors = FALSE)
  for (name in c("a.tsv", "a.tsv.gz")) {
    first <- file.path(dir, paste0("1_", name))
    second <- file.path(dir, paste0("2_", name))
    write_tsv(table, first)
    Sys.sleep(1.1)   # a timestamp in the file would differ now
    write_tsv(table, second)
    expect_identical(sha256_file(first), sha256_file(second))
  }
  back <- read_tsv(file.path(dir, "1_a.tsv.gz"))
  expect_identical(back$variant, table$variant)
  expect_identical(back$position, table$position)
  expect_equal(back$score, signif(table$score, 6), tolerance = 1e-12)
  # an empty table is a header line
  write_tsv(table[0, ], file.path(dir, "empty.tsv"))
  expect_identical(readLines(file.path(dir, "empty.tsv")), "variant\tposition\tscore\tkeep")
})

test_that("JSON output is stable and keeps arrays that were asked for", {
  dir <- new_dir()
  x <- list(a = 1 / 3, b = I("one"), c = list(), d = NULL, e = c(x = 1L))
  write_json(x, file.path(dir, "x.json"))
  back <- read_json(file.path(dir, "x.json"))
  expect_equal(back$a, 0.333333)
  expect_identical(back$b, list("one"))
  expect_null(back$d)
})

test_that("the cache key text does not depend on the order of fields", {
  expect_identical(canonical_json(list(a = 1, b = list(d = 2, c = "x"))),
                   canonical_json(list(b = list(c = "x", d = 2), a = 1)))
  expect_false(identical(canonical_json(list(a = 0.2)), canonical_json(list(a = 0.20000001))))
})

test_that("gene sets and custom edge lists are read", {
  dir <- new_dir()
  write_lines(c("SET_A\tfirst\tG1\tG2\tG2", "SET_B\tsecond\tG3"), file.path(dir, "s.gmt"))
  gmt <- read_gmt(file.path(dir, "s.gmt"))
  expect_identical(gmt$names, c("SET_A", "SET_B"))
  expect_identical(gmt$genes$SET_A, c("G1", "G2"))

  write_lines(c("from\tto\tweight", "a\tb\t0.5", "b\ta\t0.5", "b\tc\t0.25"), file.path(dir, "g.tsv"))
  A <- read_custom_graph(file.path(dir, "g.tsv"))
  expect_identical(dim(A), c(3L, 3L))
  expect_equal(as.matrix(A)["a", "b"], 0.5)
  expect_equal(as.matrix(A)["c", "b"], 0.25)
  expect_equal(max(abs(as.matrix(A) - t(as.matrix(A)))), 0)
  write_lines(c("from\tto\tweight", "a\tb\t0.5", "b\ta\t0.7"), file.path(dir, "bad.tsv"))
  expect_error(read_custom_graph(file.path(dir, "bad.tsv")), class = "flare_stage_failure")
})

test_that("the nearest protein-coding gene is found, with ties to the smaller coordinate", {
  genes <- data.frame(gene = c("A", "B", "C", "D"), chr = c("1", "1", "1", "2"),
                      tss = c(100L, 200L, 300L, 150L), stringsAsFactors = FALSE)
  found <- nearest_genes(c("1", "1", "chr1", "1", "2", "3", NA), c(90L, 150L, 260L, 1000L, 1L, 5L, 5L), genes)
  expect_identical(found$gene, c("A", "A", "C", "C", "D", NA, NA))
  expect_identical(found$distance, c(10L, 50L, 40L, 700L, 149L, NA, NA))
})

test_that("the enrichment test is the hypergeometric tail with BH within the factor", {
  sets <- data.frame(collection = "GO", gene_set = c("s1", "s2"), n_set = c(4L, 3L),
                     stringsAsFactors = FALSE)
  sets$genes <- list(c("a", "b", "c", "d"), c("x", "y", "z"))
  result <- factor_enrichment(c("a", "b", "c", "q"), sets, n_background = 20L)
  expect_identical(result$overlap, c(3L, 0L))
  expect_equal(result$p[[1]], phyper(2, 4, 16, 4, lower.tail = FALSE))
  expect_equal(result$p[[2]], 1)
  expect_equal(result$q, p.adjust(result$p, "BH"))
  expect_identical(result$genes, c("a;b;c", ""))
})
