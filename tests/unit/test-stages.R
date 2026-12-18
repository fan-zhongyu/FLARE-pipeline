# The code of the real stages, on the data of benchmark case B1.
#
# Nothing is fitted here. Where a fit is needed, FLARE::flare_fit() is
# replaced by a stand-in that returns the planted factors of B1 (or raises
# the condition of a fit that did not converge), so that everything around
# the fit is tested in seconds. The fits themselves are the business of the
# benchmark cases.

b1_bundle <- function() readRDS(benchmark_file("data", "B1.rds"))
b1_truth <- function() readRDS(benchmark_file("data", "B1_truth.rds"))

# A run directory with a specification for a given bundle object.
stage_run <- function(bundle, more = character(), name = "unit") {
  dir <- new_dir()
  saveRDS(bundle, file.path(dir, "bundle.rds"))
  bundle_spec(dir, name = name, more = more)
  loaded <- load_spec(file.path(dir, "spec.yaml"))
  stopifnot(!length(loaded$problems))
  run <- new_run(loaded, file.path(dir, paste0(name, ".run")), reference_root(), PIPELINE_HOME)
  write_run_files(run)
  run
}

run_one <- function(run, stage) {
  quiet(execute_stage(pipeline_stages()[[stage]], stage_context(run, stage)))
}

codes <- function(record) vapply(record$messages, function(m) m$code, "")

test_that("the bundle check passes a good bundle and names what is wrong with a bad one", {
  good <- b1_bundle()
  record <- run_one(stage_run(good), "bundle")
  expect_identical(record$status, "done")
  expect_identical(record$data$variants, 1000L)
  expect_identical(record$data$traits, 12L)

  failed_checks <- function(change) {
    bad <- change(good)
    record <- run_one(stage_run(bad), "bundle")
    expect_identical(record$status, "failed")
    expect_true("bundle_check_failed" %in% codes(record))
    failure <- record$messages[[which(codes(record) == "bundle_check_failed")]]
    vapply(failure$data$failed, function(f) f$check, "")
  }
  expect_identical(failed_checks(function(b) { b$SE[3, 2] <- 0; b }), "missing")
  expect_identical(failed_checks(function(b) { b$B[5, 1] <- NA; b }), "missing")
  expect_identical(failed_checks(function(b) { b$SE <- b$SE[, -1]; b }), "dimensions")
  expect_identical(failed_checks(function(b) { rownames(b$B)[2] <- rownames(b$B)[1]; b }), "names")
  expect_identical(failed_checks(function(b) { b$C <- NULL; b }), "C")
  expect_identical(failed_checks(function(b) { b$rg_se <- b$C_se; b }), "rg")   # rg_se without rg
  expect_identical(failed_checks(function(b) { b$C[1, 2] <- b$C[1, 2] + 0.01; b }), "C_symmetry")
  expect_identical(failed_checks(function(b) { b$C[4, 4] <- 0.9; b }), "C_diagonal")
  expect_identical(failed_checks(function(b) { b$sample_sd <- NULL; b }), "C_se")
  expect_identical(failed_checks(function(b) { b$traits$trait[1] <- "other"; b }), "traits")
  expect_identical(failed_checks(function(b) { b$variants <- b$variants[-1, ]; b }), "variants")

  # a bundle in the layout of the earlier cohort bundles
  legacy <- good
  legacy$variants <- NULL
  legacy$traits <- NULL
  legacy$build <- "GRCh37"
  legacy$selected_snps <- data.frame(SNP = rev(rownames(good$B)), CHR = 1L, BP = 1000:1,
                                     A1 = "A", A2 = "G", min_P = 1e-6, nearest_gene = "GENE")
  legacy$trait_metadata <- data.frame(trait = colnames(good$B), official_trait_type = "quantitative",
                                      median_N = 5e4, h2_Z = 7)
  run <- stage_run(legacy)
  expect_identical(run_one(run, "bundle")$status, "done")
  checked <- readRDS(file.path(stage_dir(run$workdir, "bundle"), "bundle.rds"))
  expect_identical(checked$variants$variant, rownames(good$B))
  expect_identical(checked$variants$pos_grch37[1:3], 1:3)   # reordered to the rows of B
  expect_identical(names(checked$traits), c("trait", "type", "n", "h2_z"))
})

test_that("standard errors far below the rest of their trait are asked about before any fit", {
  good <- b1_bundle()
  check_file <- function(run) file.path(stage_dir(run$workdir, "bundle"), "bundle_check.json")

  # The panel as it is: nothing to ask, and the check says how far the most
  # precise cell is from the median of its trait.
  run <- stage_run(good)
  record <- run_one(run, "bundle")
  expect_identical(record$status, "done")
  expect_identical(record$data$se_outliers, 0L)
  summary <- read_json(check_file(run))
  expect_identical(summary$se_outliers, 0L)
  expect_lt(summary$largest_se_ratio, 10)
  expect_true("se_outliers" %in% unlist(summary$checks))

  # Four cells made far more precise: three in one trait, one in another.
  typical <- apply(good$SE, 2L, stats::median)
  sharp <- good
  sharp$SE[c(3, 40, 77), 2] <- typical[[2]] / 1000
  sharp$SE[5, 9] <- typical[[9]] / 50
  run <- stage_run(sharp)
  record <- run_one(run, "bundle")
  expect_identical(record$status, "question")
  expect_length(record$questions, 1L)
  question <- record$questions[[1L]]
  expect_identical(question$code, "se_outliers")
  expect_identical(unlist(question$options), c("keep", "stop"))
  expect_identical(question$data$cells, 4L)
  expect_identical(question$data$traits, stats::setNames(list(3L, 1L), colnames(good$B)[c(2, 9)]))
  first <- question$data$most_extreme[[1L]]
  expect_identical(first$trait, colnames(good$B)[[2]])
  # close to 1000 and not exactly: the median is that of the trait as given,
  # the three changed cells included
  expect_equal(first$times_below_trait, 1000, tolerance = 0.01)
  # the same cell against its variant in the other traits; the smaller of the
  # two is what is compared with the threshold
  expect_gt(first$times_below_variant, 800)
  expect_identical(first$times_smaller, min(first$times_below_trait, first$times_below_variant))
  expect_match(question$text, "4 cells in 2 traits")
  # nothing is handed to the later stages
  expect_false(file.exists(file.path(stage_dir(run$workdir, "bundle"), "bundle.rds")))

  # keep: the bundle goes through and the report will carry a warning
  run <- stage_run(sharp, more = c("answers:", "  se_outliers: keep"))
  record <- run_one(run, "bundle")
  expect_identical(record$status, "done")
  expect_true("se_outliers_kept" %in% codes(record))
  kept <- record$messages[[which(codes(record) == "se_outliers_kept")]]
  expect_identical(kept$level, "warning")
  expect_identical(read_json(check_file(run))$se_outliers, 4L)

  # stop: the run ends as failed, and so does an answer that is neither
  record <- run_one(stage_run(sharp, more = c("answers:", "  se_outliers: stop")), "bundle")
  expect_identical(record$status, "failed")
  expect_true("se_outliers" %in% codes(record))
  record <- run_one(stage_run(sharp, more = c("answers:", "  se_outliers: maybe")), "bundle")
  expect_identical(record$status, "failed")
  expect_true("answer_invalid" %in% codes(record))

  # The threshold is a field of the run specification.
  record <- run_one(stage_run(sharp, more = c("checks:", "  se_ratio: 100")), "bundle")
  expect_identical(record$questions[[1L]]$data$cells, 3L)
  record <- run_one(stage_run(sharp, more = c("checks:", "  se_ratio: 5000")), "bundle")
  expect_identical(record$status, "done")

  # A trait that is precise throughout is not a reason to ask, and neither
  # is a variant that is precise in all its traits.
  whole <- good
  whole$SE[, 1] <- whole$SE[, 1] / 1000
  expect_identical(run_one(stage_run(whole), "bundle")$status, "done")
  whole <- good
  whole$SE[c(8, 9), ] <- whole$SE[c(8, 9), ] / 1000
  expect_identical(run_one(stage_run(whole), "bundle")$status, "done")
  # A variant that is precise in most of its traits and ordinary in the rest
  # is not asked about either; one that is precise in a single trait is.
  mostly <- good
  mostly$SE[8, 1:9] <- mostly$SE[8, 1:9] / 1000
  expect_identical(run_one(stage_run(mostly), "bundle")$status, "done")
  single <- good
  single$SE[8, 4] <- single$SE[8, 4] / 1000
  expect_identical(run_one(stage_run(single), "bundle")$questions[[1L]]$data$cells, 1L)

  # Cells that are not observed are not looked at.
  masked <- sharp
  masked$mask <- matrix(TRUE, nrow(good$B), ncol(good$B), dimnames = dimnames(good$B))
  masked$mask[c(3, 40, 77), 2] <- FALSE
  masked$mask[5, 9] <- FALSE
  expect_identical(run_one(stage_run(masked), "bundle")$status, "done")
})

test_that("a run with such a bundle ends with code 2 and fits nothing", {
  good <- b1_bundle()
  sharp <- good
  sharp$SE[c(3, 40, 77), 2] <- apply(good$SE, 2L, stats::median)[[2]] / 1000
  dir <- new_dir()
  saveRDS(sharp, file.path(dir, "bundle.rds"))
  bundle_spec(dir, name = "sharp")
  work <- file.path(dir, "sharp.run")
  stages <- pipeline_stages()
  code <- quiet(run_command(file.path(dir, "spec.yaml"), workdir = work,
                            reference = reference_root(), home = PIPELINE_HOME,
                            stages = stages, runner = run_stage_inprocess(stages),
                            check_flare = FALSE))
  expect_identical(code, EXIT_QUESTION)
  questions <- read_json(file.path(work, "questions.json"))
  expect_identical(questions$stage, "bundle")
  expect_identical(questions$questions[[1L]]$code, "se_outliers")
  expect_false(dir.exists(file.path(work, "report")))
  expect_false(dir.exists(stage_dir(work, "graph")))
  expect_false(dir.exists(stage_dir(work, "fit")))
})

test_that("the baselineLD graph is built among the panel variants and checked", {
  skip_if_not(have_flare())
  run <- stage_run(b1_bundle())
  run_one(run, "bundle")
  record <- run_one(run, "graph")
  expect_identical(record$status, "done")
  dir <- stage_dir(run$workdir, "graph")
  check <- read_json(file.path(dir, "graph_check.json"))
  expect_identical(check$type, "baselineLD")
  expect_identical(check$variants, 1000L)
  expect_identical(check$in_graph, 960L)          # 40 variants have no features
  expect_equal(check$coverage, 0.96)
  expect_identical(check$without_edges, 40L)
  expect_identical(check$source$name, "flare-reference-synthetic")
  expect_true(check$neighbours$min == 0 && check$neighbours$median >= 5)
  neighbours <- read_tsv(file.path(dir, "neighbours.tsv.gz"))
  degree <- read_tsv(file.path(dir, "degree.tsv"))
  expect_identical(nrow(neighbours), as.integer(2 * check$edges))
  expect_identical(sum(degree$edges), nrow(neighbours))
  expect_identical(sum(degree$edges == 0), 40L)
  # every edge is listed from both ends with the same weight
  forward <- paste(neighbours$variant, neighbours$neighbour, neighbours$weight)
  backward <- paste(neighbours$neighbour, neighbours$variant, neighbours$weight)
  expect_true(setequal(forward, backward))
  # the same specification gives the same files
  again <- stage_run(b1_bundle())
  run_one(again, "bundle")
  second <- run_one(again, "graph")
  expect_identical(lapply(second$outputs, `[[`, "sha256"), lapply(record$outputs, `[[`, "sha256"))

  # the same graph handed in as a custom edge list
  edges <- neighbours[neighbours$variant < neighbours$neighbour, ]
  names(edges) <- c("from", "to", "weight")
  custom <- stage_run(b1_bundle(), more = c("graph:", "  type: custom", "  file: edges.tsv"))
  write_tsv(edges, file.path(custom$spec_dir, "edges.tsv"))
  run_one(custom, "bundle")
  custom_record <- run_one(custom, "graph")
  expect_identical(custom_record$status, "done")
  custom_check <- read_json(file.path(stage_dir(custom$workdir, "graph"), "graph_check.json"))
  expect_identical(custom_check$edges, check$edges)
  expect_identical(custom_check$in_graph, 960L)

  # a custom graph that breaks the rules is an error
  edges$weight[1] <- -0.5
  write_tsv(edges, file.path(custom$spec_dir, "edges.tsv"))
  broken <- run_one(custom, "graph")
  expect_identical(broken$status, "failed")
  expect_true("graph_invalid" %in% codes(broken))

  # a custom graph that names few of the variants is accepted with a warning
  few <- edges[-1, ][1:40, ]
  write_tsv(few, file.path(custom$spec_dir, "edges.tsv"))
  sparse <- run_one(custom, "graph")
  expect_identical(sparse$status, "done")
  expect_true("graph_low_coverage" %in% codes(sparse))
})

test_that("a graph is built from an annotation table of the user", {
  skip_if_not(have_flare())
  base <- stage_run(b1_bundle())
  run_one(base, "bundle")
  run_one(base, "graph")
  base_dir <- stage_dir(base$workdir, "graph")
  base_check <- read_json(file.path(base_dir, "graph_check.json"))

  # the bundle stage lists the variants of the panel, in the order of the panel
  panel <- rownames(readRDS(file.path(stage_dir(base$workdir, "bundle"), "bundle.rds"))$B)
  listed <- read_tsv(file.path(stage_dir(base$workdir, "bundle"), "variants.tsv"))
  expect_identical(as.character(listed$variant), panel)

  # The feature table of the reference package handed in as the user's own
  # table gives the graph the pipeline builds from the package.
  reference <- open_reference(reference_root(), "EUR")
  features <- read_table_file(reference_file(reference, "baselineLD"))
  write_table <- function(table, run) {
    data.table::fwrite(table, file.path(run$spec_dir, "annotation.tsv"), sep = "\t", quote = FALSE)
  }
  own <- stage_run(b1_bundle(), more = c("graph:", "  type: annotation", "  file: annotation.tsv"))
  write_table(features, own)
  run_one(own, "bundle")
  record <- run_one(own, "graph")
  expect_identical(record$status, "done")
  dir <- stage_dir(own$workdir, "graph")
  check <- read_json(file.path(dir, "graph_check.json"))
  expect_identical(check$type, "annotation")
  expect_identical(check$k, 5L)
  expect_identical(check$source$file, "annotation.tsv")
  expect_identical(check$source$variants_listed, nrow(features))
  expect_identical(check$source$columns, ncol(features) - 1L)
  expect_identical(check[c("variants", "in_graph", "without_edges", "edges", "features")],
                   base_check[c("variants", "in_graph", "without_edges", "edges", "features")])
  expect_identical(read_tsv(file.path(dir, "neighbours.tsv.gz")),
                   read_tsv(file.path(base_dir, "neighbours.tsv.gz")))

  # the number of neighbours is the user's to set
  wider <- stage_run(b1_bundle(), more = c("graph:", "  type: annotation", "  file: annotation.tsv", "  k: 8"))
  write_table(features, wider)
  run_one(wider, "bundle")
  expect_identical(run_one(wider, "graph")$status, "done")
  wider_check <- read_json(file.path(stage_dir(wider$workdir, "graph"), "graph_check.json"))
  expect_identical(wider_check$k, 8L)
  expect_true(wider_check$edges > check$edges)

  # nothing is guessed about a table that is not clean
  refused <- function(table) {
    write_table(table, own)
    record <- run_one(own, "graph")
    expect_identical(record$status, "failed")
    record
  }
  text <- features
  text$label <- "enhancer"
  bad <- refused(text)
  expect_true("annotation_invalid" %in% codes(bad))
  expect_match(bad$messages[[which(codes(bad) == "annotation_invalid")]]$text, "label")

  holes <- features
  holes[match(panel[[3]], holes[[1]]), 2L] <- NA
  bad <- refused(holes)
  expect_true("annotation_invalid" %in% codes(bad))
  expect_match(bad$messages[[which(codes(bad) == "annotation_invalid")]]$text, "missing")

  # a row for a variant that is not in the panel is not read, gaps and all
  extra <- features[1, ]
  extra[[1]] <- "not_in_the_panel"
  extra[[2]] <- NA
  write_table(rbind(features, extra), own)
  more <- run_one(own, "graph")
  expect_identical(more$status, "done")
  more_check <- read_json(file.path(dir, "graph_check.json"))
  expect_identical(more_check$source$variants_listed, nrow(features) + 1L)
  expect_identical(more_check$edges, check$edges)

  twice <- rbind(features, features[1, ])
  expect_true("annotation_invalid" %in% codes(refused(twice)))

  flat <- features
  flat[-1L] <- lapply(flat[-1L], function(x) rep(1, length(x)))
  expect_true("annotation_invalid" %in% codes(refused(flat)))

  # a table that names the variants in another way cannot be used, and the
  # message shows how the panel names them
  other <- features
  other[[1]] <- paste0("chr1:", seq_len(nrow(other)))
  bad <- refused(other)
  expect_true("graph_too_few_variants" %in% codes(bad))
  expect_match(bad$messages[[which(codes(bad) == "graph_too_few_variants")]]$text, panel[[1]], fixed = TRUE)
})

test_that("without a reference package the graph stage fails with a clear message", {
  skip_if_not(have_flare())
  run <- stage_run(b1_bundle())
  run$reference_root <- NULL
  run_one(run, "bundle")
  record <- run_one(run, "graph")
  expect_identical(record$status, "failed")
  expect_true("reference_missing" %in% codes(record))
  # a reference file that was changed after the package was made is refused
  copy <- new_dir()
  file.copy(file.path(reference_root(), "EUR"), copy, recursive = TRUE)
  cat("extra\n", file = file.path(copy, "EUR", "genes_tss.tsv"), append = TRUE)
  reference <- open_reference(copy, "EUR")
  expect_error(reference_file(reference, "genes"), class = "flare_stage_failure")
  expect_silent(reference_file(reference, "gene_sets", "GO"))
})

# The whole pipeline through the driver, every stage real except that
# flare_fit() is the stand-in.
run_with_standin_fit <- function(spec_file, workdir, fit_function) {
  testthat::local_mocked_bindings(flare_fit = fit_function, .package = "FLARE")
  stages <- pipeline_stages()
  quiet(run_command(spec_file, workdir = workdir, reference = reference_root(),
                    home = PIPELINE_HOME, stages = stages, from = "bundle",
                    runner = run_stage_inprocess(stages)))
}

test_that("with a fit in hand, validation and report give the expected bundle", {
  skip_if_not(have_flare())
  truth <- b1_truth()
  fit_function <- function(B, SE, C, ..., graph, K) {
    # the pipeline must hand a graph to every fit
    stopifnot(!is.null(graph), Matrix::nnzero(graph) > 0, is.null(K))
    standin_fit(fit_call(B, SE, C, ...), truth)
  }
  dir <- new_dir()
  file.copy(benchmark_file("data", "B1.rds"), file.path(dir, "bundle.rds"))
  bundle_spec(dir, name = "b1")
  work <- file.path(dir, "work1")
  expect_identical(run_with_standin_fit(file.path(dir, "spec.yaml"), work, fit_function), EXIT_OK)

  report <- file.path(work, "report")
  expect_setequal(list.files(report), c("manifest.json", "run_spec.yaml", "status.json", "tables",
                                        "figures", "index.html", "fit", "logs"))
  expect_setequal(list.files(file.path(report, "tables")), REPORT_TABLES)
  # the driver drew the figures and the front page when the run had ended
  expect_true(report_has_figures(report))
  expect_setequal(list.files(file.path(report, "figures")),
                  c("figures.json", paste0(rep(c("loadings", "factor_screen", "factor_traits", "enrichment"), each = 2L),
                                           c(".png", ".pdf"))))
  expect_true(file.exists(file.path(report, "fit", "fit.rds")))

  # the four things every report shows
  manifest <- read_json(file.path(report, "manifest.json"))
  expect_identical(manifest$software$FLARE, as.character(utils::packageVersion("FLARE")))
  expect_identical(manifest$run_spec_sha256, sha256_file(file.path(report, "run_spec.yaml")))
  graph <- read_json(file.path(report, "tables", "graph_check.json"))
  expect_equal(graph$coverage, 0.96)
  convergence <- read_tsv(file.path(report, "tables", "convergence.tsv"))
  expect_identical(convergence$stage, 1:2)
  expect_true(all(convergence$converged))
  expect_identical(names(convergence), c("stage", "converged", "reason", "sweeps", "objective",
                                         "u_steps", "u_stop", "u_residual"))

  # every checksum in the manifest is the checksum of the file
  for (file in names(manifest$tables)) {
    expect_identical(manifest$tables[[file]], sha256_file(file.path(report, file)), info = file)
  }
  expect_true(any(grepl("^spec:", names(manifest$inputs))))
  expect_true(any(grepl("^reference:flare-reference-synthetic/test-1/", names(manifest$inputs))))
  # nothing in the checksummed files tells where or when the run was made
  for (file in c("manifest.json", file.path("tables", "graph_check.json"))) {
    text <- paste(readLines(file.path(report, file)), collapse = " ")
    expect_false(grepl(dir, text, fixed = TRUE), info = file)
    expect_false(grepl(format(Sys.Date(), "%Y-%m"), text, fixed = TRUE), info = file)
  }

  # factors: the three planted ones pass the screen; labels follow the rule
  factors <- read_tsv(file.path(report, "tables", "factors.tsv"))
  expect_identical(factors$factor, c("F1", "F2", "F3"))
  expect_true(all(factors$pass_screen))
  expect_identical(factors$verdict, rep("pass", 3))
  expect_identical(factors$label[1:2], c("GO_SIM_PLANTED_F1", "R-SIM-PLANTED-F2"))
  expect_match(factors$label_basis[1], "^enrichment: GO GO_SIM_PLANTED_F1")
  expect_match(factors$label_basis[2], "^enrichment: Reactome R-SIM-PLANTED-F2")
  expect_identical(factors$top_traits[1], "trait01, trait02, trait03")
  if (factors$gene_sets_enriched[3] == 0) {
    expect_identical(factors$label[3], factors$top_traits[3])
    expect_match(factors$label_basis[3], "^top_traits")
  }
  expect_true(all(factors$gene_sets_tested == factors$gene_sets_tested[1]))

  enrichment <- read_tsv(file.path(report, "tables", "enrichment.tsv"))
  expect_false("GO_SIM_TOO_SMALL" %in% enrichment$gene_set)     # fewer than 3 genes near the panel
  planted <- enrichment[enrichment$factor == "F1" & enrichment$gene_set == "GO_SIM_PLANTED_F1", ]
  expect_identical(planted$set_genes, 30L)                      # genes outside the panel do not count
  expect_lt(planted$q, 1e-10)
  expect_true(all(enrichment$overlap > 0))

  top <- read_tsv(file.path(report, "tables", "top_loci.tsv"))
  expect_identical(as.integer(table(top$factor)), rep(100L, 3))
  first <- top[top$factor == "F1", ]
  expect_identical(first$rank, 1:100)
  expect_false(is.unsorted(rev(abs(first$score))))

  variants <- read_tsv(file.path(report, "tables", "variants.tsv"))
  expect_identical(nrow(variants), 1000L)
  expect_false(any(grepl("^SIMNC", variants$nearest_gene)))     # non-coding genes are ignored
  expect_true(all(variants$nearest_gene[truth$class == 1] %in% sprintf("SIMG%03d", 1:30)))
  expect_true(all(variants$nearest_gene[truth$class == 2] %in% sprintf("SIMG%03d", 31:60)))
  expect_identical(variants$pos_grch38 - variants$pos_grch37, rep(12345L, 1000))
  expect_identical(sum(variants$graph_edges == 0), 40L)
  expect_true(all(variants$effect_allele %in% c("A", "C", "G", "T")))
  expect_true(all(variants$min_p > 0 & variants$min_p <= 1))

  loadings <- read_tsv(file.path(report, "tables", "loadings.tsv"))
  scores <- read_tsv(file.path(report, "tables", "scores.tsv.gz"))
  expect_identical(dim(loadings), c(12L, 4L))
  expect_identical(dim(scores), c(1000L, 4L))
  expect_identical(loadings$trait, rownames(truth$V))
  expect_equal(unname(as.matrix(loadings[, -1])), unname(signif(truth$V, 6)), tolerance = 1e-9)
  expect_identical(scores$variant, rownames(truth$U))
  expect_equal(unname(as.matrix(scores[, -1])), unname(signif(truth$U, 6)), tolerance = 1e-9)
  traits <- read_tsv(file.path(report, "tables", "traits.tsv"))
  expect_identical(traits$trait, rownames(truth$V))
  pairs <- read_tsv(file.path(report, "tables", "trait_pairs.tsv"))
  expect_identical(nrow(pairs), 66L)
  expect_true(all(is.na(pairs$rg)))

  status <- read_json(file.path(report, "status.json"))
  expect_identical(status$verdict, "complete")
  expect_true(status$converged)
  expect_identical(status$factors$passing_screen, 3L)
  saved <- readRDS(file.path(report, "fit", "fit.rds"))
  expect_identical(saved$keep, 1:3)
  expect_s3_class(saved$screen, "data.frame")

  # R1 in small: the same specification in a second run directory gives the
  # same checksum for every table
  work2 <- file.path(dir, "work2")
  expect_identical(run_with_standin_fit(file.path(dir, "spec.yaml"), work2, fit_function), EXIT_OK)
  second <- read_json(file.path(work2, "report", "manifest.json"))
  expect_identical(second$tables, manifest$tables)
  expect_identical(second, manifest)

  # a stricter enrichment threshold reruns validation and report only
  bundle_spec(dir, name = "b1", more = c("validation:", "  max_q: 1.0e-30"))
  expect_identical(run_with_standin_fit(file.path(dir, "spec.yaml"), work, fit_function), EXIT_OK)
  status <- read_json(file.path(report, "status.json"))
  cached <- vapply(status$stages, function(s) s$cached, TRUE)
  expect_identical(cached, c(TRUE, TRUE, TRUE, FALSE, FALSE))
  strict <- read_tsv(file.path(report, "tables", "factors.tsv"))
  expect_identical(strict$gene_sets_enriched, rep(0L, 3))
  expect_identical(strict$label, strict$top_traits)   # no enrichment, no biological name
  changed <- read_json(file.path(report, "manifest.json"))$changed_from_default
  expect_identical(names(changed), "validation.max_q")
})

test_that("the fit is asked for the extra variance, and the screen judges against the noise of the fit", {
  skip_if_not(have_flare())
  truth <- b1_truth()
  seen <- new.env()
  real_arguments <- names(formals(FLARE::flare_fit))   # of the package, before the stand-in takes its place
  # The stand-in answers with a noise that is clearly wider than the sampling
  # noise for three traits, so that the two screens cannot agree by accident.
  d <- c(4, 0, 0, 1.5, 0, 0, 0, 0, 0.5, 0, 0, 0)
  fit_function <- function(B, SE, C, ...) {
    call <- fit_call(B, SE, C, ...)
    seen$arguments <- names(list(...))
    seen$asked <- call$extra_variance
    seen$penalties <- list(...)[c("alpha", "lambda", "gamma")]
    call$extra_variance <- d
    standin_fit(call, truth)
  }
  dir <- new_dir()
  file.copy(benchmark_file("data", "B1.rds"), file.path(dir, "bundle.rds"))
  bundle_spec(dir, name = "b1")
  work <- file.path(dir, "work")
  expect_identical(run_with_standin_fit(file.path(dir, "spec.yaml"), work, fit_function), EXIT_OK)
  # what flare_fit() was called with: arguments the installed package has,
  # and the defaults of FLARE 4.0.0
  expect_true(all(nzchar(seen$arguments)))
  expect_identical(setdiff(seen$arguments, real_arguments), character())
  expect_true("extra_variance" %in% seen$arguments)
  expect_identical(seen$asked, TRUE)
  expect_identical(seen$penalties, list(alpha = 1, lambda = 3, gamma = 5))

  report <- file.path(work, "report")
  saved <- readRDS(file.path(report, "fit", "fit.rds"))
  bundle <- readRDS(file.path(stage_dir(work, "bundle"), "bundle.rds"))
  reference <- readRDS(file.path(stage_dir(work, "fit"), "noise_reference.rds"))
  factor <- saved$extra_variance$se_factor
  expect_equal(unname(factor), sqrt(1 + d / unname(diag(saved$covariance$C))))
  with_noise <- FLARE::flare_screen(bundle$B, sweep(bundle$SE, 2L, factor, "*"), saved$V, saved$extra_variance$C,
                                    level = 0.001, noise_reference = reference)
  sampling_only <- FLARE::flare_screen(bundle$B, bundle$SE, saved$V, saved$covariance$C,
                                       level = 0.001, noise_reference = reference)
  expect_identical(saved$screen, with_noise)
  expect_false(isTRUE(all.equal(saved$screen, sampling_only)))

  # the record of it: the table of the fit stage, the trait table, the manifest
  extra <- read_tsv(file.path(stage_dir(work, "fit"), "extra_variance.tsv"))
  expect_identical(names(extra), c("trait", "extra_variance", "se_factor"))
  expect_identical(extra$trait, colnames(bundle$B))
  expect_equal(extra$extra_variance, d)
  expect_equal(extra$se_factor, signif(unname(factor), 6))
  traits <- read_tsv(file.path(report, "tables", "traits.tsv"))
  expect_identical(utils::tail(names(traits), 4), c("median_se", "fit_unit", "extra_variance", "se_factor"))
  expect_equal(traits$se_factor, extra$se_factor)
  expect_equal(traits$extra_variance, d)
  manifest <- read_json(file.path(report, "manifest.json"))
  expect_identical(manifest$fit$extra_variance[c("asked", "source", "traits_widened")],
                   list(asked = TRUE, source = "supplied", traits_widened = 3L))
  expect_equal(manifest$fit$extra_variance$se_factor_max, signif(max(factor), 6))
  status <- read_json(file.path(report, "status.json"))
  noted <- Filter(function(m) identical(m$code, "extra_variance_estimated"), status$messages)
  expect_length(noted, 1)
  expect_match(noted[[1]]$text, "3 of 12 traits .* trait01")
})

test_that("with the default specification the package estimates the extra variance; it can be switched off", {
  skip_if_not(have_flare())
  truth <- b1_truth()
  seen <- new.env()
  fit_function <- function(B, SE, C, ...) {
    seen$asked <- list(...)$extra_variance
    standin_fit(fit_call(B, SE, C, ...), truth)
  }
  dir <- new_dir()
  file.copy(benchmark_file("data", "B1.rds"), file.path(dir, "bundle.rds"))
  bundle_spec(dir, name = "b1")
  work <- file.path(dir, "work")
  expect_identical(run_with_standin_fit(file.path(dir, "spec.yaml"), work, fit_function), EXIT_OK)
  manifest <- read_json(file.path(work, "report", "manifest.json"))
  expect_identical(manifest$fit$extra_variance$source, "estimated")
  saved <- readRDS(file.path(work, "report", "fit", "fit.rds"))
  bundle <- readRDS(file.path(stage_dir(work, "bundle"), "bundle.rds"))
  expect_equal(saved$extra_variance$d,
               FLARE::flare_extra_variance(bundle$B, bundle$SE, saved$covariance$C, K = 3L)$d)
  traits <- read_tsv(file.path(work, "report", "tables", "traits.tsv"))
  expect_true(all(traits$se_factor >= 1))
  expect_false("fit.extra_variance" %in% names(manifest$changed_from_default))

  # switched off in the run specification: the noise of 3.3.2
  bundle_spec(dir, name = "b1", more = c("fit:", "  extra_variance: false"))
  off <- file.path(dir, "off")
  expect_identical(run_with_standin_fit(file.path(dir, "spec.yaml"), off, fit_function), EXIT_OK)
  expect_identical(seen$asked, FALSE)
  manifest <- read_json(file.path(off, "report", "manifest.json"))
  expect_identical(manifest$fit$extra_variance[c("asked", "source", "traits_widened")],
                   list(asked = FALSE, source = "none", traits_widened = 0L))
  expect_identical(names(manifest$changed_from_default), "fit.extra_variance")
  traits <- read_tsv(file.path(off, "report", "tables", "traits.tsv"))
  expect_equal(traits$se_factor, rep(1, 12))
  expect_equal(traits$extra_variance, rep(0, 12))
  status <- read_json(file.path(off, "report", "status.json"))
  expect_true("extra_variance_off" %in% vapply(status$messages, function(m) m$code, ""))
  saved <- readRDS(file.path(off, "report", "fit", "fit.rds"))
  expect_identical(saved$screen, FLARE::flare_screen(
    bundle$B, bundle$SE, saved$V, saved$covariance$C, level = 0.001,
    noise_reference = readRDS(file.path(stage_dir(off, "fit"), "noise_reference.rds"))))
})

test_that("a fit that does not say which noise it was made with is not reported", {
  skip_if_not(have_flare())
  truth <- b1_truth()
  fit_function <- function(B, SE, C, ...) {
    fit <- standin_fit(fit_call(B, SE, C, ...), truth)
    fit$extra_variance <- NULL    # what a fit object of FLARE 3.3.2 looks like
    fit
  }
  dir <- new_dir()
  file.copy(benchmark_file("data", "B1.rds"), file.path(dir, "bundle.rds"))
  bundle_spec(dir, name = "old")
  work <- file.path(dir, "work")
  expect_identical(run_with_standin_fit(file.path(dir, "spec.yaml"), work, fit_function), EXIT_FAILED)
  expect_false(dir.exists(file.path(work, "report")))
  status <- read_json(file.path(work, "diagnostics", "status.json"))
  expect_identical(status$failed_stage, "fit")
  expect_true("fit_without_noise_model" %in% vapply(status$messages, function(m) m$code, ""))
  expect_false(any(grepl("fit\\.rds$|loadings|scores|factors", list.files(work, recursive = TRUE))))
})

test_that("a panel without factors is reported as such", {
  skip_if_not(have_flare())
  truth <- b1_truth()
  # one fitted factor whose loading is a direction the noise panel knows nothing about
  truth$U <- truth$U[, 1, drop = FALSE]
  truth$V <- truth$V[, 1, drop = FALSE]
  fit_function <- function(B, SE, C, ...) {
    standin_fit(fit_call(B, SE, C, ...), truth)
  }
  dir <- new_dir()
  file.copy(benchmark_file("data", "B2_01.rds"), file.path(dir, "bundle.rds"))
  bundle_spec(dir, name = "nofactor")
  out <- utils::capture.output({
    testthat::local_mocked_bindings(flare_fit = fit_function, .package = "FLARE")
    stages <- pipeline_stages()
    code <- run_command(file.path(dir, "spec.yaml"), reference = reference_root(),
                        home = PIPELINE_HOME, stages = stages,
                        runner = run_stage_inprocess(stages))
  })
  expect_identical(code, EXIT_OK)
  expect_true(any(grepl("No factors found", out)))
  report <- file.path(dir, "nofactor.run", "report")
  status <- read_json(file.path(report, "status.json"))
  expect_identical(status$factors$passing_screen, 0L)
  expect_true("no_factors_found" %in% vapply(status$messages, function(m) m$code, ""))
  factors <- read_tsv(file.path(report, "tables", "factors.tsv"))
  expect_identical(factors$verdict, "fail_screen")
  expect_identical(factors$gene_sets_tested, 0L)
  expect_match(factors$label_basis, "did not pass the noise screen")
  expect_identical(nrow(read_tsv(file.path(report, "tables", "enrichment.tsv"))), 0L)
})

test_that("a fit that does not converge leaves a convergence record and no report", {
  skip_if_not(have_flare())
  truth <- b1_truth()
  fit_function <- function(B, SE, C, ...) {
    stop(standin_nonconvergence(standin_fit(fit_call(B, SE, C, ...), truth)))
  }
  dir <- new_dir()
  file.copy(benchmark_file("data", "B1.rds"), file.path(dir, "bundle.rds"))
  bundle_spec(dir, name = "stalled")
  work <- file.path(dir, "work")
  expect_identical(run_with_standin_fit(file.path(dir, "spec.yaml"), work, fit_function), EXIT_FAILED)
  expect_false(dir.exists(file.path(work, "report")))
  diagnostics <- file.path(work, "diagnostics")
  record <- read_tsv(file.path(diagnostics, "convergence.tsv"))
  expect_identical(record$converged, c(TRUE, FALSE))
  expect_identical(record$reason[2], "line_search_stalled")
  summary <- read_json(file.path(diagnostics, "convergence.json"))
  expect_false(summary$converged)
  expect_match(summary$problems[[1]], "line_search_stalled")
  expect_true(file.exists(file.path(diagnostics, "trace.tsv")))
  expect_true(file.exists(file.path(diagnostics, "graph_check.json")))
  status <- read_json(file.path(diagnostics, "status.json"))
  expect_identical(status$failed_stage, "fit")
  expect_false(status$converged %||% FALSE)
  # no factor leaves the fit stage: no fit object, no loadings, no scores
  left <- list.files(work, recursive = TRUE)
  expect_false(any(grepl("fit\\.rds$|loadings|scores|factors", left)))
})

test_that("a fit asked for with another FLARE version is refused before anything runs", {
  skip_if_not(have_flare())
  dir <- new_dir()
  file.copy(benchmark_file("data", "B1.rds"), file.path(dir, "bundle.rds"))
  bundle_spec(dir, more = c("fit:", "  flare_version: \"9.9.9\""))
  out <- utils::capture.output(
    code <- run_command(file.path(dir, "spec.yaml"), reference = reference_root(), home = PIPELINE_HOME))
  expect_identical(code, EXIT_SPEC)
  expect_true(any(grepl("asks for FLARE 9.9.9", out)))
  expect_false(dir.exists(file.path(dir, "unit.run")))
})
