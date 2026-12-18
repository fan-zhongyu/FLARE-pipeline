test_that("defaults are filled in and the filled specification is stable", {
  dir <- new_dir()
  saveRDS(list(), file.path(dir, "bundle.rds"))
  bundle_spec(dir)
  loaded <- load_spec(file.path(dir, "spec.yaml"))
  expect_length(loaded$problems, 0)
  spec <- loaded$spec
  expect_identical(spec$spec_version, 1L)
  expect_identical(spec$run$seed, 20261203L)
  expect_identical(spec$checks, list(se_ratio = 10))
  expect_identical(spec$graph, list(type = "baselineLD", k = 5L, file = NULL))
  expect_identical(spec$fit, list(flare_version = "4.0.0", K = "auto", alpha = 1,
                                  lambda = 3, gamma = 5, extra_variance = TRUE))
  expect_identical(unlist(spec$validation$gene_sets), c("GO", "Reactome"))
  expect_identical(spec$validation$screen_level, 0.001)
  expect_identical(spec$validation$top_loci, 100L)
  expect_identical(spec$validation$max_q, 0.05)
  expect_null(spec$selection)   # a bundle run has no selection or variant step
  expect_length(spec_changes(spec), 0)
  # Writing the filled specification and reading it back changes nothing.
  again <- resolve_spec(yaml::yaml.load(spec_text(spec), handlers = yaml_handlers()))
  expect_length(again$problems, 0)
  expect_identical(spec_text(again$spec), spec_text(spec))
})

test_that("a run from summary statistics files gets the selection and variant thresholds", {
  dir <- new_dir()
  write_lines("x", file.path(dir, "t2d.txt"))
  write_lines(c(
    "run: {name: raw}", "panel: {ancestry: EAS, cohort: BBJ}",
    "traits:",
    "  - {id: BBJ_T2D, file: t2d.txt, type: binary, n_cases: 100, n_controls: 200}",
    "variants: {min_p: 1.0e-6}"
  ), file.path(dir, "spec.yaml"))
  loaded <- load_spec(file.path(dir, "spec.yaml"))
  expect_length(loaded$problems, 0)
  spec <- loaded$spec
  expect_identical(spec$selection, list(min_neff = 5000, min_hm3_snps = 200000L,
                                        duplicate_rg = 0.95, flag_h2_z = 4, flag_rg = 0.7,
                                        min_traits = 3L))
  expect_identical(spec$variants, list(min_p = 1e-6, clump_r2 = 0.2, clump_kb = 250,
                                       min_variants = 500L))
  expect_identical(spec$traits[[1]]$build, "auto")
  expect_identical(spec$traits[[1]]$include, "auto")
  expect_identical(names(spec_changes(spec)), "variants.min_p")
  expect_length(missing_files(spec, loaded$dir), 0)
})

test_that("mistakes in a specification are all reported", {
  problems_of <- function(lines) {
    dir <- new_dir()
    write_lines(lines, file.path(dir, "spec.yaml"))
    load_spec(file.path(dir, "spec.yaml"))$problems
  }
  found <- problems_of(c(
    "run: {name: 'two words'}", "panel: {ancestry: AFR}", "bundle: b.rds",
    "selection: {min_neff: 1}",
    "graph: {type: custom}",
    "fit: {gamma: 0, gama: 3, K: 0, flare_version: 3.3}",
    "validation: {gene_sets: [KEGG], max_q: 2}"
  ))
  for (field in c("run.name", "panel.ancestry", "selection", "graph.file", "fit.gama",
                  "fit.K", "fit.gamma", "fit.flare_version", "validation.gene_sets",
                  "validation.max_q")) {
    expect_true(any(startsWith(found, paste0(field, ":"))), info = field)
  }
  # both entries, or neither
  expect_match(problems_of(c("run: {name: a}", "panel: {ancestry: EUR}", "bundle: b.rds",
                             "traits: [{id: t, file: f, type: binary}]")), "not both", all = FALSE)
  expect_match(problems_of(c("run: {name: a}", "panel: {ancestry: EUR}")), "traits", all = FALSE)
  # a file that is not YAML, and a file that is not there
  expect_match(problems_of("run: [unclosed"), "not valid YAML")
  expect_match(load_spec(file.path(new_dir(), "none.yaml"))$problems, "no such file")
})

test_that("whole numbers and real numbers in the file give the same specification", {
  dir <- new_dir()
  # the default penalties written as whole numbers are still the defaults
  bundle_spec(dir, more = c("fit:", "  gamma: 5", "  lambda: 3", "  alpha: 1", "  K: 4.0", "graph:", "  k: 5.0"))
  spec <- load_spec(file.path(dir, "spec.yaml"))$spec
  expect_identical(spec$fit$gamma, 5)
  expect_identical(spec$fit$lambda, 3)
  expect_identical(spec$fit$alpha, 1)
  expect_identical(spec$fit$K, 4L)
  expect_identical(spec$graph$k, 5L)
  expect_length(spec_changes(spec)[setdiff(names(spec_changes(spec)), "fit.K")], 0)
})

test_that("the fit names FLARE 4.0.0 or later and says whether the extra variance is estimated", {
  dir <- new_dir()
  saveRDS(list(), file.path(dir, "bundle.rds"))
  problems_with <- function(...) {
    bundle_spec(dir, more = c("fit:", ...))
    load_spec(file.path(dir, "spec.yaml"))$problems
  }
  # the noise model and the penalties of 3.3.2, on the 4.0.0 package
  bundle_spec(dir, more = c("fit:", "  extra_variance: false", "  alpha: 0.1", "  lambda: 10"))
  loaded <- load_spec(file.path(dir, "spec.yaml"))
  expect_length(loaded$problems, 0)
  expect_identical(loaded$spec$fit$extra_variance, FALSE)
  expect_setequal(names(spec_changes(loaded$spec)), c("fit.alpha", "fit.lambda", "fit.extra_variance"))
  # true or false, nothing else; yes and no stay text in this reader
  expect_match(problems_with("  extra_variance: sometimes"), "fit.extra_variance: must be true or false")
  expect_match(problems_with("  extra_variance: yes"), "fit.extra_variance: must be true or false")
  expect_match(problems_with("  extra_variance: [0.5, 0, 0]"), "fit.extra_variance: must be true or false")
  # a version that has no extra variance is refused, with the way to get its fits
  old <- problems_with("  flare_version: \"3.3.2\"")
  expect_match(old, "fit.flare_version: this version of the pipeline fits with FLARE 4.0.0 or later")
  expect_match(old, "name FLARE 4.0.0 or later here and set fit.extra_variance: false, fit.alpha: 0.1 and fit.lambda: 10")
  # a later version, whatever it will be numbered, passes this check
  expect_length(problems_with("  flare_version: \"5.0.0\""), 0)
})

test_that("a fit without a graph penalty cannot be asked for", {
  dir <- new_dir()
  bundle_spec(dir, more = c("fit:", "  gamma: 0"))
  expect_match(load_spec(file.path(dir, "spec.yaml"))$problems, "fit.gamma: must be above 0")
})

test_that("yes, no and similar words stay text", {
  dir <- new_dir()
  write_lines(c("run: {name: unit}", "panel:", "  ancestry: EUR", "  cohort: NO",
                "bundle: bundle.rds", "answers:", "  demo: no", "  other: true"),
              file.path(dir, "spec.yaml"))
  spec <- load_spec(file.path(dir, "spec.yaml"))$spec
  expect_identical(spec$panel$cohort, "NO")
  expect_identical(spec$answers$demo, "no")
  expect_identical(spec$answers$other, TRUE)
  expect_match(spec_text(spec), "other: true")
})

test_that("a graph from a file needs its file, and only such a graph has one", {
  problems_of <- function(more) {
    dir <- new_dir()
    bundle_spec(dir, more = more)
    load_spec(file.path(dir, "spec.yaml"))$problems
  }
  expect_true(any(grepl("^graph.file: is required when graph.type is annotation",
                        problems_of(c("graph:", "  type: annotation")))))
  expect_true(any(grepl("^graph.file: is only read when graph.type is annotation or custom",
                        problems_of(c("graph:", "  type: baselineLD", "  file: a.tsv")))))
  dir <- new_dir()
  bundle_spec(dir, bundle = "absent.rds", more = c("graph:", "  type: annotation", "  file: a.tsv", "  k: 7"))
  loaded <- load_spec(file.path(dir, "spec.yaml"))
  expect_length(loaded$problems, 0)
  expect_identical(loaded$spec$graph$k, 7L)
  expect_match(missing_files(loaded$spec, loaded$dir)[[2]], "^graph.file: file not found")
})

test_that("missing files are named", {
  dir <- new_dir()
  bundle_spec(dir, bundle = "absent.rds", more = c("graph:", "  type: custom", "  file: g.tsv"))
  loaded <- load_spec(file.path(dir, "spec.yaml"))
  expect_length(loaded$problems, 0)
  absent <- missing_files(loaded$spec, loaded$dir)
  expect_length(absent, 2)
  expect_match(absent[[1]], "^bundle: file not found")
  expect_match(absent[[2]], "^graph.file: file not found")
})

test_that("the command line returns the exit codes of the specification", {
  dir <- new_dir()
  saveRDS(list(), file.path(dir, "bundle.rds"))
  bundle_spec(dir)
  main <- function(...) quiet(flare_run_main(c(...), PIPELINE_HOME))
  expect_identical(main("check", file.path(dir, "spec.yaml")), EXIT_OK)
  expect_identical(main("plan", file.path(dir, "spec.yaml")), EXIT_OK)
  expect_identical(main("check", file.path(dir, "none.yaml")), EXIT_SPEC)
  expect_identical(main("run", file.path(dir, "spec.yaml"), "--until", "nowhere"), EXIT_SPEC)
  expect_identical(main("run", file.path(dir, "spec.yaml"), "--from", "ldsc"), EXIT_SPEC)
  expect_identical(main("frobnicate"), EXIT_SPEC)
  # the projection checks its arguments first (the rest is in test-project.R)
  expect_identical(main("project", "--report", "x", "--trait", "y"), EXIT_SPEC)
  expect_identical(main("project", "--help"), EXIT_OK)
  expect_output(flare_run_main(c("project"), PIPELINE_HOME), "--report <report bundle> and --trait")
  # an entry that exists but is not written yet says so
  expect_identical(main("export-site", "x"), EXIT_FAILED)
  expect_output(flare_run_main(c("export-site"), PIPELINE_HOME), "not implemented yet")
})
