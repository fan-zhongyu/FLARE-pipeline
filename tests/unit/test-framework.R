# The stage framework and the driver, with stand-in stages (see helper.R).

setup_run <- function(more = character()) {
  dir <- new_dir()
  saveRDS(list(), file.path(dir, "bundle.rds"))
  bundle_spec(dir, more = more)
  list(dir = dir, spec = file.path(dir, "spec.yaml"), work = file.path(dir, "unit.run"))
}

counts <- function(counter) {
  vapply(c("bundle", "graph", "fit", "validate", "report"),
         function(s) as.integer(counter[[s]] %||% 0L), integer(1))
}

test_that("a run writes one record per stage and a report, and a second run is all cache", {
  run <- setup_run()
  counter <- new.env()
  expect_identical(run_standin(run$spec, counter), EXIT_OK)
  expect_identical(unname(counts(counter)), rep(1L, 5))
  for (stage in c("bundle", "graph", "fit", "validate", "report")) {
    record <- read_stage_record(run$work, stage)
    expect_identical(record$status, "done")
    expect_true(nzchar(record$key))
    expect_true(all(c("params", "inputs", "outputs", "messages") %in% names(record)))
  }
  graph <- read_stage_record(run$work, "graph")
  expect_identical(graph$inputs$bundle$file, "stages/06_bundle/out.txt")
  expect_identical(graph$outputs$out$sha256,
                   sha256_file(file.path(stage_dir(run$work, "graph"), "out.txt")))
  status <- read_json(file.path(run$work, "report", "status.json"))
  expect_identical(status$verdict, "complete")
  expect_true(status$converged)
  expect_identical(vapply(status$stages, function(s) s$stage, ""),
                   c("bundle", "graph", "fit", "validate", "report"))
  expect_true(file.exists(file.path(run$work, "report", "run_spec.yaml")) ||
                file.exists(file.path(run$work, "run_spec.yaml")))

  expect_identical(run_standin(run$spec, counter), EXIT_OK)
  expect_identical(unname(counts(counter)), rep(1L, 5))
  status <- read_json(file.path(run$work, "report", "status.json"))
  expect_true(all(vapply(status$stages, function(s) s$cached, TRUE)))
})

test_that("a changed parameter reruns its stage and what follows, nothing before", {
  run <- setup_run()
  counter <- new.env()
  run_standin(run$spec, counter)
  # validation threshold: validate and report only
  bundle_spec(run$dir, more = c("validation:", "  max_q: 0.01"))
  expect_identical(run_standin(run$spec, counter), EXIT_OK)
  expect_identical(counts(counter), c(bundle = 1L, graph = 1L, fit = 1L, validate = 2L, report = 2L))
  # graph setting: graph and everything after it
  bundle_spec(run$dir, more = c("validation:", "  max_q: 0.01", "graph:", "  k: 6"))
  expect_identical(run_standin(run$spec, counter), EXIT_OK)
  expect_identical(counts(counter), c(bundle = 1L, graph = 2L, fit = 2L, validate = 3L, report = 3L))
  # an output that was tampered with is not trusted
  write_lines("edited", file.path(stage_dir(run$work, "fit"), "out.txt"))
  expect_identical(run_standin(run$spec, counter), EXIT_OK)
  expect_identical(counts(counter)[["fit"]], 3L)
  expect_identical(counts(counter)[["graph"]], 2L)
})

test_that("plan states follow the cache", {
  run <- setup_run()
  counter <- new.env()
  stages <- standin_stages(counter)
  loaded <- load_spec(run$spec)
  states <- function() {
    loaded <- load_spec(run$spec)
    unlist(stage_states(new_run(loaded, run$work, NULL, PIPELINE_HOME), stages))
  }
  expect_identical(unname(states()[1:5]), rep("skipped", 5))
  expect_identical(unname(states()[6:7]), c("to run", "after bundle"))
  run_standin(run$spec, counter)
  expect_identical(unname(states()[6:10]), rep("cached", 5))
  bundle_spec(run$dir, more = c("fit:", "  K: 4"))
  expect_identical(unname(states()[6:10]), c("cached", "cached", "to run", "after fit", "after fit"))
})

test_that("--until stops after the stage asked for", {
  run <- setup_run()
  counter <- new.env()
  expect_identical(run_standin(run$spec, counter, until = "graph"), EXIT_OK)
  expect_identical(counts(counter), c(bundle = 1L, graph = 1L, fit = 0L, validate = 0L, report = 0L))
  expect_false(dir.exists(file.path(run$work, "report")))
})

test_that("a question ends the run with code 2 and the answer lets it go on", {
  run <- setup_run(more = c("fit:", "  lambda: 99   # stands for: has to ask", "answers: {}"))
  counter <- new.env()
  expect_identical(run_standin(run$spec, counter), EXIT_QUESTION)
  questions <- read_json(file.path(run$work, "questions.json"))
  expect_identical(questions$stage, "fit")
  expect_identical(questions$questions[[1]]$code, "demo_question")
  expect_identical(unlist(questions$questions[[1]]$options), c("yes", "no"))
  expect_false(dir.exists(file.path(run$work, "report")))
  expect_identical(read_stage_record(run$work, "fit")$status, "question")

  record_answer(run$spec, "demo_question", "yes")
  text <- readLines(run$spec)
  expect_true(any(grepl("stands for: has to ask", text)))   # the user's comment survives
  expect_identical(load_spec(run$spec)$spec$answers$demo_question, "yes")

  expect_identical(run_standin(run$spec, counter), EXIT_OK)
  # the stages that had finished were read from the cache
  expect_identical(counts(counter), c(bundle = 1L, graph = 1L, fit = 2L, validate = 1L, report = 1L))
  expect_false(file.exists(file.path(run$work, "questions.json")))
  expect_true(dir.exists(file.path(run$work, "report")))
})

test_that("answers can be keyed by subject and replace an existing section", {
  dir <- new_dir()
  write_lines(c("run: {name: a}", "answers:", "  old: 1", "# trailing comment", "panel: {ancestry: EUR}",
                "bundle: b.rds"), file.path(dir, "s.yaml"))
  record_answer(file.path(dir, "s.yaml"), "build_unknown", "GRCh37", subject = "BBJ_T2D")
  record_answer(file.path(dir, "s.yaml"), "build_unknown", "GRCh38", subject = "BBJ_HDL")
  spec <- load_spec(file.path(dir, "s.yaml"))$spec
  expect_identical(spec$answers$old, 1L)
  expect_identical(spec_answer(spec, "build_unknown", "BBJ_T2D"), "GRCh37")
  expect_identical(spec_answer(spec, "build_unknown", "BBJ_HDL"), "GRCh38")
  expect_null(spec_answer(spec, "build_unknown", "other"))
  expect_identical(spec$panel$ancestry, "EUR")
  expect_true(any(grepl("trailing comment", readLines(file.path(dir, "s.yaml")))))
})

test_that("a failed stage ends the run with code 3, a diagnostics bundle and no report", {
  run <- setup_run()
  counter <- new.env()
  expect_identical(run_standin(run$spec, counter), EXIT_OK)
  expect_true(dir.exists(file.path(run$work, "report")))

  bundle_spec(run$dir, more = c("fit:", "  alpha: 99"))
  expect_identical(run_standin(run$spec, counter), EXIT_FAILED)
  # the report of the earlier, successful run is gone
  expect_false(dir.exists(file.path(run$work, "report")))
  diagnostics <- file.path(run$work, "diagnostics")
  status <- read_json(file.path(diagnostics, "status.json"))
  expect_identical(status$verdict, "failed")
  expect_identical(status$failed_stage, "fit")
  expect_true(any(vapply(status$messages, function(m) m$code, "") == "fit_not_converged"))
  expect_true(file.exists(file.path(diagnostics, "convergence.tsv")))
  expect_true(file.exists(file.path(diagnostics, "run_spec.yaml")))
  expect_true(file.exists(file.path(diagnostics, "stages", "08_fit.json")))
  expect_identical(counts(counter)[["validate"]], 1L)   # nothing ran after the failure

  # once the cause is removed the run completes and the diagnostics go away
  bundle_spec(run$dir)
  expect_identical(run_standin(run$spec, counter), EXIT_OK)
  expect_false(dir.exists(diagnostics))
  expect_true(dir.exists(file.path(run$work, "report")))
})

test_that("an R error or warning inside a stage is recorded, not lost", {
  run <- setup_run()
  loaded <- load_spec(run$spec)
  context <- new_run(loaded, run$work, NULL, PIPELINE_HOME)
  write_run_files(context)
  stage <- list(name = "bundle", available = function(spec) TRUE, questions = character(),
                params = function(spec) list(), inputs = function(ctx) list(),
                output_base = function(ctx) ctx$dir,
                run = function(ctx) { warning("careful"); stop("broken") })
  record <- quiet(execute_stage(stage, stage_context(context, "bundle")))
  expect_identical(record$status, "failed")
  codes <- vapply(record$messages, function(m) m$code, "")
  expect_identical(codes, c("r_warning", "stage_error"))
  expect_identical(record$messages[[2]]$text, "broken")
  expect_identical(names(record$messages[[1]]), c("level", "code", "text", "data"))
})

test_that("stages that are not written yet stop the run and say so", {
  dir <- new_dir()
  write_lines("x", file.path(dir, "t.txt"))
  write_lines(c("run: {name: raw}", "panel: {ancestry: EAS}",
                "traits: [{id: T1, file: t.txt, type: quantitative}]"), file.path(dir, "spec.yaml"))
  out <- utils::capture.output(
    code <- run_command(file.path(dir, "spec.yaml"), home = PIPELINE_HOME, check_flare = FALSE))
  expect_identical(code, EXIT_FAILED)
  expect_true(any(grepl("not implemented|reference_missing", out)))
  expect_false(dir.exists(file.path(dir, "raw.run", "report")))
  # the text-embedding graph is a valid choice that is not available yet
  graph <- graph_stage()
  spec <- resolve_spec(list(run = list(name = "a"), panel = list(ancestry = "EUR"), bundle = "b",
                            graph = list(type = "text_embedding")))$spec
  expect_match(graph$available(spec), "not implemented")
})
