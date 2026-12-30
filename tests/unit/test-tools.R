# The tool layer: what each tool returns, and the rules it keeps. Nothing is
# fitted here; where a fit is needed, flare_fit() is the stand-in of
# helper.R, as in the tests of the stages.

tool_spec <- function(name, more = character()) {
  paste(c("run:", paste0("  name: ", name), "panel:", "  ancestry: EUR",
          "bundle: files/bundle.rds", more), collapse = "\n")
}

# A session with the real stages, run inside this process.
real_session <- function(bundle = NULL, ...) {
  stages <- pipeline_stages()
  session <- open_session(new_dir(), PIPELINE_HOME, reference = reference_root(), stages = stages,
                          runner = run_stage_inprocess(stages), ...)
  if (!is.null(bundle)) file.copy(benchmark_file("data", bundle), file.path(session$files, "bundle.rds"))
  session
}

# A session with the stand-in stages of helper.R.
standin_session <- function(counter = new.env(), ...) {
  stages <- standin_stages(counter)
  session <- open_session(new_dir(), PIPELINE_HOME, stages = stages,
                          runner = run_stage_inprocess(stages), check_flare = FALSE, ...)
  saveRDS(list(), file.path(session$files, "bundle.rds"))
  session
}

tool <- function(session, name, ...) call_tool(session, name, list(...))
# A return after a trip through JSON, as a caller sees it.
as_seen <- function(x) jsonlite::fromJSON(tool_json(x), simplifyVector = FALSE)
b1_fit <- function(B, SE, C, ...) {
  standin_fit(fit_call(B, SE, C, ...), readRDS(benchmark_file("data", "B1_truth.rds")))
}

test_that("the fourteen tools are there, and none has a way around a check", {
  tools <- pipeline_tools()
  expect_identical(names(tools), c(
    "search_catalogue", "inspect_file", "check_inputs", "select_traits", "build_panel", "get_graph", "fit",
    "validate_factors", "make_report", "project_trait", "list_fits", "get_table", "get_status",
    "answer_question"))
  for (t in tools) {
    expect_false(isTRUE(t$input$additionalProperties), info = t$name)
    expect_false(any(grepl("skip|force|ignore|override|unchecked|no_", names(t$input$properties))), info = t$name)
    expect_true(nzchar(t$description), info = t$name)
  }
  # the fit takes a run and nothing else: no call fits without a graph
  expect_identical(names(tools$fit$input$properties), "run")
  session <- standin_session()
  refused <- tool(session, "fit", run = "unit", graph = "none")
  expect_false(refused$ok)
  expect_identical(refused$error$code, "arguments_invalid")
  expect_identical(tool(session, "run_code", code = "1 + 1")$error$code, "tool_unknown")
  expect_identical(tool(session, "get_status")$error$code, "arguments_invalid")
  expect_identical(tool(session, "get_status", run = 3)$error$code, "arguments_invalid")
  # a specification that asks for a fit without the graph penalty is refused
  no_graph <- tool(session, "check_inputs", spec = tool_spec("unit", c("fit:", "  gamma: 0")))
  expect_identical(no_graph$error$code, "spec_invalid")
  expect_match(unlist(no_graph$error$data$problems), "fit.gamma", all = FALSE)
  # the definitions are plain JSON with the fields a model is given
  seen <- as_seen(tool_definitions())
  expect_length(seen, 14)
  expect_identical(names(seen[[1]]), c("name", "description", "inputSchema"))
  expect_identical(seen[[5]]$name, "build_panel")
  expect_identical(seen[[5]]$inputSchema$required, list("run"))
  # the catalogue is searched without a run, and no argument of it fetches anything
  expect_length(seen[[1]]$inputSchema$required, 0)
  expect_false(any(grepl("download|fetch|url", names(tools$search_catalogue$input$properties))))
})

test_that("check_inputs stores a valid specification and reads no file outside the session", {
  session <- standin_session()
  outside <- file.path(dirname(session$dir), "outside.rds")
  saveRDS(list(), outside)
  problems <- function(spec) {
    out <- tool(session, "check_inputs", spec = spec)
    expect_false(out$ok)
    expect_identical(out$error$code, "spec_invalid")
    unlist(out$error$data$problems)
  }
  expect_match(problems(sub("files/bundle.rds", "../outside.rds", tool_spec("unit"))), "only files in files/")
  expect_match(problems(sub("files/bundle.rds", outside, tool_spec("unit"))), "only files in files/")
  file.symlink(outside, file.path(session$files, "link.rds"))
  expect_match(problems(sub("bundle.rds", "link.rds", tool_spec("unit"))), "only files in files/")
  expect_match(problems(sub("bundle.rds", "absent.rds", tool_spec("unit"))), "file not found")
  expect_match(problems("run: [unclosed"), "not valid YAML")
  expect_match(problems(tool_spec("two words")), "run.name")
  expect_length(session_runs(session), 0)   # nothing was stored
  expect_length(list.files(session$dir, pattern = "incoming"), 0)

  stored <- tool(session, "check_inputs", spec = tool_spec("unit"))
  expect_true(stored$ok)
  expect_identical(stored$state, "done")
  expect_identical(stored$entry, "bundle")
  expect_identical(stored$files$bundle, "files/bundle.rds")
  expect_identical(stored$specification, list(stored_as = "unit.yaml", replaced_an_earlier_one = FALSE))
  expect_true(tool(session, "check_inputs", spec = tool_spec("unit"))$specification$replaced_an_earlier_one)
  expect_identical(session_runs(session), "unit")

  # the other tools read only files of the session, and only runs that exist
  expect_identical(tool(session, "inspect_file", file = "../outside.rds")$error$code, "file_outside_session")
  expect_identical(tool(session, "inspect_file", file = outside)$error$code, "file_outside_session")
  expect_identical(tool(session, "inspect_file", file = "files/link.rds")$error$code, "file_outside_session")
  expect_identical(tool(session, "inspect_file", file = "files/none.txt")$error$code, "file_unknown")
  expect_identical(tool(session, "get_status", run = "../unit")$error$code, "run_unknown")
  expect_identical(tool(session, "fit", run = "other")$error$code, "run_unknown")
  expect_identical(tool(session, "get_table", fit = "run/../unit", table = "factors")$error$code, "fit_unknown")
  # trait selection is not part of a run that starts from a bundle
  expect_match(tool(session, "select_traits", run = "unit")$note, "starts from a bundle")
})

test_that("a question is handed back, and only an answer to it is recorded", {
  session <- real_session("B11.rds")
  expect_true(tool(session, "check_inputs", spec = tool_spec("tiny"))$ok)
  asked <- tool(session, "build_panel", run = "tiny")
  expect_true(asked$ok)
  expect_identical(asked$state, "question")
  expect_length(asked$questions, 1)
  expect_identical(asked$questions[[1]]$code, "se_outliers")
  expect_identical(unlist(asked$questions[[1]]$options), c("keep", "stop"))
  expect_identical(asked$questions[[1]]$stage, "bundle")
  expect_null(asked$panel)
  # one question stays a list of one after the trip through JSON
  expect_null(names(as_seen(asked)$questions))
  # a later tool cannot get past the question
  expect_identical(tool(session, "fit", run = "tiny")$state, "question")
  expect_false(dir.exists(stage_dir(file.path(session$dir, "tiny.run"), "graph")))
  status <- tool(session, "get_status", run = "tiny")
  expect_identical(status$state, "question")
  expect_identical(status$questions[[1]]$code, "se_outliers")
  expect_identical(vapply(status$stages, function(s) s$status, "")[6:7], c("question", "not run"))

  expect_identical(tool(session, "answer_question", run = "tiny", code = "other", value = "keep")$error$code,
                   "question_unknown")
  expect_identical(tool(session, "answer_question", run = "tiny", code = "se_outliers", value = "maybe")$error$code,
                   "answer_invalid")
  expect_identical(tool(session, "answer_question", run = "tiny", code = "se_outliers", skip = TRUE)$error$code,
                   "arguments_invalid")
  answered <- tool(session, "answer_question", run = "tiny", code = "se_outliers", value = "stop")
  expect_true(answered$ok)
  expect_identical(answered$state, "ready")
  expect_match(answered$specification, "se_outliers: stop")
  expect_length(answered$still_waiting_for, 0)
  # nothing is waiting any more, so a second answer is refused
  expect_identical(tool(session, "answer_question", run = "tiny", code = "se_outliers", value = "keep")$error$code,
                   "question_unknown")
  stopped <- tool(session, "build_panel", run = "tiny")
  expect_false(stopped$ok)
  expect_identical(stopped$state, "failed")
  expect_identical(stopped$error$code, "se_outliers")
  expect_identical(stopped$error$stage, "bundle")

  # the same panel kept on the user's word: the check passes with a warning
  kept <- real_session("B11.rds")
  tool(kept, "check_inputs", spec = tool_spec("tiny"))
  tool(kept, "build_panel", run = "tiny")
  tool(kept, "answer_question", run = "tiny", code = "se_outliers", value = "keep")
  built <- tool(kept, "build_panel", run = "tiny")
  expect_identical(built$state, "done")
  expect_identical(built$panel$variants, 1000L)
  expect_identical(built$panel$source, list(run = "tiny", stage = "bundle", file = "bundle_check.json"))
  expect_identical(vapply(built$messages, function(m) m$code, ""), "se_outliers_kept")
})

test_that("a run through the tools returns values with their source, and the report can be read", {
  skip_if_not(have_flare())
  testthat::local_mocked_bindings(flare_fit = b1_fit, .package = "FLARE")
  session <- real_session("B1.rds")
  work <- file.path(session$dir, "b1.run")
  expect_true(tool(session, "check_inputs", spec = tool_spec("b1"))$ok)
  expect_identical(tool(session, "get_status", run = "b1")$state, "ready")
  expect_identical(tool(session, "get_table", fit = "run/b1", table = "factors")$error$code, "report_unavailable")

  panel <- tool(session, "build_panel", run = "b1")
  expect_identical(panel$state, "done")
  expect_identical(panel$panel$traits, 12L)
  expect_identical(panel$panel$bundle_sha256, sha256_file(file.path(stage_dir(work, "bundle"), "bundle.rds")))
  expect_identical(vapply(panel$stages, function(s) s$stage, ""), "bundle")
  # where the variants of the panel are listed, for a graph from the user's own annotations
  expect_identical(panel$panel$variants_table, "b1.run/stages/06_bundle/variants.tsv")
  expect_true(file.exists(file.path(session$dir, panel$panel$variants_table)))

  graph <- tool(session, "get_graph", run = "b1")
  expect_identical(graph$graph$type, "baselineLD")
  expect_null(graph$graph$file)
  check <- read_json(file.path(stage_dir(work, "graph"), "graph_check.json"))
  expect_identical(graph$graph$coverage, check$coverage)
  expect_identical(graph$graph$without_edges, check$without_edges)
  expect_identical(graph$graph$edges, check$edges)
  expect_identical(graph$graph$source$stage, "graph")

  fitted <- tool(session, "fit", run = "b1")
  expect_true(fitted$ok)
  expect_identical(fitted$fit$K, 3L)
  expect_true(fitted$fit$converged)
  expect_length(fitted$convergence$rows, 2)
  expect_identical(fitted$convergence$rows[[2]]$reason, "fixed_point")
  expect_identical(fitted$convergence$source, list(run = "b1", stage = "fit", file = "convergence.tsv", key = list("stage")))
  expect_identical(vapply(fitted$stages, function(s) s$stage, ""), c("bundle", "graph", "fit"))

  factors <- tool(session, "validate_factors", run = "b1")
  expect_identical(factors$summary$factors_passing, 3L)
  expect_length(factors$factors$rows, 3)
  expect_true(all(vapply(factors$factors$rows, function(row) row$pass_screen, NA)))
  expect_true(all(c("label", "label_basis") %in% names(factors$factors$rows[[1]])))

  report <- tool(session, "make_report", run = "b1")
  expect_identical(report$report$fit, "run/b1")
  expect_identical(report$report$location, "b1.run/report")
  expect_length(report$report$tables, 11)
  expect_identical(names(report$report$always_shown),
                   c("graph_and_coverage", "convergence_record", "package_versions", "run_specification"))
  # the figures of the report and its front page, by their paths inside the report
  expect_identical(report$report$front_page, "index.html")
  expect_identical(vapply(report$report$figures, function(figure) figure$name, ""),
                   c("loadings", "factor_screen", "factor_traits", "enrichment"))
  expect_identical(report$report$figures[[1]]$file, "figures/loadings.png")
  where <- file.path(session$dir, "b1.run", "report")
  for (figure in report$report$figures) expect_true(file.exists(file.path(where, figure$file)), info = figure$name)
  expect_identical(tool(session, "get_status", run = "b1")$state, "complete")

  fits <- tool(session, "list_fits")
  expect_length(fits$fits, 1)
  expect_identical(fits$fits[[1]][c("fit", "ancestry", "traits", "variants", "K", "factors_passing_screen")],
                   list(fit = "run/b1", ancestry = "EUR", traits = 12L, variants = 1000L, K = 3L,
                        factors_passing_screen = 3L))

  # tables: the numbers are those of the file, the source names table and keys
  loadings <- tool(session, "get_table", fit = "run/b1", table = "loadings", keys = list(trait = "trait03"))
  file_row <- read_text_table(file.path(work, "report", "tables", "loadings.tsv"))
  expect_identical(loadings$rows_matching, 1L)
  expect_identical(loadings$rows[[1]]$F2, as.numeric(file_row$F2[file_row$trait == "trait03"]))
  expect_identical(loadings$source[c("fit", "run", "stage", "table")],
                   list(fit = "run/b1", run = "b1", stage = "fit", table = "tables/loadings.tsv"))
  expect_identical(loadings$source$key, list("trait"))
  expect_identical(loadings$source$sha256, sha256_file(file.path(work, "report", "tables", "loadings.tsv")))
  expect_null(names(as_seen(loadings)$rows))   # one row is still a list of rows
  top <- tool(session, "get_table", fit = "run/b1", table = "top_loci", keys = list(factor = list("F1", "F3")),
              sort_by = "score", absolute = TRUE, descending = TRUE, limit = 4, columns = list("score", "nearest_gene"))
  expect_identical(top$rows_matching, 200L)
  expect_identical(top$rows_returned, 4L)
  expect_identical(names(top$rows[[1]]), c("factor", "variant", "score", "nearest_gene"))
  scores <- abs(vapply(top$rows, function(row) row$score, 0))
  expect_identical(scores, sort(scores, decreasing = TRUE))
  all_scores <- tool(session, "get_table", fit = "run/b1", table = "scores", limit = 100000)
  expect_identical(c(all_scores$rows_matching, all_scores$rows_returned), c(1000L, 200L))
  expect_identical(tool(session, "get_table", fit = "run/b1", table = "graph_check")$content$coverage, check$coverage)
  expect_identical(tool(session, "get_table", fit = "run/b1", table = "factors", sort_by = "nothing")$error$code,
                   "column_unknown")
  expect_identical(tool(session, "get_table", fit = "run/b1", table = "fit")$error$code, "arguments_invalid")
  expect_identical(tool(session, "get_table", fit = "atlas/b1", table = "factors")$error$code, "fit_unknown")

  # the report as a fit of the atlas, read from another session
  atlas <- new_dir()
  file.copy(file.path(work, "report"), atlas, recursive = TRUE)
  file.rename(file.path(atlas, "report"), file.path(atlas, "planted"))
  reader <- open_session(new_dir(), PIPELINE_HOME, atlas = atlas)
  expect_identical(tool(reader, "list_fits")$fits[[1]]$fit, "atlas/planted")
  expect_length(tool(reader, "get_table", fit = "atlas/planted", table = "factors")$rows, 3)
  missing <- tool(reader, "project_trait", fit = "atlas/planted", file = "files/new.txt")
  expect_identical(missing$error$code, "file_unknown")

  # a changed specification: the old report no longer answers for the run
  expect_true(tool(session, "check_inputs", spec = tool_spec("b1", c("fit:", "  gamma: 6")))$ok)
  expect_identical(tool(session, "get_table", fit = "run/b1", table = "factors")$error$code, "report_unavailable")
  listed <- tool(session, "list_fits")
  expect_length(listed$fits, 0)
  expect_identical(listed$runs_without_a_report[[1]], list(run = "b1", state = "ready"))
})

test_that("the graph of a run is changed to one from the user's annotation table, and the panel is not built again", {
  skip_if_not(have_flare())
  session <- real_session("B1.rds")
  expect_true(tool(session, "check_inputs", spec = tool_spec("b1"))$ok)
  panel <- tool(session, "build_panel", run = "b1")
  bundle_record <- file.path(session$dir, "b1.run", "stages", "06_bundle", "stage.json")
  built_at <- file.mtime(bundle_record)

  # the user's table: the identifiers of the panel's variant table and six columns of scores
  variants <- read_tsv(file.path(session$dir, panel$panel$variants_table))
  set.seed(7)
  scores <- as.data.frame(matrix(round(stats::rnorm(nrow(variants) * 6L), 4L), ncol = 6L,
                                 dimnames = list(NULL, paste0("score", 1:6))))
  write_tsv(cbind(variant = variants$variant, scores), file.path(session$files, "scores.tsv"))
  own <- tool_spec("b1", c("graph:", "  type: annotation", "  file: files/scores.tsv"))

  # a table that is not there is found by the check of the inputs
  absent <- tool(session, "check_inputs", spec = sub("scores.tsv", "other.tsv", own, fixed = TRUE))
  expect_false(absent$ok)
  expect_true(tool(session, "check_inputs", spec = own)$ok)
  graph <- tool(session, "get_graph", run = "b1")
  expect_identical(graph$state, "done")
  expect_identical(graph$graph$type, "annotation")
  expect_identical(graph$graph$file, list(file = "files/scores.tsv", variants_listed = nrow(variants), columns = 6L))
  expect_identical(graph$graph$features, 6L)
  expect_true(graph$graph$edges > 0)
  expect_identical(file.mtime(bundle_record), built_at)

  # a table that names the variants differently stops at the graph, and the message shows a name of the panel
  write_tsv(cbind(variant = paste0("chr1:", seq_len(nrow(variants))), scores), file.path(session$files, "other.tsv"))
  expect_true(tool(session, "check_inputs", spec = sub("scores.tsv", "other.tsv", own, fixed = TRUE))$ok)
  stopped <- tool(session, "get_graph", run = "b1")
  expect_false(stopped$ok)
  expect_identical(stopped$error$code, "graph_too_few_variants")
  expect_match(stopped$error$text, variants$variant[[1]], fixed = TRUE)
  expect_match(stopped$error$text, panel$panel$variants_table, fixed = TRUE)   # where the names of the panel are
  expect_identical(stopped$error$data$variants_table, panel$panel$variants_table)
  expect_null(stopped$graph)
  # and no fit is made on the graph that was there before
  expect_identical(tool(session, "fit", run = "b1")$error$code, "graph_too_few_variants")
})

test_that("a fit that did not converge comes back with its record and without factors", {
  skip_if_not(have_flare())
  testthat::local_mocked_bindings(flare_fit = function(B, SE, C, ...) stop(standin_nonconvergence(b1_fit(B, SE, C, ...))),
                                  .package = "FLARE")
  session <- real_session("B1.rds")
  tool(session, "check_inputs", spec = tool_spec("stalled"))
  fitted <- tool(session, "fit", run = "stalled")
  expect_false(fitted$ok)
  expect_identical(fitted$state, "failed")
  expect_identical(fitted$error$code, "fit_not_converged")
  expect_identical(fitted$error$stage, "fit")
  expect_identical(fitted$convergence$rows[[2]]$reason, "line_search_stalled")
  expect_false(fitted$convergence$rows[[2]]$converged)
  expect_identical(fitted$convergence$source$file, "diagnostics/convergence.tsv")
  expect_false(any(c("fit", "factors", "loadings") %in% names(fitted)))
  for (later in c("validate_factors", "make_report")) {
    out <- tool(session, later, run = "stalled")
    expect_identical(out$error$code, "fit_not_converged", info = later)
    expect_false(any(c("factors", "report") %in% names(out)), info = later)
  }
  expect_identical(tool(session, "get_status", run = "stalled")$state, "failed")
  expect_identical(tool(session, "get_table", fit = "run/stalled", table = "factors")$error$code, "report_unavailable")
  expect_identical(tool(session, "list_fits")$runs_without_a_report[[1]]$state, "failed")
})

test_that("long tasks return at once, as a script or as a process that get_status reads", {
  counter <- new.env()
  scripted <- standin_session(counter, long_tasks = "script", script_header = "#SBATCH --time=01:00:00")
  tool(scripted, "check_inputs", spec = tool_spec("unit"))
  out <- tool(scripted, "fit", run = "unit")
  expect_true(out$ok)
  expect_identical(out$state, "script_written")
  script <- readLines(file.path(scripted$dir, out$script))
  expect_identical(script[1:2], c("#!/bin/bash", "#SBATCH --time=01:00:00"))
  expect_match(script[[4]], "bin/flare-run' run .*unit.yaml' --until fit")
  expect_length(ls(counter), 0)   # nothing ran
  status <- tool(scripted, "get_status", run = "unit")
  expect_identical(c(status$state, status$last_call$state, status$last_call$tool), c("ready", "script", "fit"))
  # a short tool of the same session still runs at once
  expect_identical(tool(scripted, "get_graph", run = "unit")$error$code, "internal_error")  # stand-ins write no graph check
  expect_identical(counter$graph, 1L)

  # a record that says "running": by this process, the run is busy; by a
  # process that is gone, the run is reported as lost
  r <- run_paths(scripted, "unit")
  write_launch(r, "fit", "fit", "running")
  expect_identical(tool(scripted, "fit", run = "unit")$error$code, "run_busy")
  expect_identical(tool(scripted, "check_inputs", spec = tool_spec("unit"))$error$code, "run_busy")
  expect_identical(tool(scripted, "get_status", run = "unit")$state, "running")
  launch <- read_json(r$launch)
  launch$pid <- 4194303L   # above the largest process number Linux hands out by default
  write_json(launch, r$launch)
  skip_if_not(dir.exists("/proc") && !file.exists("/proc/4194303"))
  lost <- tool(scripted, "get_status", run = "unit")
  expect_identical(lost$last_call$state, "lost")
  expect_match(lost$note, "ended without a record")

  # in the background: the bundle check of a real session, as its own process
  session <- open_session(new_dir(), PIPELINE_HOME, long_tasks = "background")
  file.copy(benchmark_file("data", "B1.rds"), file.path(session$files, "bundle.rds"))
  tool(session, "check_inputs", spec = tool_spec("bg"))
  started <- tool(session, "build_panel", run = "bg")
  expect_identical(started$state, "running")
  expect_null(started$panel)
  r <- run_paths(session, "bg")
  for (i in 1:120) {   # the process needs a few seconds; this is a wait, not a poll of a queue
    if (identical(launch_state(read_launch(r)), "ended")) break
    Sys.sleep(0.5)
  }
  ended <- tool(session, "get_status", run = "bg")
  expect_identical(ended$last_call$state, "ended")
  expect_identical(ended$stages[[6]]$status, "done")
  again <- tool(open_session(session$dir, PIPELINE_HOME), "build_panel", run = "bg")
  expect_identical(again$panel$variants, 1000L)
})

test_that("the MCP server answers its requests and nothing else", {
  session <- standin_session()
  ask <- function(...) {
    out <- mcp_handle(session, mcp_json(list(jsonrpc = "2.0", ...)))
    if (is.null(out)) NULL else jsonlite::fromJSON(out, simplifyVector = FALSE)
  }
  started <- ask(id = 1, method = "initialize", params = list(protocolVersion = "2024-11-05"))
  expect_identical(started$result$protocolVersion, "2024-11-05")
  expect_identical(names(started$result$capabilities), c("tools", "prompts", "resources"))
  expect_identical(ask(id = 2, method = "initialize", params = list(protocolVersion = "1999-01-01"))$result$protocolVersion,
                   MCP_VERSIONS[[1]])
  expect_null(ask(method = "notifications/initialized"))
  expect_length(ask(id = "a", method = "tools/list")$result$tools, 14)
  called <- ask(id = 3, method = "tools/call", params = list(name = "get_status", arguments = list(run = "none")))
  expect_identical(called$id, 3L)
  expect_true(called$result$isError)
  expect_identical(called$result$structuredContent$error$code, "run_unknown")
  expect_identical(jsonlite::fromJSON(called$result$content[[1]]$text, simplifyVector = FALSE),
                   called$result$structuredContent)
  listed <- ask(id = 4, method = "tools/call", params = list(name = "list_fits"))
  expect_false(listed$result$isError)
  expect_identical(ask(id = 5, method = "tools/call", params = list(name = "shell"))$error$code, -32602L)
  expect_identical(ask(id = 6, method = "sampling/createMessage")$error$code, -32601L)
  expect_identical(ask(id = 7, method = "server/discover")$error$code, -32601L)
  expect_identical(jsonlite::fromJSON(mcp_handle(session, "not json"))$error$code, -32700L)

  # the same through the real program, on standard input and output
  lines <- c(mcp_json(list(jsonrpc = "2.0", id = 1, method = "initialize", params = list(protocolVersion = "2025-06-18"))),
             mcp_json(list(jsonrpc = "2.0", method = "notifications/initialized")),
             mcp_json(list(jsonrpc = "2.0", id = 2, method = "tools/call", params = list(name = "list_fits"))))
  input <- tempfile()
  write_lines(lines, input)
  replies <- system2(file.path(R.home("bin"), "Rscript"),
                     c("--vanilla", shQuote(file.path(PIPELINE_HOME, "R", "tools_main.R")), "serve",
                       "--session", shQuote(session$dir)), stdin = input, stdout = TRUE)
  expect_length(replies, 2)
  expect_identical(jsonlite::fromJSON(replies[[2]], simplifyVector = FALSE)$result$structuredContent$tool, "list_fits")
})
