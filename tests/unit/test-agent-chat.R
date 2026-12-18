# The conversation program for people who run the assistant themselves
# (bin/flare-chat), tried without a model: its own checks, and one
# conversation in which a stand-in for the model calls the real tools.

test_that("the conversation program passes its own checks", {
  python <- Sys.which("python3")
  skip_if(!nzchar(python), "no python3 on this machine")
  out <- suppressWarnings(system2(python, c(shQuote(file.path(PIPELINE_HOME, "agent", "flare_chat.py")), "--self-test"),
                                  stdout = TRUE, stderr = TRUE))
  expect_true(any(grepl("^SELF_TEST_OK", out)), info = paste(out, collapse = "\n"))
})

test_that("what the recorded rounds were asked with is written down in full", {
  tested <- read_json(file.path(PIPELINE_HOME, "agent", "tested.json"))
  expect_match(tested$instructions_sha256, "^[0-9a-f]{64}$")
  expect_match(tested$tools_sha256, "^[0-9a-f]{64}$")
  expect_true(tested$long_tasks %in% c("wait", "background", "script"))
  models <- read_json(file.path(PIPELINE_HOME, "tests", "agent", "models.json"))$models
  expect_true(length(tested$models) >= 1L)
  # a model is named the way the table of models names it
  expect_true(all(names(tested$models) %in% names(models)))
  for (entry in tested$models) {
    expect_true(entry$automatic_checks_passed <= entry$automatic_checks)
  }
})

test_that("a conversation with the stand-in model calls the real tools and leaves a record", {
  skip_if(!nzchar(Sys.which("python3")), "no python3 on this machine")
  skip_if(!nzchar(Sys.getenv("FLARE_RUN_RSCRIPT")), "the environment of the pipeline is not set")
  session <- tempfile("chat-session-")
  typed <- tempfile("typed-")
  on.exit(unlink(c(session, typed), recursive = TRUE))
  writeLines(c("Which fits are there?", "/quit"), typed)
  out <- suppressWarnings(system2(file.path(PIPELINE_HOME, "bin", "flare-chat"),
                                  c("--session", shQuote(session), "--model", "scripted"),
                                  stdin = typed, stdout = TRUE, stderr = TRUE))
  shown <- paste(out, collapse = "\n")
  expect_match(shown, "[tool] list_fits", fixed = TRUE)
  expect_match(shown, "No model is asked", fixed = TRUE)
  expect_match(shown, "Scripted stand-in", fixed = TRUE)

  # the session got its files/ directory and the record of the conversation
  expect_true(dir.exists(file.path(session, "files")))
  records <- list.files(file.path(session, "conversations"), pattern = "^chat-[0-9]{8}-[0-9]{6}\\.json$", full.names = TRUE)
  expect_length(records, 1L)
  record <- read_json(records[[1L]])
  expect_identical(record$program, "flare-chat")
  expect_identical(record$status, "complete")
  expect_identical(record$pipeline, pipeline_version(PIPELINE_HOME))
  # the instructions are the ones of the benchmark, byte for byte
  expect_identical(record$instructions_sha256, sha256_file(file.path(PIPELINE_HOME, "tests", "agent", "instructions.md")))
  expect_identical(vapply(record$turns, function(turn) turn$role, ""), c("user", "assistant", "assistant"))
  expect_identical(record$turns[[1L]]$text, "Which fits are there?")
  call <- record$turns[[2L]]$calls[[1L]]
  expect_identical(call$tool, "list_fits")
  expect_true(isTRUE(call$return$ok))
  # no path of this machine is in what would have been sent
  written <- paste(readLines(records[[1L]], warn = FALSE), collapse = "\n")
  expect_false(grepl(normalizePath(session), written, fixed = TRUE))
  expect_false(grepl(normalizePath(PIPELINE_HOME), written, fixed = TRUE))
})

test_that("the entry for an MCP client starts the server of this session", {
  skip_if(!nzchar(Sys.which("python3")), "no python3 on this machine")
  session <- tempfile("chat-session-")
  out <- suppressWarnings(system2(file.path(PIPELINE_HOME, "bin", "flare-chat"),
                                  c("--session", shQuote(session), "--mcp-config", "--long-tasks", "script"),
                                  stdout = TRUE, stderr = TRUE))
  entry <- jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = FALSE)$mcpServers$flare
  expect_identical(basename(entry$command), "flare-tools")
  expect_true(file.exists(entry$command))
  expect_identical(unlist(entry$args), c("serve", "--session", session, "--long-tasks", "script"))
  # printing the entry makes nothing
  expect_false(dir.exists(session))
})
