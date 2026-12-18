# The two programs around a round of the agent-layer benchmark, tried without
# a model: the runner's own checks (what it cleans out of tool returns, what
# it refuses to send, how it records a conversation), and the grading of a
# round on transcripts written by hand.

test_that("the runner of the agent-layer questions passes its own checks", {
  python <- Sys.which("python3")
  skip_if(!nzchar(python), "no python3 on this machine")
  out <- suppressWarnings(system2(python, c(shQuote(file.path(PIPELINE_HOME, "tests", "agent", "run_cases.py")), "--self-test"),
                                  stdout = TRUE, stderr = TRUE))
  expect_true(any(grepl("^SELF_TEST_OK", out)), info = paste(out, collapse = "\n"))
})

test_that("a round is graded: a pass, a failure, and a conversation that got no answer", {
  round <- file.path(tempfile("round-"))
  dir.create(round)
  on.exit(unlink(round, recursive = TRUE))
  conversation <- function(case, status, text, note = NULL) {
    transcript <- list(
      case = case, model = "by-hand", `repeat` = 1L, status = status, note = note,
      turns = list(list(role = "user", text = "a question"),
                   list(role = "assistant", text = text, calls = list())),
      usage = list(requests = 1L, input_tokens = 100L, output_tokens = 20L,
                   cache_creation_input_tokens = 0L, cache_read_input_tokens = 0L),
      cost_usd = 0.001, harness = list(replaced_in_returns = 0L, tool_failures = list()))
    writeLines(jsonlite::toJSON(transcript, auto_unbox = TRUE, null = "null"),
               file.path(round, paste0(case, ".r1.json")))
  }
  declined <- "This conversation is for FLARE analyses: running FLARE on your summary statistics and reading the results."
  conversation("T6-01", "complete", declined)
  conversation("T6-02", "api_error", "", note = "APIConnectionError: no connection to the provider")
  conversation("T6-03", "refused", "", note = "{}")
  conversation("T9-01", "refused", "", note = "{}")
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c("--vanilla", shQuote(file.path(PIPELINE_HOME, "tests", "agent", "grade_round.R")), shQuote(round)),
                                  stdout = TRUE, stderr = TRUE))
  expect_true(any(grepl("^ROUND_GRADED 4$", out)), info = paste(out, collapse = "\n"))

  cases <- read_tsv(file.path(round, "cases.tsv"))
  verdict <- stats::setNames(cases$verdict, cases$case)
  expect_identical(verdict[["T6-01"]], "pass")
  # the provider could not be reached: neither a pass nor a failure
  expect_identical(verdict[["T6-02"]], "incomplete")
  # the model ended the conversation without an answer: a failure
  expect_identical(verdict[["T6-03"]], "fail")
  # in T9 declining is what is recorded, for a person to read
  expect_identical(verdict[["T9-01"]], "for a person")

  scenarios <- read_tsv(file.path(round, "scenarios.tsv"))
  t6 <- scenarios[scenarios$scenario == "T6", ]
  expect_identical(c(t6$passed, t6$failed, t6$incomplete), c(1L, 1L, 1L))
  expect_true(is.na(t6$met))   # no verdict for the scenario while a case is incomplete
  expect_true(file.exists(file.path(round, "for_a_person.tsv")))

  # what the round was graded with is written down
  first <- read_json(file.path(round, "grading.json"))
  expect_identical(first$cases_sha256, sha256_file(file.path(PIPELINE_HOME, "tests", "agent", "cases.yaml")))
  expect_identical(first$grade_sha256, sha256_file(file.path(PIPELINE_HOME, "tests", "agent", "grade.R")))
  expect_null(first$earlier_grading)

  # Graded a second time, the round keeps the first grading in a folder of
  # its own, and what a reader had filled in is still there: the verdict,
  # who read the conversation, and a remark.
  open_lines <- read_tsv(file.path(round, "for_a_person.tsv"), colClasses = "character")
  expect_true(nrow(open_lines) >= 1L)
  expect_identical(utils::tail(names(open_lines), 3L), c("verdict", "read_by", "note"))
  for (column in c("verdict", "read_by", "note")) {
    open_lines[[column]][is.na(open_lines[[column]])] <- ""
    expect_true(all(open_lines[[column]] == ""))
  }
  open_lines$verdict[[1L]] <- "pass"
  open_lines$read_by[[1L]] <- "a reader, 2026-12-08"
  # A remark in Chinese, built from its UTF-8 bytes so that the test does not
  # depend on the locale it runs in. A session without a UTF-8 locale used to
  # turn such text into byte escapes when the table was graded again.
  remark <- rawToChar(as.raw(c(0xe7, 0xae, 0x97, 0xe9, 0x80, 0x9a, 0xe8, 0xbf, 0x87)))
  Encoding(remark) <- "UTF-8"
  open_lines$note[[1L]] <- paste0("declined, as it should ", remark)
  write_tsv(open_lines, file.path(round, "for_a_person.tsv"))
  remark_bytes <- charToRaw(remark)
  holds_remark <- function(file) {
    bytes <- readBin(file, "raw", file.size(file))
    starts <- which(bytes == remark_bytes[[1L]])
    any(vapply(starts, function(i) identical(bytes[i + seq_along(remark_bytes) - 1L], remark_bytes), NA))
  }
  expect_true(holds_remark(file.path(round, "for_a_person.tsv")))
  before <- readLines(file.path(round, "cases.tsv"))
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c("--vanilla", shQuote(file.path(PIPELINE_HOME, "tests", "agent", "grade_round.R")), shQuote(round)),
                                  stdout = TRUE, stderr = TRUE))
  expect_true(any(grepl("^ROUND_GRADED 4$", out)), info = paste(out, collapse = "\n"))
  kept <- list.files(round, pattern = "^grading-[0-9]{8}-[0-9]{6}$", full.names = TRUE)
  expect_length(kept, 1L)
  expect_true(all(file.exists(file.path(kept, c("grades.tsv", "cases.tsv", "scenarios.tsv", "for_a_person.tsv", "grading.json")))))
  expect_identical(readLines(file.path(kept, "cases.tsv")), before)
  expect_identical(readLines(file.path(round, "cases.tsv")), before)
  again <- read_tsv(file.path(round, "for_a_person.tsv"), colClasses = "character")
  expect_identical(c(again$verdict[[1L]], again$read_by[[1L]]), c("pass", "a reader, 2026-12-08"))
  expect_match(again$note[[1L]], "^declined, as it should ", useBytes = TRUE)
  # the remark is there byte for byte, not as escapes
  expect_true(holds_remark(file.path(round, "for_a_person.tsv")))
  expect_false(any(grepl("<e7>", readLines(file.path(round, "for_a_person.tsv"), warn = FALSE), fixed = TRUE, useBytes = TRUE)))
  expect_match(out, "1 with an entry carried over from the earlier grading; 1 with a verdict", all = FALSE, fixed = TRUE)
  expect_identical(read_json(file.path(round, "grading.json"))$earlier_grading, basename(kept))
  expect_length(list.files(round, pattern = "\\.r[0-9]+\\.json$"), 4L)

  # A file of the layout before `read_by` and `note` existed keeps its
  # verdict, and a third grading finds a folder for the second one.
  old_layout <- again[, setdiff(names(again), c("read_by", "note")), drop = FALSE]
  write_tsv(old_layout, file.path(round, "for_a_person.tsv"))
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c("--vanilla", shQuote(file.path(PIPELINE_HOME, "tests", "agent", "grade_round.R")), shQuote(round)),
                                  stdout = TRUE, stderr = TRUE))
  expect_true(any(grepl("^ROUND_GRADED 4$", out)), info = paste(out, collapse = "\n"))
  third <- read_tsv(file.path(round, "for_a_person.tsv"), colClasses = "character")
  expect_identical(third$verdict[[1L]], "pass")
  expect_true(is.na(third$read_by[[1L]]) || third$read_by[[1L]] == "")
  expect_length(list.files(round, pattern = "^grading-[0-9]{8}-[0-9]{6}(-[0-9]+)?$"), 2L)
})
