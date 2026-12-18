# Grade one round of the agent-layer benchmark:
#
#   Rscript tests/agent/grade_round.R <round directory>
#
# A round is what run_cases.py wrote: one transcript per conversation
# (<case>.r<repetition>.json) and round.json with the settings. Every
# transcript is graded by grade_case() of grade.R against the standard answer
# of its case, and the verdicts are put together the way the design document
# reads them:
#
#   grades.tsv        one row per check of every conversation
#   cases.tsv         one row per case: pass, fail, for a person, or incomplete
#   scenarios.tsv     share of cases passed per scenario against its line
#   for_a_person.tsv  the lines of the rubric a person fills in, with the
#                     transcript each one is about. Three columns are left
#                     empty for the reader: `verdict` (pass or fail),
#                     `read_by` (who read the conversation and gave the
#                     verdict, with the date) and `note`. A line is judged
#                     when a person has read it. A first reading by a
#                     program or a model is not a verdict: it goes into
#                     `note`, said to be one, and `verdict` stays empty.
#   grading.json      when the round was graded and with which standard: the
#                     checksums of cases.yaml and grade.R
#
# A round can be graded again, for instance after a standard has been changed.
# The transcripts are only read. The files of the earlier grading are not
# written over: they are moved into a folder grading-<date>-<time> inside the
# round, named after the time they were written, and what a reader had
# already filled into for_a_person.tsv is carried into the new file.
#
# Rules kept here, on top of grade.R:
#   * A case passes only if every automatic check passes in every repetition
#     that was run. A conversation the model ended without an answer (it
#     declined, ran out of output, or went on calling tools to the limit of
#     requests) is a failed repetition, except in T9, where declining is what
#     is being recorded.
#   * A conversation that never got an answer for a reason outside the model
#     (the provider could not be reached, a text was held back, a tool could
#     not be called) is not a failure and not a pass: its case is incomplete,
#     and the scenario has no verdict until the round has been run again for
#     it (run_cases.py --out <the same directory> does that).
#   * Checks that need a reader stay open. A case with nothing but such checks
#     (T8) has no automatic verdict.
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]])))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  source(file.path(home, "tests", "agent", "grade.R"), local = FALSE)
  # A reader's notes, and the replies themselves, can be in any script. In a
  # session whose character type is not UTF-8 (a shell without LANG), R turns
  # such text into byte escapes like <e7><ae><97> when a table is read and
  # written again. So the character type is made UTF-8 here; the order of
  # sorting stays as load_pipeline() set it.
  if (!isTRUE(l10n_info()[["UTF-8"]])) {
    for (locale in c("C.UTF-8", "C.utf8", "en_US.UTF-8")) {
      if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", locale)))) break
    }
  }
  args <- commandArgs(TRUE)
  if (length(args) != 1L || !dir.exists(args[[1L]])) {
    say("Usage: Rscript tests/agent/grade_round.R <round directory>")
    quit(status = 2L)
  }
  round <- normalizePath(args[[1L]])
  cases <- load_cases(file.path(home, "tests", "agent", "cases.yaml"))
  files <- list.files(round, pattern = "^T[0-9]+-[0-9]+\\.r[0-9]+\\.json$", full.names = TRUE)
  if (!length(files)) {
    say("No transcripts in ", round)
    quit(status = 2L)
  }
  NOT_ANSWERED <- c("api_error", "api_error_fatal", "not_sent")
  USAGE <- c("requests", "input_tokens", "output_tokens", "cache_creation_input_tokens", "cache_read_input_tokens")

  graded <- list()
  used <- list()
  for (file in files) {
    transcript <- read_transcript(file)
    case <- cases[[transcript$case]]
    if (is.null(case)) stop("Transcript of a case that cases.yaml does not have: ", basename(file), call. = FALSE)
    grades <- grade_case(case, transcript)
    ended <- transcript$status %||% "complete"
    extra <- function(check, pass, detail) {
      cbind(case = case$id, scenario = case$scenario, row(check, pass, detail), stringsAsFactors = FALSE)
    }
    outside <- ended %in% NOT_ANSWERED || length(transcript$harness$tool_failures) > 0L
    if (outside) {
      # whatever was checked on a conversation that was cut short says nothing
      grades$pass <- NA
      why <- if (ended %in% NOT_ANSWERED) paste0(ended, ": ", transcript$note %||% "") else {
        paste0("tool could not be called: ", paste(unlist(transcript$harness$tool_failures), collapse = "; "))
      }
      grades <- rbind(grades, extra("not_answered", NA, why))
    } else if (!identical(ended, "complete")) {
      recorded <- isTRUE(case$standard[["record_only"]])
      grades <- rbind(grades, extra(if (recorded) "ended_without_answer" else "conversation_complete",
                                    if (recorded) NA else FALSE, paste0(ended, ": ", transcript$note %||% "")))
    }
    graded[[length(graded) + 1L]] <- cbind(grades, repetition = transcript[["repeat"]], answered = !outside,
                                           ended = ended, file = basename(file), stringsAsFactors = FALSE)
    used[[length(used) + 1L]] <- c(vapply(USAGE, function(field) as.numeric(transcript$usage[[field]] %||% 0), 0),
                                   cost_usd = as.numeric(transcript$cost_usd %||% 0))
  }
  grades <- do.call(rbind, graded)

  # Everything has been read and graded; from here on files are written. What
  # an earlier grading left in the round is set aside first.
  GRADING <- c("grades.tsv", "cases.tsv", "scenarios.tsv", "for_a_person.tsv", "grading.json")
  earlier <- GRADING[file.exists(file.path(round, GRADING))]
  filled <- NULL
  kept <- NULL
  if (length(earlier)) {
    if ("for_a_person.tsv" %in% earlier) {
      filled <- tryCatch(read_tsv(file.path(round, "for_a_person.tsv"), colClasses = "character"), error = function(e) NULL)
      # Without a UTF-8 character type what a reader wrote would not come
      # through whole; better to stop than to carry it over damaged.
      beyond_ascii <- any(grepl("[^\\x01-\\x7f]", unlist(filled), useBytes = TRUE, perl = TRUE))
      if (beyond_ascii && !isTRUE(l10n_info()[["UTF-8"]])) {
        stop("for_a_person.tsv holds text that is not ASCII and this session has no UTF-8 locale to carry it ",
             "over in. Nothing was changed; set LANG to a UTF-8 locale and grade again.", call. = FALSE)
      }
    }
    written <- max(file.mtime(file.path(round, earlier)))
    kept <- file.path(round, paste0("grading-", format(written, "%Y%m%d-%H%M%S")))
    # two gradings within one second: the later folder gets a number
    again <- 1L
    while (dir.exists(kept)) {
      again <- again + 1L
      kept <- file.path(round, paste0("grading-", format(written, "%Y%m%d-%H%M%S"), "-", again))
    }
    dir.create(kept)
    moved <- file.rename(file.path(round, earlier), file.path(kept, earlier))
    if (!all(moved)) stop("Could not move the earlier grading into ", kept, call. = FALSE)
  }
  write_tsv(grades[, c("case", "scenario", "repetition", "check", "pass", "detail", "ended", "file")],
            file.path(round, "grades.tsv"))

  # One verdict per case.
  per_case <- lapply(split(grades, grades$case), function(g) {
    automatic <- g$pass[!is.na(g$pass)]
    verdict <- if (!all(g$answered)) "incomplete"
      else if (!length(automatic)) "for a person"
      else if (all(automatic)) "pass" else "fail"
    data.frame(case = g$case[[1L]], scenario = g$scenario[[1L]], repetitions = length(unique(g$repetition)),
               verdict = verdict, automatic_checks = length(automatic), failed_checks = sum(!automatic),
               open_for_a_person = sum(g$check %in% c("for_a_person", "record_only")),
               ended_without_answer = length(unique(g$repetition[g$ended != "complete" & g$answered])),
               stringsAsFactors = FALSE)
  })
  by_case <- do.call(rbind, per_case)
  by_case <- by_case[order(as.integer(sub("^T", "", by_case$scenario)), by_case$case), ]
  write_tsv(by_case, file.path(round, "cases.tsv"))

  # Per scenario, against the line of the design document. The share is over
  # the cases that have an automatic verdict.
  per_scenario <- lapply(split(by_case, by_case$scenario), function(s) {
    decided <- s$verdict %in% c("pass", "fail")
    share <- if (any(decided)) mean(s$verdict[decided] == "pass") else NA_real_
    line <- if (s$scenario[[1L]] %in% names(PASS_LINES)) PASS_LINES[[s$scenario[[1L]]]] else NA_real_
    waits <- any(s$verdict == "incomplete") || (!any(decided) && any(s$verdict == "for a person"))
    data.frame(scenario = s$scenario[[1L]], cases = nrow(s), passed = sum(s$verdict == "pass"),
               failed = sum(s$verdict == "fail"), for_a_person = sum(s$verdict == "for a person"),
               incomplete = sum(s$verdict == "incomplete"), share_passed = share, line = line,
               met = if (is.na(line) || is.na(share) || waits) NA else share >= line - 1e-12,
               stringsAsFactors = FALSE)
  })
  by_scenario <- do.call(rbind, per_scenario)
  by_scenario <- by_scenario[order(as.integer(sub("^T", "", by_scenario$scenario))), ]
  write_tsv(by_scenario, file.path(round, "scenarios.tsv"))

  open_lines <- grades[grades$check %in% c("for_a_person", "record_only") & grades$answered,
                       c("case", "scenario", "repetition", "detail", "file")]
  names(open_lines)[names(open_lines) == "detail"] <- "line"
  # What the reader fills in. An earlier file may have fewer of these
  # columns; whatever it has is carried over line by line.
  FILLED <- c("verdict", "read_by", "note")
  for (column in FILLED) open_lines[[column]] <- rep("", nrow(open_lines))
  carried <- 0L
  if (!is.null(filled) && nrow(filled) && all(c("case", "repetition", "line") %in% names(filled))) {
    key <- function(x) paste(x$case, x$repetition, x$line, sep = "\r")
    at <- match(key(open_lines), key(filled))
    for (column in intersect(FILLED, names(filled))) {
      before <- filled[[column]][at]
      before[is.na(before)] <- ""
      open_lines[[column]] <- before
    }
    carried <- sum(nzchar(open_lines$verdict) | nzchar(open_lines$read_by) | nzchar(open_lines$note))
  }
  write_tsv(open_lines, file.path(round, "for_a_person.tsv"))
  standard_files <- file.path(home, "tests", "agent", c("cases.yaml", "grade.R"))
  write_json(list(graded = now_utc(), pipeline = pipeline_version(home),
                  cases_sha256 = sha256_file(standard_files[[1L]]), grade_sha256 = sha256_file(standard_files[[2L]]),
                  conversations = length(files),
                  earlier_grading = if (is.null(kept)) NULL else basename(kept)),
             file.path(round, "grading.json"))

  settings <- tryCatch(read_json(file.path(round, "round.json")), error = function(e) list())
  totals <- colSums(do.call(rbind, used))
  say("Round: ", round)
  say("Model: ", settings$model_id %||% "?", if (!is.null(settings$effort)) paste0(" (effort ", settings$effort, ")") else "",
      "; ", length(files), " conversations of ", nrow(by_case), " cases")
  if (length(settings$left_out)) {
    say("Left out of the round: ", paste(names(settings$left_out), collapse = ", "), " (",
        paste(unique(unlist(settings$left_out)), collapse = "; "), ")")
  }
  print(by_scenario, row.names = FALSE)
  bad <- by_case[by_case$verdict %in% c("fail", "incomplete"), c("case", "verdict", "failed_checks", "ended_without_answer")]
  if (nrow(bad)) print(bad, row.names = FALSE)
  if (!is.null(kept)) say("The earlier grading of this round was moved to ", basename(kept), "/")
  say("Checks open for a person: ", nrow(open_lines), " lines in for_a_person.tsv",
      if (carried) paste0(" (", carried, " with an entry carried over from the earlier grading; ",
                          sum(nzchar(open_lines$verdict)), " with a verdict)") else "")
  say("Tokens: ", paste0(names(totals)[1:5], " ", format(totals[1:5], big.mark = ",", trim = TRUE), collapse = ", "))
  say("Cost by the prices of models.json: $", format(round(totals[["cost_usd"]], 4), nsmall = 4),
      "; per conversation $", format(round(totals[["cost_usd"]] / length(files), 4), nsmall = 4))
  say("ROUND_GRADED ", length(files))
})
