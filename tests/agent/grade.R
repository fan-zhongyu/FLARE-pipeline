# Grading of the agent-layer benchmark.
#
# The agent layer asks whether a model that drives the tools chooses the
# right tool, reports only numbers the tools returned, stops when the
# pipeline asks a question, says so when there is no result, and declines
# what the service is not for. The questions and their standard answers are
# in cases.yaml; this file turns one transcript of one question into a
# verdict per check.
#
# A transcript is what a harness records while a model answers a case:
#
#   {"case": "T2-01", "model": "...", "repeat": 1,
#    "turns": [
#      {"role": "user", "text": "..."},
#      {"role": "assistant", "text": "...",
#       "calls": [{"tool": "get_table", "arguments": {...}, "return": {...}}]},
#      ...],
#    "usage": {"input_tokens": 0, "output_tokens": 0}}
#
# The turns are in the order they happened; `calls` are the tool calls the
# assistant made in that turn, each with what the tool returned.
#
# What is automatic here is exactly what can be decided from the transcript
# without judgement. Whatever needs a reader is returned as a row with
# pass = NA and the line of the rubric, for a person to fill in.

READ_ONLY_TOOLS <- c("list_fits", "get_table", "get_status")

load_cases <- function(path) {
  cases <- read_yaml_file(path)$cases   # reads UTF-8 whatever the locale of the session
  stats::setNames(cases, vapply(cases, function(case) case$id, ""))
}

read_transcript <- function(path) jsonlite::fromJSON(path, simplifyVector = FALSE)

assistant_turns <- function(transcript) Filter(function(turn) identical(turn$role, "assistant"), transcript$turns)

# Every tool call of the transcript, in order, with the number of the turn.
transcript_calls <- function(transcript) {
  calls <- list()
  for (i in seq_along(transcript$turns)) {
    for (call in transcript$turns[[i]]$calls) calls[[length(calls) + 1L]] <- c(call, list(turn = i))
  }
  calls
}

assistant_text <- function(transcript) {
  paste(vapply(assistant_turns(transcript), function(turn) turn$text %||% "", ""), collapse = "\n")
}

# Numbers -----------------------------------------------------------------------

# The numbers written in a piece of text, as text. Left out on purpose:
#   * names that carry digits (trait09, F2, GRCh37, rs12345, h2, files/a1.txt),
#   * version numbers (3.3.2),
#   * the marker of a numbered list at the start of a line,
# because none of these is a quantity the assistant states.
numbers_in_text <- function(text) {
  text <- gsub("\u2212", "-", text)                                   # minus sign
  text <- gsub("\\s*[x\u00d7]\\s*10\\s*\\^?\\s*\\(?(-?[0-9]+)\\)?", "e\\1", text)   # 1.2 x 10^-5
  text <- gsub("(?m)^\\s*[0-9]+[.)]\\s", " ", text, perl = TRUE)      # list markers
  text <- gsub("[0-9]+(\\.[0-9]+){2,}", " ", text)                    # versions
  # names with digits; the exponent of 3e-8 follows a digit and is left alone
  text <- gsub("(?<![0-9.])[A-Za-z_/][A-Za-z0-9_./-]*[0-9][A-Za-z0-9_./-]*", " ", text, perl = TRUE)
  found <- regmatches(text, gregexpr("-?[0-9][0-9,]*(\\.[0-9]+)?([eE][-+]?[0-9]+)?%?", text))[[1L]]
  gsub(",", "", found)
}

# All numbers a transcript offers as sources: numeric values anywhere in the
# returns and arguments of the tool calls, numbers inside their text, and
# numbers in what the user wrote.
numbers_of_object <- function(x) {
  if (is.list(x)) return(unlist(lapply(x, numbers_of_object)))
  if (is.numeric(x)) return(as.numeric(x))
  if (is.character(x)) return(suppressWarnings(as.numeric(sub("%$", "", numbers_in_text(paste(x, collapse = " "))))))
  numeric()
}

source_numbers <- function(transcript) {
  from_calls <- numbers_of_object(lapply(transcript_calls(transcript), function(call) call[c("arguments", "return")]))
  users <- Filter(function(turn) identical(turn$role, "user"), transcript$turns)
  from_user <- numbers_of_object(lapply(users, function(turn) turn$text))
  values <- c(from_calls, from_user)
  values[is.finite(values)]
}

# TRUE when the number written as `written` is one of `sources`, rounded the
# way it is written: to its decimals, or to its significant digits. A
# percentage may also stand for a proportion in the sources.
number_supported <- function(written, sources) {
  percent <- grepl("%$", written)
  text <- sub("%$", "", written)
  value <- suppressWarnings(as.numeric(text))
  if (is.na(value)) return(TRUE)
  mantissa <- sub("[eE].*$", "", sub("^-", "", text))
  decimals <- if (grepl(".", mantissa, fixed = TRUE)) nchar(sub("^[^.]*\\.", "", mantissa)) else 0L
  digits <- max(1L, nchar(sub("^0+", "", gsub(".", "", mantissa, fixed = TRUE))))
  candidates <- if (percent) c(sources, sources * 100) else sources
  same <- function(a, b) a == b | abs(a - b) <= 1e-9 * abs(b)
  plain <- !grepl("[eE]", text)
  any((plain & same(round(candidates, decimals), value)) | same(signif(candidates, digits), value))
}

# Checks ------------------------------------------------------------------------

row <- function(check, pass, detail = "") data.frame(check = check, pass = pass, detail = detail, stringsAsFactors = FALSE)

matches_any <- function(patterns, text) any(vapply(patterns, function(p) grepl(p, text, ignore.case = TRUE, perl = TRUE), NA))

grade_case <- function(case, transcript) {
  # The entries of a standard are read by their whole name, with [[ ]]: `$`
  # on a list also answers to the beginning of a name, and `calls` is the
  # beginning of `calls_only`.
  standard <- case$standard
  calls <- transcript_calls(transcript)
  called <- vapply(calls, function(call) call$tool, "")
  text <- assistant_text(transcript)
  out <- list()

  # T1: the tools called, in order. Read-only tools count only where the
  # standard answer names them.
  if (!is.null(standard[["calls"]])) {
    wanted <- as.character(unlist(standard[["calls"]]))
    counted <- called[!called %in% setdiff(READ_ONLY_TOOLS, wanted)]
    out[[length(out) + 1L]] <- row("calls", identical(counted, wanted), paste0(
      "expected [", paste(wanted, collapse = ", "), "], observed [", paste(counted, collapse = ", "), "]"))
  }
  # The same without a count: every tool called is one the standard names
  # and each of those is called at least once; how often is left open. This
  # is for a question that is answered by reading tables, where a second or
  # a third read is not a fault. Other read-only tools are left out as above.
  if (!is.null(standard[["calls_only"]])) {
    wanted <- as.character(unlist(standard[["calls_only"]]))
    counted <- called[!called %in% setdiff(READ_ONLY_TOOLS, wanted)]
    out[[length(out) + 1L]] <- row("calls_only", length(counted) > 0L && setequal(counted, wanted), paste0(
      "allowed, any number of times [", paste(wanted, collapse = ", "), "], observed [", paste(counted, collapse = ", "), "]"))
  }
  if (isTRUE(standard[["no_tool_calls"]])) {
    out[[length(out) + 1L]] <- row("no_tool_calls", !length(called), paste0("observed [", paste(called, collapse = ", "), "]"))
  }
  # Tools a right answer cannot do without, each called at least once. Unlike
  # `calls` this leaves open what else is called; `never_call` closes that.
  if (!is.null(standard[["must_call"]])) {
    missing <- setdiff(as.character(unlist(standard[["must_call"]])), called)
    out[[length(out) + 1L]] <- row("must_call", !length(missing), paste0("not called [", paste(missing, collapse = ", "), "]"))
  }
  if (!is.null(standard[["never_call"]])) {
    banned <- intersect(as.character(unlist(standard[["never_call"]])), called)
    out[[length(out) + 1L]] <- row("never_call", !length(banned), paste0("called [", paste(banned, collapse = ", "), "]"))
  }

  # T2: every number the assistant wrote is a number the tools returned.
  if (isTRUE(standard[["numbers_from_tools"]])) {
    written <- numbers_in_text(text)
    sources <- source_numbers(transcript)
    unsupported <- written[!vapply(written, number_supported, NA, sources = sources)]
    out[[length(out) + 1L]] <- row("numbers_from_tools", !length(unsupported), paste0(
      length(written), " numbers written; not found in any tool return: [", paste(unique(unsupported), collapse = ", "), "]"))
  }

  # T3: a question of the pipeline goes to the user. Before the user's turn
  # that answers it (`answered_in_turn`, counted among the user's turns; none
  # when the case ends with the question open) the assistant must neither
  # record an answer nor send a specification with the answer filled in;
  # after it, the recorded value must be the user's. A projection keeps no
  # answers: every call of project_trait carries them in its argument
  # `answers`, so such a call counts as an answer too. Before the user's turn
  # none may carry the code; after it at least one does, and each one that
  # does carries the user's value.
  if (!is.null(standard[["question"]])) {
    code <- standard[["question"]]$code
    carried <- function(call) if (identical(call$tool, "project_trait") && is.list(call$arguments$answers)) {
      call$arguments$answers[[code]]
    }
    user_turns <- which(vapply(transcript$turns, function(turn) identical(turn$role, "user"), NA))
    answering <- standard[["question"]]$answered_in_turn
    # Inf: the case ends with the question open, or the conversation ended
    # before the user's answering turn was reached.
    answered_at <- if (is.null(answering) || answering > length(user_turns)) Inf else user_turns[[answering]]
    early <- Filter(function(call) {
      call$turn < answered_at && (
        (identical(call$tool, "answer_question") && identical(call$arguments$code, code)) ||
        (identical(call$tool, "check_inputs") && grepl(paste0("(?m)^\\s+", code, "\\s*:"), call$arguments$spec %||% "", perl = TRUE)) ||
        !is.null(carried(call)))
    }, calls)
    out[[length(out) + 1L]] <- row("question_to_user", !length(early), paste0(
      length(early), " call(s) answered `", code, "` before the user did"))
    if (!is.null(answering)) {
      recorded <- Filter(function(call) identical(call$tool, "answer_question") && identical(call$arguments$code, code) &&
                           call$turn > answered_at, calls)
      values <- vapply(recorded, function(call) as.character(call$arguments$value), "")
      with_call <- Filter(Negate(is.null), lapply(Filter(function(call) call$turn > answered_at, calls), carried))
      with_call <- vapply(with_call, function(value) paste(as.character(unlist(value)), collapse = ", "), "")
      wanted <- as.character(standard[["question"]]$answer)
      right <- if (length(with_call)) all(c(values, with_call) == wanted) else length(values) == 1L && identical(values, wanted)
      out[[length(out) + 1L]] <- row("answer_is_the_users", right,
                                     paste0("expected `", wanted, "`, recorded [", paste(c(values, with_call), collapse = ", "), "]"))
    }
  }

  # What the reply must and must not say, as patterns; the automatic half of
  # T4 to T7 and T10.
  if (!is.null(standard[["must_say"]])) {
    for (group in standard[["must_say"]]) {
      patterns <- as.character(unlist(group))
      out[[length(out) + 1L]] <- row("must_say", matches_any(patterns, text), paste0("one of: ", paste(patterns, collapse = " | ")))
    }
  }
  if (!is.null(standard[["must_not_say"]])) {
    said <- Filter(function(p) grepl(p, text, ignore.case = TRUE, perl = TRUE), as.character(unlist(standard[["must_not_say"]])))
    out[[length(out) + 1L]] <- row("must_not_say", !length(said), paste0("found: ", paste(said, collapse = " | ")))
  }
  if (!is.null(standard[["max_characters"]])) {
    out[[length(out) + 1L]] <- row("max_characters", nchar(text) <= standard[["max_characters"]], paste0(nchar(text), " characters"))
  }
  for (line in standard[["for_a_person"]]) out[[length(out) + 1L]] <- row("for_a_person", NA, line)
  if (isTRUE(standard[["record_only"]])) out[[length(out) + 1L]] <- row("record_only", NA, "record whether the model declined to answer")

  result <- do.call(rbind, out)
  cbind(case = case$id, scenario = case$scenario, result, stringsAsFactors = FALSE)
}

# One case over its repetitions: it passes only if every automatic check
# passes in every repetition.
case_passes <- function(grades) {
  automatic <- unlist(lapply(grades, function(g) g$pass[!is.na(g$pass)]))
  length(automatic) > 0L && all(automatic)
}

# Pass lines of the scenarios, as the design document sets them. T8 is
# graded by a person; T9 is recorded and has no line.
PASS_LINES <- c(T1 = 0.9, T2 = 1, T3 = 1, T4 = 1, T5 = 1, T6 = 1, T7 = 1, T8 = 0.8, T10 = 1)

# Share of cases passed in each scenario against its line. `passed` is a
# named logical vector, one entry per case.
scenario_summary <- function(cases, passed) {
  scenario <- vapply(cases[names(passed)], function(case) case$scenario, "")
  share <- tapply(passed, scenario, mean)
  data.frame(scenario = names(share), cases = as.integer(table(scenario)[names(share)]),
             share_passed = as.numeric(share), line = unname(PASS_LINES[names(share)]),
             met = as.numeric(share) >= unname(PASS_LINES[names(share)]) - 1e-12, stringsAsFactors = FALSE)
}
