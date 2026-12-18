# Stopping to ask, and taking the answer.
#
# The pipeline does not guess. A stage that cannot decide something raises a
# question; the run ends with exit code 2 and a questions.json in the run
# directory. The answer goes into the `answers` section of the run
# specification, keyed by the question code (and by the subject when the
# question is about one trait or file), and the run is started again. Stages
# that had finished are read from the cache. The website form, the agent and
# a user at the command line all go through this one mechanism.

write_questions <- function(run, stage, questions) {
  write_json(list(
    run = run$spec$run$name,
    stage = stage,
    questions = questions,
    how_to_answer = paste0(
      "Write each answer under `answers` in the run specification, keyed by the ",
      "question code, or by code and then subject when the question names a ",
      "subject. Then run the same command again; finished stages are read from ",
      "the cache.")
  ), file.path(run$workdir, "questions.json"))
}

# The answer to a question, or NULL when it has not been given.
spec_answer <- function(spec, code, subject = NULL) {
  answer <- spec$answers[[code]]
  if (is.null(answer) || is.null(subject)) return(answer)
  if (is.list(answer)) answer[[subject]] else NULL
}

# Write an answer into the run specification file.
#
# Only the `answers` section of the file is rewritten. The rest of the text,
# including the comments a user keeps next to the thresholds, is left as it
# is, because the specification is also the record of the run. Comments
# inside the answers section itself are not kept: the section is written by
# the pipeline.
record_answer <- function(spec_file, code, value, subject = NULL) {
  stopifnot(is_string(code), is.null(subject) || is_string(subject))
  raw <- read_yaml_file(spec_file)
  answers <- raw$answers %||% structure(list(), names = character())
  if (!is.list(answers)) stop("The `answers` section of ", spec_file, " is not a mapping.")
  if (is.null(subject)) {
    answers[[code]] <- value
  } else {
    current <- answers[[code]]
    if (!is.list(current)) current <- structure(list(), names = character())
    current[[subject]] <- value
    answers[[code]] <- current
  }
  block <- strsplit(sub("\n$", "", to_yaml(list(answers = answers))), "\n", fixed = TRUE)[[1L]]

  lines <- readLines(spec_file, warn = FALSE, encoding = "UTF-8")
  start <- grep("^answers[ \t]*:", lines)
  if (length(start) > 1L) stop("More than one `answers` section in ", spec_file, ".")
  if (!length(start)) {
    lines <- c(lines, block)
  } else {
    # The section runs to the next line that starts a top-level key.
    later <- which(seq_along(lines) > start & grepl("^[^ \t#-]", lines))
    end <- if (length(later)) later[[1L]] - 1L else length(lines)
    # Unindented comments and blank lines at the end of the section belong to
    # whatever follows it.
    while (end > start && grepl("^(#.*|[ \t]*)$", lines[[end]])) end <- end - 1L
    lines <- c(lines[seq_len(start - 1L)], block,
               if (end < length(lines)) lines[(end + 1L):length(lines)] else character())
  }
  con <- file(spec_file, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
  invisible(answers)
}
