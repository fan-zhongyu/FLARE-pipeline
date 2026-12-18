# Shared helpers: checksums, deterministic table and JSON writers, messages,
# and the two conditions a stage uses to end early.
#
# Reproducibility rests on this file. The run specification promises that two
# runs of the same specification in the same environment give tables with
# identical checksums, so every table goes through write_tsv() or
# write_json(): fixed row order (the caller's), numbers at six significant
# digits, no timestamps, no absolute paths.

`%||%` <- function(a, b) if (is.null(a)) b else a

now_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Checksums ---------------------------------------------------------------------

sha256_file <- function(path) {
  if (!file.exists(path)) stop("Cannot checksum a missing file: ", path)
  digest::digest(file = path, algo = "sha256")
}

sha256_text <- function(text) {
  digest::digest(paste(text, collapse = "\n"), algo = "sha256", serialize = FALSE)
}

# Numbers -----------------------------------------------------------------------

# Six significant digits, written the same way whatever R's `digits` and
# `scipen` options are. Whole numbers stored as integers are not touched here;
# the writer sends them through format_integer() so that a base-pair position
# is never rounded. Files that carry estimates from one stage to the next are
# written with 17 digits instead, which gives back the same number when read.
format_number <- function(x, digits = 6L) {
  out <- formatC(x, digits = digits, format = "g", flag = "")
  out <- trimws(out)
  out[is.na(x)] <- "NA"
  out[!is.na(x) & x == 0] <- "0"   # formatC can give "-0"
  out
}

format_integer <- function(x) {
  out <- format(x, scientific = FALSE, trim = TRUE)
  out[is.na(x)] <- "NA"
  out
}

format_column <- function(x, digits = 6L) {
  if (is.factor(x)) x <- as.character(x)
  if (is.logical(x)) {
    out <- ifelse(x, "TRUE", "FALSE")
    out[is.na(x)] <- "NA"
    return(out)
  }
  if (is.integer(x)) return(format_integer(x))
  if (is.numeric(x)) return(format_number(x, digits))
  out <- as.character(x)
  out[is.na(out)] <- "NA"
  # A tab or a line break inside a field would break the table.
  gsub("[\t\r\n]+", " ", out)
}

# Tables ------------------------------------------------------------------------

# Tab-separated, with a header, "\n" line ends, UTF-8. A path ending in .gz is
# compressed; the gzip stream written by R carries no timestamp, so the
# compressed file is reproducible as well.
write_tsv <- function(table, path, digits = 6L) {
  table <- as.data.frame(table, stringsAsFactors = FALSE, check.names = FALSE)
  columns <- lapply(table, format_column, digits = digits)
  lines <- if (nrow(table)) do.call(paste, c(columns, sep = "\t")) else character()
  lines <- c(paste(names(table), collapse = "\t"), lines)
  con <- if (grepl("\\.gz$", path)) gzfile(path, open = "wb") else file(path, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
  invisible(path)
}

read_tsv <- function(path, ...) {
  utils::read.delim(path, header = TRUE, sep = "\t", quote = "", comment.char = "",
                    stringsAsFactors = FALSE, check.names = FALSE,
                    na.strings = "NA", ...)
}

# A matrix as a table with the row names in a first column.
matrix_table <- function(x, id_name) {
  out <- data.frame(id = rownames(x), as.data.frame(x, check.names = FALSE),
                    stringsAsFactors = FALSE, check.names = FALSE)
  names(out)[[1L]] <- id_name
  rownames(out) <- NULL
  out
}

# JSON --------------------------------------------------------------------------

# Numbers at six significant digits, as in the tables. Length-one vectors
# become scalars; wrap a value in I() to keep it an array.
write_json <- function(x, path) {
  text <- jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, digits = I(6),
                           null = "null", na = "null", force = TRUE)
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(as.character(text)), con, sep = "\n", useBytes = TRUE)
  invisible(path)
}

read_json <- function(path) {
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

# Canonical text of a list of parameters, for cache keys. Names are sorted at
# every level so that the key does not depend on the order in which a list
# was built; numbers keep 15 digits so that 0.2 and 0.20000001 differ.
canonical_json <- function(x) {
  sort_names <- function(v) {
    if (!is.list(v)) return(v)
    if (!is.null(names(v))) v <- v[order(names(v), method = "radix")]
    lapply(v, sort_names)
  }
  as.character(jsonlite::toJSON(sort_names(x), auto_unbox = TRUE, digits = 15,
                                null = "null", na = "null", force = TRUE))
}

# Messages ----------------------------------------------------------------------

# Every message a stage leaves has the same four parts. The tool layer and the
# website read these records from stage.json; nothing downstream parses logs.
message_record <- function(level = c("info", "warning", "error"), code, text,
                           data = NULL) {
  level <- match.arg(level)
  stopifnot(is.character(code), length(code) == 1L, nzchar(code),
            is.character(text), length(text) == 1L)
  list(level = level, code = code, text = text, data = data %||% structure(list(), names = character()))
}

# Ending a stage early ----------------------------------------------------------

# A stage that cannot go on raises one of two conditions. A failure ends the
# run with exit code 3. A question ends it with exit code 2 and is written to
# questions.json; the stage runs again once the answer is in the run
# specification.
stage_failure <- function(code, text, data = NULL, diagnostics = character()) {
  stop(structure(
    class = c("flare_stage_failure", "error", "condition"),
    list(message = text, call = NULL, code = code, data = data,
         diagnostics = diagnostics)
  ))
}

question_record <- function(code, text, options, subject = NULL, data = NULL) {
  stopifnot(is.character(code), length(code) == 1L, nzchar(code))
  list(code = code, subject = subject, text = text, options = as.list(options),
       data = data %||% structure(list(), names = character()))
}

stage_question <- function(questions) {
  # One record or a list of records.
  if (!is.null(questions$code)) questions <- list(questions)
  stop(structure(
    class = c("flare_stage_question", "error", "condition"),
    list(message = paste0("The pipeline needs an answer: ",
                          paste(vapply(questions, function(q) q$code, ""), collapse = ", ")),
         call = NULL, questions = questions)
  ))
}

# Files -------------------------------------------------------------------------

remove_path <- function(path) {
  if (dir.exists(path) || file.exists(path)) unlink(path, recursive = TRUE, force = TRUE)
  invisible(NULL)
}

ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(path)) stop("Cannot create directory: ", path)
  invisible(path)
}

# A path written in the run specification is taken relative to the directory
# of the specification file unless it is absolute.
resolve_path <- function(path, base) {
  if (is.null(path) || !nzchar(path)) return(path)
  if (grepl("^(/|~)", path)) return(path.expand(path))
  file.path(base, path)
}
