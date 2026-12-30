# What a server that only reads needs: Rscript read_only_needs.R <pipeline> [<atlas>]
#
# run_checks.sh starts this with an empty environment: no library that holds
# FLARE, no LD score regression, no PLINK 2, no reference data. It calls the
# three tools of such a server the way the server does (every table of every
# fit of the atlas, the catalogue with and without arguments), reads every
# prompt and every resource, and prints which R packages were loaded by the
# end. Its exit status is 0 when every call returned without an error and
# FLARE was neither loaded nor to be found.
arguments <- commandArgs(trailingOnly = TRUE)
home <- normalizePath(arguments[[1L]])
atlas <- if (length(arguments) > 1L) normalizePath(arguments[[2L]]) else NULL
source(file.path(home, "R", "load.R"))
load_pipeline(home)

session <- open_session(file.path(tempfile("read-only-needs-"), "session"), home, atlas = atlas)
tools <- served_tools(TRUE)
failed <- 0L
report <- function(what, ok, more = "") {
  if (!ok) failed <<- failed + 1L
  cat(if (ok) "ok   " else "FAIL ", what, if (nzchar(more)) paste0("  [", more, "]"), "\n", sep = "")
}
ask <- function(method, params = NULL) {
  message <- list(jsonrpc = "2.0", id = 1L, method = method)
  if (!is.null(params)) message$params <- params
  jsonlite::fromJSON(mcp_handle(session, mcp_json(message), tools), simplifyVector = FALSE)
}

cat("settings of the environment that name the pipeline's programs and data:\n")
for (name in c("FLARE_RUN_RLIB", "FLARE_RUN_PROJECT_RLIB", "FLARE_RUN_LDSC_HOME", "FLARE_RUN_LDSC_PYTHON",
               "FLARE_RUN_PLINK2", "FLARE_RUN_REFERENCE")) {
  cat("  ", name, ": ", if (nzchar(Sys.getenv(name))) "set" else "not set", "\n", sep = "")
}
cat("\n")

fits <- call_tool(session, "list_fits", list(), tools)
report("list_fits", isTRUE(fits$ok), paste(length(fits$fits), "fit(s)"))
tables <- pipeline_tools()$get_table$input$properties$table$enum
for (fit in fits$fits) {
  for (table in tables) {
    got <- call_tool(session, "get_table", list(fit = fit$fit, table = table, limit = 5L), tools)
    report(paste0("get_table ", fit$fit, " ", table), isTRUE(got$ok),
           if (isTRUE(got$ok)) paste(got$rows_matching %||% 1L, "row(s) in all") else got$error$code)
  }
}
all_rows <- call_tool(session, "search_catalogue", list(), tools)
report("search_catalogue without arguments", isTRUE(all_rows$ok))
found <- call_tool(session, "search_catalogue", list(text = "cholesterol", ancestry = "EAS", limit = 3L), tools)
report("search_catalogue for a word", isTRUE(found$ok) && length(found$rows) > 0L, paste(length(found$rows), "row(s)"))
ids <- lapply(found$rows, function(row) row$id)
by_id <- call_tool(session, "search_catalogue", list(ids = ids), tools)
report("search_catalogue by id", isTRUE(by_id$ok) && length(by_id$rows) == length(ids))
for (prompt in ask("prompts/list")$result$prompts) {
  got <- ask("prompts/get", list(name = prompt$name))
  report(paste0("prompt ", prompt$name), is.null(got$error) && length(got$result$messages) >= 2L,
         paste(length(got$result$messages), "message(s)"))
}
for (resource in ask("resources/list")$result$resources) {
  got <- ask("resources/read", list(uri = resource$uri))
  report(paste0("resource ", resource$uri), is.null(got$error) && nchar(got$result$contents[[1L]]$text) > 0L)
}
refused <- ask("tools/call", list(name = "fit", arguments = list(run = "x")))
report("a call of fit is refused", identical(refused$error$code, -32602L))

loaded <- sort(loadedNamespaces())
base <- c("base", "compiler", "datasets", "graphics", "grDevices", "grid", "methods", "parallel", "splines",
          "stats", "stats4", "tcltk", "tools", "utils")
cat("\nR ", as.character(getRversion()), "; packages loaded by the end, apart from those that come with R:\n", sep = "")
for (package in setdiff(loaded, base)) cat("  ", package, " ", as.character(utils::packageVersion(package)), "\n", sep = "")
report("FLARE was not loaded", !"FLARE" %in% loaded)
report("FLARE is not to be found in this environment", !requireNamespace("FLARE", quietly = TRUE))
unlink(dirname(session$dir), recursive = TRUE)
cat(sprintf("\nREAD_ONLY_NEEDS %d failed\n", failed))
quit(save = "no", status = if (failed > 0L) 1L else 0L)
