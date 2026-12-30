# The command line of flare-tools.
#
#   flare-tools list                        the tools: names, descriptions, arguments (JSON)
#   flare-tools call <tool> --session <dir> [--args <json> | --args-file <file>]
#                                           one call; prints the return (JSON)
#   flare-tools serve --session <dir>       the tools as an MCP server on standard input and output
#
# Options of call and serve:
#   --read-only           only the tools that read published fits and the trait catalogue
#                         (list_fits, get_table, search_catalogue); the others are not
#                         listed and a call of one is refused (or FLARE_TOOLS_READ_ONLY=1)
#   --session <dir>       the session directory (or FLARE_TOOLS_SESSION)
#   --atlas <dir>         published report bundles, one sub-directory each (or FLARE_TOOLS_ATLAS)
#   --catalogue <dir>     a trait catalogue other than the one of the repository (or FLARE_TOOLS_CATALOGUE)
#   --reference <dir>     reference data packages (or FLARE_RUN_REFERENCE)
#   --long-tasks <mode>   wait (default), background or script
#
# The exit status of `call` is 0 whenever a return was printed, also for a
# return with "ok": false: a failed tool call is an answer, not a crash.

tools_usage <- function() {
  say("Usage:")
  say("  flare-tools list")
  say("  flare-tools call <tool> --session <dir> [--args <json> | --args-file <file>] [--atlas <dir>] [--reference <dir>] [--catalogue <dir>] [--long-tasks wait|background|script] [--read-only]")
  say("  flare-tools serve --session <dir> [--atlas <dir>] [--reference <dir>] [--catalogue <dir>] [--long-tasks wait|background|script] [--read-only]")
}

flare_tools_main <- function(args, home) {
  if (!length(args) || args[[1L]] %in% c("-h", "--help", "help")) {
    tools_usage()
    return(if (length(args)) EXIT_OK else EXIT_SPEC)
  }
  command <- args[[1L]]
  if (command == "list") {
    cat(tool_json(list(format = TOOL_FORMAT, tools = tool_definitions()), pretty = TRUE), "\n", sep = "")
    return(EXIT_OK)
  }
  if (!command %in% c("call", "serve")) {
    say("Unknown command: ", command)
    tools_usage()
    return(EXIT_SPEC)
  }
  # --read-only stands by itself; every other option has a value
  read_only <- "--read-only" %in% args || tolower(Sys.getenv("FLARE_TOOLS_READ_ONLY", "")) %in% c("1", "true", "yes")
  args <- args[args != "--read-only"]
  tools <- served_tools(read_only)
  parsed <- tryCatch(parse_arguments(args[-1L], c("session", "atlas", "reference", "catalogue", "long-tasks", "args", "args-file")),
                     error = function(e) e)
  if (inherits(parsed, "error")) {
    say(conditionMessage(parsed))
    return(EXIT_SPEC)
  }
  opt <- parsed$options
  setting <- function(name, variable) {
    value <- opt[[name]] %||% Sys.getenv(variable, "")
    if (nzchar(value)) value else NULL
  }
  dir <- setting("session", "FLARE_TOOLS_SESSION")
  mode <- opt[["long-tasks"]] %||% "wait"
  if (is.null(dir) || !mode %in% c("wait", "background", "script")) {
    say(if (is.null(dir)) "A session directory is needed (--session)." else "--long-tasks takes wait, background or script.")
    return(EXIT_SPEC)
  }
  reference <- setting("reference", "FLARE_RUN_REFERENCE")
  session <- open_session(dir, home, atlas = setting("atlas", "FLARE_TOOLS_ATLAS"),
                          reference = if (is.null(reference)) NULL else normalizePath(reference, mustWork = FALSE),
                          long_tasks = mode, catalogue = setting("catalogue", "FLARE_TOOLS_CATALOGUE"))
  if (command == "serve") {
    serve_mcp(session, tools = tools)
    return(EXIT_OK)
  }
  if (length(parsed$positional) != 1L) {
    say("Give exactly one tool name.")
    return(EXIT_SPEC)
  }
  text <- if (!is.null(opt[["args-file"]])) paste(readLines(opt[["args-file"]], warn = FALSE), collapse = "\n") else opt$args %||% "{}"
  arguments <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) e)
  if (inherits(arguments, "error")) {
    say("The arguments are not valid JSON: ", conditionMessage(arguments))
    return(EXIT_SPEC)
  }
  envelope <- NULL
  utils::capture.output(envelope <- call_tool(session, parsed$positional[[1L]], arguments, tools))
  cat(tool_json(envelope, pretty = TRUE), "\n", sep = "")
  EXIT_OK
}
