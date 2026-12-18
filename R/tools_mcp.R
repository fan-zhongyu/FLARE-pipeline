# The tool layer as a local MCP server (Model Context Protocol, stdio
# transport): one JSON-RPC message per line on standard input, one reply per
# line on standard output. This is the wrapping for a user who runs the
# agent themselves; the website backend calls call_tool() directly. Both see
# the same tool names, arguments and returns.
#
# Only what a tool server needs is implemented: initialize, ping, tools/list
# and tools/call. Nothing but replies may be written to standard output, so
# whatever a tool prints is captured and dropped here (flare-run's own output
# is already kept in the log of the run).

MCP_VERSIONS <- c("2025-06-18", "2025-03-26", "2024-11-05")

mcp_json <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, force = TRUE))
}

# The reply to one message as a line of JSON, or NULL when the message is a
# notification and gets none.
mcp_handle <- function(session, line, tools = pipeline_tools(), home = session$home) {
  reply <- function(id, result = NULL, error = NULL) {
    out <- list(jsonrpc = "2.0", id = id)
    if (is.null(error)) out$result <- result else out$error <- error
    mcp_json(out)
  }
  message <- tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(message) || !is.list(message) || !is_string(message$method)) {
    return(reply(NULL, error = list(code = -32700L, message = "Not a JSON-RPC request.")))
  }
  id <- message$id
  method <- message$method
  if (is.null(id)) return(NULL)   # a notification, such as notifications/initialized
  if (method == "initialize") {
    asked <- message$params$protocolVersion
    version <- if (is_string(asked) && asked %in% MCP_VERSIONS) asked else MCP_VERSIONS[[1L]]
    return(reply(id, list(
      protocolVersion = version,
      capabilities = list(tools = structure(list(), names = character())),
      serverInfo = list(name = "flare-tools", version = pipeline_version(home)),
      instructions = paste(
        "Tools of the FLARE pipeline. Every number you report must come from a return of these tools,",
        "with the table it came from. When a tool returns a question, put it to the user; do not answer it yourself."))))
  }
  if (method == "ping") return(reply(id, structure(list(), names = character())))
  if (method == "tools/list") return(reply(id, list(tools = tool_definitions(tools))))
  if (method == "tools/call") {
    name <- message$params$name
    if (!is_string(name) || !name %in% names(tools)) {
      return(reply(id, error = list(code = -32602L, message = paste0("Unknown tool: ", format(name)))))
    }
    envelope <- NULL
    utils::capture.output(envelope <- call_tool(session, name, message$params$arguments, tools))
    return(reply(id, list(content = list(list(type = "text", text = tool_json(envelope))),
                          structuredContent = envelope, isError = !isTRUE(envelope$ok))))
  }
  reply(id, error = list(code = -32601L, message = paste0("Method not found: ", method)))
}

serve_mcp <- function(session, input = file("stdin", open = "r"), output = stdout()) {
  tools <- pipeline_tools()
  repeat {
    line <- readLines(input, n = 1L, warn = FALSE)
    if (!length(line)) break
    if (!nzchar(trimws(line))) next
    answer <- mcp_handle(session, line, tools)
    if (!is.null(answer)) {
      writeLines(answer, output)
      flush(output)
    }
  }
  invisible(NULL)
}
