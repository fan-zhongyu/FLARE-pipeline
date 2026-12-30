# The tool layer as an MCP server (Model Context Protocol, stdio transport):
# one JSON-RPC message per line on standard input, one reply per line on
# standard output. This is the wrapping for a user who runs the agent
# themselves; the website backend calls call_tool() directly. Both see the
# same tool names, arguments and returns.
#
# Implemented: initialize, ping, the tools (tools/list, tools/call), and two
# things that hand out text and files that are already there and compute
# nothing:
#   prompts     the instructions an assistant keeps when it uses the tools,
#               word for word, and the workflows of agent/workflows that can
#               be done with the tools served (agent_texts.R). A workflow is
#               sent after the instructions, as a message of its own.
#   resources   small files a client can show or attach without a tool call:
#               the trait catalogue, and of every fit of the atlas its
#               manifest and its factor table.
# Nothing but replies may be written to standard output, so whatever a tool
# prints is captured and dropped here (flare-run's own output is already kept
# in the log of the run).
#
# `tools` is what is served. A server that only reads is given
# READ_ONLY_SERVER_TOOLS alone: the other tools are then not listed, and a call of
# one of them is refused like a call of a tool that does not exist.

MCP_VERSIONS <- c("2025-06-18", "2025-03-26", "2024-11-05")
MCP_RESOURCE_BYTES <- 1e6    # a larger file is not offered as a resource; get_table reads the tables

mcp_json <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, force = TRUE))
}

mcp_empty <- function() structure(list(), names = character())

# TRUE when the tools served are the three that only read.
mcp_reads_only <- function(tools) !any(setdiff(names(pipeline_tools()), READ_ONLY_SERVER_TOOLS) %in% names(tools))

# The words a server opens with (`instructions` of the reply to initialize).
# A client hands them to its model whether or not the user picks a prompt, so
# a server that only reads says here what it cannot do and where the pipeline
# that can do it is: in a first conversation through such a server the model
# was asked to run an analysis and could not tell the user where to turn.
mcp_opening_words <- function(tools) {
  paste(c(
    "Tools of the FLARE pipeline. Every number you report must come from a return of these tools,",
    "with the table it came from. When a tool returns a question, put it to the user; do not answer it yourself.",
    "The prompt `instructions` holds the full rules.",
    if (mcp_reads_only(tools)) c(
      "This server only reads published analyses and the trait catalogue;",
      "it starts no analysis and reads no file of the user.",
      "To run FLARE on their own data, the user installs the pipeline:", PIPELINE_REPOSITORY)),
    collapse = " ")
}

# Prompts ---------------------------------------------------------------------------

mcp_prompts <- function(tools) {
  workflows <- AGENT_WORKFLOWS[agent_workflows_for(names(tools))]
  c(list(instructions = list(
      title = "Instructions for an assistant that uses the FLARE tools",
      description = paste(
        "The rules an assistant keeps when it runs FLARE and reads its results with these tools:",
        "the text the pipeline's own assistant is given, word for word."))),
    workflows)
}

mcp_prompt_list <- function(tools) {
  prompts <- mcp_prompts(tools)
  unname(lapply(names(prompts), function(name) {
    list(name = name, title = prompts[[name]]$title, description = prompts[[name]]$description)
  }))
}

# The messages of one prompt: the instructions, the note of a server that
# only reads where it is one, and the workflow when one was asked for.
mcp_prompt_messages <- function(home, name, tools) {
  texts <- c(agent_instructions(home),
             if (mcp_reads_only(tools)) agent_read_only_note(home),
             if (name != "instructions") agent_workflow_text(home, name))
  lapply(unname(texts), function(text) list(role = "user", content = list(type = "text", text = text)))
}

# Resources -------------------------------------------------------------------------

# What can be read, by address. Only files that exist, are text and are small
# are listed, and only what is listed is ever read: an address is looked up
# in this list and never turned into a path.
mcp_resources <- function(session) {
  found <- list()
  add <- function(uri, name, title, description, type, path) {
    if (file.exists(path) && !dir.exists(path) && file.size(path) <= MCP_RESOURCE_BYTES) {
      found[[uri]] <<- list(uri = uri, name = name, title = title, description = description,
                            mimeType = type, size = as.integer(file.size(path)), path = path)
    }
  }
  catalogue <- session$catalogue %||% ""
  add("flare://catalogue/traits.tsv", "catalogue/traits.tsv", "Trait catalogue",
      paste("The catalogue of public GWAS summary statistics that search_catalogue looks rows up in:",
            "one row per trait of a public release in one ancestry group."),
      "text/tab-separated-values", file.path(catalogue, "traits.tsv"))
  add("flare://catalogue/sources.json", "catalogue/sources.json", "Sources of the trait catalogue",
      "The releases the catalogue was built from, and when.",
      "application/json", file.path(catalogue, "sources.json"))
  if (!is.null(session$atlas) && dir.exists(session$atlas)) {
    for (fit in sort(list.files(session$atlas))) {
      report <- file.path(session$atlas, fit)
      if (!grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", fit) || !file.exists(file.path(report, "manifest.json"))) next
      add(paste0("flare://atlas/", fit, "/manifest.json"), paste0("atlas/", fit, "/manifest.json"),
          paste0("Manifest of the fit atlas/", fit),
          "What the report of this fit was made from: inputs, software versions, the settings of the fit, checksums of the tables.",
          "application/json", file.path(report, "manifest.json"))
      add(paste0("flare://atlas/", fit, "/tables/factors.tsv"), paste0("atlas/", fit, "/tables/factors.tsv"),
          paste0("Factor table of the fit atlas/", fit),
          "One row per factor: its top traits, whether it passed the screen, enriched gene sets, its label and what the label rests on.",
          "text/tab-separated-values", file.path(report, "tables", "factors.tsv"))
    }
  }
  found
}

mcp_resource_list <- function(session) {
  unname(lapply(mcp_resources(session), function(r) r[setdiff(names(r), "path")]))
}

# The server -------------------------------------------------------------------------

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
      capabilities = list(tools = mcp_empty(), prompts = mcp_empty(), resources = mcp_empty()),
      serverInfo = list(name = "flare-tools", version = pipeline_version(home)),
      instructions = mcp_opening_words(tools))))
  }
  if (method == "ping") return(reply(id, mcp_empty()))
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
  if (method == "prompts/list") return(reply(id, list(prompts = mcp_prompt_list(tools))))
  if (method == "prompts/get") {
    name <- message$params$name
    prompts <- mcp_prompts(tools)
    if (!is_string(name) || !name %in% names(prompts)) {
      return(reply(id, error = list(code = -32602L, message = paste0("Unknown prompt: ", format(name)))))
    }
    messages <- tryCatch(mcp_prompt_messages(home, name, tools), error = function(e) NULL)
    if (is.null(messages)) {
      return(reply(id, error = list(code = -32603L, message = "The text of this prompt cannot be read.")))
    }
    return(reply(id, list(description = prompts[[name]]$description, messages = messages)))
  }
  if (method == "resources/list") return(reply(id, list(resources = mcp_resource_list(session))))
  if (method == "resources/templates/list") return(reply(id, list(resourceTemplates = list())))
  if (method == "resources/read") {
    uri <- message$params$uri
    found <- if (is_string(uri)) mcp_resources(session)[[uri]] else NULL
    if (is.null(found)) {
      return(reply(id, error = list(code = -32002L, message = "Resource not found.",
                                    data = list(uri = if (is_string(uri)) uri else NULL))))
    }
    text <- tryCatch(read_whole_text(found$path), error = function(e) NULL)
    if (is.null(text)) {
      return(reply(id, error = list(code = -32603L, message = "This resource cannot be read.")))
    }
    return(reply(id, list(contents = list(list(uri = found$uri, mimeType = found$mimeType, text = text)))))
  }
  reply(id, error = list(code = -32601L, message = paste0("Method not found: ", method)))
}

serve_mcp <- function(session, input = file("stdin", open = "r"), output = stdout(), tools = pipeline_tools()) {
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
