# The texts handed out with the tools (the instructions and the workflows),
# the prompts and resources of the MCP server, the server that only reads,
# and the files of the plugin in agent/plugin. Nothing is fitted and no
# client program is started here; tests/plugin has the checks with a client.

mcp_ask <- function(session, ..., tools = pipeline_tools()) {
  out <- mcp_handle(session, mcp_json(list(jsonrpc = "2.0", ...)), tools)
  if (is.null(out)) NULL else jsonlite::fromJSON(out, simplifyVector = FALSE)
}
file_bytes <- function(...) readBin(file.path(...), "raw", file.size(file.path(...)))
text_bytes <- function(text) charToRaw(enc2utf8(text))

# A stand-in atlas: two fits with a manifest and a factor table, one folder
# that is no fit, and one fit whose factor table is too large to hand out.
planted_atlas <- function() {
  atlas <- new_dir()
  for (fit in c("first", "second", "large")) {
    dir.create(file.path(atlas, fit, "tables"), recursive = TRUE)
    write_lines(sprintf('{"run": "%s", "fit": {"K": 2}}', fit), file.path(atlas, fit, "manifest.json"))
    write_lines(c("factor\tpass_screen", "F1\tTRUE", "F2\tFALSE"), file.path(atlas, fit, "tables", "factors.tsv"))
    write_lines("{}", file.path(atlas, fit, "status.json"))
    write_lines(c("panel:", "  ancestry: EUR"), file.path(atlas, fit, "run_spec.yaml"))
    write_lines("{}", file.path(atlas, fit, "tables", "graph_check.json"))
  }
  write_lines(c("factor\tfiller", paste0("F1\t", strrep("x", MCP_RESOURCE_BYTES))),
              file.path(atlas, "large", "tables", "factors.tsv"))
  dir.create(file.path(atlas, "not-a-fit"))
  atlas
}

test_that("the skill of the plugin is the instructions, word for word, and the workflows", {
  home <- PIPELINE_HOME
  skill_file <- file.path(home, "agent", "plugin", "skills", SKILL_NAME, "SKILL.md")
  skill <- read_whole_text(skill_file)
  # the file in the repository is what the texts give now (agent/write_skill.R writes it)
  expect_identical(file_bytes(skill_file), text_bytes(agent_skill_text(home)))
  instructions <- agent_instructions(home)
  expect_identical(text_bytes(instructions), file_bytes(home, "tests", "agent", "instructions.md"))
  expect_true(grepl(instructions, skill, fixed = TRUE))
  place <- regexpr(instructions, skill, fixed = TRUE)[[1]]
  for (name in names(AGENT_WORKFLOWS)) {
    workflow <- agent_workflow_text(home, name)
    expect_identical(text_bytes(workflow), file_bytes(home, "agent", "workflows", AGENT_WORKFLOWS[[name]]$file))
    expect_gt(regexpr(workflow, skill, fixed = TRUE)[[1]], place)   # after the instructions, as it is
  }
  # the head: the name of the skill is the name of its folder, and the description fits the format
  lines <- strsplit(skill, "\n", fixed = TRUE)[[1]]
  expect_identical(lines[1:2], c("---", paste0("name: ", SKILL_NAME)))
  expect_identical(lines[[4]], "---")
  expect_identical(lines[[3]], paste0("description: ", SKILL_DESCRIPTION))
  expect_lte(nchar(SKILL_DESCRIPTION), 1024)
  expect_false(grepl(": ", SKILL_DESCRIPTION, fixed = TRUE))   # one plain line of YAML
  # nothing a client would replace before the text reaches the model
  expect_false(grepl("$", skill, fixed = TRUE))
  expect_false(grepl("!`", skill, fixed = TRUE))
  # every tool a workflow names is a tool, and its text names it
  for (name in names(AGENT_WORKFLOWS)) {
    expect_true(all(AGENT_WORKFLOWS[[name]]$tools %in% names(pipeline_tools())), info = name)
    for (tool_name in setdiff(AGENT_WORKFLOWS[[name]]$tools, "get_table")) {
      expect_true(grepl(paste0("`", tool_name, "`"), agent_workflow_text(home, name), fixed = TRUE), info = tool_name)
    }
  }
})

test_that("the server hands out the instructions and the workflows as prompts", {
  session <- open_session(new_dir(), PIPELINE_HOME)
  instructions <- agent_instructions(PIPELINE_HOME)
  listed <- mcp_ask(session, id = 1, method = "prompts/list")$result$prompts
  expect_identical(vapply(listed, function(p) p$name, ""), c("instructions", names(AGENT_WORKFLOWS)))
  expect_true(all(vapply(listed, function(p) nzchar(p$title) && nzchar(p$description), TRUE)))
  texts <- function(name, ...) {
    got <- mcp_ask(session, id = 2, method = "prompts/get", params = list(name = name), ...)$result
    expect_true(all(vapply(got$messages, function(m) m$role == "user" && m$content$type == "text", TRUE)))
    vapply(got$messages, function(m) m$content$text, "")
  }
  expect_identical(texts("instructions"), instructions)
  for (name in names(AGENT_WORKFLOWS)) {
    expect_identical(texts(name), c(instructions, agent_workflow_text(PIPELINE_HOME, name)))
  }
  expect_identical(mcp_ask(session, id = 3, method = "prompts/get", params = list(name = "none"))$error$code, -32602L)
  expect_identical(mcp_ask(session, id = 4, method = "prompts/get")$error$code, -32602L)

  # a server that only reads: the note, and the one workflow its tools can do
  reading <- served_tools(TRUE)
  listed <- mcp_ask(session, id = 5, method = "prompts/list", tools = reading)$result$prompts
  expect_identical(vapply(listed, function(p) p$name, ""), c("instructions", "explore_published_analysis"))
  note <- agent_read_only_note(PIPELINE_HOME)
  expect_identical(texts("instructions", tools = reading), c(instructions, note))
  expect_identical(texts("explore_published_analysis", tools = reading),
                   c(instructions, note, agent_workflow_text(PIPELINE_HOME, "explore_published_analysis")))
  expect_identical(mcp_ask(session, id = 6, method = "prompts/get", params = list(name = "run_new_analysis"),
                           tools = reading)$error$code, -32602L)
  for (tool_name in READ_ONLY_SERVER_TOOLS) expect_true(grepl(paste0("`", tool_name, "`"), note, fixed = TRUE))
})

test_that("the server hands out the catalogue and, of each fit of the atlas, manifest and factor table", {
  atlas <- planted_atlas()
  session <- open_session(new_dir(), PIPELINE_HOME, atlas = atlas)
  listed <- mcp_ask(session, id = 1, method = "resources/list")$result$resources
  uris <- vapply(listed, function(r) r$uri, "")
  expect_identical(uris, c(
    "flare://catalogue/traits.tsv", "flare://catalogue/sources.json",
    "flare://atlas/first/manifest.json", "flare://atlas/first/tables/factors.tsv",
    "flare://atlas/large/manifest.json",
    "flare://atlas/second/manifest.json", "flare://atlas/second/tables/factors.tsv"))
  expect_false(any(vapply(listed, function(r) "path" %in% names(r), TRUE)))   # no path of this machine is sent
  where <- c(file.path(PIPELINE_HOME, "catalogue", c("traits.tsv", "sources.json")),
             file.path(atlas, "first", c("manifest.json", file.path("tables", "factors.tsv"))),
             file.path(atlas, "large", "manifest.json"),
             file.path(atlas, "second", c("manifest.json", file.path("tables", "factors.tsv"))))
  for (i in seq_along(listed)) {
    got <- mcp_ask(session, id = 2, method = "resources/read", params = list(uri = uris[[i]]))$result$contents
    expect_length(got, 1)
    expect_identical(got[[1]]$uri, uris[[i]])
    expect_identical(got[[1]]$mimeType, listed[[i]]$mimeType)
    expect_identical(text_bytes(got[[1]]$text), file_bytes(where[[i]]), info = uris[[i]])
    expect_identical(listed[[i]]$size, as.integer(file.size(where[[i]])))
  }
  # only what is listed is read: nothing is made into a path
  for (uri in c("flare://atlas/large/tables/factors.tsv", "flare://atlas/not-a-fit/manifest.json",
                "flare://atlas/first/../second/manifest.json", "flare://atlas/first/status.json",
                "flare://catalogue/README.md", "file:///etc/passwd", "")) {
    refused <- mcp_ask(session, id = 3, method = "resources/read", params = list(uri = uri))
    expect_identical(refused$error$code, -32002L, info = uri)
  }
  expect_identical(mcp_ask(session, id = 4, method = "resources/templates/list")$result$resourceTemplates, list())
  # without an atlas the catalogue is all there is
  bare <- mcp_ask(open_session(new_dir(), PIPELINE_HOME), id = 5, method = "resources/list")$result$resources
  expect_identical(vapply(bare, function(r) r$uri, ""), uris[1:2])
})

test_that("a server that only reads says so when it opens, and where the pipeline is", {
  session <- open_session(new_dir(), PIPELINE_HOME)
  opening <- function(tools) {
    mcp_ask(session, id = 1, method = "initialize", params = list(protocolVersion = "2025-06-18"),
            tools = tools)$result$instructions
  }
  with_all <- opening(pipeline_tools())
  reading <- opening(served_tools(TRUE))
  expect_identical(with_all, mcp_opening_words(pipeline_tools()))
  expect_false(grepl("github.com", with_all, fixed = TRUE))
  # the words of the full server stand unchanged at the start
  expect_true(startsWith(reading, with_all))
  expect_true(grepl("This server only reads", reading, fixed = TRUE))
  expect_true(endsWith(reading, PIPELINE_REPOSITORY))
  expect_identical(PIPELINE_REPOSITORY, "https://github.com/fan-zhongyu/FLARE-pipeline")
})

test_that("a server that only reads lists three tools and refuses the others", {
  reading <- served_tools(TRUE)
  expect_identical(names(reading), c("search_catalogue", "list_fits", "get_table"))
  expect_setequal(names(reading), READ_ONLY_SERVER_TOOLS)
  expect_identical(names(served_tools(FALSE)), names(pipeline_tools()))
  expect_true(mcp_reads_only(reading))
  expect_false(mcp_reads_only(pipeline_tools()))
  # the definitions are those of the full server, not copies
  expect_identical(tool_definitions(reading), Filter(function(t) t$name %in% READ_ONLY_SERVER_TOOLS, tool_definitions()))

  atlas <- planted_atlas()
  session <- open_session(new_dir(), PIPELINE_HOME, atlas = atlas)
  listed <- mcp_ask(session, id = 1, method = "tools/list", tools = reading)$result$tools
  expect_identical(vapply(listed, function(t) t$name, ""), names(reading))
  for (name in setdiff(names(pipeline_tools()), READ_ONLY_SERVER_TOOLS)) {
    refused <- mcp_ask(session, id = 2, method = "tools/call", params = list(name = name, arguments = list()),
                       tools = reading)
    expect_identical(refused$error$code, -32602L, info = name)
    expect_identical(call_tool(session, name, list(), reading)$error$code, "tool_unknown", info = name)
  }
  fits <- mcp_ask(session, id = 3, method = "tools/call", params = list(name = "list_fits"), tools = reading)
  expect_false(fits$result$isError)
  found <- mcp_ask(session, id = 4, method = "tools/call", params = list(name = "search_catalogue"), tools = reading)
  expect_false(found$result$isError)

  # the same through the real program: the option, and the setting of the environment
  rscript <- file.path(R.home("bin"), "Rscript")
  main <- shQuote(file.path(PIPELINE_HOME, "R", "tools_main.R"))
  lines <- c(mcp_json(list(jsonrpc = "2.0", id = 1, method = "tools/list")),
             mcp_json(list(jsonrpc = "2.0", id = 2, method = "tools/call",
                           params = list(name = "inspect_file", arguments = list(file = "files/x")))))
  input <- tempfile()
  write_lines(lines, input)
  replies <- system2(rscript, c("--vanilla", main, "serve", "--read-only", "--session", shQuote(session$dir)),
                     stdin = input, stdout = TRUE)
  expect_length(jsonlite::fromJSON(replies[[1]], simplifyVector = FALSE)$result$tools, 3)
  expect_identical(jsonlite::fromJSON(replies[[2]], simplifyVector = FALSE)$error$code, -32602L)
  called <- system2(rscript, c("--vanilla", main, "call", "inspect_file", "--session", shQuote(session$dir)),
                    stdout = TRUE, env = "FLARE_TOOLS_READ_ONLY=1")
  expect_identical(jsonlite::fromJSON(paste(called, collapse = "\n"), simplifyVector = FALSE)$error$code, "tool_unknown")
  # `list` prints the fourteen whatever is set: it is the list the pipeline is defined by
  all_tools <- system2(rscript, c("--vanilla", main, "list"), stdout = TRUE, env = "FLARE_TOOLS_READ_ONLY=1")
  expect_length(jsonlite::fromJSON(paste(all_tools, collapse = "\n"), simplifyVector = FALSE)$tools, 14)
})

test_that("the files of the plugin fit together", {
  plugin <- file.path(PIPELINE_HOME, "agent", "plugin")
  # the two manifests lie in the hidden folder the plugin format names
  manifest_file <- Sys.glob(file.path(plugin, ".*", "plugin.json"))
  source_file <- Sys.glob(file.path(PIPELINE_HOME, ".*", "marketplace.json"))
  expect_length(manifest_file, 1)
  expect_length(source_file, 1)
  manifest <- read_json(manifest_file)
  sources <- read_json(source_file)
  expect_identical(manifest$version, pipeline_version(PIPELINE_HOME))
  expect_identical(manifest$license, "MIT")
  entry <- sources$plugins[[1]]
  expect_length(sources$plugins, 1)
  expect_identical(entry$name, manifest$name)
  expect_identical(normalizePath(file.path(PIPELINE_HOME, entry$source)), normalizePath(plugin))
  # one skill, in a folder of its name; the launcher of the local server is there
  expect_identical(list.files(file.path(plugin, "skills")), SKILL_NAME)
  server <- manifest$mcpServers[[1]]
  expect_identical(server$command, "bash")
  launcher <- sub("^\\$\\{[A-Z_]+\\}/", "", server$args[[1]])
  expect_true(file.exists(file.path(plugin, launcher)))
  # a plugin with a top-level bin/ cannot be installed in the chat products
  expect_false(dir.exists(file.path(plugin, "bin")))
  # the launcher says what is wrong when there is no pipeline, on standard error only
  said <- suppressWarnings(system2("bash", c(shQuote(file.path(plugin, launcher)), shQuote(new_dir())),
                                   stdout = TRUE, stderr = FALSE, stdin = "",
                                   env = c("FLARE_PIPELINE_HOME=", "PATH=/usr/bin:/bin")))
  expect_identical(attr(said, "status"), 1L)
  expect_length(as.character(said), 0)
})
