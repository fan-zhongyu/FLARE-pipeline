# The texts an assistant is given together with the tools: the instructions
# and three workflows. They are read in this one place, so that every way of
# handing them out gives the same words: the prompts of the MCP server
# (tools_mcp.R) and the skill of the plugin (agent/plugin).
#
#   tests/agent/instructions.md   the instructions the agent-layer benchmark
#                                 was asked with, the text flare-chat sends.
#                                 It is handed out as it is, byte for byte.
#   agent/workflows/*.md          the order of the steps of three common
#                                 tasks, and a note for a server that only
#                                 reads. No benchmark question was asked with
#                                 any of them (agent/README.md says what was
#                                 tested).

# A workflow is offered where every tool it names is served: a server that
# only reads offers the first one alone.
AGENT_WORKFLOWS <- list(
  explore_published_analysis = list(
    title = "Explore a published analysis",
    description = paste(
      "Read a fit that is already there: which fits there are, the factors of one of them,",
      "and the traits, variants and gene sets of a factor. Nothing is run."),
    file = "explore_published_analysis.md",
    tools = c("list_fits", "get_table")),
  run_new_analysis = list(
    title = "Run a new analysis from summary statistics",
    description = paste(
      "From GWAS summary statistics of several traits to factors and a report, in four parts,",
      "each of which ends with something the user decides."),
    file = "run_new_analysis.md",
    tools = c("search_catalogue", "inspect_file", "check_inputs", "select_traits", "build_panel", "get_graph",
              "fit", "validate_factors", "make_report", "get_status", "answer_question")),
  project_new_trait = list(
    title = "Project a trait onto a fit",
    description = paste(
      "Where one more trait falls on the factors of a fit that is already there.",
      "The fit stays as it is."),
    file = "project_new_trait.md",
    tools = c("list_fits", "project_trait", "get_table")))

# The tools a server that only reads offers: they read published fits and the
# trait catalogue, start nothing and read no file a user handed in.
READ_ONLY_SERVER_TOOLS <- c("list_fits", "get_table", "search_catalogue")

# Where the pipeline is published. A server that only reads names it when it
# opens: a client that was given nothing but the address of such a server has
# no other way to learn where the tools that run an analysis are.
PIPELINE_REPOSITORY <- "https://github.com/fan-zhongyu/FLARE-pipeline"

# The tools a server offers, in the order of the pipeline.
served_tools <- function(read_only = FALSE, tools = pipeline_tools()) {
  if (read_only) tools[names(tools) %in% READ_ONLY_SERVER_TOOLS] else tools
}

SKILL_NAME <- "flare"
SKILL_DESCRIPTION <- paste(
  "Run FLARE and read its results with the tools of the FLARE pipeline. FLARE is a factor analysis of GWAS",
  "summary statistics across many traits; a factor is a group of traits that share genetic variants.",
  "Use this when the user asks about FLARE or its factors, wants to explore a published FLARE analysis",
  "(the traits, variants and gene sets of a factor), wants to choose traits from the FLARE catalogue of public",
  "GWAS, wants to run FLARE on summary statistics, or wants to project a new trait onto an existing fit.")

# A text file as it is: every byte, the last line break included.
read_whole_text <- function(path) {
  text <- readChar(path, file.size(path), useBytes = TRUE)
  Encoding(text) <- "UTF-8"
  text
}

agent_instructions <- function(home) read_whole_text(file.path(home, "tests", "agent", "instructions.md"))

agent_workflow_text <- function(home, name) {
  read_whole_text(file.path(home, "agent", "workflows", AGENT_WORKFLOWS[[name]]$file))
}

agent_read_only_note <- function(home) read_whole_text(file.path(home, "agent", "workflows", "read_only_server.md"))

# The workflows a server with these tools offers, by name.
agent_workflows_for <- function(tool_names) {
  names(Filter(function(w) all(w$tools %in% tool_names), AGENT_WORKFLOWS))
}

# The skill of the plugin: a head that says what the two parts are, the
# instructions word for word, and the three workflows. agent/write_skill.R
# writes it to agent/plugin/skills/<name>/SKILL.md, and a unit test fails
# when the file there is not this text.
agent_skill_text <- function(home) {
  head <- c(
    "---",
    paste0("name: ", SKILL_NAME),
    paste0("description: ", SKILL_DESCRIPTION),
    "---",
    "",
    "# FLARE analyses with the tools of the FLARE pipeline",
    "",
    "This skill is for running FLARE, a factor analysis of GWAS summary statistics",
    "across many traits, and for reading its results. All of it is done through",
    "the tools of the FLARE pipeline. The skill has two parts.",
    "",
    "- Part 1 is the instruction text of the pipeline's own assistant, word for",
    "  word. It is the text the pipeline's benchmark of its assistant was asked",
    "  with.",
    "- Part 2 holds three workflows: the order of the steps of three common",
    "  tasks. They add no rule. Where a workflow and Part 1 seem to differ,",
    "  Part 1 holds.",
    "",
    "The tools named in both parts come from a FLARE tool server. Look at which",
    "of them this conversation has before promising a step.",
    "",
    "- All fourteen: a pipeline installed on the user's own machine",
    "  (`flare-tools serve`). Every step below can be done.",
    paste0("- Only ", paste0("`", READ_ONLY_SERVER_TOOLS, "`", collapse = ", "), ": a server that reads"),
    "  published analyses and the trait catalogue. It runs nothing and reads no",
    "  file of the user. The first workflow can be done; for a step that needs",
    "  another tool, say that this server cannot do it and that the pipeline on",
    "  the user's own machine can.",
    "- None: say that the FLARE tools are not connected in this conversation.",
    "  Do not answer from memory what a tool would have returned.",
    "",
    "---",
    "",
    "# Part 1: the instructions, word for word",
    "")
  between <- c(
    "",
    "---",
    "",
    "# Part 2: three workflows",
    "",
    "These three texts are not part of the instructions above, and the benchmark",
    "was not asked with them.",
    "")
  workflows <- vapply(names(AGENT_WORKFLOWS), function(name) agent_workflow_text(home, name), "")
  paste0(paste0(head, collapse = "\n"), "\n", agent_instructions(home),
         paste0(between, collapse = "\n"), "\n", paste0(workflows, collapse = "\n"))
}
