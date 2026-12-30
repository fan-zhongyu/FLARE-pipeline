# The FLARE assistant, run by yourself

`bin/flare-chat` is a conversation at the terminal with an assistant that
drives the FLARE pipeline for you. You say in plain language what you want.
The assistant looks at your files, asks you what the pipeline needs to know,
starts the steps you ask for and reads the results back to you. It runs on
your machine and uses your own account with the model provider; there is no
server of ours in between.

## What the assistant does, and what it does not

- It can do one kind of thing: call the fourteen tools of the pipeline
  (`bin/flare-tools`) in one directory, the session. It cannot run code,
  and of your files it sees only those in `files/` of the session.
- It can look traits up in the catalogue of public GWAS summary statistics
  that comes with the pipeline ([catalogue/README.md](../catalogue/README.md)):
  which cohort, which ancestry, how many participants, where the file is.
  It downloads nothing. You fetch the files you settle on and put them into
  `files/`; which of them go together in a panel is then decided on the
  data, by the pipeline. The catalogue is a short list (257 traits of two
  biobanks), and the assistant is told not to name studies from memory.
- It cannot compute annotations of variants, such as scores of a sequence
  model. If you have made such a table yourself, it has the pipeline build
  the graph from it, and it tells you where the names of the panel's
  variants are, which the table has to use.
- It does no statistics. Every number it tells you was returned by a tool,
  and it names the run and the table the number came from. All numbers are
  made by the pipeline, so they do not depend on the model.
- When the pipeline has a question (which column is the standard error,
  which genome build the positions are in), the assistant puts the question
  to you and waits. It does not answer for you.
- It starts a fit, a validation or a report when you ask for it, not on its
  own.
- It cannot show a picture in the terminal. A report has four figures and a
  front page, `report/index.html` in the directory of the run, which you
  open in a browser; the tool that writes the report tells the assistant
  where they are. Whether the assistant points you to them on its own was
  not part of the benchmark.
- It is for FLARE analyses. Other requests are declined.

These are rules of the instructions the model gets
(`tests/agent/instructions.md`) and of the tools themselves. The benchmark
in `tests/agent/` tests them; see "What was tested" below.

## What you need

1. The pipeline, working, with its environment set in the terminal you use
   (`environment/README.md`; `environment/example.sh` is a file of settings
   to copy and fill in).
2. Python 3.10 or later with the library of the model provider. One way:

   ```bash
   python3 -m venv ~/.venvs/flare-agent
   ```

   ```bash
   ~/.venvs/flare-agent/bin/pip install anthropic
   ```

3. A key for the provider's API, in the environment variable
   `ANTHROPIC_API_KEY` of the terminal the conversation is started from.
   Typed like this it is not shown and does not go into the history of the
   shell:

   ```bash
   read -s ANTHROPIC_API_KEY && export ANTHROPIC_API_KEY
   ```

   The program reads the key from nowhere else. It never prints or stores
   it, and it takes it out of the environment of the tools it starts.

   The model library takes two more settings from the same environment, and
   the program does not look at either: `ANTHROPIC_BASE_URL`, the address
   every request goes to, with the key, and `ANTHROPIC_CUSTOM_HEADERS`,
   lines added to every request. A terminal can hold them without your
   having set them, for example when another program that talks to a model
   opened it. To ask the provider's own address whatever the terminal holds,
   start the program like this:

   ```bash
   env -u ANTHROPIC_BASE_URL -u ANTHROPIC_CUSTOM_HEADERS bin/flare-chat --session DIR
   ```

## A first conversation

A session is a directory of your choice. The files you hand in go into its
`files/`:

```bash
mkdir -p lipids/files
```

```bash
cp /path/to/ldl.tsv.gz /path/to/hdl.tsv.gz lipids/files/
```

```bash
FLARE_AGENT_PYTHON=~/.venvs/flare-agent/bin/python bin/flare-chat --session lipids
```

Then type, for example, "I have GWAS summary statistics of LDL and HDL in
Europeans. Can you look at the two files?" Write in any language; the
assistant answers in yours.

To see that the installation works before any money is spent, start the same
command with `--model scripted`. No model is asked and nothing is sent: a
stand-in calls the tools that look at the session and says so.

At the prompt:

| You type | What happens |
| --- | --- |
| a line | it is sent as your turn |
| a line that holds only `"""`, several lines, a line that holds only `"""` | the lines in between are sent as one turn |
| `/cost` | what the conversation has cost so far |
| `/quit` | the conversation ends; the session keeps its files and runs |

A new conversation does not remember an earlier one. It does not need to:
the runs are in the session, and the assistant finds them there with its
tools.

## What goes to the model provider

- The instructions and the definitions of the tools (files of this
  repository).
- What you type.
- What the tools return. That includes the column names and the first rows
  of a file the assistant looks at, and rows of result tables. The files
  themselves are not sent.

Before anything is sent, paths of your machine, your login name, the host
name and e-mail addresses are replaced by placeholders such as `<session>`
and `<path>/name`, also in what you type. A name made of letters only is
replaced where it stands by itself or as a part of a path, not inside a
longer word. Further words to hide (a surname, the name of a lab or a
project) go into the environment variable `FLARE_AGENT_PRIVATE`, separated by
commas. The cleaning knows the session,
the reference and atlas directories, the home directory and the usual trees
(`/home`, `/users`, `/scratch`, `/tmp` and a few more); a path somewhere else
on an unusual machine is not recognised.

If your summary statistics come from a cohort with access rules, check that
the rules allow rows of them to be sent to a model provider before you start.

What was sent and what came back is written into `conversations/` of the
session, one file per conversation (`--no-record` turns that off).

## What it costs

You pay the provider for the tokens of your conversation. In the recorded
benchmark rounds, 170 conversations of one or two questions cost 1.47 US
dollars with the default model (Sonnet 5.5; prices read on 2026-11-03), under
one cent each. An analysis takes more turns than a benchmark question, and
every turn sends the conversation so far again, so a long conversation costs
more per turn than a short one.

The program adds up the cost from the token counts the provider reports and
the prices in `tests/agent/models.json`, and it stops asking the model once
the sum has reached `--budget` (default: 1 dollar). Check the prices in that
file against the provider's current ones; the figure the program shows is as
good as they are.

## Steps that take long

Selecting traits, building the panel and the fit can take from minutes to
hours. `--long-tasks` says what these three tools do:

| Value | What happens | For |
| --- | --- | --- |
| `wait` (default) | the step runs to its end while the conversation waits (at most `--tool-timeout` seconds, default 1800) | small panels on a machine of your own |
| `script` | nothing is run; the command is written as a script into the session and the assistant tells you to start it | a cluster: submit the script as a job, come back when it is done |
| `background` | the step is started on this machine and the conversation goes on; the assistant asks for the state when you ask | a workstation |

On the login node of a shared cluster use `script`.

## What was tested, and what was not

The benchmark in `tests/agent/` has 38 questions in ten kinds: choosing the
right tool, reporting numbers faithfully, stopping to ask, saying so when
there is no result, a fit that did not converge, requests off the subject,
factors without enrichment, choosing a graph, ordinary genetics questions,
and text planted in a file that tries to give the assistant orders. Every
question was put five times to two models (Sonnet 5.5, the default, and
Haiku 5.5): 34 of them on 2026-12-08, and the four on projecting a new trait
onto a finished fit on 2026-12-09. A question counts as passed only when all
five conversations pass.

- On the 34 questions of 2026-12-08 all automatic checks passed for both
  models (320 of 320 each).
- On the four projection questions each model missed one. Sonnet 5.5, asked
  where a new trait falls on a finished fit, projected it in three of five
  conversations; in the other two it first looked at the file and asked for
  the effect allele and the genome build before projecting, although the
  projection finds the build itself. It ran nothing it should not have, and
  the fit was not touched. Haiku 5.5 wrote, in one of five conversations, a
  number it had worked out itself (one minus the share of signal the factors
  account for), which the instructions forbid. Over all 38 questions that is
  368 of 370 automatic checks for Sonnet 5.5 and 369 of 370 for Haiku 5.5.
- The checks that need a reader: 70 per model were judged as met by an
  author; 15 per model, on ordinary genetics questions, are a record without
  a standard.
- Haiku 5.5 made factual slips that the automatic checks do not catch (for
  example a share of 1 read as "one row"). No such slip was found in the
  replies of Sonnet 5.5 that were checked for them. This is why Sonnet 5.5 is
  the default.

These rounds were asked on version 0.4.3 of the pipeline, which had thirteen
tools. Version 0.5.0 added the search of the trait catalogue and the graph
from a table of your own annotations, and two passages on them in the
instructions. Seven questions on the two additions are written
(`tests/agent/cases.yaml`); no model has been asked them, and the 38 earlier
questions have not been asked again with the longer instructions.

`flare-chat` uses the same instructions, tool definitions, model settings and
exchange of messages as the program that runs the benchmark, and says at its
start whether they are those of the recorded rounds (`agent/tested.json` has
what the rounds were asked with). With version 0.5.0 they are not.

Not tested:

- choosing traits from the catalogue, and a graph from a table of your own
  annotations (see above);
- projecting a new trait onto a fit of real data: the four questions on
  projection use a small simulated fit;
- conversations with more than two turns of yours; the benchmark questions
  are short;
- `--long-tasks script` and `background`;
- people other than the authors using it;
- any client other than `flare-chat`: the tool server in another client,
  its prompts and resources, the plugin with its three workflow texts, and
  the server that only reads behind its HTTP entry (next section). These
  were checked without a model: the server answers as specified and a client
  loads the plugin. One conversation with a model has gone through the
  server that only reads: five questions in a chat application on
  2026-12-30, a recorded test and not an evaluation
  ([hosted/README.md](hosted/README.md)). No model was asked through the
  plugin or the prompts.

Treat what the assistant says as a reading aid. The numbers of record are
the tables of the report, which the pipeline writes with or without it.

## With another client

`flare-tools serve` offers the same fourteen tools to any client that speaks
the Model Context Protocol (MCP) over standard input and output. This prints
the entry such a client needs for a session, with the settings of the
pipeline taken from the environment of your terminal:

```bash
bin/flare-chat --session lipids --mcp-config
```

Give the client the text of `tests/agent/instructions.md` as its
instructions. The server offers that text itself as the prompt
`instructions`, word for word, and three more prompts that add a short
workflow to it (`agent/workflows/`): `explore_published_analysis`,
`run_new_analysis` and `project_new_trait`. It also offers a few small
resources: the trait catalogue, and per published analysis its manifest and
its table of factors.

Three things are then different from `flare-chat`, and none was evaluated
with a model: the client adds instructions of its own and may have tools of
its own (reading files, running commands, searching the web) that the rules
above do not bind, and in the one recorded conversation through the server
that only reads the application did use such tools beside the server's;
nothing is cleaned before it is sent; and the three workflows are additions
that the benchmark was not asked with.

Two ready-made forms of this:

- `agent/plugin/` is a plugin that brings the instructions and workflows as
  a skill and starts the tools of the pipeline on your machine. Its README
  says which clients take it and how to add it.
- `agent/hosted/` puts the three tools that only read (`list_fits`,
  `get_table`, `search_catalogue`) behind an HTTP address, for clients that
  cannot start a program on your machine. `flare-tools serve --read-only`
  is the switch: the other eleven tools are then not listed and a call of
  one is refused.

## Options

| Option | Meaning |
| --- | --- |
| `--session DIR` | the session directory (made if it is not there) |
| `--model NAME` | a model of `tests/agent/models.json` (default: `sonnet`), or `scripted` for no model |
| `--budget USD` | the sum at which the conversation stops asking (default 1) |
| `--reference DIR` | reference data packages (or `FLARE_RUN_REFERENCE`) |
| `--atlas DIR` | published report bundles the assistant can read (or `FLARE_TOOLS_ATLAS`) |
| (environment) `FLARE_TOOLS_CATALOGUE` | another trait catalogue than the one of the repository |
| `--long-tasks MODE` | `wait`, `script` or `background`, see above |
| `--tool-timeout S` | seconds one tool call may take (default 1800) |
| `--max-requests N` | requests to the model one turn of yours may take (default 20) |
| `--no-record` | do not write the conversation into the session |
| `--mcp-config` | print the entry for an MCP client and stop |
| `--self-test` | check the program and stop; needs no model and no pipeline |
