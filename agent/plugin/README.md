# The FLARE assistant as a plugin

This folder is a plugin for Claude Code and for the Claude apps that take
plugins of the same form. It gives the client two things:

- **a skill** (`skills/flare/SKILL.md`): the instructions the FLARE assistant
  was evaluated with (`tests/agent/instructions.md`), word for word, followed
  by three short workflows: exploring a published analysis, running a new
  analysis from summary statistics, and placing a trait on a fit;
- **the tools** (`server/start.sh`): the fourteen tools of a FLARE pipeline
  that is installed on your machine, as a local tool server
  (`flare-tools serve`).

The plugin holds no copy of the pipeline. It starts the one you have.

## What you need

1. The pipeline, working (`environment/README.md` of the repository).
2. In the environment your client is started from:

   | Variable | Meaning |
   | --- | --- |
   | `FLARE_PIPELINE_HOME` | the folder of the pipeline, the one that holds `bin/flare-tools`. Without it, `flare-tools` is looked for on `PATH`. |
   | `FLARE_PIPELINE_SETTINGS` | optional: a file of settings that is read first, for example a filled-in copy of `environment/example.sh` |
   | `FLARE_TOOLS_SESSION` | optional: the session folder. Default: `flare-session` in the folder of your project |
   | `FLARE_TOOLS_ATLAS` | optional: published report bundles the assistant can read |
   | `FLARE_TOOLS_LONG_TASKS` | optional: `wait` (default), `background` or `script` |

   When the pipeline is not found, the tool server does not start and says
   so in three lines; the skill still loads.

## How to add it

In Claude Code, from the repository on GitHub:

```
/plugin marketplace add fan-zhongyu/FLARE-pipeline
/plugin install flare@flare-pipeline
```

From a checkout on your machine:

```bash
claude plugin marketplace add /path/to/FLARE-pipeline
```

```bash
claude plugin install flare@flare-pipeline
```

For one session only, without installing anything:

```bash
claude --plugin-dir /path/to/FLARE-pipeline/agent/plugin
```

The skill is then called `flare:flare`, and the tools appear under the
server `flare` of the plugin. The server also offers the instructions and
the three workflows as prompts, and a few small resources (the trait
catalogue, and per published analysis its manifest and its table of
factors).

The tool server is a program on your own computer. A client that runs
there starts it. A chat app in a browser or on a phone does not start local
programs, so there the skill loads without the tools; the server that only
reads (`agent/hosted/`) is made for that case.

## What is the same as `flare-chat`, and what is not

The same: the instruction text and the definitions of the fourteen tools.
Both are byte for byte those of `bin/flare-chat`, and a unit test fails when
the skill file and the instruction text drift apart
(`Rscript agent/write_skill.R` writes the skill file again).

Not the same, and not covered by the evaluation in `tests/agent/`:

- the client adds instructions of its own and has tools of its own (reading
  files, running commands) that the rules of the FLARE assistant do not
  bind;
- nothing is cleaned before it is sent to the model provider, and the
  client can read your files itself;
- the model is the one your client uses;
- the three workflows are additions; the benchmark was not asked with them.

What was checked, all without a model: the client validates the plugin and
the list of plugin sources at the top of the repository; it installs the
plugin from the repository and lists one skill and one tool server; in a
dry run against a stand-in for a model on the same machine it starts the
server, asks it for its tools, prompts and resources, knows the fourteen
tools, and passes a call of `list_fits` and its return on. No conversation
with a model through the plugin has been recorded, and installing it in an
app other than Claude Code has not been tried.
