# The tools that only read, as a server on the internet

The pipeline's tools normally run on your own machine. This folder holds
what it takes to put three of them, the ones that only read, on a public
address, so that a chat client anywhere can read the published FLARE
analyses without installing anything.

| File | What it is |
| --- | --- |
| `gateway.py` | the HTTP entry: takes requests at `/mcp` and hands each to a `flare-tools serve` process. Python standard library only; the R code is not touched |
| `Dockerfile` | the image: R with three packages, Python, the pipeline, the analyses |
| `atlas_sources.tsv` | the published analyses the server serves: every file with its SHA-256 and the public address it is fetched from |
| `fetch_atlas.sh` | fetches those files and stops at the first one whose SHA-256 is not the listed one |
| `build_folder.sh` | puts the folder together that the image is built from, and looks through it |
| `folder_README.md` | the README of that folder |
| `../../.github/workflows/hosted-image.yml` | the recipe by which GitHub builds the image, tries it and publishes it |

## The server that runs

```text
https://flare-tools.thankfulgrass-7c265742.northcentralus.azurecontainerapps.io/mcp
```

This is the deployment described under "What was checked", started from the
published image. It may move or stop; the README at the top of the
repository gives the current address.

## Which tools, and why only those

`flare-tools serve --read-only` (or `FLARE_TOOLS_READ_ONLY=1`) lists and
serves `list_fits`, `get_table` and `search_catalogue`. The other eleven are
not listed, and a call of one is refused. Those three read tables that exist
and compute nothing, so the server needs neither FLARE nor LD score
regression, PLINK 2 or reference data, and nothing a visitor sends can start
a computation or write a file. The prompts and resources follow: a
read-only server offers the instructions with a note on what it cannot do,
and the one workflow that needs no other tool. A client that is given
nothing but the address gets that note only when its user picks a prompt, so
the server also says in its opening words that it only reads, and where the
pipeline is to be had.

## Try it on your own machine

```bash
python3 agent/hosted/gateway.py --port 8080 -- bin/flare-tools serve --read-only --session /tmp/flare-session --atlas /path/to/atlas
```

The address for a client is then `http://127.0.0.1:8080/mcp`. `/path/to/atlas`
is a folder with one report bundle per analysis.

## The image

The recipe `.github/workflows/hosted-image.yml` builds the image at GitHub
and publishes it as `ghcr.io/fan-zhongyu/flare-tools`, with the tag `latest`
and a tag of the first seven characters of the commit it was built from. It
runs when a file the image is made of changes on the main branch, and when
it is started by hand on the repository's Actions page. Its steps:

1. the source of the commit;
2. `fetch_atlas.sh`: the files of the published analyses, from the addresses
   in `atlas_sources.tsv`, each compared with its SHA-256;
3. `build_folder.sh --public-source`: the folder the image is built from;
4. the build. It checks the image itself and stops when R or Python cannot
   load what the server needs, or when the server in the image cannot answer
   one `list_fits` call from the atlas;
5. a container is started from the image and asked over HTTP: it must
   answer `list_fits` with the analyses and refuse a tool that is not
   served;
6. only then the image is published.

The steps use the programs of GitHub's runner (git, curl, docker) and no
action from elsewhere, and no secret other than the token GitHub gives the
run for its own repository.

What GitHub's pages said on 2026-12-30: a run in a public repository and a
public package cost nothing; a package that a workflow creates with that
token takes the visibility of the repository, so the image of a public
repository can be pulled by anyone without signing in. If the package turns
out not to be public, its owner changes that on the package's page
(Package settings, Change visibility).

## Put the folder together yourself

For analyses of your own, or to build the image somewhere else:

```bash
agent/hosted/build_folder.sh /path/to/flare-tools-server bbj120=/path/to/bbj120.run/report tenk10k=/path/to/tenk10k.run/report
```

Each `<name>=<report>` is one analysis: the name it gets on the server and
the report folder of its finished run. Of a report only `manifest.json`,
`status.json`, `run_spec.yaml` and `tables/` are copied. The script ends
with an error when a file in the folder holds the login name of whoever runs
it or a path of their machine.

The folder builds on its own: the `Dockerfile` in it needs nothing outside
it. Everything in it becomes public once the server is: every table of every
analysis, the trait catalogue, and this part of the pipeline's code.

## Deploy it on Azure Container Apps

These are steps for whoever owns the Azure account. Nothing in this
repository does them. What is known of one run of them is at the end of this
page.

Container Apps runs a container behind an HTTPS address of its own and
stops it when nobody calls, so a server that is used now and then costs
little or nothing. The commands can be typed into Azure Cloud Shell, a
terminal in the browser that is already signed in to your account (it
offers a session with "no storage account required", which is enough here;
such a session ends after 20 minutes without input, and step 1 has to be
repeated in a new one), or on a computer with the Azure CLI after
`az login`.

1. Once per subscription:

   ```bash
   az extension add --name containerapp --upgrade
   ```

   ```bash
   az provider register --namespace Microsoft.App
   ```

   ```bash
   az provider register --namespace Microsoft.OperationalInsights
   ```

2. Deploy the published image. The names and the region are yours to
   choose. A student subscription is reported to allow only a few regions,
   which differ from account to account; the portal lists them under
   Policy, Assignments, "Allowed resource deployment regions", Parameters.
   Put one of them in place of `eastus`.

   ```bash
   az containerapp up --name flare-tools --resource-group flare-tools --location eastus --image ghcr.io/fan-zhongyu/flare-tools:latest --ingress external --target-port 8080
   ```

   This creates a resource group, a Container Apps environment with a log
   workspace and the app, and prints the address of the app at the end. No
   container registry is created and nothing is built.

3. Keep it to one copy that stops when idle, and fix its size at half a
   processor core and 1 GiB of memory:

   ```bash
   az containerapp update --name flare-tools --resource-group flare-tools --min-replicas 0 --max-replicas 1 --cpu 0.5 --memory 1.0Gi
   ```

   On the machine the checks ran on, one server process reached 0.3 GiB
   after reading every table of three analyses once, and two processes are
   kept ready, so the smallest size on offer (a quarter of a core, 0.5 GiB)
   is too small for an atlas of that size.

4. The server's address for a chat client is the address step 2 printed,
   followed by `/mcp`. A first look: the same address followed by `/health`
   answers `{"status": "ok", "workers": 2}` in a browser.

To move to a newer image, repeat step 2 with the same names and the tag of
that image. To take everything down, delete the resource group
(`az group delete --name flare-tools`); that removes the app and the log
workspace together.

### Building at the provider instead

`az containerapp up` can also build the image itself, from a folder that
`build_folder.sh` has put together: bring the folder to where you type the
commands (for Cloud Shell: pack it with `tar czf`, upload the archive,
unpack it), register `Microsoft.ContainerRegistry` as well in step 1, and
give `--source flare-tools-server` in place of `--image ...` in step 2. The
command then also creates a container registry.

**This may be closed to a subscription that runs on free credit.** The
command builds a folder that has a `Dockerfile` through tasks of the
container registry (its own source says that this is the only way it has to
build one), and the provider's page on those tasks said on 2026-12-30:
"Azure Container Registry task runs are temporarily paused from Azure free
credits." Whether that holds for a student subscription was not tried. The
command creates the registry before it builds, so an attempt that fails
leaves a registry, an environment and a log workspace behind; delete the
resource group to remove them.

### Settings, and what the provider's pages say

Settings of the gateway are environment variables of the app
(`az containerapp update ... --set-env-vars NAME=value`):

| Variable | Meaning |
| --- | --- |
| `FLARE_GATEWAY_ORIGINS` | pages that may call the server from a browser, with commas; `*` for any. A chat client that calls from its provider's servers or from a program is expected to name no origin and then needs no entry here; this was not tried with a real client |
| `FLARE_GATEWAY_WORKERS` | server processes kept ready (default 2) |
| `FLARE_GATEWAY_TIMEOUT` | seconds a request may take (default 60; the address in front gives up after 240) |

What the provider's pages said on 2026-12-29, for the plan called
Consumption:

- free in every calendar month, per subscription: 180,000 vCPU-seconds,
  360,000 GiB-seconds and 2 million requests. At half a processor core and
  1 GiB that is 100 hours of running a month;
- an app that has no running copy costs nothing; the least number of copies
  is 0 unless you set it higher, the most is 10 unless you set it lower;
- a request may take 240 seconds at most;
- the image must be for Linux on x86-64;
- an app whose least number of copies is 0 pays the full rate for a copy
  while it runs, and a copy keeps running for 300 seconds after its last
  request. In the region North Central US the price list of 2026-12-30
  gave 0.000024 USD for a vCPU-second and 0.000003 USD for a GiB-second:
  at half a core and 1 GiB that is 0.054 USD for an hour beyond the free
  amounts, and about 34 USD for a month in which the copy never stops.

Not known:

- what the log workspace costs. The command creates it, and it is charged
  apart from the app;
- which regions a student subscription allows. Users report in the
  provider's forum that a region outside the allowed ones is refused with
  an error named `RequestDisallowedByAzure`. North Central US was allowed
  in the one student subscription the steps were run in;
- how long the first request waits after the app had no running copy.

## What was checked, and what was not

Checked on one machine, without a model and without a container program:
the gateway answers over HTTP exactly as the server answers on standard
input and output; it refuses the eleven tools that are not served, a body
that is not a message, a body that is too large and a call from a page of
another site; it answers sixteen requests at once each with its own reply
and replaces a server process that died; the server runs from the folder
that `build_folder.sh` puts together, with nothing else of the pipeline and
with only the three R packages; and the check that the `Dockerfile` runs at
the end of a build, taken from the `Dockerfile` and run with the R of that
machine, passes with the atlas of the folder and fails with an empty one.
The gateway was run with Python 3.13, the version of the image.

Of the recipe, on the same machine: every step parses; `fetch_atlas.sh`
fetched the 42 files of the three analyses from their public addresses, all
with the listed SHA-256, and stops at a wrong one; steps 2 and 3 were run
word for word, and the folder they end in passed the same checks as above.
The script of step 5 was run with a stand-in for the container program that
starts the HTTP entry from that folder: it passed with the read-only
server, and stopped with a server that serves all tools and with nothing
started. The build, a real container and the publication need a container
program and were not run there: they run at GitHub, where a build or a
container that fails stops the recipe before anything is published. Whether
a given commit's image was built and published is on the repository's
Actions page.

The image takes R and the three packages from the distribution (R 4.5.0,
jsonlite 1.9.1, yaml 2.3.10, digest 0.6.37), while the checks on that
machine ran with R 4.5.2, jsonlite 2.0.0, yaml 2.3.12 and digest 0.6.39.

The deployment: on 2026-12-30 the owner of this repository ran the steps
above in a student subscription, in the region North Central US, with the
published image and without giving the provider credentials for the
registry, and reported them done. The server at the address they gave was
then asked from another machine, without a model: 54 requests (every table
of the three analyses, both prompts, the eight resources, a search of the
catalogue, two refusals) were answered exactly as the HTTP entry answers
them from the folder the checks ran on; and a command-line client that was
given only the address connected, listed the three tools and called
`list_fits`, with a stand-in in place of the model.

One conversation with a model: on 2026-12-30 the owner added the address to
a chat application as a custom connector, which worked at the first try and
without a login, and asked five questions that had been fixed beforehand, in
two chats, each once. Every number in the five answers that was said to come
from FLARE agrees with the tables, and nothing was claimed to have been run.
The lines the server wrote for the second chat agree with the calls the
application showed, call for call; those of the first chat were not
collected. This is one recorded test with one application and one model, not
an evaluation. Two things it showed: a chat application has tools of its own
(a web search, a literature search) and used them beside the server's; and,
asked to run an analysis on the user's own data, the model said that the
server only reads and could not say where the pipeline is. The server has
since said so in its opening words (`instructions` of its reply to
`initialize`), with the address of the repository; that change was checked
without a model and has not been tried in a conversation.

Not done: no evaluation with a model has gone through the server, and the
prompts were not used in the conversation above. How many visitors it can
serve at once, and how long a first request waits after the app had no
running copy, were not measured.
