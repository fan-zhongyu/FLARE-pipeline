# Record of every check of the plugin and of the hosted server

One line for each time the checks of this folder were run, with or without a model, in the order of time. Times are cluster time (US Eastern). Nothing is removed from this list, a run that failed stays in it, and no record file is edited: every folder under `records/` has a file `SHA256SUMS` that lists its files, and the SHA-256 of that list is given here. Paths are relative to this folder (`tests/plugin/`).

## 1. Conversations with a model

None. No model was asked in any run listed here, and none through the plugin, the prompts, the resources or the hosted server anywhere else. The two dry runs of the client (step 11 of `run_checks.sh`) sent their requests to `scripted_model_endpoint.py` on 127.0.0.1, a stand-in that asks for one tool and says one sentence.

When there is one, it gets a line here with: when it was started, what was asked, the model, whether the questions were fixed beforehand, the record with its SHA-256, the terminal text, its state, and what it is used for.

## 2. Runs without a model

Client in every run: the command-line client, version 2.1.358, with an empty home folder and a configuration folder of its own. Published pipeline compared with: the public checkout at commit `3503002`.

| When | What | Files, SHA-256 of `SHA256SUMS` |
|---|---|---|
| 2026-12-29, a few minutes before 22:53 | `run_checks.sh` in its first form with nine steps. It ended after step 1 (which passed) because of a fault in the script: an `exit` inside a group of commands ended the whole script | none kept |
| 2026-12-29 22:53 | `run_checks.sh` with nine steps, on the working tree on top of commit `1743437`; atlas of one analysis (BBJ 120). Steps 1 to 7 and 9 passed (unit tests 2,182 expectations, 0 failed; tool server 25, 27 and 26 checks). **Step 8, the dry run, failed: 3 of 6 checks.** The fault was in what the check expected; see below | `records/20261229-225331-trial/`, `2235e17664aa9b194d0fdc84e63dfa5f8e6c334b6547976ee7a425c355088557` |
| 2026-12-29 22:59 | First run of `http_check.py`, by hand, before it was a step of `run_checks.sh`: the HTTP entry on 127.0.0.1 in front of the read-only server, atlas of one analysis. 20 of 20 checks | `records/20261229-225900-http-first/`, `24e0cf71bf13c90b2794c2e9e119ebb04281fc020fab58434d8d0a9a7d173f2d` |
| 2026-12-29 23:10 | `run_checks.sh` with its twelve steps, on the working tree on top of commit `1743437` (commit `a86dad5` holds that tree with three small changes made after the run: one sentence of `agent/hosted/README.md`, one line of `run_checks.sh`, a section of the development record); atlas of the three published analyses (Pan-UKBB 137, BBJ 120, TenK10K). All twelve steps passed | `records/20261229-231016/`, `ef85d0c07f7a1a12f8fdca5e61789fee16412b668c451ee1d57f740fe8baf6d9` |
| 2026-12-29 23:20 | The run before, repeated on commit `e990e29` with nothing uncommitted and with a temporary folder of a plain name. All twelve steps passed, with the same counts | `records/20261229-232019/`, `a365c91c2d1d7fbd06a55e6543b9ce42704dc1e7b578f4824ecc3da7d772c142` |
| 2026-12-29 23:19 to 23:28, after each commit | `tools/public_snapshot.sh` on commits `a86dad5`, `e990e29` and `cf42f03`: the look through a copy of the repository as it would be published. On `a86dad5` it failed, because `README.md` of this folder named a file that a public copy leaves out; the sentence was reworded in `e990e29`, which passed, as did `cf42f03` (171 files) | none kept |
| 2026-12-29 23:34 | `run_checks.sh` on commit `d970241` with nothing uncommitted, after the hosted server was made independent of any one host (the gateway and the image on port 8080, the folder script renamed, the limit of 10 MB a file dropped). Same atlas of three analyses. All twelve steps passed, with the same counts as the two runs before | `records/20261229-233456/`, `44ae84e5e4925ead059ceb200ac2d93cb9529df27c63aab19c3e592989a5c549` |
| 2026-12-29 23:42 | The read-only server run once more from the folder for a container host, to see how much memory one server process takes: every table of the three analyses read once, 0 calls failed, 0.3 GiB at the most (311,588 kB), 7 seconds | none kept; the number is in `agent/hosted/README.md` |
| 2026-12-30 00:04 | `run_checks.sh` on commit `9541ee3` with nothing uncommitted, after the `Dockerfile` was given two checks of its own and step 7 was given one more part: the check that the `Dockerfile` runs at the end of a build is taken from the `Dockerfile` and run with the R of this machine, with the atlas of the folder (it must pass) and with an empty atlas (it must fail). Same atlas of three analyses. All twelve steps passed, with the same counts as before. The run of record until the recipe of the image was added | `records/20261230-000430/`, `a0bcd0d1cf4648fb1975fcd213c67f0516260000972b19291ad5c9dc664a9c59` |
| 2026-12-30 00:55 | By hand, while the recipe by which GitHub builds the image (`.github/workflows/hosted-image.yml`) was written: the steps of the recipe before the container build, run with the files of the atlas read from a copy of the published site; the folder they ended in compared file by file with the folder for a container host that the run of 00:04 had checked (87 files: all equal but `CONTENTS.txt`, which holds the checksums, and the three `status.json`, which are the same when parsed and differ by 4 bytes of layout each); a list with one wrong SHA-256 (the fetch stopped with status 1); and the two requests the recipe sends to a container, sent to the HTTP entry started from that folder on 127.0.0.1: `list_fits` answered with the analyses, the tool `fit` was refused as unknown | none kept; the same steps are part of step 7 of `run_checks.sh` since then |
| 2026-12-30 00:57 | `agent/hosted/fetch_atlas.sh` with `agent/hosted/atlas_sources.tsv`, from the network: the one time the files were fetched from their public addresses. 42 files of three analyses, 29,109 kB, 8 seconds, every SHA-256 as listed. The files were deleted after the comparison; their checksums and the list are kept | `records/20261230-005717-atlas-fetch/`, `7d1fe93f483a25cb09950b0084ffd5f8f5c684526d98104a24521c8e1318cd1e` |
| 2026-12-30 00:58 | `run_checks.sh` on commit `0dd390b` with nothing uncommitted, after the recipe of the image, the list of the atlas files and `fetch_atlas.sh` were added and step 7 was given a second part: the steps of the recipe are written out, each must parse, and steps 2 and 3 are run word for word with the files of the atlas read from a copy of the published site (`--site-copy`; no network). Same atlas of three analyses for the first part. All twelve steps passed, with the same counts as before | `records/20261230-005846/`, `846a6d1959446e00794f17eaf33a442fd195fbfecebec500876e0b4812b70598` |
| 2026-12-30 01:06 | By hand: the script of step 5 of the recipe (a container is started from the image and asked over HTTP), after it was rewritten to say what failed. Run word for word with a stand-in for the container program that starts the HTTP entry from the folder steps 2 and 3 had made, three ways: the read-only server (the step passed: `list_fits` answered with the analyses, the tool `fit` was refused with the error for an unknown tool); the server with all its tools (the step stopped with status 1: the call was not refused); nothing started (the step stopped with status 1 after a minute). The stand-in is not a container: this tries the script, not the image | `records/20261230-010608-recipe-container-step/`, `8747036a7e9d0edaa5498b263768409ee204f7b6c4deee014369f2ce29889b3b` |
| 2026-12-30 01:07 | `run_checks.sh` on commit `3a76d22` with nothing uncommitted: commit `0dd390b` with the rewritten step 5 of the recipe. All twelve steps passed, with the same counts as before. **The run of record** | `records/20261230-010731/`, `a94a917f2ee0a0441e1956d09856c5f5e31ace9ceeafafe3f8e4bb950d09faf0` |
| 2026-12-30 01:00, and after the last commit | `tools/public_snapshot.sh` on commit `0dd390b`, and again on the commit that holds this line: nothing found in 175 files each time | none kept |

The first three kept folders used a temporary folder whose path is long and names the working session they were started from; that path is in many of their files. The later ones used a temporary folder of a plain name.

After each run of `run_checks.sh` from 23:20 on, the programs the checks had started had left a few empty folders in the temporary folder that was given (eight after the run of record, no file); they were removed by hand. `README.md` says to give the checks a temporary folder of their own.

Why step 8 failed at 22:53: the check expected the definitions of the fourteen tools in the request the client sent to the stand-in for a model. This client, as it is by default, names the tools of a server in the text of its request and loads their definitions when one is needed, so the stand-in was given none and made no call. The client had started the server, asked it for its tools, prompts and resources, and listed all fourteen (`08_dryrun_stream.jsonl`). The check was not loosened: the dry run was split into two, one as the client is by default, which checks that the fourteen tools are named, and one with the definitions given at once (`ENABLE_TOOL_SEARCH=false`), which checks the definitions and a call of `list_fits` with its return.

The twelve steps, with what `SUMMARY.txt` of the run of record says:

| Step | Result |
|---|---|
| 1 | the instruction text and the output of `flare-tools list` are byte for byte those of the published pipeline |
| 2 | unit tests: 2,182 expectations, 0 failed, 0 skipped |
| 3 | self-tests of `flare-chat` (38 checks) and of the benchmark runner (22 checks) |
| 4 | tool server: all tools 29 of 29 checks; read-only 31 of 31; started through the plugin 30 of 30 |
| 5 | read-only server in an empty environment: 0 calls failed; R packages loaded by the end: digest, jsonlite, yaml; FLARE not to be found |
| 6 | HTTP entry on 127.0.0.1: 20 of 20 checks |
| 7 | folder for a container host, put together by `agent/hosted/build_folder.sh`: no login name and no path of a machine in any file; the build check of the `Dockerfile` passes with the atlas of the folder and fails with an empty atlas; the server run from the folder alone: 0 calls failed, HTTP 20 of 20. The recipe of the image: 6 steps, none uses an action from elsewhere, all 6 parse; steps 2 and 3 run word for word: 42 files of 3 analyses from a copy on this machine, every SHA-256 as listed; the folder they end in has no path of a machine in any file, passes the build check of the `Dockerfile` (and fails it with an empty atlas), and serves from it alone: 0 calls failed, HTTP 20 of 20 |
| 8 | the client validates the plugin and the list of plugin sources, warnings counted as errors |
| 9 | the client installs the plugin from the repository and lists one skill and one tool server |
| 10 | the client loads the plugin for one session from its folder |
| 11 | dry run, client as it is by default: 7 of 7 checks; with the definitions given at once: 8 of 8, with one call of `list_fits` and its return passed on |
| 12 | the settings of whoever ran this were the same before and after; nothing was installed there |

What the validation said besides "passed" (`08_validate.txt`): the plugin has no icon, and it does not declare the hosts its parts reach. Neither changes the result. Both matter for a submission to the client's plugin directory, a step of its own that has not been decided.

What these runs do not show:

- a conversation with a model through the plugin, a prompt, a resource or the hosted server;
- that a model follows the three workflow texts, or does better with them;
- the plugin in any app other than the command-line client, or installed from GitHub instead of from a folder;
- the container image: it has not been built. Step 7 runs the server and the build check of the `Dockerfile` from the folder the image is built from, with the R of this machine (R 4.5.2, jsonlite 2.0.0, yaml 2.3.12, digest 0.6.39); the image would take R 4.5.0, jsonlite 1.9.1, yaml 2.3.10 and digest 0.6.37 from its distribution;
- steps 1 and 4 to 6 of the recipe of the image (the source of a commit from GitHub, the build, the container asked over HTTP, the publication): they need GitHub and a container program and run there for the first time. The two requests of step 5 were sent by hand once to the HTTP entry on this machine (the row of 00:55);
- any step of the deployment in `agent/hosted/README.md`: none was run, and no resource exists at any host. Whether the provider pulls the published image without being given credentials is open (see that page);
- a client reaching the HTTP entry over the internet, and how many visitors it serves at once.

## 3. Elsewhere

- The benchmark of the assistant with models: `tests/agent/README.md`.
- The first conversation of `flare-chat` with a model, and the dry runs of the tool server with a client that came before the plugin, are records of the manuscript's figure on the assistant and are kept with that figure, not in this repository.
