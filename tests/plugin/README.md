# Checks of the plugin, of the server's prompts and resources, and of the hosted server

Everything here runs without a model, and nothing leaves the machine it runs
on. `RECORDS.md` lists every run that was kept, with where its files are.

## One command

With the environment of the pipeline set (`environment/README.md`):

```bash
tests/plugin/run_checks.sh tests/plugin/records/$(date +%Y%m%d-%H%M%S) --client /path/to/client --atlas /path/to/atlas --published /path/to/published-pipeline --site-copy /path/to/copy-of-the-published-site
```

Every option leaves out the steps that need it when it is not given.
`--site-copy` is a copy of the repository of the published website (the
folder that holds `data/`): the recipe of the image takes the files of the
atlas from it, so that the check needs no network.

The temporary work area is made in `$TMPDIR`. Its path is written into the
records, so give it a plain one, and a folder of its own: the programs the
checks start leave a few empty folders there, which the script does not
remove.

The head of `run_checks.sh` says what its twelve steps are. In short:

| Step | What is checked |
| --- | --- |
| 1 | the instruction text and the tool definitions are those of the published pipeline, byte for byte |
| 2 | the unit tests |
| 3 | the self-tests of `flare-chat` and of the benchmark runner |
| 4 | the tool server, spoken to line by line: all tools, the three that only read, and started the way the plugin starts it |
| 5 | a server that only reads needs neither FLARE nor the other programs of the pipeline |
| 6 | the HTTP entry, on 127.0.0.1 |
| 7 | the folder for a container host: put together, looked through, and the server run from it alone; and the recipe by which a build service makes the image: every step parses, and the steps before the container is built are run word for word |
| 8 | the client validates the plugin and the list of plugin sources |
| 9 | the client installs the plugin from the repository |
| 10 | the client loads the plugin for one session |
| 11 | dry run of the client with the plugin against a stand-in for a model, twice |
| 12 | the settings of whoever runs the checks are as before |

Steps 8 to 12 need the command-line program of the client. It is run with an
empty home folder and an empty configuration folder of its own in a
temporary work area, and with every variable of the terminal that names a
provider, a key or a session of the client removed. In step 11 the only
address it is given for a model is `127.0.0.1`, where
`scripted_model_endpoint.py` answers: no request reaches a model.

## The files

| File | What it is |
| --- | --- |
| `run_checks.sh` | the twelve steps; writes one file or more per step into the record folder, `SUMMARY.txt` and `SHA256SUMS` |
| `stdio_check.py` | speaks to `flare-tools serve` on standard input and output and compares every reply with what is expected |
| `serve_logged.py` | stands between a client and the server and keeps every line that passes, with the time |
| `read_only_needs.R` | calls everything a read-only server offers, in an empty environment, and prints the R packages loaded by the end |
| `recipe_steps.R` | writes the script of every step of `.github/workflows/hosted-image.yml` to a file, and stops when a step uses an action from elsewhere |
| `http_check.py` | starts the HTTP entry on 127.0.0.1, sends it requests the way a client does, and stops it |
| `scripted_model_endpoint.py` | the stand-in for a model: answers a request with a call of `list_fits` when that tool was given to it, and with one sentence otherwise |
| `dryrun_read.py` | reads what a dry run kept and says what it shows |
| `tools_checksum.py` | the checksum of the tool definitions the way `flare-chat` takes it |

## Records

A run is kept as a folder `records/<date>-<time>/`, never changed after the
run. `RECORDS.md` has one entry per kept run, oldest first, with the commit
it was made on, what passed, and what the run does not show. A run that
failed is kept and listed like any other.
