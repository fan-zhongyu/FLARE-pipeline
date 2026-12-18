# Environment

The pipeline is a set of R files that is run from a checkout; nothing is
installed from this repository. What it needs is found through environment
variables. `example.sh` in this directory lists them: copy it, fill in the
paths of your machine and `source` the copy in the terminal or the job the
pipeline runs in.

There is no container image yet. Until there is one, "the same environment"
means the versions below on the same machine: two runs of one specification
on the same inputs give byte-identical tables there. Identical results
across machines are not promised.

## What was used

| Component | Version |
| --- | --- |
| Operating system | Oracle Linux Server 9.6, x86_64 |
| R | 4.5.2 |
| Linear algebra | OpenBLAS 0.3.30 (LAPACK 3.12.0), on one thread |
| FLARE | 4.0.0 |
| yaml | 2.3.12 |
| jsonlite | 2.0.0 |
| digest | 0.6.39 |
| data.table | 1.17.8 |
| Matrix | 1.7-4 |
| testthat (unit tests only) | 3.3.2 |

FLARE itself brings glmnet 4.1-10, corpcor 1.6.10, Rcpp 1.1.1 and RcppEigen
0.3.4.0.2. The figures of the report are drawn with base R graphics.
Compressed tables are read and written with R's own gzip connections, so
R.utils is not needed.

The three programs set `OMP_NUM_THREADS`, `OPENBLAS_NUM_THREADS` and
`MKL_NUM_THREADS` to 1. With several threads the order of floating-point
additions can change from run to run, and the last digits of a fit with it.

## For a run that starts from summary statistics files

Stages 2 and 5 call LD score regression, stage 4 calls PLINK 2. A run that
starts from a prepared bundle needs neither.

| Component | Version |
| --- | --- |
| LD score regression | the Python 3 port <https://github.com/CBIIT/ldsc>, commit `6c673952cee74bd5c57aef1555a03b1c015399a0` |
| Python for it | 3.9.23, with numpy 1.21.5, pandas 1.3.3, scipy 1.7.3 |
| PLINK 2 | v2.0.0-a.6.9 (29 January 2025) |

`python/ldsc_job.py` imports the LD score regression code from the directory
`FLARE_RUN_LDSC_HOME` names and runs it in one process: 200 jackknife blocks
for the heritability of a trait; in the pairwise regressions the LD scores
are read once and neither intercept is fixed. Every run writes the checksums
of the LD score regression files it used into the `stage.json` of stages 2
and 5.

## Variables

| Variable | Meaning | Default |
| --- | --- | --- |
| `FLARE_RUN_RSCRIPT` | the `Rscript` to use | `Rscript` on the `PATH` |
| `FLARE_RUN_RLIB` | an R library that holds FLARE, put in front of the default ones | none: FLARE is looked for in the default libraries |
| `FLARE_RUN_REFERENCE` | the directory of the reference data packages, one sub-directory per ancestry (same as `--reference`) | none |
| `FLARE_RUN_LDSC_PYTHON` | the Python that LD score regression runs in | needed for stages 2 and 5 |
| `FLARE_RUN_LDSC_HOME` | the directory of the LD score regression code (`ldsc.py`, `ldscore/`) | needed for stages 2 and 5 |
| `FLARE_RUN_PLINK2` | the PLINK 2 program | needed for stage 4 |
| `FLARE_RUN_THREADS` | worker processes for the pairwise regressions | the number of cores Slurm gave the job; 1 outside a job |
| `FLARE_RUN_PROJECT_RLIB` | an R library with a FLARE that has `flare_project()`, used by `flare-run project` only | none: the same FLARE as for the fits |
| `FLARE_TOOLS_SESSION` | the session directory of `flare-tools` (same as `--session`) | none |
| `FLARE_TOOLS_ATLAS` | a directory of finished report bundles the tools may read (same as `--atlas`) | none |
| `FLARE_TOOLS_CATALOGUE` | a directory with the trait catalogue that `search_catalogue` reads, `traits.tsv` and `sources.json` (same as `--catalogue`) | `catalogue/` of the repository |
| `FLARE_AGENT_PYTHON` | the Python that has the library of the model provider, for `flare-chat` | `python3` |
| `FLARE_AGENT_PRIVATE` | further words that `flare-chat` replaces before anything is sent, separated by commas | none |

`FLARE_RUN_PROJECT_RLIB` exists because the fits of record were made with a
library that was installed before `flare_project()` became part of FLARE
4.0.0. With FLARE 4.0.0 as released, one library serves both and the
variable stays empty.

## For the assistant

`flare-chat` and the evaluation in `tests/agent` need Python 3.10 or later
with the library of the model provider; the evaluation also needs a YAML
library. `agent/README.md` and `tests/agent/README.md` give the commands,
and say where the API key is read from: the environment of the terminal the
program is started from, and nowhere else.
