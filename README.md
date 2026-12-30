# FLARE-pipeline

`flare-run` takes a set of GWAS or QTL summary statistics from the files to a
FLARE fit and a report, without any code written by the person who runs it.
It reads one run specification (a YAML file), goes through ten fixed stages
and writes a report bundle: tables, four figures, a front page and a record
of every input and setting. Where it cannot decide something from the files
(which column is the standard error, which genome build the positions are
in), it stops, writes the question down and waits for the answer. It does
not guess.

Three programs are in this repository:

| Program | What it is |
| --- | --- |
| `bin/flare-run` | the pipeline |
| `bin/flare-tools` | the pipeline as fourteen tools with JSON returns, for a language-model assistant or a website backend; also a local MCP server |
| `bin/flare-chat` | an assistant at the terminal that drives the pipeline through those tools, with a model account of your own ([agent/README.md](agent/README.md)) |

This is version 0.5.0 of the pipeline. It fits with
[FLARE](https://github.com/fan-zhongyu/FLARE) 4.0.0.

## What has been run

- **Simulated panels.** The benchmark in `tests/benchmark` (panels of 1,000
  variants and 12 traits: one with three planted factors, twenty of pure
  noise, one with a few standard errors made far too small) meets all of its
  16 criteria with FLARE 4.0.0.
- **Three real panels**, each to a finished report:
  120 Biobank Japan phenotypes from their 120 summary statistics files (East
  Asian reference; 6,751 variants, 46 factors fitted);
  137 Pan-UK Biobank traits from their 137 files (European reference; 45,699
  variants, 42 factors);
  the TenK10K single-cell eQTL matrix, 9,370 genes by 28 blood cell types,
  from a prepared bundle (26 factors).
  For the Biobank Japan panel, the variants, effect estimates, standard
  errors, graph and factors agree with an analysis made outside the pipeline;
  the sampling correlations differ from it by up to 2.5e-4, which is more
  than the 1e-6 set beforehand, and the cause has not been examined. For the
  Pan-UK Biobank panel the number of factors was set to 42 by hand: the
  number the package chose (90) is beyond a size limit of the package for a
  panel of this size. The three fits are shown in the atlas of the
  [FLARE website](https://fan-zhongyu.github.io/FLARE-site/).
- **The assistant** was evaluated on 38 questions with two models, on
  version 0.4.3 ([tests/agent/README.md](tests/agent/README.md)).

Not done, or not tested:

- Projection of a new trait (`flare-run project`) was run on simulated
  panels only, not on a fit of real data.
- The graph from text embeddings of the variants (`graph.type:
  text_embedding`) is not implemented. The graphs are the baselineLD graph,
  a graph built from a table of annotations you bring, and a finished graph
  you bring.
- A graph from an annotation table (`graph.type: annotation`, new in 0.5.0)
  was built on simulated panels only. The pipeline computes no annotations:
  scores of a sequence model, for example, are made outside it.
- The trait catalogue (new in 0.5.0) lists the 257 traits of two of the
  panels above and nothing else of the three releases they come from. The
  pipeline downloads no file. Of the 120 Biobank Japan addresses in it, 35
  were never tried ([catalogue/README.md](catalogue/README.md)).
- The assistant has not been evaluated on these two additions: seven
  questions on them are written and no model has been asked them.
- There is no container image. The environment is whatever you install
  ([environment/README.md](environment/README.md) lists what was used).
  Tables are byte-identical between two runs in the same environment; that
  was not tested across machines.
- The stages run one after the other inside one call of `flare-run run`.
  There is no built-in splitting into cluster jobs.
- The reference packages have GRCh37 positions only. Files in GRCh38 are
  read when they name their variants by rsID.
- Ancestries: reference packages exist for European (EUR) and East Asian
  (EAS) panels.

## What you need

- Linux and R (4.5.2 was used) with the packages FLARE 4.0.0, `yaml`,
  `jsonlite`, `digest`, `data.table` and `Matrix`; `testthat` for the unit
  tests.

  ```r
  remotes::install_github("fan-zhongyu/FLARE@v4.0.0")
  ```

- A reference data package for the ancestry of your panel
  ([runs/reference/README.md](runs/reference/README.md)).
- For a run that starts from summary statistics files: LD score regression
  (the Python 3 port, pinned to one commit) and PLINK 2. A run that starts
  from a prepared bundle needs neither.
- For `flare-chat` only: Python 3.10 or later with the library of the model
  provider, and an API key of your own.

The programs find all of this through environment variables.
[environment/README.md](environment/README.md) lists them with the versions
that were used; `environment/example.sh` is a file to copy and fill in.

## A first run

The repository carries a small simulated panel and a synthetic reference
package, so this works as soon as R and FLARE are installed:

```bash
bin/flare-run check tests/benchmark/specs/B1.yaml
```

```bash
bin/flare-run plan tests/benchmark/specs/B1.yaml --reference tests/reference
```

```bash
bin/flare-run run tests/benchmark/specs/B1.yaml --from bundle --reference tests/reference
```

The last command fits (about ten seconds on this panel) and writes
`tests/benchmark/specs/B1.run/report/`. Open `report/index.html` in a
browser. `check` and `plan` fit nothing. The fits of the three real panels
above took 14 minutes, 58 minutes and about 16 hours, in jobs that were
given 32 to 128 GB of memory, so on a shared cluster `run` belongs in a job
on a compute node.

## Commands

| Command | What it does |
| --- | --- |
| `flare-run check spec.yaml` | checks the run specification and that the files it names exist |
| `flare-run plan spec.yaml` | lists the ten stages: skipped, cached, to be run |
| `flare-run run spec.yaml` | runs; `--until <stage>` stops after a stage, `--from bundle` declares the entry from a prepared bundle |
| `flare-run project --report <report> --trait <file>` | projects a trait that was not in the panel onto a finished fit |
| `flare-run figures --report <report>` | draws the figures and the front page of a report again from its tables |

`plan` and `run` take `--workdir <dir>` (the run directory; default
`<run.name>.run` next to the specification) and `--reference <dir>` (the
directory that holds the reference packages; default: the environment
variable `FLARE_RUN_REFERENCE`).

| Exit code | Meaning |
| --- | --- |
| 0 | finished; the report bundle is written |
| 1 | the run specification is wrong (this includes a FLARE version other than the installed one) |
| 2 | the pipeline has a question for you; see `questions.json` in the run directory |
| 3 | a stage failed, or the fit did not converge; there is no report, only `diagnostics/` |

## The ten stages

| Stage | What it does |
| --- | --- |
| 1 intake | recognises the columns and the genome build of each file, pairs the variants with the HapMap3 table of the reference, filters; asks where it cannot tell |
| 2 ldsc | heritability of each trait, genetic correlation and intercept of each pair (LD score regression) |
| 3 select | drops or flags traits by the thresholds; one row per candidate with the reason |
| 4 variants | variants that every selected trait has an estimate for and whose smallest P is small enough, pruned by LD with PLINK 2 |
| 5 covariance | the sampling correlation between traits, from the pairwise intercepts estimated without the panel's variants |
| 6 bundle | puts the panel together, or reads a prepared bundle; both go through the same checks |
| 7 graph | the graph between variants: built from baselineLD annotations or from a table of annotations of your own, or a finished graph of your own |
| 8 fit | the FLARE fit |
| 9 validate | the noise screen of the package, and enrichment of each factor in GO and Reactome gene sets |
| 10 report | the tables, `manifest.json`, the figures and the front page |

Every stage is an R process of its own and hands over through files. A stage
is not run again when its inputs, its settings, the version of the pipeline
and the answers it used are unchanged.

There is no option for a fit without a graph: `fit.gamma` must be above 0.

## The run specification

Entry from a prepared bundle; fields left out take the defaults shown:

```yaml
spec_version: 1
run:
  name: B1
  seed: 20261203
panel:
  ancestry: EUR            # EUR or EAS
  cohort: simulated
bundle: ../data/B1.rds     # relative to the directory of this file
checks:
  se_ratio: 10             # see "A cell with a far too small standard error"
graph:
  type: baselineLD         # baselineLD, annotation or custom
  k: 5
fit:
  flare_version: "4.0.0"   # an error if another version is installed
  K: auto                  # auto, or a whole number
  alpha: 1                 # the three penalties are the defaults of FLARE 4.0.0
  lambda: 3
  gamma: 5
  extra_variance: true     # the package estimates an extra variance per trait
validation:
  gene_sets: [GO, Reactome]
answers: {}
```

Entry from summary statistics files: a list `traits` takes the place of
`bundle`, one entry per file.

```yaml
panel:
  ancestry: EUR
  cohort: my-study
traits:
  - id: ldl
    name: "LDL cholesterol"
    file: files/ldl.tsv.gz
    type: quantitative      # or binary, with n_cases and n_controls
    n: 400000
    build: GRCh37           # may be left out; the positions are then checked against both builds
    columns: {chr: chr, pos: pos, effect_allele: alt, other_allele: ref, eaf: af, beta: beta, se: se}
  - id: hdl
    file: files/hdl.tsv.gz
    type: quantitative
    n: 400000
selection:                  # defaults
  min_neff: 5000
  min_hm3_snps: 200000
  duplicate_rg: 0.95
  min_traits: 3
variants:                   # defaults
  min_p: 1.0e-5
  clump_r2: 0.2
  clump_kb: 250
  min_variants: 500
```

`columns` may be left out; stage 1 then recognises the columns by their
names and asks when two columns fit the same role. A misspelt field is an
error and is never silently ignored. Every setting that differs from its
default is listed in the report.

A bundle is an R list saved with `saveRDS()`: the matrices `B` (effects) and
`SE` (standard errors), variants by traits, with row and column names, and
`C`, the sampling correlation between traits (the identity matrix when the
samples do not overlap). Optional: `C_se` and `sample_sd`, a logical `mask`
of observed cells, and the tables `variants` and `traits`. `R/stage_bundle.R`
has the full list and the checks.

### A graph from annotations of your own

```yaml
graph:
  type: annotation
  file: files/scores.tsv   # relative to the directory of the run specification
  k: 5
```

The file is a tab-separated table with a header: the variant identifier in
the first column and one annotation per further column, numbers only, no
missing values among the variants of the panel. It may list more variants
than the panel has. The graph is built from it exactly as the baselineLD
graph is built from the features of the reference package: the columns are
normalised, and every variant is connected to its `k` nearest neighbours
among the variants of the panel.

The table has to name the variants as the panel does. Stage 6 writes those
names, in the order of the panel, into `stages/06_bundle/variants.tsv` of
the working directory of the run (first column). The panel does not depend
on the graph, so the usual order is: run with `--until bundle`, make the table
for the variants listed there, then name it in the run specification and
run again; stages 1 to 6 are not repeated. A table that covers too few
variants of the panel stops stage 7, and the message shows a name the panel
uses.

`type: custom` takes a finished graph instead: an `.rds` matrix, or a
tab-separated edge list with the columns `from`, `to` and `weight`. It is
checked and not rebuilt.

### A cell with a far too small standard error

The fit weights every cell by the inverse of its squared standard error. A
few dozen cells with standard errors a thousand times too small (a truncated
number, a column in other units) outweigh everything else in their rows;
FLARE still converges, and the factors are no longer those of the data.
Nothing in the fit shows it. So the bundle check compares every cell with
its trait and with its variant, and when a cell is more than
`checks.se_ratio` times (default 10) more precise by both comparisons, the
pipeline stops before the fit and asks (`se_outliers`): `stop`, or `keep`
when the standard errors are right. On the GWAS panels this was tried on,
the most extreme cell was at 1.0 to 1.4; on the single-cell eQTL matrix, at
6.6 (genes expressed in one cell type only).

## Questions

A stage that cannot decide writes its question into `questions.json` in the
run directory and the run ends with exit code 2. The answer goes into the
section `answers` of the run specification, and the same command is run
again; finished stages are read from the cache.

| Code | Stage | When | Answers |
| --- | --- | --- | --- |
| `columns_ambiguous` | 1 | a needed column is not recognised, or two columns fit | the column for each role |
| `build_unknown` | 1 | the positions fit neither build, or not the one the specification names | `GRCh37`, `GRCh38`, `drop` |
| `allele_direction` | 1 | allele frequencies run against the reference, or there is no frequency column to check with | `keep`, `swap`, `drop` |
| `ancestry_mismatch` | 1 | allele frequencies do not look like the ancestry named | `drop`, `keep` |
| `sample_size_missing` | 1 | no sample size in the file or in the specification | add it to the specification |
| `too_few_traits` | 3 | fewer traits selected than `selection.min_traits` | change the specification |
| `too_few_variants` | 4 | fewer variants than `variants.min_variants` | change the specification |
| `se_outliers` | 6 | see above | `keep`, `stop` |

Stage 1 looks at all files before it stops, so the questions come together.

## The report bundle

```
report/
  index.html         front page: what was found, the four figures, the table of factors,
                     where each file is. Opens in a browser, needs no network.
  manifest.json      checksums of the specification, of every input file and of every
                     table; versions of the software
  run_spec.yaml      the specification with defaults and answers filled in
  status.json        the verdict and the state of every stage
  tables/
    traits.tsv  trait_pairs.tsv  variants.tsv  loadings.tsv  scores.tsv.gz
    factors.tsv  top_loci.tsv  enrichment.tsv  convergence.tsv
    graph_check.json  neighbours.tsv.gz
  figures/
    loadings.png|pdf        loadings, traits by factors
    factor_screen.png|pdf   every fitted factor against the noise threshold
    factor_traits.png|pdf   the traits with the largest loadings on each factor
    enrichment.png|pdf      the most significant gene sets of each factor
    figures.json            what was drawn, from which tables, and what was not drawn and why
  fit/fit.rds        the fitted object
  logs/
```

- Three of the figures show the factors that pass the noise screen;
  `factor_screen` shows all fitted factors. When no factor passes, the
  report is still written and says "No factors found".
- A factor is labelled with its most significant gene set when it has one,
  and with its three largest traits otherwise; `factors.tsv` says which.
- The tables hold no time stamps and no absolute paths, and numbers are
  written with six significant digits, so two runs of the same specification
  on the same inputs in the same environment give byte-identical tables.
  `manifest.json` is what to compare.
- When `flare_fit()` reports that it did not converge, the run ends with
  exit code 3 and keeps the convergence record only. No factors are written
  anywhere, and a report left by an earlier run in the same directory is
  removed.

## Projecting a new trait

```bash
bin/flare-run project --report <report> --trait <summary statistics file>
```

The variant scores of the fit stay as they are, and one column of loadings
is solved for the new trait, with `flare_project()` of FLARE 4.0.0. The file
goes through the checks of stage 1, and the questions are answered with
options of the command (`--columns`, `--build`, `--allele-direction`). A
trait whose file covers fewer than 80% of the variants of the fit that can
be paired is refused; missing variants are not imputed.

The result directory (default `<file>.projection`) holds `projection.json`,
`loadings.tsv` (loading on each factor that passed the screen, with a
jackknife standard error over 200 blocks of the genome),
`similar_traits.tsv` and `trait_on_panel.tsv.gz`. Whether the trait "falls
on the factors" is decided by 1,000 permutations of the rows of the scores.
A trait with little signal at these variants comes out as "not on the
factors"; that is a matter of power and does not show that the trait is
unrelated to them. Loadings are inflated when the new trait comes from the
same individuals as the traits of the fit; by how much has not been
measured.

## The tools and the assistant

```bash
bin/flare-tools list
```

```bash
bin/flare-tools call get_status --session <session directory> --args '{"run": "lipids"}'
```

```bash
bin/flare-tools serve --session <session directory>
```

The fourteen tools: `search_catalogue`, `inspect_file`, `check_inputs`,
`select_traits`, `build_panel`, `get_graph`, `fit`, `validate_factors`,
`make_report`, `project_trait`, `list_fits`, `get_table`, `get_status`,
`answer_question`. `search_catalogue` looks traits up in the catalogue of
public GWAS summary statistics in [catalogue/](catalogue/README.md): cohort,
ancestry, sample sizes, where the file is and how a run specification names
its columns. It reads that list and nothing else, and no tool downloads
anything. The other tools
read only the files in `files/` of the session directory. No tool fits
without the checks. A fit that did not converge returns its convergence
record and no factors. Every number comes with its source (run, stage,
file). `serve` offers the tools over the Model Context Protocol on standard
input and output.

`bin/flare-chat` is a conversation with a language model that can do one
thing, call these tools. How to start it, what is sent to the model
provider, what it costs and what was tested are in
[agent/README.md](agent/README.md). The evaluation, with its questions,
checks and results, is in [tests/agent/README.md](tests/agent/README.md).

### The published analyses in a chat application, without installing anything

A server that only reads runs at this address:

```text
https://flare-tools.thankfulgrass-7c265742.northcentralus.azurecontainerapps.io/mcp
```

Add it to a chat application that takes a remote server of the Model Context
Protocol (many call this a custom connector). No login is asked. The
application then has three of the tools, `list_fits`, `get_table` and
`search_catalogue`, over the published analyses of the atlas and the trait
catalogue, with two prompts and eight resources. It starts no analysis and
reads no file of yours: to run FLARE on your own data, install this
pipeline.

- The first answer after a pause can take longer: the server stops when
  nobody uses it and starts again at the next request.
- What you type and what the model answers go to the provider of your chat
  application, as always. The server sees the calls of its tools. Its own log
  has one line per request (time, method, name of the tool, prompt or
  resource, status, time taken), without the address of the caller and
  without the arguments of a call.
- The address is that of a small deployment that may move or stop. This page
  gives the current one.
- It was tried once with a chat application and a model (2026-12-30): one
  recorded test, not an evaluation. The benchmark of
  [tests/agent/README.md](tests/agent/README.md) was run with `flare-chat`,
  not through this server.

What the server is, how it was checked and how to run one of your own are in
[agent/hosted/README.md](agent/hosted/README.md).

## Reference data packages

One directory per ancestry, `<reference>/<ancestry>/`, with a record
`reference.json` that names every file with its SHA-256. The pipeline reads
reference files only through this record and refuses a file whose checksum
differs, so that a report can say which reference it was computed with.

[runs/reference/README.md](runs/reference/README.md) says what a package
holds, which public files it is built from and how to build one. The package
in `tests/reference/EUR` is synthetic and is for the tests only.

## Tests

```bash
Rscript --vanilla tests/unit/run.R
```

The unit tests fit nothing and take a few minutes. Where a fit is needed
they use a stand-in built from the truth of the simulated panel, and
stand-ins for LD score regression and PLINK 2; on a machine that has the two
real programs they also run a 3,000-variant example with them.

```bash
Rscript --vanilla tests/benchmark/run_benchmark.R --work tests/benchmark/work
```

The benchmark makes 24 runs on simulated panels, with real fits, through
the command line a user would type, and compares the results with
`tests/benchmark/expected/expected.yaml`, which was written before the first
run ([tests/benchmark/README.md](tests/benchmark/README.md)). Run it on a
compute node.

## Layout

```
bin/               flare-run, flare-tools, flare-chat
R/                 the pipeline: specification, stages, driver, command line, tools
python/ldsc_job.py calls the pinned LD score regression code in one process
agent/             the assistant: program, guide for its users, what the evaluation was run with
catalogue/         public GWAS summary statistics to choose traits from: the list, its sources, the script that builds it
environment/       what to install, and a file of settings to copy
runs/reference/    building a reference data package
tests/unit/        unit tests
tests/benchmark/   simulated panels, specifications, criteria, the script that runs them
tests/agent/       the evaluation of the assistant: questions, checks, grader, runner
tests/reference/   a synthetic reference package for the tests
```

## Licence

MIT; see [LICENSE](LICENSE). The public files a reference data package is
built from have terms of their own;
[runs/reference/README.md](runs/reference/README.md) lists the sources.
