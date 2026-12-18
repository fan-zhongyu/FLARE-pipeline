# Benchmark of the pipeline

Simulated panels that the pipeline is run on through the command line a user
would type (`bin/flare-run run <spec> --from bundle`). The fits are real.
What each case must show is written in `expected/expected.yaml`; that file
was written before the cases were run for the first time, and the script
reads its thresholds from there.

| File | What it is |
| --- | --- |
| `world.R`, `make_data.R` | the simulation and the script that writes `data/` and `specs/` from it |
| `data/` | the panels as bundles, with the truth of the planted panel |
| `specs/` | one run specification per panel |
| `expected/expected.yaml` | the criteria |
| `run_benchmark.R` | runs the cases and compares |
| `B11_construction.yaml`, `explore_B11.R` | which cells of panel B11 get too small a standard error, and the experiment behind that choice (below) |

Every panel has 1,000 variants and 12 traits.

| Case | Panel | What must come out |
| --- | --- | --- |
| B1 | three planted factors | three factors pass the screen; cosine with the truth at least 0.9 for loadings and for scores |
| B2 | twenty panels of pure noise | no factor passes the screen in any of them, and the report says "No factors found" |
| B11 | the planted panel with 40 standard errors divided by 1,000 | the bundle check stops the run with the question `se_outliers`; nothing is fitted, no report, no factor output |
| R1 | the specification of B1 run twice | every table has the same checksum in the two manifests |

```bash
Rscript --vanilla tests/benchmark/run_benchmark.R --work tests/benchmark/work
```

That is 24 runs of `flare-run` one after the other, a few minutes on one
core with FLARE 4.0.0 (about 15 seconds for B1 and 11 seconds for each noise
panel). Run it on a compute node. The script writes
`results.tsv` (one row per criterion, expected and observed) and
`details.json` into the work directory and ends with status 1 when a
criterion is not met.

## Result of record

Version 0.4.0 of the pipeline, FLARE 4.0.0 with its default penalties and
the extra variance per trait, 6 December 2026: all 16 criteria met.

| Case | Criterion | Expected | Observed |
| --- | --- | --- | --- |
| B1 | exit code | 0 | 0 |
| B1 | factors passing the screen | 3 | 3 |
| B1 | smallest cosine of the loadings with the truth | at least 0.9 | 0.9996 |
| B1 | smallest cosine of the scores with the truth | at least 0.9 | 0.973 |
| B1 | signs of scores and loadings agree | yes | yes |
| B2 | panels with exit code 0 | 20 | 20 |
| B2 | panels without a factor passing the screen | 20 | 20 |
| B2 | panels whose report says that no factors were found | 20 | 20 |
| B11 | exit code | 2 | 2 |
| B11 | question | `se_outliers` | `se_outliers` |
| B11 | stages run after the bundle check | none | none |
| B11 | report bundle | none | none |
| B11 | factor output left in the run directory | none | none |
| R1 | tables with the same checksum in two runs | 11 of 11 | 11 of 11 |
| R1 | checksums of the manifest agree with the files | yes | yes |
| also | the same run directory run again reads every stage from the cache | yes | yes |

## Why B11 is stopped before the fit

B11 was first written as "a panel with tiny standard errors; the fit does
not converge and no factors are given". No such panel was found. Thirteen
constructions were fitted with FLARE 3.3.2 (`explore_B11.R`): 40, 200 or
1,000 single cells, or the whole column of one trait, with standard errors
divided by 10 up to a million. All thirteen fits ended as converged.

- With scattered cells (ten constructions) the factors were not those of the
  data: the package chose 9 or 12 factors where 3 were planted, and the
  cosine of the loadings with the truth was between 0.03 and 0.82 (0.998 on
  the unchanged panel). For the panel that became B11, 40 cells of 12,000
  divided by 1,000, it was 0.36.
- With a whole trait made more precise (three constructions) the three
  planted factors came back (cosine 0.995 or more).

So input of this kind is a matter of the data and not of convergence, and
the pipeline checks it when it reads the bundle: a cell that is more precise
than its trait and than its variant by more than `checks.se_ratio` (default
10) stops the run with a question before anything is fitted. The criteria of
B11 were changed accordingly on 3 December 2026; this is the one change made
to `expected.yaml` after it was written.

The rule for a fit that does not converge (exit code 3, no report, no factor
output) has no real case for the same reason. It is tested in `tests/unit`
with a stand-in for the fit.
