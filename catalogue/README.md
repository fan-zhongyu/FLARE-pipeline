# The trait catalogue

A list of public GWAS summary statistics to choose traits from before any
file is downloaded: one row per trait of a public release in one ancestry
group. The tool `search_catalogue` of `flare-tools` reads it, and so does the
assistant when someone asks which traits of which cohorts could go into a
panel.

The catalogue holds what a source publishes about a trait. It does not hold
summary statistics, it downloads nothing, and it does not say which traits go
together: that is decided on the files, by stages 2 and 3 of the pipeline
(heritability, genetic correlation, the thresholds of the run specification).

## What is listed

| Source | Cohort | Ancestry | Rows | What they are |
| --- | --- | --- | ---: | --- |
| `panukbb` | UK Biobank | EUR | 137 | the traits of the Pan-UKBB panel that was run with this pipeline |
| `bbj2021` | BioBank Japan | EAS | 101 | the traits of the BBJ 120 panel from the 2021 release |
| `bbj2018` | BioBank Japan | EAS | 19 | the traits of the BBJ 120 panel from Kanai et al. 2018 |

These 257 rows are the traits of two panels this pipeline was run on. Each of
the three releases holds more traits than are listed, and there are many
releases that are not listed at all. A search that finds nothing says that
the catalogue has nothing, not that no such data exist.

All 137 Pan-UKBB files were downloaded once, and their sizes and MD5 sums
agreed with those the release states. Of the 120 BioBank Japan addresses, 85
are those of an earlier download and 35 were written by the pattern of the
others and never tried; the column `url_checked` says which.

## Files

| File | What it is |
| --- | --- |
| `traits.tsv` | the catalogue: written by `build_catalogue.R`, not by hand |
| `sources.json` | per source: the release, its site, what of it is listed, what its files are and how one is made ready for the pipeline |
| `sources/` | one list per release, in the columns below without `id`, `cohort` and `n_eff`, and with `code`, what the source calls the trait |
| `build_catalogue.R` | writes `traits.tsv` from the lists and checks it |

## The columns of `traits.tsv`

| Column | Meaning |
| --- | --- |
| `id` | the name of the row: source, ancestry and the code of the source, joined by dots. It can be used as the `id` of the trait in a run specification |
| `source` | the key of the source in `sources.json` |
| `cohort` | the cohort the trait was measured in |
| `ancestry` | the ancestry group of the results |
| `trait`, `category` | as the source names them |
| `type` | `binary` or `quantitative` |
| `sex` | which participants, where the source says |
| `n`, `n_cases`, `n_controls` | sample sizes as the source states them |
| `n_eff` | the effective sample size as stage 1 computes it: `n` for a quantitative trait, 2 x cases x controls / (cases + controls) for a binary one |
| `qc` | the quality flag of the source, where it has one |
| `build` | the genome build of the positions in the file |
| `file`, `bytes`, `md5` | the file of the release; size and checksum where the source states them |
| `url` | where the file is |
| `url_checked` | `yes` when a download from this address has worked, `no` when the address was never tried |
| `columns` | the `columns` entry of the run specification for the file once it is made ready (see `preparation` of the source) |

## From a row to a run

A file of these sources is not read by the pipeline as it is downloaded: a
Pan-UKBB file holds every ancestry group in one table of about 28 million
rows, and a BioBank Japan file is a zip archive. `sources.json` says for each
source what has to be taken out (`preparation`). The steps are the user's:
download the file from `url`, make it ready, put the table into `files/` of
the session. The trait then enters a run specification with the `type`, the
sample sizes, the `build` and the `columns` of its row:

```yaml
traits:
  - id: bbj2021.EAS.LDLC
    name: "LDL-cholesterol (LDL-C)"
    file: files/LDLC.txt.gz
    type: quantitative
    n: 72866
    build: GRCh37
    columns: {snp: SNP, chr: CHR, pos: BP, effect_allele: ALLELE1, other_allele: ALLELE0, eaf: A1FREQ, info: INFO, beta: BETA, se: SE, p: P_BOLT_LMM_INF}
```

## Searching

```bash
bin/flare-tools call search_catalogue --session my-session
```

```bash
bin/flare-tools call search_catalogue --session my-session --args '{"text": "cholesterol triglycerides", "ancestry": "EAS", "min_n_eff": 50000}'
```

```bash
bin/flare-tools call search_catalogue --session my-session --args '{"ids": ["bbj2021.EAS.LDLC"]}'
```

Without arguments the return says what the catalogue holds: rows per source
and ancestry, and the categories of each source. `text` is a list of words; a
row is returned when its trait name, category, cohort or id has at least one
of them, and rows with more of the words come first. Rows asked for by `ids`
come with every column and with the description of their sources. Every
return names the file it was read from and its checksum.

## Adding a source

1. Write the list of the release into `sources/`, one row per trait and
   ancestry group, in the columns of the lists that are there.
2. Describe the source in `sources.json`: `cohort`, `release`, `site`,
   `terms`, `listed` (what of the release the list covers), `files`,
   `preparation`, and `list`, the file of the list.
3. Build and check:

   ```bash
   "$FLARE_RUN_RSCRIPT" --vanilla catalogue/build_catalogue.R
   ```

   Nothing is written when a check fails. The same checks run before every
   search, so a catalogue that does not pass them is not searched.

Another catalogue can be used in place of this one: `flare-tools --catalogue
<directory>`, or the environment variable `FLARE_TOOLS_CATALOGUE`.
