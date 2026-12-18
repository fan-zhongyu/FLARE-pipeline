# Reference data packages

The pipeline reads everything that is not the user's own data from a
reference package: one directory per ancestry, `<reference>/<ancestry>/`,
with a record `reference.json` that names the package, its version and every
file with its SHA-256. A file whose checksum differs from the record is
refused. `R/reference.R` describes the layout.

| In the package | Used for |
| --- | --- |
| `variants.tsv.gz` | the positions of the variants in the report |
| `baselineLD_features.tsv.gz` | the default graph between variants |
| `genes_tss.tsv` | the nearest protein-coding gene of a variant |
| `gene_sets/GO.gmt`, `gene_sets/Reactome.gmt` | enrichment of the factors |
| `hm3.tsv.gz` | stage 1: pairing the variants of a file, genome build, allele direction |
| `ldscores/`, `weights/` | stages 2 and 5: LD score regression |
| `plink/` | stage 4: pruning by LD, with the 1000 Genomes genotypes of the ancestry |

The last four are needed only by a run that starts from summary statistics
files.

Built packages are not distributed with this repository. The two packages
the real panels were run with were built with the script in this directory
from public files, as described below. The package in `tests/reference/EUR`
is synthetic (made-up variants, genes and gene sets) and serves the tests
only.

## Sources

Genotypes, LD scores, annotations and regression weights are the files LD
score regression is distributed with (1000 Genomes Phase 3, GRCh37), taken
from the public Zenodo record
[10515792](https://zenodo.org/records/10515792) ("S-LDSC reference files",
CC BY 4.0).

| Ancestry | File of the record | MD5 |
| --- | --- | --- |
| EUR | `1000G_Phase3_plinkfiles.tgz` | `a7773ab485827b533cb300c76356d76b` |
| EUR | `1000G_Phase3_frq.tgz` | `ac29686ffd5b6378789857a522ebca77` |
| EUR | `1000G_Phase3_baselineLD_v2.2_ldscores.tgz` | `b261e0caf06a003e7522938e01b3d349` |
| EUR | `1000G_Phase3_weights_hm3_no_MHC.tgz` | `a98ac0f089ee285177544a3e6e721ca3` |
| EAS | `1000G_Phase3_EAS_plinkfiles.tgz` | `abf52fba6416622ea0757ca9aca51a87` |
| EAS | `1000G_Phase3_EAS_baselineLD_v2.2_ldscores.tgz` | `d36e5ca0bf52bde58f442270f7999afb` |
| EAS | `1000G_Phase3_EAS_weights_hm3_no_MHC.tgz` | not recorded |

The EUR genotypes come without allele frequencies, which are a separate
archive (`--frq-tgz` below); the EAS genotype archive holds its own.

Three more files do not depend on the ancestry:

| File | What it is | SHA-256 of the copy used |
| --- | --- | --- |
| `refGene_hg19.txt.gz` | the refGene transcript table for GRCh37 | `28e7fe22cf1923a6887c7b60e6004c75987f810b8374d4d396021a34ac0410d1` |
| `GO_Biological_Process_2023.txt` | gene sets, one per line: name, description, gene symbols, separated by tabs | `4be7e1b5ed62ab3a8a4837743fa8c9520fc572c5d28dcad8478ed136189908b9` |
| `Reactome_2022.txt` | the same layout | `cfe1adc75aa3137ba74c1b35a3098e88ea1708b204e5edfd788092b7ef5c08f8` |

These three were on disk from an earlier project, and the addresses they
were fetched from were not recorded. A copy fetched today may differ from
the one used, and a package built from it then has other checksums than the
packages of record.

## Building a package

Fetch the archives of one ancestry into a directory and check them:

```bash
cd /path/to/reference/source/EUR
for name in 1000G_Phase3_plinkfiles.tgz 1000G_Phase3_frq.tgz \
            1000G_Phase3_baselineLD_v2.2_ldscores.tgz 1000G_Phase3_weights_hm3_no_MHC.tgz; do
  curl --fail --location --continue-at - --output "$name" \
       "https://zenodo.org/api/records/10515792/files/$name/content"
done
md5sum *.tgz
```

Unpack the weights, then build. The annotation files are large: the build
ran in a job with one core and 24 GB of memory and took three to four
minutes.

```bash
SRC=/path/to/reference/source/EUR
mkdir -p "$SRC/weights" && tar -xzf "$SRC/1000G_Phase3_weights_hm3_no_MHC.tgz" -C "$SRC/weights"
WEIGHTS=$(dirname "$(find "$SRC/weights" -name '*.22.l2.ldscore.gz' | head -n 1)")

Rscript --vanilla runs/reference/build_reference.R \
  --out /path/to/reference/EUR \
  --plink-tgz "$SRC/1000G_Phase3_plinkfiles.tgz" \
  --frq-tgz "$SRC/1000G_Phase3_frq.tgz" \
  --baselineld-tgz "$SRC/1000G_Phase3_baselineLD_v2.2_ldscores.tgz" \
  --weights-dir "$WEIGHTS" \
  --refgene "$SRC/refGene_hg19.txt.gz" \
  --gene-sets "GO=$SRC/GO_Biological_Process_2023.txt,Reactome=$SRC/Reactome_2022.txt" \
  --name 1000G-Phase3-EUR --version 1
```

For EAS the three archives are named as in the table and `--frq-tgz` is left
out. The head of `build_reference.R` describes every option and what goes
into each file of the package. The script writes `reference.json`, and
`sources.json` with the checksum of every source file and the counts of the
build per chromosome. `record_reference.R` writes `reference.json` for a
directory whose files were put in place by other means.

What the build does, in short:

- The HapMap3 table holds the variants the LD score files list, as far as
  the genotype files hold them once, at the same position, with two
  single-letter alleles. `a1` and `a2` are in the order of the bim file;
  `freq` is the frequency of `a1` in these genotypes.
- The LD scores are the column `baseL2` of the baselineLD files (the LD
  score to all variants), written as the source file has them.
- The annotation table has every column of the `.annot.gz` files but `CHR`,
  `BP`, `SNP`, `CM` and `base`: 96 features in version 2.2.
- The gene table has one transcription start per gene. For a gene with
  protein-coding transcripts (`NM_`) only these are looked at.

## The packages of record

| | EUR | EAS |
| --- | --- | --- |
| Name, version | `1000G-Phase3-EUR`, 1 | `1000G-Phase3-EAS`, 1 |
| Samples | 489 | 481 |
| HapMap3 variants | 1,190,321 | 1,071,448 |
| Annotation features | 96 | 96 |
| Genes | 28,237 | 28,237 |
| Size on disk | 1.6 GB | 1.4 GB |

Of the 1,190,321 EUR variants the pipeline pairs files with 1,187,345: those
outside the MHC that are not palindromic and stand alone at their position.
The gene sets are 5,407 of GO and 1,818 of Reactome.

## GRCh38

The source files are in GRCh37, and both packages of record have GRCh37
positions only. With such a package the pipeline reads files in GRCh37, and
files in GRCh38 that name their variants by rsID (with the warning
`reference_without_grch38`); a GRCh38 file without rsIDs fails with a
message that says why. `build_reference.R` takes a table of GRCh38 positions
(`--grch38`, columns `variant` and `pos_grch38`); a variant the table does
not list gets no GRCh38 position.
