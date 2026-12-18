# The reference data package.
#
# One package per ancestry: a directory <root>/<ancestry>/ with a
# reference.json that names the package, its version, and every file with its
# checksum. The pipeline reads reference files only through this record and
# refuses a file whose checksum differs, so that a report can say exactly
# which reference it was computed with.
#
# reference.json:
#   {
#     "name": "...", "version": "...", "ancestry": "EUR",
#     "files": {
#       "variants":   {"path": "variants.tsv.gz", "sha256": "..."},
#       "baselineLD": {"path": "baselineLD_features.tsv.gz", "sha256": "..."},
#       "genes":      {"path": "genes_tss.tsv", "sha256": "...", "build": "GRCh37"},
#       "gene_sets":  {"GO": {"path": "gene_sets/GO.gmt", "sha256": "..."},
#                      "Reactome": {"path": "gene_sets/Reactome.gmt", "sha256": "..."}}
#     }
#   }
# A run that starts from summary statistics files needs four more entries:
#       "hm3":        {"path": "hm3.tsv.gz", "sha256": "..."},
#       "ld_scores":  {"prefix": "ldscores/base.", "files": {"<file>": "<sha256>", ...}},
#       "ld_weights": {"prefix": "weights/weights.", "files": {...}},
#       "genotypes":  {"prefix": "plink/1000G.EAS.QC.", "files": {...}}
# The last three are groups of files a program reads by a prefix followed by
# the chromosome: LD scores and regression weights in the layout of LDSC,
# genotypes of the 1000 Genomes samples of the ancestry as PLINK bed/bim/fam.
#
# Tables:
#   variants    variant, chr, pos_grch37, pos_grch38, effect_allele, other_allele
#   hm3         variant, chr, pos_grch37, pos_grch38, a1, a2, freq (HapMap3)
#   baselineLD  variant, then one column per annotation feature
#   genes       gene_id, gene, gene_type, chr, tss   (coordinates in `build`)
#   gene sets   GMT: set name, description, then the gene symbols

open_reference <- function(root, ancestry) {
  if (is.null(root) || !nzchar(root)) {
    stage_failure("reference_missing", paste0(
      "No reference data package was given. Pass --reference <directory> or set ",
      "FLARE_RUN_REFERENCE; the directory holds one sub-directory per ancestry."))
  }
  dir <- file.path(root, ancestry)
  record_file <- file.path(dir, "reference.json")
  if (!file.exists(record_file)) {
    stage_failure("reference_missing", paste0(
      "No reference data package for ancestry ", ancestry, " under ", root,
      " (expected ", file.path(ancestry, "reference.json"), ")."))
  }
  record <- read_json(record_file)
  if (!identical(record$ancestry, ancestry)) {
    stage_failure("reference_ancestry", paste0(
      "The reference package under ", ancestry, "/ declares ancestry ",
      record$ancestry %||% "(none)", "."))
  }
  list(dir = dir, name = record$name, version = record$version, ancestry = ancestry,
       files = record$files)
}

reference_entry <- function(reference, ...) {
  entry <- reference$files
  for (key in c(...)) entry <- entry[[key]]
  entry
}

# The file behind an entry as an input of a stage, or NULL when the package
# does not have it.
reference_input <- function(reference, ...) {
  entry <- reference_entry(reference, ...)
  if (is.null(entry)) return(NULL)
  input_file(paste0("reference:", reference$name, "/", reference$version, "/", entry$path),
             file.path(reference$dir, entry$path))
}

# Path of a reference file after its checksum has been compared with the
# record of the package.
reference_file <- function(reference, ...) {
  entry <- reference_entry(reference, ...)
  if (is.null(entry)) {
    stage_failure("reference_missing", paste0(
      "The reference package ", reference$name, " ", reference$version,
      " has no entry ", paste(c(...), collapse = "/"), "."))
  }
  path <- file.path(reference$dir, entry$path)
  if (!file.exists(path)) {
    stage_failure("reference_missing", paste0("Reference file not found: ", entry$path, "."))
  }
  if (!identical(sha256_file(path), entry$sha256)) {
    stage_failure("reference_checksum", paste0(
      "Reference file ", entry$path, " does not have the checksum recorded in ",
      "reference.json; the package is damaged or was edited."))
  }
  path
}

# The record of the package itself as an input of a stage. Stages that read
# many reference files through one prefix (LD scores by chromosome, genotype
# files) take the record as their input: it holds the checksum of every one of
# those files, and the files are compared with it when the stage runs.
reference_record_input <- function(reference) {
  input_file(paste0("reference:", reference$name, "/", reference$version, "/reference.json"),
             file.path(reference$dir, "reference.json"))
}

# A group of files that a program reads by a common prefix. The entry is
#   {"prefix": "ldscores/base.", "files": {"ldscores/base.1.l2.ldscore.gz": "<sha256>", ...}}
# Every file is compared with its checksum; the result is the prefix on this
# machine.
reference_prefix <- function(reference, key) {
  entry <- reference_entry(reference, key)
  if (is.null(entry) || !is_string(entry$prefix) || !length(entry$files)) {
    stage_failure("reference_missing", paste0(
      "The reference package ", reference$name, " ", reference$version, " has no entry ", key,
      " (a prefix and the checksums of its files)."))
  }
  for (file in names(entry$files)) {
    path <- file.path(reference$dir, file)
    if (!file.exists(path)) stage_failure("reference_missing", paste0("Reference file not found: ", file, "."))
    if (!identical(sha256_file(path), entry$files[[file]])) {
      stage_failure("reference_checksum", paste0(
        "Reference file ", file, " does not have the checksum recorded in reference.json; ",
        "the package is damaged or was edited."))
    }
  }
  file.path(reference$dir, entry$prefix)
}

# Write reference.json for a package directory whose files lie in the layout
# below; whatever is there is recorded with its checksum.
#   hm3.tsv.gz  variants.tsv.gz  baselineLD_features.tsv.gz  genes_tss.tsv
#   gene_sets/<collection>.gmt
#   ldscores/<prefix><chr>.l2.ldscore.gz and <prefix><chr>.l2.M_5_50
#   weights/<prefix><chr>.l2.ldscore.gz
#   plink/<prefix><chr>.bed, .bim, .fam
# The prefix of a group is what its file names share before the chromosome
# number.
write_reference_record <- function(dir, name, version, ancestry, genes_build = "GRCh37") {
  single <- function(path, more = list()) {
    if (!file.exists(file.path(dir, path))) return(NULL)
    c(list(path = path, sha256 = sha256_file(file.path(dir, path))), more)
  }
  group <- function(sub) {
    names <- sort(list.files(file.path(dir, sub)))
    if (!length(names)) return(NULL)
    prefix <- unique(sub("[0-9]+\\.[^.]*(\\.[^0-9][^.]*)*$", "", names))
    if (length(prefix) != 1L || !nzchar(prefix)) {
      stop("The files under ", sub, "/ do not share one prefix followed by the chromosome number.")
    }
    paths <- file.path(sub, names)
    list(prefix = file.path(sub, prefix),
         files = lapply(stats::setNames(paths, paths), function(p) sha256_file(file.path(dir, p))))
  }
  sets <- sort(list.files(file.path(dir, "gene_sets"), pattern = "\\.gmt$"))
  files <- list(
    variants = single("variants.tsv.gz"), baselineLD = single("baselineLD_features.tsv.gz"),
    genes = single("genes_tss.tsv", list(build = genes_build)),
    gene_sets = if (length(sets)) lapply(stats::setNames(sets, sub("\\.gmt$", "", sets)),
                                         function(f) single(file.path("gene_sets", f))),
    hm3 = single("hm3.tsv.gz"), ld_scores = group("ldscores"), ld_weights = group("weights"),
    genotypes = group("plink"))
  files <- files[!vapply(files, is.null, NA)]
  write_json(list(name = name, version = version, ancestry = ancestry, files = files),
             file.path(dir, "reference.json"))
  invisible(names(files))
}

reference_label <- function(reference) {
  list(name = reference$name, version = reference$version, ancestry = reference$ancestry)
}

# Gene sets in GMT format: one set per line, tab-separated: name,
# description, genes.
read_gmt <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(lines)]
  parts <- strsplit(lines, "\t", fixed = TRUE)
  names <- vapply(parts, `[[`, "", 1L)
  if (anyDuplicated(names)) stop("Duplicated gene set names in ", basename(path), ".")
  sets <- lapply(parts, function(p) unique(p[-(1:2)][nzchar(p[-(1:2)])]))
  descriptions <- vapply(parts, function(p) if (length(p) > 1L) p[[2L]] else "", "")
  list(names = names, descriptions = descriptions, genes = stats::setNames(sets, names))
}
