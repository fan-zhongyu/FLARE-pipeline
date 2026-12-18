# Build the reference package of one ancestry from the files LD score
# regression is distributed with (1000 Genomes Phase 3, GRCh37):
#
#   Rscript runs/reference/build_reference.R --out <root>/<ancestry> \
#       --plink-tgz <1000G_Phase3_<ancestry>_plinkfiles.tgz> \
#       --baselineld-tgz <1000G_Phase3_<ancestry>_baselineLD_v2.2_ldscores.tgz> \
#       --weights-dir <directory of <prefix><chr>.l2.ldscore.gz> \
#       --refgene <refGene_hg19.txt.gz> \
#       --gene-sets GO=<file>,Reactome=<file> \
#       --name <name> --version <version> \
#       [--frq-tgz <archive of the .frq files>] [--grch38 <table>] [--compare-with <table>] \
#       [--chromosomes 1-22] [--work <directory>]
#
# What goes into the package (the layout of R/reference.R):
#
#   plink/        the bed, bim and fam files of the genotype archive, as they are
#   ldscores/     base.<chr>.l2.ldscore.gz: the LD score to all variants (the
#                 column baseL2 of the baselineLD files), for the variants those
#                 files list, which are the HapMap3 variants; base.<chr>.l2.M_5_50:
#                 the number of common variants (first entry of the source file)
#   weights/      the regression weights, renamed to weights.<chr>.l2.ldscore.gz
#   hm3.tsv.gz    the HapMap3 variants: those of the LD score files that the
#                 genotype files hold once, at the same position, with two
#                 single-letter alleles. a1 and a2 are the two alleles in the
#                 order of the bim file; freq is the frequency of a1 in the
#                 genotypes, from the .frq files of the genotype archive or,
#                 where the genotypes are distributed without them (EUR), of
#                 the archive --frq-tgz names.
#   variants.tsv.gz             the same variants in the columns a bundle uses
#   baselineLD_features.tsv.gz  the annotation of those variants: every column
#                 of the .annot.gz files but CHR, BP, SNP, CM and base
#   genes_tss.tsv  one transcription start per gene from refGene (GRCh37)
#   gene_sets/     the gene set files, copied
#   reference.json the record with every checksum
#   sources.json   where each file came from, and the counts of the build
#
# GRCh38 positions. The source files are in GRCh37. --grch38 names a table
# with the columns variant and pos_grch38 (tab-separated, may be gzipped);
# variants it does not list, and all variants without it, get no GRCh38
# position (NA). The pipeline pairs such variants with files in GRCh37 and
# with files that are paired by name.
#
# --compare-with names a table with the columns SNP, CHR, BP, A1, A2 (the
# variant table of an earlier panel). The build prints how many of its
# variants are in the HapMap3 table with the same position and the same
# allele order; it changes nothing.
#
# The archives are unpacked under --work (default: <out>.work), which is
# removed at the end. Run it in a Slurm job: the annotation files are large.

local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]])))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  data.table::setDTthreads(1L)

  args <- commandArgs(TRUE)
  value <- function(flag, default = NULL) {
    at <- match(flag, args)
    if (is.na(at) || at == length(args)) default else args[[at + 1L]]
  }
  needed <- c("--out", "--plink-tgz", "--baselineld-tgz", "--weights-dir", "--refgene", "--gene-sets",
              "--name", "--version")
  missing <- needed[vapply(needed, function(flag) is.null(value(flag)), NA)]
  if (length(missing)) {
    cat("build_reference.R: missing", paste(missing, collapse = ", "), "\n(see the head of the script)\n")
    quit(save = "no", status = 1L)
  }
  say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
  fail <- function(...) {
    cat("BUILD_FAILED", ..., "\n")
    quit(save = "no", status = 1L)
  }
  read_gz <- function(path, ...) {
    data.table::fread(cmd = paste("gzip -dc", shQuote(path)), showProgress = FALSE, data.table = FALSE, ...)
  }
  write_gz_lines <- function(lines, path) {
    con <- gzfile(path, open = "wb")
    on.exit(close(con))
    writeLines(lines, con, sep = "\n", useBytes = TRUE)
  }

  out <- value("--out")
  ancestry <- basename(out)
  work <- value("--work", paste0(sub("/+$", "", out), ".work"))
  range <- as.integer(strsplit(value("--chromosomes", "1-22"), "-", fixed = TRUE)[[1L]])
  chromosomes <- seq(range[[1L]], range[[length(range)]])
  sources <- list()
  source_file <- function(role, path) {
    if (!file.exists(path)) fail("source file not found:", path)
    sources[[role]] <<- list(file = basename(path), sha256 = sha256_file(path), bytes = file.size(path))
    path
  }
  if (file.exists(file.path(out, "reference.json"))) fail("there is a package in", out, "already; remove it first")
  unlink(work, recursive = TRUE)
  for (dir in c(out, work, file.path(out, c("plink", "ldscores", "weights", "gene_sets")))) ensure_dir(dir)
  say("building the reference package of", ancestry, "in", out)

  # The files of an unpacked archive by chromosome: <anything>.<chr>.<ending>
  by_chromosome <- function(dir, ending) {
    files <- list.files(dir, recursive = TRUE, full.names = TRUE)
    files <- files[grepl(paste0("\\.[0-9]+\\.", ending, "$"), files)]
    chr <- as.integer(sub(paste0("^.*\\.([0-9]+)\\.", ending, "$"), "\\1", files))
    # two files for one chromosome would leave it to chance which one is read
    if (anyDuplicated(chr[chr %in% chromosomes])) fail("more than one", ending, "file for a chromosome in", dir)
    found <- stats::setNames(files[match(chromosomes, chr)], chromosomes)
    if (anyNA(found)) fail("no", ending, "file for chromosome", paste(chromosomes[is.na(found)], collapse = ", "), "in", dir)
    found
  }
  unpack <- function(archive, name) {
    dir <- file.path(work, name)
    ensure_dir(dir)
    if (system2("tar", c("-xzf", shQuote(archive), "-C", shQuote(dir))) != 0L) fail("could not unpack", archive)
    dir
  }

  # Genotypes --------------------------------------------------------------------
  say("unpacking the genotype archive")
  plink_dir <- unpack(source_file("genotypes", value("--plink-tgz")), "plink")
  bim_files <- by_chromosome(plink_dir, "bim")
  # The allele frequencies of the same samples: files of the genotype archive,
  # or of an archive of their own.
  frq_dir <- if (is.null(value("--frq-tgz"))) plink_dir else unpack(source_file("frequencies", value("--frq-tgz")), "frq")
  frq_files <- by_chromosome(frq_dir, "frq")
  for (ending in c("bed", "bim", "fam")) {
    files <- by_chromosome(plink_dir, ending)
    if (!all(file.copy(files, file.path(out, "plink", basename(files))))) fail("could not copy the", ending, "files")
  }
  samples <- unique(vapply(by_chromosome(plink_dir, "fam"), function(f) length(readLines(f)), 1L))
  if (length(samples) != 1L) fail("the fam files do not hold the same number of samples")
  say("genotypes:", samples, "samples,", length(chromosomes), "chromosomes")

  # LD scores, HapMap3 variants and their annotation --------------------------------
  say("unpacking the baselineLD archive")
  ld_dir <- unpack(source_file("baselineLD", value("--baselineld-tgz")), "baselineLD")
  ld_files <- by_chromosome(ld_dir, "l2\\.ldscore\\.gz")
  m_files <- by_chromosome(ld_dir, "l2\\.M_5_50")
  annot_files <- by_chromosome(ld_dir, "annot\\.gz")
  not_features <- c("CHR", "BP", "SNP", "CM", "base")
  hm3 <- list()
  features <- list()
  feature_names <- NULL
  counts <- list()
  for (chr in chromosomes) {
    key <- as.character(chr)
    ld <- read_gz(ld_files[[key]], select = c("CHR", "SNP", "BP", "baseL2"),
                  colClasses = list(character = c("SNP", "baseL2")))
    if (anyDuplicated(ld$SNP)) fail("chromosome", chr, ": the LD score file lists a variant twice")
    # the LD score as it is written in the source, not as a number read and written again
    write_gz_lines(c("CHR\tSNP\tBP\tL2", paste(ld$CHR, ld$SNP, ld$BP, ld$baseL2, sep = "\t")),
                   file.path(out, "ldscores", paste0("base.", chr, ".l2.ldscore.gz")))
    common <- scan(m_files[[key]], what = "", quiet = TRUE)[[1L]]
    writeLines(common, file.path(out, "ldscores", paste0("base.", chr, ".l2.M_5_50")))

    bim <- data.table::fread(bim_files[[key]], header = FALSE, showProgress = FALSE, data.table = FALSE,
                             col.names = c("chr", "variant", "cm", "pos", "a1", "a2"),
                             colClasses = list(character = c(2L, 5L, 6L)))
    frq <- data.table::fread(frq_files[[key]], header = TRUE, showProgress = FALSE, data.table = FALSE,
                             colClasses = list(character = c("SNP", "A1", "A2")))
    once <- !(duplicated(bim$variant) | duplicated(bim$variant, fromLast = TRUE))
    at <- match(ld$SNP, bim$variant)
    in_genotypes <- !is.na(at)
    named_once <- in_genotypes & once[at]
    same_position <- named_once & bim$pos[at] == ld$BP
    a1 <- toupper(bim$a1[at])
    a2 <- toupper(bim$a2[at])
    letters_only <- same_position & a1 %in% c("A", "C", "G", "T") & a2 %in% c("A", "C", "G", "T") & a1 != a2
    keep <- which(letters_only)
    in_frq <- match(ld$SNP[keep], frq$SNP)
    f_a1 <- toupper(frq$A1[in_frq])
    f_a2 <- toupper(frq$A2[in_frq])
    freq <- ifelse(f_a1 == a1[keep] & f_a2 == a2[keep], frq$MAF[in_frq],
                   ifelse(f_a1 == a2[keep] & f_a2 == a1[keep], 1 - frq$MAF[in_frq], NA_real_))
    here <- data.frame(variant = ld$SNP[keep], chr = chr, pos_grch37 = as.integer(ld$BP[keep]),
                       pos_grch38 = NA_integer_, a1 = a1[keep], a2 = a2[keep], freq = freq,
                       stringsAsFactors = FALSE)

    annot <- read_gz(annot_files[[key]], colClasses = list(character = "SNP"))
    columns <- setdiff(names(annot), not_features)
    if (is.null(feature_names)) feature_names <- columns
    if (!identical(columns, feature_names)) fail("chromosome", chr, ": the annotation columns differ from those of chromosome", chromosomes[[1L]])
    listed_once <- !(duplicated(annot$SNP) | duplicated(annot$SNP, fromLast = TRUE))
    row <- match(here$variant, annot$SNP)
    annotated <- !is.na(row) & listed_once[row] & annot$BP[row] == here$pos_grch37
    features[[key]] <- data.frame(variant = here$variant[annotated], annot[row[annotated], columns, drop = FALSE],
                                  stringsAsFactors = FALSE, check.names = FALSE)
    rm(annot)
    hm3[[key]] <- here
    counts[[key]] <- data.frame(chr = chr, ld_score_variants = nrow(ld), in_genotypes = sum(in_genotypes),
                                named_once = sum(named_once), same_position = sum(same_position),
                                hm3 = nrow(here), with_frequency = sum(!is.na(freq)), with_annotation = sum(annotated))
    say("chromosome", chr, ":", nrow(ld), "variants with an LD score,", nrow(here), "in the HapMap3 table,",
        sum(annotated), "with annotation")
  }
  hm3 <- do.call(rbind, hm3)
  hm3 <- hm3[order(hm3$chr, hm3$pos_grch37), , drop = FALSE]
  rownames(hm3) <- NULL
  counts <- do.call(rbind, counts)
  if (anyDuplicated(hm3$variant)) fail("a variant is on two chromosomes of the HapMap3 table")

  grch38 <- "none"
  if (!is.null(value("--grch38"))) {
    path <- source_file("grch38", value("--grch38"))
    lifted <- if (grepl("\\.gz$", path)) read_gz(path, colClasses = list(character = "variant")) else {
      data.table::fread(path, showProgress = FALSE, data.table = FALSE, colClasses = list(character = "variant"))
    }
    if (!all(c("variant", "pos_grch38") %in% names(lifted)) || anyDuplicated(lifted$variant)) {
      fail("--grch38 needs the columns variant and pos_grch38, one row per variant")
    }
    hm3$pos_grch38 <- as.integer(lifted$pos_grch38[match(hm3$variant, lifted$variant)])
    grch38 <- paste0(sum(!is.na(hm3$pos_grch38)), " of ", nrow(hm3), " variants")
  }
  say("HapMap3 table:", nrow(hm3), "variants; GRCh38 positions:", grch38)

  write_tsv(hm3, file.path(out, "hm3.tsv.gz"))
  write_tsv(data.frame(variant = hm3$variant, chr = hm3$chr, pos_grch37 = hm3$pos_grch37, pos_grch38 = hm3$pos_grch38,
                       effect_allele = hm3$a1, other_allele = hm3$a2, stringsAsFactors = FALSE),
            file.path(out, "variants.tsv.gz"))
  features <- data.table::rbindlist(features)
  features <- features[match(intersect(hm3$variant, features$variant), features$variant)]
  data.table::fwrite(features, file.path(out, "baselineLD_features.tsv.gz"), sep = "\t", quote = FALSE,
                     compress = "gzip", showProgress = FALSE)
  say("annotation:", nrow(features), "variants,", length(feature_names), "features")
  rm(features)

  # Regression weights ---------------------------------------------------------------
  weights_dir <- value("--weights-dir")
  files <- list.files(weights_dir, pattern = "\\.[0-9]+\\.l2\\.ldscore\\.gz$", full.names = TRUE)
  chr <- as.integer(sub("^.*\\.([0-9]+)\\.l2\\.ldscore\\.gz$", "\\1", files))
  files <- files[match(chromosomes, chr)]
  if (anyNA(files)) fail("the weights directory lacks a chromosome")
  if (!all(file.copy(files, file.path(out, "weights", paste0("weights.", chromosomes, ".l2.ldscore.gz"))))) {
    fail("could not copy the weights")
  }
  sources$weights <- list(directory = basename(weights_dir),
                          files = lapply(stats::setNames(files, basename(files)), sha256_file))

  # Genes ------------------------------------------------------------------------------
  # refGene lists transcripts. A gene gets one start: among its transcripts of
  # the kind that decides its type (protein-coding ones, NM_, where it has
  # any), on the chromosome and strand that carry most of them, the start
  # furthest upstream. gene_id is the accession of that transcript.
  ref <- read_gz(source_file("genes", value("--refgene")), header = FALSE, select = c(2L, 3L, 4L, 5L, 6L, 13L),
                 col.names = c("accession", "chrom", "strand", "start", "end", "gene"))
  ref <- ref[grepl("^chr([0-9]+|X|Y)$", ref$chrom) & nzchar(ref$gene), , drop = FALSE]
  ref$coding <- grepl("^NM_", ref$accession)
  ref <- ref[ref$coding == (ref$gene %in% ref$gene[ref$coding]), , drop = FALSE]
  ref$chr <- sub("^chr", "", ref$chrom)
  ref$tss <- ifelse(ref$strand == "+", ref$start + 1L, ref$end)   # refGene starts count from 0
  # the transcripts that carry the value of `column` most transcripts of their
  # gene carry; between equally frequent values the one of lower rank
  commonest <- function(table, column, rank) {
    n <- stats::ave(rep(1L, nrow(table)), paste(table$gene, table[[column]]), FUN = sum)
    first <- order(table$gene, -n, rank, method = "radix")
    top <- first[!duplicated(table$gene[first])]
    table[[column]] == table[[column]][top][match(table$gene, table$gene[top])]
  }
  ref <- ref[commonest(ref, "chr", match(ref$chr, c(1:22, "X", "Y"))), , drop = FALSE]
  ref <- ref[commonest(ref, "strand", match(ref$strand, c("+", "-"))), , drop = FALSE]
  upstream <- order(ref$gene, ifelse(ref$strand == "+", ref$tss, -ref$tss), ref$accession, method = "radix")
  ref <- ref[upstream, , drop = FALSE]
  ref <- ref[!duplicated(ref$gene), , drop = FALSE]
  genes <- data.frame(gene_id = ref$accession, gene = ref$gene,
                      gene_type = ifelse(ref$coding, "protein_coding", "non_coding"),
                      chr = ref$chr, tss = as.integer(ref$tss), stringsAsFactors = FALSE)
  genes <- genes[order(match(genes$chr, c(1:22, "X", "Y")), genes$tss, genes$gene, method = "radix"), , drop = FALSE]
  write_tsv(genes, file.path(out, "genes_tss.tsv"), digits = 12L)
  say("genes:", nrow(genes), "of which protein-coding", sum(genes$gene_type == "protein_coding"))

  # Gene sets ----------------------------------------------------------------------------
  for (pair in strsplit(value("--gene-sets"), ",", fixed = TRUE)[[1L]]) {
    collection <- sub("=.*$", "", pair)
    path <- source_file(paste0("gene_sets_", collection), sub("^[^=]*=", "", pair))
    target <- file.path(out, "gene_sets", paste0(collection, ".gmt"))
    if (!file.copy(path, target)) fail("could not copy the gene sets", collection)
    sets <- read_gmt(target)
    say("gene sets", collection, ":", length(sets$names), "sets")
  }

  # Record ---------------------------------------------------------------------------------
  entries <- write_reference_record(out, value("--name"), value("--version"), ancestry, genes_build = "GRCh37")
  write_json(list(built = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), ancestry = ancestry,
                  genome_build_of_the_sources = "GRCh37", grch38_positions = grch38,
                  samples = samples, hm3_variants = nrow(hm3), features = as.list(feature_names),
                  genes = nrow(genes), sources = sources,
                  by_chromosome = lapply(seq_len(nrow(counts)), function(i) as.list(counts[i, ]))),
             file.path(out, "sources.json"))
  write_tsv(counts, file.path(out, "build_counts.tsv"))
  say("reference.json written with the entries:", paste(entries, collapse = ", "))

  # What the pipeline will read from it ---------------------------------------------------
  reference <- open_reference(dirname(out), ancestry)
  matched <- read_hm3(reference)
  for (group in c("ld_scores", "ld_weights", "genotypes")) reference_prefix(reference, group)
  say("the pipeline matches files on", nrow(matched), "of the", nrow(hm3),
      "variants (outside the MHC, not palindromic, one variant per position)")

  if (!is.null(value("--compare-with"))) {
    earlier <- data.table::fread(value("--compare-with"), showProgress = FALSE, data.table = FALSE,
                                 colClasses = list(character = c("SNP", "A1", "A2")))
    at <- match(earlier$SNP, matched$variant)
    found <- !is.na(at)
    same_place <- found & matched$chr[at] == earlier$CHR & matched$pos_grch37[at] == earlier$BP
    same_order <- same_place & matched$a1[at] == earlier$A1 & matched$a2[at] == earlier$A2
    swapped <- same_place & matched$a1[at] == earlier$A2 & matched$a2[at] == earlier$A1
    cat(sprintf("COMPARED_WITH %s: %d variants | in the table %d | same position %d | same allele order %d | alleles swapped %d\n",
                basename(value("--compare-with")), nrow(earlier), sum(found), sum(same_place), sum(same_order), sum(swapped)))
  }

  unlink(work, recursive = TRUE)
  cat(sprintf("REFERENCE_BUILT %s %s %s | %d HapMap3 variants, %d matched on | %d features | %d samples | GRCh38 positions: %s\n",
              ancestry, value("--name"), value("--version"), nrow(hm3), nrow(matched), length(feature_names),
              samples, grch38))
})
