# The script that builds a reference package (runs/reference/build_reference.R)
# on miniature source files in the layout of the real ones: two chromosomes,
# with one variant of every kind the build has to tell apart.

build_sources <- function() {
  dir <- new_dir()
  gz <- function(lines, path) {
    con <- gzfile(path, "wb")
    writeLines(lines, con, sep = "\n")
    close(con)
  }
  tab <- function(...) paste(..., sep = "\t")

  # genotypes: bim, fam, bed and the frequency files, inside one directory of the archive
  plink <- file.path(dir, "1000G_Phase3_XYZ_plinkfiles")
  dir.create(plink)
  bim <- list(
    "1" = c(tab(1, "rs1", 0, 1000, "A", "G"), tab(1, "rs2", 0, 2000, "C", "T"),
            tab(1, "rs4", 0, 4004, "A", "C"),                                     # not where the LD scores have it
            tab(1, "rs5", 0, 5000, "A", "C"), tab(1, "rs5", 0, 5001, "A", "C"),   # named twice
            tab(1, "rs6", 0, 6000, "AT", "A"),                                    # not a single-letter change
            tab(1, "rs7", 0, 7000, "G", "A"), tab(1, "rs8", 0, 8000, "A", "T"),
            tab(1, "rs9", 0, 9000, "T", "G"), tab(1, "rs50", 0, 9500, "C", "A")),
    "2" = c(tab(2, "rs21", 0, 500, "C", "A"), tab(2, "rs22", 0, 900, "G", "T")))
  frq <- list(
    "1" = c(" CHR  SNP   A1   A2   MAF  NCHROBS", "   1  rs1    A    G   0.2      962",
            "   1  rs2    T    C   0.3      962",                                 # the alleles the other way round
            "   1  rs7    G    A   0.45     962", "   1  rs8    A    T   0.11     962",
            "   1  rs50   C    A   0.25     962"),                                # rs9 has no frequency
    "2" = c(" CHR  SNP   A1   A2   MAF  NCHROBS", "   2  rs21   C    A   0.05     962", "   2  rs22   G    T   0.5      962"))
  for (chr in c("1", "2")) {
    prefix <- file.path(plink, paste0("1000G.XYZ.QC.", chr))
    write_lines(bim[[chr]], paste0(prefix, ".bim"))
    write_lines(frq[[chr]], paste0(prefix, ".frq"))
    write_lines(paste("F", paste0("S", 1:3), 0, 0, 0, -9), paste0(prefix, ".fam"))
    writeBin(as.raw(c(108, 27, 1, as.integer(chr))), paste0(prefix, ".bed"))
  }
  stopifnot(system2("tar", c("-czf", file.path(dir, "plink.tgz"), "-C", dir, basename(plink))) == 0L)

  # LD scores and annotation, at the top level of the archive
  ld <- file.path(dir, "ld")
  dir.create(ld)
  head_ld <- tab("CHR", "SNP", "BP", "baseL2", "featAL2")
  gz(c(head_ld, tab(1, "rs1", 1000, "57.691", "0.1"), tab(1, "rs2", 2000, "12.340", "0.2"),
       tab(1, "rs3", 3000, "1.000", "0.3"),                                       # not in the genotypes
       tab(1, "rs4", 4000, "2.5", "0.4"), tab(1, "rs5", 5000, "3.5", "0.5"), tab(1, "rs6", 6000, "4.5", "0.6"),
       tab(1, "rs7", 7000, "5.5", "0.7"), tab(1, "rs8", 8000, "6.5", "0.8"), tab(1, "rs9", 9000, "7.5", "0.9")),
     file.path(ld, "baselineLD.1.l2.ldscore.gz"))
  gz(c(head_ld, tab(2, "rs21", 500, "8.25", "1.1"), tab(2, "rs22", 900, "9.75", "1.2")),
     file.path(ld, "baselineLD.2.l2.ldscore.gz"))
  write_lines("280889.0\t3472.0", file.path(ld, "baselineLD.1.l2.M_5_50"))
  write_lines("190000.0\t2100.0", file.path(ld, "baselineLD.2.l2.M_5_50"))
  write_lines("300000.0\t4000.0", file.path(ld, "baselineLD.1.l2.M"))
  head_annot <- tab("CHR", "BP", "SNP", "CM", "base", "featA.bed", "featB.bed.flanking.500")
  gz(c(head_annot, tab(1, 1000, "rs1", 0.1, 1, 1, 0.25), tab(1, 2000, "rs2", 0.2, 1, 0, 0.5),
       tab(1, 4000, "rs4", 0.4, 1, 1, 1), tab(1, 8000, "rs8", 0.8, 1, 1, 0.75),
       tab(1, 9000, "rs9", 0.9, 1, 0, 0), tab(1, 9000, "rs9", 0.9, 1, 1, 1),      # listed twice: no annotation
       tab(1, 9500, "rs50", 0.95, 1, 0, 0.125)),                                  # rs7 is not listed
     file.path(ld, "baselineLD.1.annot.gz"))
  gz(c(head_annot, tab(2, 500, "rs21", 0.05, 1, 0, 2), tab(2, 900, "rs22", 0.09, 1, 1, 3)),
     file.path(ld, "baselineLD.2.annot.gz"))
  stopifnot(system2("tar", c("-czf", file.path(dir, "ld.tgz"), "-C", ld, ".")) == 0L)

  weights <- file.path(dir, "weights_XYZ")
  dir.create(weights)
  for (chr in 1:2) {
    gz(c(tab("CHR", "SNP", "BP", "L2"), tab(chr, paste0("rs", chr), 1000, 6.861)),
       file.path(weights, paste0("weights.XYZ.hm3_noMHC.", chr, ".l2.ldscore.gz")))
    write_lines("1", file.path(weights, paste0("weights.XYZ.hm3_noMHC.", chr, ".l2.M")))
  }

  # transcripts in the columns of refGene (16 of them; the starts count from 0)
  transcript <- function(accession, chrom, strand, start, end, gene) {
    tab(1, accession, chrom, strand, start, end, start, end, 1, paste0(start, ","), paste0(end, ","), 0, gene, "cmpl", "cmpl", "0,")
  }
  gz(c(transcript("NM_0002", "chr1", "+", 999, 5000, "GENE1"), transcript("NM_0001", "chr1", "+", 1499, 5000, "GENE1"),
       transcript("NR_0009", "chr1", "+", 100, 5000, "GENE1"),               # a non-coding transcript of a coding gene
       transcript("NM_0010", "chr1", "-", 2000, 8000, "GENE2"), transcript("NM_0011", "chr1", "-", 2000, 9000, "GENE2"),
       transcript("NR_0020", "chr2", "+", 49, 300, "GENE3"),
       transcript("NM_0031", "chrX", "+", 10, 90, "GENE4"), transcript("NM_0030", "chrX", "+", 20, 90, "GENE4"),
       transcript("NM_0032", "chrY", "+", 5, 90, "GENE4"),
       transcript("NM_0050", "chr6_apd_hap1", "+", 5, 90, "GENE5"),            # not on a chromosome
       transcript("NM_0040", "chr2", "+", 700, 900, "GENE6"), transcript("NM_0041", "chr2", "-", 100, 950, "GENE6")),
     file.path(dir, "refGene_hg19.txt.gz"))

  write_lines(c("Set one (GO:1)\t\tGENE1\tGENE2", "Set two (GO:2)\t\tGENE2\tGENE6\tGENE4"), file.path(dir, "GO_library.txt"))
  write_lines("Pathway R-HSA-1\t\tGENE1\tGENE6", file.path(dir, "Reactome_library.txt"))
  write_lines(c(tab("variant", "pos_grch38"), tab("rs1", 1100), tab("rs2", 2100), tab("rs21", 600), tab("rs77", 5)),
              file.path(dir, "grch38.tsv"))
  write_lines(c(tab("SNP", "CHR", "BP", "A1", "A2"), tab("rs1", 1, 1000, "A", "G"), tab("rs2", 1, 2000, "T", "C"),
                tab("rs99", 1, 10, "A", "C")), file.path(dir, "earlier.tsv"))
  dir
}

run_build <- function(src, out, more = character(), plink = "plink.tgz") {
  script <- file.path(PIPELINE_HOME, "runs", "reference", "build_reference.R")
  args <- c("--vanilla", script, "--out", out, "--plink-tgz", file.path(src, plink),
            "--baselineld-tgz", file.path(src, "ld.tgz"), "--weights-dir", file.path(src, "weights_XYZ"),
            "--refgene", file.path(src, "refGene_hg19.txt.gz"),
            "--gene-sets", paste0("GO=", file.path(src, "GO_library.txt"), ",Reactome=", file.path(src, "Reactome_library.txt")),
            "--name", "unit-built", "--version", "7", "--chromosomes", "1-2", more)
  suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), shQuote(args), stdout = TRUE, stderr = TRUE))
}

test_that("a reference package is built from the files LD score regression comes with", {
  src <- build_sources()
  root <- new_dir()
  out <- file.path(root, "XYZ")
  log <- run_build(src, out, c("--grch38", file.path(src, "grch38.tsv"), "--compare-with", file.path(src, "earlier.tsv")))
  expect_null(attr(log, "status"), info = paste(log, collapse = "\n"))
  expect_true(any(grepl("^REFERENCE_BUILT XYZ unit-built 7 \\| 7 HapMap3 variants, 6 matched on \\| 2 features \\| 3 samples \\| GRCh38 positions: 3 of 7 variants$", log)),
              info = paste(log, collapse = "\n"))
  expect_true(any(grepl("^COMPARED_WITH earlier.tsv: 3 variants \\| in the table 2 \\| same position 2 \\| same allele order 1 \\| alleles swapped 1$", log)))
  expect_false(dir.exists(paste0(out, ".work")))

  # the HapMap3 table: what the LD score files list and the genotypes hold once, where they say
  hm3 <- read_tsv(file.path(out, "hm3.tsv.gz"))
  expect_identical(hm3$variant, c("rs1", "rs2", "rs7", "rs8", "rs9", "rs21", "rs22"))
  expect_identical(hm3$chr, c(1L, 1L, 1L, 1L, 1L, 2L, 2L))
  expect_identical(hm3$pos_grch37, c(1000L, 2000L, 7000L, 8000L, 9000L, 500L, 900L))
  expect_identical(hm3$pos_grch38, c(1100L, 2100L, NA, NA, NA, 600L, NA))
  expect_identical(hm3$a1, c("A", "C", "G", "A", "T", "C", "G"))
  expect_identical(hm3$a2, c("G", "T", "A", "T", "G", "A", "T"))
  expect_equal(hm3$freq, c(0.2, 0.7, 0.45, 0.11, NA, 0.05, 0.5))     # of a1, also where the source names a2 first
  variants <- read_tsv(file.path(out, "variants.tsv.gz"))
  expect_identical(names(variants), c("variant", "chr", "pos_grch37", "pos_grch38", "effect_allele", "other_allele"))
  expect_identical(variants$effect_allele, hm3$a1)
  expect_identical(variants$pos_grch38, hm3$pos_grch38)

  # the annotation: every column but the coordinates and `base`, for the variants listed once
  features <- read_tsv(file.path(out, "baselineLD_features.tsv.gz"))
  expect_identical(names(features), c("variant", "featA.bed", "featB.bed.flanking.500"))
  expect_identical(features$variant, c("rs1", "rs2", "rs8", "rs21", "rs22"))
  expect_equal(features[["featB.bed.flanking.500"]], c(0.25, 0.5, 0.75, 2, 3))

  # LD scores as they are written in the source; weights and genotypes unchanged
  lines <- function(path) readLines(gzfile(path))
  expect_identical(lines(file.path(out, "ldscores", "base.1.l2.ldscore.gz"))[1:3],
                   c("CHR\tSNP\tBP\tL2", "1\trs1\t1000\t57.691", "1\trs2\t2000\t12.340"))
  expect_length(lines(file.path(out, "ldscores", "base.1.l2.ldscore.gz")), 10L)
  expect_identical(readLines(file.path(out, "ldscores", "base.2.l2.M_5_50")), "190000.0")
  same <- function(a, b) identical(sha256_file(a), sha256_file(b))
  expect_true(same(file.path(out, "weights", "weights.2.l2.ldscore.gz"),
                   file.path(src, "weights_XYZ", "weights.XYZ.hm3_noMHC.2.l2.ldscore.gz")))
  expect_setequal(list.files(file.path(out, "plink")),
                  paste0("1000G.XYZ.QC.", rep(1:2, each = 3), ".", c("bed", "bim", "fam")))
  expect_identical(readBin(file.path(out, "plink", "1000G.XYZ.QC.2.bed"), "raw", 10L), as.raw(c(108, 27, 1, 2)))

  # one start per gene
  genes <- read_tsv(file.path(out, "genes_tss.tsv"))
  expect_identical(genes$gene, c("GENE1", "GENE2", "GENE3", "GENE6", "GENE4"))
  expect_identical(genes$gene_id, c("NM_0002", "NM_0011", "NR_0020", "NM_0040", "NM_0031"))
  expect_identical(genes$tss, c(1000L, 9000L, 50L, 701L, 11L))
  expect_identical(as.character(genes$chr), c("1", "1", "2", "2", "X"))
  expect_identical(genes$gene_type, c("protein_coding", "protein_coding", "non_coding", "protein_coding", "protein_coding"))
  expect_identical(read_gmt(file.path(out, "gene_sets", "GO.gmt"))$genes[["Set two (GO:2)"]], c("GENE2", "GENE6", "GENE4"))

  # the pipeline reads the package: every entry, every checksum
  reference <- open_reference(root, "XYZ")
  expect_identical(c(reference$name, reference$version), c("unit-built", "7"))
  expect_setequal(names(reference$files), c("variants", "baselineLD", "genes", "gene_sets", "hm3", "ld_scores",
                                            "ld_weights", "genotypes"))
  expect_identical(read_hm3(reference)$variant, c("rs1", "rs2", "rs7", "rs9", "rs21", "rs22"))   # rs8 is A/T
  expect_identical(basename(reference_prefix(reference, "ld_scores")), "base.")
  expect_identical(basename(reference_prefix(reference, "ld_weights")), "weights.")
  expect_identical(basename(reference_prefix(reference, "genotypes")), "1000G.XYZ.QC.")
  expect_identical(rownames(panel_features(reference_file(reference, "baselineLD"), c("rs22", "rs7", "rs1"))), c("rs22", "rs1"))
  recorded <- read_json(file.path(out, "sources.json"))
  expect_identical(recorded$sources$genotypes$sha256, sha256_file(file.path(src, "plink.tgz")))
  expect_identical(recorded$grch38_positions, "3 of 7 variants")
  expect_identical(recorded$hm3_variants, 7L)

  # a package that is there is not overwritten
  again <- run_build(src, out)
  expect_identical(attr(again, "status"), 1L)
  expect_true(any(grepl("BUILD_FAILED there is a package", again)))

  # without a table of GRCh38 positions the package has none, and says so
  bare <- file.path(new_dir(), "XYZ")
  log <- run_build(src, bare)
  expect_null(attr(log, "status"), info = paste(log, collapse = "\n"))
  expect_true(any(grepl("GRCh38 positions: none$", log)))
  expect_true(all(is.na(read_tsv(file.path(bare, "hm3.tsv.gz"))$pos_grch38)))
  expect_identical(nrow(read_hm3(open_reference(dirname(bare), "XYZ"))), 6L)
})

test_that("the allele frequencies may come from an archive of their own", {
  src <- build_sources()
  plink <- "1000G_Phase3_XYZ_plinkfiles"
  stopifnot(system2("tar", c("-czf", file.path(src, "plink_only.tgz"), shQuote("--exclude=*.frq"), "-C", src, plink)) == 0L)
  frq <- file.path(src, "1000G_Phase3_frq")
  dir.create(frq)
  stopifnot(all(file.copy(list.files(file.path(src, plink), pattern = "\\.frq$", full.names = TRUE), frq)))
  stopifnot(system2("tar", c("-czf", file.path(src, "frq.tgz"), "-C", src, basename(frq))) == 0L)

  # genotypes without frequency files, and no archive of them: the build stops
  none <- run_build(src, file.path(new_dir(), "XYZ"), plink = "plink_only.tgz")
  expect_identical(attr(none, "status"), 1L)
  expect_true(any(grepl("BUILD_FAILED no frq file for chromosome 1, 2", none)), info = paste(none, collapse = "\n"))

  out <- file.path(new_dir(), "XYZ")
  log <- run_build(src, out, c("--frq-tgz", file.path(src, "frq.tgz")), plink = "plink_only.tgz")
  expect_null(attr(log, "status"), info = paste(log, collapse = "\n"))
  expect_equal(read_tsv(file.path(out, "hm3.tsv.gz"))$freq, c(0.2, 0.7, 0.45, 0.11, NA, 0.05, 0.5))
  expect_setequal(list.files(file.path(out, "plink")),
                  paste0("1000G.XYZ.QC.", rep(1:2, each = 3), ".", c("bed", "bim", "fam")))
  recorded <- read_json(file.path(out, "sources.json"))
  expect_identical(recorded$sources$frequencies$sha256, sha256_file(file.path(src, "frq.tgz")))
  expect_identical(nrow(read_hm3(open_reference(dirname(out), "XYZ"))), 6L)

  # two frequency files for one chromosome: the build does not pick one
  file.copy(file.path(frq, "1000G.XYZ.QC.1.frq"), file.path(frq, "1000G.ABC.QC.1.frq"))
  stopifnot(system2("tar", c("-czf", file.path(src, "frq_twice.tgz"), "-C", src, basename(frq))) == 0L)
  twice <- run_build(src, file.path(new_dir(), "XYZ"), c("--frq-tgz", file.path(src, "frq_twice.tgz")), plink = "plink_only.tgz")
  expect_identical(attr(twice, "status"), 1L)
  expect_true(any(grepl("BUILD_FAILED more than one frq file for a chromosome", twice)), info = paste(twice, collapse = "\n"))
})
