# Simulated data of the benchmark cases that enter through a bundle, and the
# small synthetic reference package they use.
#
#   B1   planted factors: data drawn from the FLARE model with known U and V
#   B2   pure noise, 20 panels
#   B11  a planted panel in which a few cells have tiny standard errors
#
# Everything is drawn with fixed seeds. The files written here are committed
# together with the expected results; running this script again must give
# the same files (data/checksums.tsv records what it gave).
#
# Usage, from the repository root:  Rscript tests/benchmark/make_data.R
#
# The variants, features, genes and gene sets, and the function that draws a
# panel, are defined in world.R.

source("tests/benchmark/world.R")

# ---- Reference package ----------------------------------------------------------
reference <- file.path(root, "reference", "EUR")
dir.create(file.path(reference, "gene_sets"), recursive = TRUE, showWarnings = FALSE)
write_gmt <- function(sets, path) {
  lines <- vapply(names(sets), function(name) {
    paste(c(name, "synthetic gene set", sets[[name]]), collapse = "\t")
  }, "")
  con <- file(path, open = "wb"); writeLines(lines, con, sep = "\n"); close(con)
}
write_tsv(variant_table[, c("variant", "chr", "pos_grch37", "pos_grch38")],
          file.path(reference, "variants.tsv.gz"))
write_tsv(matrix_table(features[-uncovered, ], "variant"),
          file.path(reference, "baselineLD_features.tsv.gz"))
write_tsv(gene_table, file.path(reference, "genes_tss.tsv"))
write_gmt(go_sets, file.path(reference, "gene_sets", "GO.gmt"))
write_gmt(reactome_sets, file.path(reference, "gene_sets", "Reactome.gmt"))
entry <- function(path, ...) c(list(path = path, sha256 = sha256_file(file.path(reference, path))), list(...))
write_json(list(
  name = "flare-reference-synthetic",
  version = "test-1",
  ancestry = "EUR",
  description = paste0("Synthetic reference for the benchmark cases. Variants, genes and gene ",
                       "sets are made up; nothing here is genomic data."),
  files = list(
    variants = entry("variants.tsv.gz"),
    baselineLD = entry("baselineLD_features.tsv.gz"),
    genes = entry("genes_tss.tsv", build = "GRCh37"),
    gene_sets = list(GO = entry("gene_sets/GO.gmt"), Reactome = entry("gene_sets/Reactome.gmt"))
  )
), file.path(reference, "reference.json"))

# ---- Panels -----------------------------------------------------------------------
data_dir <- file.path(root, "benchmark", "data")
spec_dir <- file.path(root, "benchmark", "specs")
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(spec_dir, recursive = TRUE, showWarnings = FALSE)

write_spec <- function(name) {
  write_lines(spec_lines(name, paste0("../data/", name, ".rds")),
              file.path(spec_dir, paste0(name, ".yaml")))
}

# B1: planted factors.
b1 <- draw_panel(101L, signal = TRUE)
saveRDS(as_bundle(b1), file.path(data_dir, "B1.rds"))
saveRDS(list(U = b1$U_true, V = b1$V_true, class = class), file.path(data_dir, "B1_truth.rds"))
write_spec("B1")

# B2: twenty panels of pure noise.
for (i in 1:20) {
  name <- sprintf("B2_%02d", i)
  saveRDS(as_bundle(draw_panel(200L + i, signal = FALSE)), file.path(data_dir, paste0(name, ".rds")))
  write_spec(name)
}

# B11: a planted panel in which a few cells are measured far more precisely
# than everything else. Which cells, and how much more precisely, is read
# from B11_construction.yaml. The case was first meant as a fit that does not
# converge; explore_B11.R tried thirteen such constructions through the
# pipeline and all of them converged, with factors that were not the planted
# ones. The panel is now the case the bundle check has to stop.
b11_construction <- yaml::read_yaml(file.path(root, "benchmark", "B11_construction.yaml"))
stopifnot(all(c("kind", "count", "shrink") %in% names(b11_construction)))
b11 <- tiny_se_panel(b11_construction$kind, as.integer(b11_construction$count),
                     as.numeric(b11_construction$shrink))
saveRDS(as_bundle(b11), file.path(data_dir, "B11.rds"))
write_spec("B11")

# Checksums of everything written, to notice if a later run of this script
# gives different data.
written <- c(
  list.files(data_dir, pattern = "\\.rds$", full.names = TRUE),
  list.files(reference, recursive = TRUE, full.names = TRUE)
)
written <- sort(written, method = "radix")
write_tsv(data.frame(file = sub(paste0("^", root, "/"), "", written),
                     sha256 = vapply(written, sha256_file, ""), stringsAsFactors = FALSE),
          file.path(data_dir, "checksums.tsv"))
cat("BENCHMARK_DATA_WRITTEN", length(written), "files\n")
