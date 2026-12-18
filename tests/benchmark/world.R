# The synthetic world of the benchmark cases that enter through a bundle:
# variants, annotation features, genes, gene sets, and the function that
# draws a panel. This file only defines things; make_data.R writes the data
# and the reference package from them, and explore_B11.R builds candidate
# panels from the same definitions.
#
# Source it from the repository root. The order of the random draws below
# is part of the data: moving a line changes every file that is committed.
#
# The layout follows the example data of the FLARE package (data-raw/
# flare_example.R): variants in annotation classes, the variants of class c
# tend to carry factor c, traits 1-4, 5-8 and 9-12 load on factors 1, 2, 3
# with one shared trait between neighbours, standard errors that differ
# between traits, and sample overlap among the first three traits.

root <- "tests"
stopifnot(file.exists(file.path(root, "benchmark", "world.R")))
source("R/util.R")
RNGkind("Mersenne-Twister", "Inversion", "Rejection")

N <- 1000L
M <- 12L
K <- 3L
variants <- sprintf("sim%04d", seq_len(N))
traits <- sprintf("trait%02d", seq_len(M))
factors <- paste0("F", seq_len(K))

# ---- The synthetic world shared by all cases ---------------------------------
set.seed(20261203)

# Annotation classes: 150 variants each, the rest background.
class <- rep(c(1L, 2L, 3L, 0L), times = c(150L, 150L, 150L, 550L))

# Twelve features: six binary marks enriched in one class each, three
# continuous scores shifted in one class each, three uninformative ones.
features <- matrix(0, N, 12L, dimnames = list(variants, c(
  paste0("mark", 1:6), paste0("score", 1:3), paste0("noise", 1:3))))
for (j in 1:6) {
  target <- (j + 1L) %/% 2L
  features[, j] <- rbinom(N, 1L, ifelse(class == target, 0.85, 0.05))
}
for (j in 1:3) features[, 6L + j] <- rnorm(N, mean = ifelse(class == j, 1.5, 0))
features[, 10L] <- rbinom(N, 1L, 0.5)
features[, 11:12] <- rnorm(2L * N)
# Forty background variants are missing from the feature table, as real
# panels always hold some variants an annotation source does not cover.
uncovered <- sort(sample(which(class == 0L), 40L))

# Genes: 300 protein-coding genes on chromosomes 1-22, one megabase apart,
# and 20 non-coding genes placed right next to coding ones (they must be
# ignored when the nearest gene is looked up).
n_genes <- 300L
genes <- data.frame(
  gene_id = sprintf("SIMID%05d", seq_len(n_genes)),
  gene = sprintf("SIMG%03d", seq_len(n_genes)),
  gene_type = "protein_coding",
  chr = as.character((seq_len(n_genes) - 1L) %% 22L + 1L),
  tss = as.integer(1e6 * (1L + (seq_len(n_genes) - 1L) %/% 22L)),
  stringsAsFactors = FALSE
)
decoys <- sort(sample(n_genes, 20L))
noncoding <- data.frame(
  gene_id = sprintf("SIMID9%04d", seq_along(decoys)),
  gene = sprintf("SIMNC%02d", seq_along(decoys)),
  gene_type = "lncRNA",
  chr = genes$chr[decoys],
  tss = genes$tss[decoys] + 500L,
  stringsAsFactors = FALSE
)
gene_table <- rbind(genes, noncoding)
gene_table <- gene_table[order(as.integer(gene_table$chr), gene_table$tss, gene_table$gene), ]

# Each variant sits within 50 kb of one gene. Class 1 variants lie near the
# first 30 genes and class 2 variants near the next 30; these two gene pools
# are the planted gene sets. Class 3 and background variants lie near the
# other 240 genes, so factor 3 has no gene set of its own.
pool <- list(`1` = 1:30, `2` = 31:60, `3` = 61:300, `0` = 61:300)
near <- vapply(class, function(c) sample(pool[[as.character(c)]], 1L), integer(1L))
offset <- sample(seq(-50000L, 50000L), N)          # distinct offsets, distinct positions
variant_table <- data.frame(
  variant = variants,
  chr = genes$chr[near],
  pos_grch37 = genes$tss[near] + offset,
  pos_grch38 = genes$tss[near] + offset + 12345L,
  effect_allele = sample(c("A", "C", "G", "T"), N, replace = TRUE),
  stringsAsFactors = FALSE
)
variant_table$other_allele <- vapply(variant_table$effect_allele, function(a) {
  sample(setdiff(c("A", "C", "G", "T"), a), 1L)
}, "")

# Gene sets. Besides the two planted sets: random sets of 5 to 40 genes, a
# few genes that no panel variant is near (they must not count), and one set
# too small to be tested.
random_sets <- function(prefix, n) {
  out <- lapply(seq_len(n), function(i) {
    c(genes$gene[sample(n_genes, sample(5:40, 1L))], sprintf("SIMX%03d", sample(50L, 3L)))
  })
  names(out) <- sprintf("%s_RANDOM_%02d", prefix, seq_len(n))
  out
}
go_sets <- c(list(GO_SIM_PLANTED_F1 = c(genes$gene[1:30], "SIMX901", "SIMX902")),
             random_sets("GO_SIM", 40L),
             list(GO_SIM_TOO_SMALL = c(genes$gene[70:71], "SIMX903")))
reactome_sets <- c(list(`R-SIM-PLANTED-F2` = c(genes$gene[31:60], "SIMX904")),
                   random_sets("R-SIM", 20L))


# ---- Panels -----------------------------------------------------------------------
trait_se <- c(0.004, 0.004, 0.005, 0.006, 0.004, 0.008, 0.010, 0.006,
              0.012, 0.020, 0.015, 0.005)
loading_pattern <- matrix(0, M, K, dimnames = list(traits, factors))
loading_pattern[1:4, 1] <- c(1, 0.8, -0.6, 0.5)
loading_pattern[4:8, 2] <- c(0.4, 1, 0.7, 0.9, -0.5)
loading_pattern[8:12, 3] <- c(0.4, 1, -0.8, 0.6, 0.7)
C_true <- diag(M)
C_true[1:3, 1:3] <- c(1, 0.45, 0.30, 0.45, 1, 0.35, 0.30, 0.35, 1)
dimnames(C_true) <- list(traits, traits)

# One panel. With signal = FALSE the estimates are noise only.
draw_panel <- function(seed, signal) {
  set.seed(seed)
  U <- matrix(0, N, K, dimnames = list(variants, factors))
  V <- loading_pattern * trait_se * 6
  if (signal) {
    for (k in seq_len(K)) {
      carrier <- rbinom(N, 1L, ifelse(class == k, 0.7, 0.03)) == 1L
      # Carriers inside the class share the sign of their score, which is
      # what a graph penalty on signed scores assumes; the few carriers
      # outside the class have scores of either sign.
      U[carrier, k] <- ifelse(class[carrier] == k, rnorm(sum(carrier), mean = 1, sd = 0.4),
                              rnorm(sum(carrier), mean = 0, sd = 1))
    }
  }
  # Standard errors: trait scale times a variant factor (allele frequency).
  frequency <- runif(N, 0.05, 0.5)
  variant_factor <- 1 / sqrt(2 * frequency * (1 - frequency))
  variant_factor <- variant_factor / median(variant_factor)
  SE <- outer(variant_factor, trait_se)
  dimnames(SE) <- list(variants, traits)
  # What LD score regression would report for the sampling correlation.
  wobble <- matrix(rnorm(M * M, sd = 0.02), M, M)
  wobble <- (wobble + t(wobble)) / 2
  diag(wobble) <- 0
  C <- C_true + wobble
  C_se <- matrix(0.02, M, M, dimnames = list(traits, traits))
  diag(C_se) <- 0
  E <- matrix(rnorm(N * M), N, M) %*% chol(C_true) * SE
  B <- tcrossprod(U, V) + E
  dimnames(B) <- list(variants, traits)
  list(B = B, SE = SE, C = C, C_se = C_se, sample_sd = setNames(rep(1, M), traits),
       U_true = U, V_true = V)
}

as_bundle <- function(panel) {
  list(
    B = panel$B, SE = panel$SE, C = panel$C, C_se = panel$C_se, sample_sd = panel$sample_sd,
    variants = variant_table[, c("variant", "effect_allele", "other_allele")],
    traits = data.frame(trait = traits, name = sprintf("Simulated trait %02d", seq_len(M)),
                        type = "quantitative", n = 50000, stringsAsFactors = FALSE)
  )
}

# ---- Panels with a few very precise cells (B11) -----------------------------------

# Which cells of a panel are made precise. `kind` is "cells" (n cells, one in
# each of n different variants, the trait drawn at random) or "trait" (the
# whole column of trait number n). Returns a two-column matrix of (variant,
# trait) indices. The random draws come from the stream as it stands.
precise_cells <- function(kind, n) {
  if (identical(kind, "cells")) {
    cbind(sample.int(N, n), sample.int(M, n, replace = TRUE))
  } else if (identical(kind, "trait")) {
    cbind(seq_len(N), rep(as.integer(n), N))
  } else {
    stop("Unknown kind of precise cells: ", kind)
  }
}

# A copy of a panel in which the given cells are measured `shrink` times more
# precisely: the standard error is divided by `shrink` and the estimate is
# redrawn around the true signal with the new standard error, as if those
# cells came from a study shrink^2 times larger.
sharpen_cells <- function(panel, cells, shrink) {
  signal <- tcrossprod(panel$U_true, panel$V_true)
  panel$SE[cells] <- panel$SE[cells] / shrink
  panel$B[cells] <- signal[cells] + rnorm(nrow(cells)) * panel$SE[cells]
  panel
}

# The panel of B11 for one construction: always the same planted panel (seed
# 301) and the same stream for the choice of cells (seed 302), so that two
# constructions differ only in which cells are precise and by how much.
tiny_se_panel <- function(kind, n, shrink) {
  panel <- draw_panel(301L, signal = TRUE)
  set.seed(302L)
  sharpen_cells(panel, precise_cells(kind, n), shrink)
}

# ---- Run specifications -----------------------------------------------------------

# The run specification every benchmark case uses: defaults throughout (the
# penalties and the extra variance per trait of FLARE 4.0.0), the baselineLD
# graph, K chosen by the package. `bundle` is the path of the
# bundle as seen from the directory the specification is written to. The
# FLARE version is the one the committed cases were written for; a run on
# another version has to say so, because the fit stage refuses a library
# whose version is not the one the specification names.
spec_lines <- function(name, bundle, flare_version = "4.0.0") {
  c(
    "spec_version: 1",
    "run:",
    paste0("  name: ", name),
    "  seed: 20261203",
    "panel:",
    "  ancestry: EUR",
    "  cohort: simulated",
    paste0("bundle: ", bundle),
    "graph:",
    "  type: baselineLD",
    "  k: 5",
    "fit:",
    paste0("  flare_version: \"", flare_version, "\""),
    "  K: auto",
    "  alpha: 1",
    "  lambda: 3",
    "  gamma: 5",
    "  extra_variance: true",
    "validation:",
    "  gene_sets: [GO, Reactome]",
    "answers: {}"
  )
}

write_lines <- function(lines, path) {
  con <- file(path, open = "wb")
  writeLines(lines, con, sep = "\n")
  close(con)
}
