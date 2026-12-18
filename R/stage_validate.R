# Stage 9, validate: which factors are more than noise, and what they are
# enriched for.
#
# Two things are done, and nothing else:
#
#   1. The factor screen of the package, FLARE::flare_screen(), at the level
#      of the run specification, against the noise the fit was made with
#      (extra variance per trait included). A factor that fails stays in
#      every table and is marked; it is not removed.
#   2. Gene-set enrichment for the factors that pass. Each factor is
#      represented by the nearest protein-coding genes of its top loci (the
#      variants with the largest absolute scores); the background is the set
#      of nearest genes of all panel variants. One-sided hypergeometric test
#      per gene set, Benjamini-Hochberg within the factor over all tested
#      sets of all collections.
#
# There is no replication by splitting the panel.
#
# A factor gets a biological label only when a gene set is enriched at the
# threshold. Otherwise its label is its three top traits. The column
# label_basis says which of the two a label rests on.

validate_stage <- function() {
  list(
    name = "validate",
    available = function(spec) TRUE,
    questions = character(),
    params = function(spec) {
      list(screen_level = spec$validation$screen_level, top_loci = spec$validation$top_loci,
           max_q = spec$validation$max_q, gene_sets = unlist(spec$validation$gene_sets),
           min_set_genes = MIN_SET_GENES)
    },
    inputs = function(ctx) {
      inputs <- list(bundle = ctx$upstream("bundle", "bundle.rds"),
                     fit = ctx$upstream("fit", "fit.rds"),
                     noise_reference = ctx$upstream("fit", "noise_reference.rds"))
      reference <- open_reference(ctx$reference_root, ctx$spec$panel$ancestry)
      inputs$genes <- reference_input(reference, "genes")
      if (is.null(inputs$genes)) reference_file(reference, "genes")  # raises
      variants <- reference_input(reference, "variants")
      if (!is.null(variants)) inputs$reference_variants <- variants
      for (collection in unlist(ctx$spec$validation$gene_sets)) {
        entry <- reference_input(reference, "gene_sets", collection)
        if (is.null(entry)) reference_file(reference, "gene_sets", collection)  # raises
        inputs[[paste0("gene_sets_", collection)]] <- entry
      }
      inputs
    },
    output_base = function(ctx) ctx$dir,
    run = run_validate_stage
  )
}

# A gene set is tested when at least this many of its genes are among the
# nearest genes of the panel; sets without any overlap with a factor are
# tested too, so that the correction is not biased by looking at the overlap
# first. (The rule of the earlier BBJ downstream analysis.)
MIN_SET_GENES <- 3L

# Nearest protein-coding transcription start site on the same chromosome.
# Ties go to the gene with the smaller coordinate, then by name.
nearest_genes <- function(chr, pos, genes) {
  gene <- rep(NA_character_, length(chr))
  distance <- rep(NA_integer_, length(chr))
  chr <- sub("^chr", "", as.character(chr))
  usable <- !is.na(chr) & !is.na(pos)
  for (one in unique(chr[usable])) {
    g <- genes[genes$chr == one, , drop = FALSE]
    if (!nrow(g)) next
    g <- g[order(g$tss, g$gene, method = "radix"), , drop = FALSE]
    at <- which(usable & chr == one)
    left <- findInterval(pos[at], g$tss)
    right <- pmin(left + 1L, nrow(g))
    left <- pmax(left, 1L)
    d_left <- abs(pos[at] - g$tss[left])
    d_right <- abs(g$tss[right] - pos[at])
    pick <- ifelse(d_right < d_left, right, left)
    gene[at] <- g$gene[pick]
    distance[at] <- as.integer(pmin(d_left, d_right))
  }
  list(gene = gene, distance = distance)
}

# Coordinates and nearest gene of every panel variant.
#
# Coordinates come from the reference package by variant identifier where it
# knows the variant, otherwise from the bundle. Alleles are taken from the
# bundle only: the effect allele of B is whatever the bundle says, and the
# reference cannot know it. The nearest gene is computed from the gene table
# of the reference package; a variant without coordinates keeps the gene the
# bundle names for it, if any.
annotate_variants <- function(bundle, reference) {
  ids <- rownames(bundle[["B"]])
  given <- bundle[["variants"]]
  column <- function(name, default) if (name %in% names(given)) given[[name]] else default
  out <- data.frame(
    variant = ids,
    chr = as.character(column("chr", NA_character_)),
    pos_grch37 = as.integer(column("pos_grch37", NA_integer_)),
    pos_grch38 = as.integer(column("pos_grch38", NA_integer_)),
    effect_allele = as.character(column("effect_allele", NA_character_)),
    other_allele = as.character(column("other_allele", NA_character_)),
    stringsAsFactors = FALSE
  )
  if (!is.null(reference_entry(reference, "variants"))) {
    known <- read_table_file(reference_file(reference, "variants"))
    at <- match(ids, as.character(known$variant))
    found <- !is.na(at)
    out$chr[found] <- sub("^chr", "", as.character(known$chr[at[found]]))
    out$pos_grch37[found] <- as.integer(known$pos_grch37[at[found]])
    out$pos_grch38[found] <- as.integer(known$pos_grch38[at[found]])
  }

  entry <- reference_entry(reference, "genes")
  genes <- read_table_file(reference_file(reference, "genes"))
  genes <- genes[genes$gene_type == "protein_coding", , drop = FALSE]
  genes$chr <- sub("^chr", "", as.character(genes$chr))
  genes$tss <- as.integer(genes$tss)
  genes$gene <- as.character(genes$gene)
  build <- entry$build %||% "GRCh37"
  position <- if (identical(build, "GRCh38")) out$pos_grch38 else out$pos_grch37
  nearest <- nearest_genes(out$chr, position, genes)
  out$nearest_gene <- nearest$gene
  out$gene_distance <- nearest$distance
  out$gene_source <- ifelse(is.na(nearest$gene), NA_character_,
                            paste0("reference_", build))
  from_bundle <- is.na(out$nearest_gene) & !is.na(column("nearest_gene", NA_character_))
  if (any(from_bundle)) {
    out$nearest_gene[from_bundle] <- as.character(given$nearest_gene[from_bundle])
    out$gene_source[from_bundle] <- "bundle"
  }
  out
}

# Enrichment of one factor. `sets` is a table of the tested gene sets with
# the list column `genes` (already restricted to the background).
factor_enrichment <- function(factor_genes, sets, n_background) {
  overlap_genes <- lapply(sets$genes, intersect, factor_genes)
  overlap <- lengths(overlap_genes)
  p <- stats::phyper(overlap - 1, sets$n_set, n_background - sets$n_set,
                     length(factor_genes), lower.tail = FALSE)
  data.frame(
    collection = sets$collection, gene_set = sets$gene_set,
    set_genes = sets$n_set, factor_genes = length(factor_genes),
    background_genes = n_background, overlap = overlap, p = p,
    q = stats::p.adjust(p, method = "BH"),
    genes = vapply(overlap_genes, function(g) paste(sort(g, method = "radix"), collapse = ";"), ""),
    stringsAsFactors = FALSE
  )
}

run_validate_stage <- function(ctx) {
  spec <- ctx$spec
  v <- spec$validation
  bundle <- readRDS(ctx$from("bundle", "bundle.rds"))
  fit <- readRDS(ctx$from("fit", "fit.rds"))
  noise_reference <- readRDS(ctx$from("fit", "noise_reference.rds"))
  reference <- open_reference(ctx$reference_root, spec$panel$ancestry)
  U <- fit$U
  V <- fit$V
  K <- ncol(V)
  factors <- colnames(V)
  ids <- rownames(U)
  traits <- rownames(V)

  # 1. Screen, against the noise of the fit: the standard errors with the
  # fit's multiplier per trait and the correlation matrix that goes with
  # them. This is what flare_fit() does when it runs the screen itself.
  noise <- fit_noise(fit, bundle[["SE"]])
  screen <- FLARE::flare_screen(bundle[["B"]], noise$SE, V, noise$C,
                                level = v$screen_level, noise_reference = noise_reference)
  stopifnot(identical(screen$factor, factors))
  pass <- as.logical(screen$keep)
  fit$screen <- screen
  fit$keep <- which(pass)
  saveRDS(fit, file.path(ctx$dir, "fit.rds"))

  # 2. Top loci and their genes.
  variants <- annotate_variants(bundle, reference)
  write_tsv(variants, file.path(ctx$dir, "variant_annotation.tsv"))
  background <- sort(unique(variants$nearest_gene[!is.na(variants$nearest_gene)]), method = "radix")
  if (!length(background)) {
    ctx$note("warning", "no_gene_mapping", paste0(
      "No panel variant could be assigned a nearest gene (no coordinates in the reference ",
      "package or in the bundle); gene-set enrichment was not run."))
  }

  top <- lapply(seq_len(K), function(k) {
    u <- U[, k]
    order_k <- order(-abs(u), seq_along(u))
    order_k <- order_k[u[order_k] != 0]
    head(order_k, v$top_loci)
  })
  top_loci <- do.call(rbind, lapply(seq_len(K), function(k) {
    at <- top[[k]]
    if (!length(at)) return(NULL)
    data.frame(factor = factors[[k]], rank = seq_along(at), variant = ids[at],
               chr = variants$chr[at], pos_grch37 = variants$pos_grch37[at],
               pos_grch38 = variants$pos_grch38[at], nearest_gene = variants$nearest_gene[at],
               score = U[at, k], stringsAsFactors = FALSE)
  }))
  if (is.null(top_loci)) {
    top_loci <- data.frame(factor = character(), rank = integer(), variant = character(),
                           chr = character(), pos_grch37 = integer(), pos_grch38 = integer(),
                           nearest_gene = character(), score = numeric(), stringsAsFactors = FALSE)
  }
  write_tsv(top_loci, file.path(ctx$dir, "top_loci.tsv"))

  # 3. Gene sets, restricted to the background.
  sets <- NULL
  if (length(background)) {
    sets <- do.call(rbind, lapply(unlist(v$gene_sets), function(collection) {
      gmt <- read_gmt(reference_file(reference, "gene_sets", collection))
      genes <- lapply(gmt$genes, intersect, background)
      keep <- lengths(genes) >= MIN_SET_GENES
      if (!any(keep)) return(NULL)
      out <- data.frame(collection = collection, gene_set = gmt$names[keep],
                        n_set = lengths(genes)[keep], stringsAsFactors = FALSE)
      out$genes <- unname(genes[keep])
      out
    }))
  }

  enrichment <- list()
  tested <- integer(K)
  enriched <- integer(K)
  best <- vector("list", K)
  for (k in which(pass)) {
    genes_k <- unique(variants$nearest_gene[top[[k]]])
    genes_k <- genes_k[!is.na(genes_k)]
    if (is.null(sets) || !length(genes_k)) next
    result <- factor_enrichment(genes_k, sets, length(background))
    tested[[k]] <- nrow(result)
    result <- result[order(result$p, result$collection, result$gene_set, method = "radix"), , drop = FALSE]
    significant <- result$q < v$max_q & result$overlap > 0
    enriched[[k]] <- sum(significant)
    if (any(significant)) best[[k]] <- result[which(significant)[[1L]], , drop = FALSE]
    shown <- result[result$overlap > 0, , drop = FALSE]
    if (nrow(shown)) enrichment[[length(enrichment) + 1L]] <- cbind(factor = factors[[k]], shown, stringsAsFactors = FALSE)
  }
  enrichment <- if (length(enrichment)) do.call(rbind, enrichment) else {
    data.frame(factor = character(), collection = character(), gene_set = character(),
               set_genes = integer(), factor_genes = integer(), background_genes = integer(),
               overlap = integer(), p = numeric(), q = numeric(), genes = character(),
               stringsAsFactors = FALSE)
  }
  rownames(enrichment) <- NULL
  write_tsv(enrichment, file.path(ctx$dir, "enrichment.tsv"))

  # 4. One row per factor.
  # Top traits are ranked on the scale on which the model was fitted (every
  # trait in units of its median standard error), where loadings of
  # different traits can be compared; V itself is in the units of each trait.
  V_fit <- sweep(V, 1L, fit$unit[traits], "/")
  top_traits <- vapply(seq_len(K), function(k) {
    loading <- V_fit[, k]
    order_k <- order(-abs(loading), seq_along(loading))
    order_k <- order_k[loading[order_k] != 0]
    paste(traits[head(order_k, 3L)], collapse = ", ")
  }, "")
  n_traits <- as.integer(colSums(V != 0))
  n_variants <- as.integer(colSums(U != 0))
  empty <- n_traits == 0L | n_variants == 0L
  verdict <- ifelse(empty, "empty", ifelse(pass, "pass", "fail_screen"))
  label <- top_traits
  basis <- ifelse(empty, "none: the factor is empty",
                  ifelse(pass, "top_traits: no gene set is enriched at the threshold",
                         "top_traits: the factor did not pass the noise screen"))
  for (k in which(pass)) {
    if (is.null(best[[k]])) next
    b <- best[[k]]
    label[[k]] <- b$gene_set
    basis[[k]] <- paste0("enrichment: ", b$collection, " ", b$gene_set, " (", b$overlap,
                         " of ", b$factor_genes, " factor genes, q = ", format_number(b$q), ")")
  }
  factor_table <- data.frame(
    factor = factors, n_traits = n_traits, n_variants = n_variants, top_traits = top_traits,
    screen_statistic = screen$energy, screen_marginal = screen$marginal_energy,
    screen_threshold = screen$threshold, pass_screen = pass, verdict = verdict,
    gene_sets_tested = as.integer(tested), gene_sets_enriched = as.integer(enriched),
    label = label, label_basis = basis, stringsAsFactors = FALSE
  )
  write_tsv(factor_table, file.path(ctx$dir, "factors.tsv"))

  n_pass <- sum(pass)
  if (n_pass == 0L) {
    ctx$note("warning", "no_factors_found", paste0(
      "No factors found: ",
      if (K > 1L) paste0("none of the ", K, " fitted factors passed") else "the one fitted factor did not pass",
      " the noise screen at level ", format(v$screen_level), "."),
      list(fitted = K, passing = 0L, level = v$screen_level))
  } else {
    ctx$note("info", "factors_screened", paste0(
      n_pass, " of ", K, " factors passed the noise screen; ", sum(enriched > 0L),
      " of them have an enriched gene set."),
      list(fitted = K, passing = n_pass, enriched = sum(enriched > 0L)))
  }
  list(outputs = list(fit = "fit.rds", factors = "factors.tsv", top_loci = "top_loci.tsv",
                      enrichment = "enrichment.tsv", variants = "variant_annotation.tsv"),
       data = list(factors_fitted = K, factors_passing = n_pass,
                   factors_enriched = sum(enriched > 0L),
                   background_genes = length(background),
                   gene_sets_tested = if (is.null(sets)) 0L else nrow(sets)))
}
