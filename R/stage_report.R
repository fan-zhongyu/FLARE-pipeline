# Stage 10, report: the report bundle.
#
#   report/
#     manifest.json      checksum of the run specification, of every input
#                        file and of every table; software versions
#     run_spec.yaml      the run specification with defaults and answers filled in
#     status.json        verdict of the run and status of every stage
#                        (written by the driver when the run has ended)
#     tables/            traits.tsv  trait_pairs.tsv  variants.tsv  loadings.tsv
#                        scores.tsv.gz  factors.tsv  top_loci.tsv  enrichment.tsv
#                        convergence.tsv  graph_check.json  neighbours.tsv.gz
#     figures/           the figures of the report and their list (figures.json)
#     index.html         the front page: counts, figures, factor table, files
#                        (both drawn by the driver from the tables when the run
#                        has ended; see figures.R)
#     fit/fit.rds        the flare_fit object, for users of R; not for the website
#     logs/              (copied by the driver)
#
# Tables are tab-separated text with a header, or JSON; nothing in tables/
# needs R to be read. The checksums in the manifest are what "the same run
# gives the same result" is tested on, so nothing in tables/ or in the
# manifest carries a time or a path of this machine.

report_stage <- function() {
  list(
    name = "report",
    available = function(spec) TRUE,
    questions = character(),
    params = function(spec) list(layout = REPORT_LAYOUT),
    inputs = function(ctx) {
      list(
        run_spec = input_file("run_spec.yaml", file.path(ctx$workdir, "run_spec.yaml")),
        bundle = ctx$upstream("bundle", "bundle.rds"),
        graph_check = ctx$upstream("graph", "graph_check.json"),
        neighbours = ctx$upstream("graph", "neighbours.tsv.gz"),
        degree = ctx$upstream("graph", "degree.tsv"),
        convergence = ctx$upstream("fit", "convergence.tsv"),
        fit_summary = ctx$upstream("fit", "fit_summary.json"),
        fit = ctx$upstream("validate", "fit.rds"),
        factors = ctx$upstream("validate", "factors.tsv"),
        top_loci = ctx$upstream("validate", "top_loci.tsv"),
        enrichment = ctx$upstream("validate", "enrichment.tsv"),
        variants = ctx$upstream("validate", "variant_annotation.tsv")
      )
    },
    # The report is written next to the stage directories, not inside one.
    output_base = function(ctx) ctx$workdir,
    run = run_report_stage
  )
}

# Bumped when the set of files or columns of the report changes, so that
# cached reports of an older layout are rewritten.
REPORT_LAYOUT <- 1L

REPORT_TABLES <- c("traits.tsv", "trait_pairs.tsv", "variants.tsv", "loadings.tsv",
                   "scores.tsv.gz", "factors.tsv", "top_loci.tsv", "enrichment.tsv",
                   "convergence.tsv", "graph_check.json", "neighbours.tsv.gz")

# Inputs of the run that came from outside the run directory, with their
# checksums, collected from the records of the stages.
external_inputs <- function(workdir) {
  found <- list()
  for (name in STAGES) {
    record <- read_stage_record(workdir, name)
    for (input in record$inputs) {
      if (grepl("^(spec|reference):", input$file)) found[[input$file]] <- input$sha256
    }
  }
  found[order(names(found), method = "radix")]
}

run_report_stage <- function(ctx) {
  spec <- ctx$spec
  report <- file.path(ctx$workdir, "report")
  remove_path(report)
  tables <- file.path(report, "tables")
  ensure_dir(tables)
  ensure_dir(file.path(report, "figures"))
  ensure_dir(file.path(report, "fit"))

  bundle <- readRDS(ctx$from("bundle", "bundle.rds"))
  fit <- readRDS(ctx$from("validate", "fit.rds"))
  ids <- rownames(bundle[["B"]])
  traits <- colnames(bundle[["B"]])
  M <- length(traits)

  # traits.tsv: one row per candidate trait. A run that starts from a bundle
  # has no selection step: every trait of the bundle is in the fit, and the
  # sample size and heritability columns hold what the bundle supplied. A run
  # that starts from summary statistics files lists every candidate with the
  # result of the selection; the last four columns are empty for a trait that
  # is not in the fit. extra_variance and se_factor are the noise the fit
  # added to the trait for effects of a variant on that trait alone: the
  # variance on the scale of squared Z-scores, and the number the standard
  # errors of the trait were multiplied by (1 when nothing was added).
  given <- bundle[["traits"]]
  column <- function(name, default) if (name %in% names(given)) given[[name]] else rep(default, M)
  trait_table <- data.frame(
    trait = traits,
    name = as.character(column("name", NA_character_)),
    type = as.character(column("type", NA_character_)),
    n = as.numeric(column("n", NA_real_)),
    n_cases = as.numeric(column("n_cases", NA_real_)),
    n_controls = as.numeric(column("n_controls", NA_real_)),
    neff = as.numeric(column("neff", NA_real_)),
    h2 = as.numeric(column("h2", NA_real_)),
    h2_z = as.numeric(column("h2_z", NA_real_)),
    selected = TRUE,
    reason_code = "bundle_entry",
    flags = "",
    median_se = apply(bundle[["SE"]], 2L, stats::median),
    fit_unit = as.numeric(fit$unit[traits]),
    extra_variance = as.numeric(fit[["extra_variance"]][["d"]][traits]),
    se_factor = as.numeric(fit[["extra_variance"]][["se_factor"]][traits]),
    stringsAsFactors = FALSE
  )
  candidates <- bundle[["candidates"]]
  if (!is.null(candidates)) {
    at <- match(candidates$trait, traits)
    trait_table <- data.frame(
      trait = candidates$trait, name = as.character(candidates$name), type = as.character(candidates$type),
      n = as.numeric(candidates$n), n_cases = as.numeric(candidates$n_cases),
      n_controls = as.numeric(candidates$n_controls), neff = as.numeric(candidates$neff),
      h2 = as.numeric(candidates$h2), h2_z = as.numeric(candidates$h2_z),
      selected = candidates$selected, reason_code = candidates$reason,
      flags = ifelse(is.na(candidates$flags), "", as.character(candidates$flags)),
      median_se = trait_table$median_se[at], fit_unit = trait_table$fit_unit[at],
      extra_variance = trait_table$extra_variance[at], se_factor = trait_table$se_factor[at],
      stringsAsFactors = FALSE
    )
  }
  write_tsv(trait_table, file.path(tables, "traits.tsv"))

  # trait_pairs.tsv: genetic correlation and LD score regression intercept of
  # every pair. From a bundle the intercept is the entry of C.
  pairs <- which(upper.tri(diag(M)), arr.ind = TRUE)
  pairs <- pairs[order(pairs[, 1L], pairs[, 2L]), , drop = FALSE]
  pick <- function(x) if (is.null(x)) rep(NA_real_, nrow(pairs)) else as.numeric(x[pairs])
  write_tsv(data.frame(
    trait_1 = traits[pairs[, 1L]], trait_2 = traits[pairs[, 2L]],
    rg = pick(bundle[["rg"]]), rg_se = pick(bundle[["rg_se"]]),
    intercept = pick(bundle[["C"]]), intercept_se = pick(bundle[["C_se"]]),
    stringsAsFactors = FALSE
  ), file.path(tables, "trait_pairs.tsv"))

  # variants.tsv
  annotation <- read_tsv(ctx$from("validate", "variant_annotation.tsv"),
                         colClasses = c(variant = "character", chr = "character",
                                        effect_allele = "character", other_allele = "character",
                                        nearest_gene = "character", gene_source = "character"))
  degree <- read_tsv(ctx$from("graph", "degree.tsv"), colClasses = c(variant = "character"))
  stopifnot(identical(annotation$variant, ids), identical(degree$variant, ids))
  min_p <- if ("min_p" %in% names(bundle[["variants"]])) {
    as.numeric(bundle[["variants"]]$min_p)
  } else {
    # smallest two-sided P of the variant across the traits of the panel
    2 * stats::pnorm(-apply(abs(bundle[["B"]] / bundle[["SE"]]), 1L, max))
  }
  write_tsv(data.frame(
    variant = ids, chr = annotation$chr,
    pos_grch37 = as.integer(annotation$pos_grch37), pos_grch38 = as.integer(annotation$pos_grch38),
    effect_allele = annotation$effect_allele, other_allele = annotation$other_allele,
    nearest_gene = annotation$nearest_gene, min_p = min_p,
    graph_edges = as.integer(degree$edges), stringsAsFactors = FALSE
  ), file.path(tables, "variants.tsv"))

  # loadings.tsv (V, traits x factors, in the units of each trait) and
  # scores.tsv.gz (U, variants x factors).
  write_tsv(matrix_table(fit$V, "trait"), file.path(tables, "loadings.tsv"))
  write_tsv(matrix_table(fit$U, "variant"), file.path(tables, "scores.tsv.gz"))

  # Tables that earlier stages wrote in their final form.
  copy <- function(stage, file) {
    ok <- file.copy(ctx$from(stage, file), file.path(tables, file), overwrite = TRUE)
    if (!ok) stop("Could not copy ", file, " into the report.")
  }
  copy("validate", "factors.tsv")
  copy("validate", "top_loci.tsv")
  copy("validate", "enrichment.tsv")
  copy("fit", "convergence.tsv")
  copy("graph", "graph_check.json")
  copy("graph", "neighbours.tsv.gz")

  file.copy(file.path(ctx$workdir, "run_spec.yaml"), file.path(report, "run_spec.yaml"),
            overwrite = TRUE)
  file.copy(ctx$from("validate", "fit.rds"), file.path(report, "fit", "fit.rds"), overwrite = TRUE)

  fit_summary <- read_json(ctx$from("fit", "fit_summary.json"))
  packages <- c("Matrix", "glmnet", "corpcor", "Rcpp", "data.table", "digest", "jsonlite", "yaml")
  manifest <- list(
    manifest_version = 1L,
    run = spec$run$name,
    run_spec_sha256 = sha256_file(file.path(report, "run_spec.yaml")),
    inputs = external_inputs(ctx$workdir),
    software = list(
      pipeline = ctx$pipeline_version,
      R = paste(R.version$major, R.version$minor, sep = "."),
      FLARE = as.character(utils::packageVersion("FLARE")),
      packages = lapply(stats::setNames(packages, packages),
                        function(p) as.character(utils::packageVersion(p))),
      container_image = NULL,
      linear_algebra_threads = 1L
    ),
    changed_from_default = spec_changes(spec),
    # What a later projection of a new trait onto this fit needs, so that it
    # can work from the report alone.
    fit = fit_summary,
    tables = lapply(stats::setNames(REPORT_TABLES, file.path("tables", REPORT_TABLES)),
                    function(file) sha256_file(file.path(tables, file)))
  )
  write_json(manifest, file.path(report, "manifest.json"))

  outputs <- c(
    list(manifest = "report/manifest.json", run_spec = "report/run_spec.yaml",
         fit = "report/fit/fit.rds"),
    stats::setNames(as.list(file.path("report", "tables", REPORT_TABLES)),
                    sub("\\..*$", "", REPORT_TABLES))
  )
  ctx$note("info", "report_written", paste0(
    "Report bundle written with ", length(REPORT_TABLES), " tables."),
    list(tables = length(REPORT_TABLES)))
  list(outputs = outputs, data = list(tables = length(REPORT_TABLES)))
}
