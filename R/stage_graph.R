# Stage 7, graph: the graph that guides the fit.
#
# The graph connects each variant of the panel to its nearest neighbours in
# a feature space. Neighbours are searched among the variants of the panel
# itself, so the graph cannot be looked up ready-made; what the reference
# package stores is the feature table, one row per variant, read here by
# variant identifier.
#
#   baselineLD   features from the reference package of the ancestry;
#                normalized and searched by FLARE::flare_graph() (exact
#                cosine nearest neighbours, k of them per variant)
#   annotation   features from a table of the user (one row per variant, one
#                column per annotation); the graph is built from them in the
#                same way as from the baselineLD features
#   custom       a graph file supplied by the user; checked, not rebuilt
#
# Either way FLARE::flare_check_graph() has the last word on whether the
# graph can be used. A custom graph that breaks its rules is an error. Low
# coverage of the panel is only a warning: the variants the graph does not
# name enter the fit without edges.

graph_stage <- function() {
  list(
    name = "graph",
    available = function(spec) {
      if (!identical(spec$graph$type, "text_embedding")) return(TRUE)
      paste0("The text-embedding graph is not implemented in this version; use ",
             "graph.type baselineLD, annotation or custom.")
    },
    questions = character(),
    params = function(spec) {
      if (identical(spec$graph$type, "custom")) list(type = "custom")
      else list(type = spec$graph$type, k = spec$graph$k)
    },
    inputs = function(ctx) {
      inputs <- list(bundle = ctx$upstream("bundle", "bundle.rds"))
      if (ctx$spec$graph$type %in% GRAPH_FILE_TYPES) {
        inputs$graph_file <- input_file(paste0("spec:", ctx$spec$graph$file),
                                        resolve_path(ctx$spec$graph$file, ctx$spec_dir))
      } else {
        reference <- open_reference(ctx$reference_root, ctx$spec$panel$ancestry)
        inputs$features <- reference_input(reference, "baselineLD")
        if (is.null(inputs$features)) reference_file(reference, "baselineLD")  # raises
      }
      inputs
    },
    output_base = function(ctx) ctx$dir,
    run = run_graph_stage
  )
}

# A tab-separated table, compressed or not, as a data frame.
read_table_file <- function(path) {
  data.table::setDTthreads(1L)
  if (grepl("\\.gz$", path)) {
    data.table::fread(cmd = paste("gzip -dc", shQuote(path)), sep = "\t", header = TRUE,
                      data.table = FALSE, showProgress = FALSE, quote = "")
  } else {
    data.table::fread(path, sep = "\t", header = TRUE, data.table = FALSE,
                      showProgress = FALSE, quote = "")
  }
}

# Feature rows of the panel variants, in panel order; variants the table does
# not have are left out.
panel_features <- function(path, ids) {
  table <- read_table_file(path)
  feature_ids <- as.character(table[[1L]])
  if (anyDuplicated(feature_ids)) {
    stage_failure("reference_invalid", "The feature table lists a variant more than once.")
  }
  covered <- ids[ids %in% feature_ids]
  X <- table[match(covered, feature_ids), -1L, drop = FALSE]
  rownames(X) <- covered
  X
}

# Feature rows of the panel variants from an annotation table of the user.
# The table is tab-separated with a header; its first column names the
# variants the way the panel does, every other column is one annotation and
# holds numbers. It may list more variants than the panel has; the others are
# not read. Nothing is guessed: a column that is not numeric, a missing value
# or a variant listed twice stops the stage with the place it was found.
user_features <- function(path, ids) {
  table <- tryCatch(read_table_file(path), error = function(e) NULL)
  if (is.null(table) || ncol(table) < 2L) {
    stage_failure("annotation_invalid", paste0(
      "The annotation table must be tab-separated with a header: the variant identifier in the ",
      "first column and one annotation per further column."))
  }
  feature_ids <- as.character(table[[1L]])
  if (anyDuplicated(feature_ids)) {
    twice <- unique(feature_ids[duplicated(feature_ids)])
    stage_failure("annotation_invalid", paste0(
      "The annotation table lists ", length(twice), " variant", if (length(twice) > 1L) "s" else "",
      " more than once (the first: ", twice[[1L]], ")."),
      data = list(listed_twice = length(twice), first = twice[[1L]]))
  }
  features <- table[, -1L, drop = FALSE]
  not_numeric <- names(features)[!vapply(features, is.numeric, logical(1L))]
  if (length(not_numeric)) {
    stage_failure("annotation_invalid", paste0(
      "Every annotation column must hold numbers; these do not: ",
      paste(utils::head(not_numeric, 10L), collapse = ", "),
      if (length(not_numeric) > 10L) paste0(" and ", length(not_numeric) - 10L, " more") else "", "."),
      data = list(columns = as.list(not_numeric)))
  }
  rows <- match(ids[ids %in% feature_ids], feature_ids)
  X <- features[rows, , drop = FALSE]
  gaps <- vapply(X, function(x) sum(!is.finite(x)), numeric(1L))
  if (any(gaps > 0)) {
    stage_failure("annotation_invalid", paste0(
      "The annotation table has missing or non-finite values for variants of the panel in ",
      sum(gaps > 0), " column", if (sum(gaps > 0) > 1L) "s" else "", " (the first: ",
      names(gaps)[gaps > 0][[1L]], ", ", gaps[gaps > 0][[1L]], " values). Fill them in or leave the ",
      "column out; the pipeline does not decide what a missing annotation means."),
      data = list(columns = as.list(names(gaps)[gaps > 0]), values = as.list(unname(gaps[gaps > 0]))))
  }
  rownames(X) <- feature_ids[rows]
  list(X = X, listed = length(feature_ids), columns = ncol(features))
}

# The features that are left for the graph once the package has dropped the
# constant ones, or a failure that says none is.
usable_features <- function(X, what) {
  tryCatch(ncol(FLARE::flare_normalize_annotation(X)), error = function(e) {
    stage_failure("annotation_invalid", paste0(
      "No annotation of ", what, " differs between the variants of the panel, so no graph can be ",
      "built from it."))
  })
}

# A graph supplied by the user.
#   .rds            a square matrix (base or Matrix), ideally with the variant
#                   identifiers as row and column names
#   anything else   a tab-separated edge list with a header and the columns
#                   from, to, weight; one row per undirected edge
read_custom_graph <- function(path) {
  if (grepl("\\.rds$", path, ignore.case = TRUE)) {
    A <- tryCatch(readRDS(path), error = function(e) NULL)
    if (is.null(A) || !(is.matrix(A) || methods::is(A, "Matrix"))) {
      stage_failure("graph_invalid", "The graph file does not hold a matrix.")
    }
    return(A)
  }
  edges <- tryCatch(read_table_file(path), error = function(e) NULL)
  if (is.null(edges) || !all(c("from", "to", "weight") %in% names(edges))) {
    stage_failure("graph_invalid", paste0(
      "The graph file must be an .rds matrix or a tab-separated edge list with the ",
      "columns from, to and weight."))
  }
  from <- as.character(edges$from)
  to <- as.character(edges$to)
  weight <- suppressWarnings(as.numeric(edges$weight))
  if (anyNA(from) || anyNA(to) || anyNA(weight)) {
    stage_failure("graph_invalid", "The edge list has missing values or weights that are not numbers.")
  }
  # An undirected edge is the same whichever end is written first.
  a <- ifelse(from <= to, from, to)
  b <- ifelse(from <= to, to, from)
  pair <- paste(a, b, sep = "\t")
  if (any(tapply(weight, pair, function(w) length(unique(w))) > 1L)) {
    stage_failure("graph_invalid", "The edge list gives one edge more than once with different weights.")
  }
  first <- !duplicated(pair)
  a <- a[first]; b <- b[first]; weight <- weight[first]
  nodes <- unique(c(a, b))
  i <- match(a, nodes)
  j <- match(b, nodes)
  loops <- i == j
  Matrix::sparseMatrix(i = c(i, j[!loops]), j = c(j, i[!loops]),
                       x = c(weight, weight[!loops]),
                       dims = c(length(nodes), length(nodes)), dimnames = list(nodes, nodes))
}

# The graph among the panel variants, rows and columns in panel order;
# variants the graph does not name have empty rows. Used for the neighbour
# table only: the fit aligns the graph by name itself.
align_to_panel <- function(A, ids) {
  A <- methods::as(methods::as(methods::as(Matrix::Matrix(A, sparse = TRUE), "dMatrix"),
                               "generalMatrix"), "TsparseMatrix")
  N <- length(ids)
  if (is.null(rownames(A))) {
    row <- A@i + 1L
    col <- A@j + 1L
  } else {
    row <- match(rownames(A)[A@i + 1L], ids)
    col <- match(colnames(A)[A@j + 1L], ids)
  }
  keep <- !is.na(row) & !is.na(col) & row != col & A@x != 0
  data.frame(row = row[keep], col = col[keep], weight = A@x[keep])
}

run_graph_stage <- function(ctx) {
  spec <- ctx$spec
  bundle <- readRDS(ctx$from("bundle", "bundle.rds"))
  ids <- rownames(bundle[["B"]])
  N <- length(ids)
  type <- spec$graph$type
  source <- NULL
  features_used <- NULL
  k <- NULL

  if (identical(type, "custom")) {
    path <- resolve_path(spec$graph$file, ctx$spec_dir)
    A <- read_custom_graph(path)
    source <- list(file = spec$graph$file, sha256 = sha256_file(path))
  } else if (identical(type, "annotation")) {
    path <- resolve_path(spec$graph$file, ctx$spec_dir)
    k <- spec$graph$k
    read <- user_features(path, ids)
    X <- read$X
    if (nrow(X) <= k) {
      # Where the panel's variants are listed, as a path beside the run's
      # working directory, which is how a session names its files.
      listed_in <- file.path(basename(ctx$workdir), "stages", basename(stage_dir(ctx$workdir, "bundle")), "variants.tsv")
      stage_failure("graph_too_few_variants", paste0(
        "Only ", nrow(X), " of the ", N, " panel variants are in the annotation table; a graph with ",
        k, " neighbours per variant needs more. The table must name the variants the way the panel ",
        "does (the first of the panel: ", ids[[1L]], "). The first column of ", listed_in,
        " has the names of all of them."),
        data = list(variants = N, with_features = nrow(X), first_panel_variant = ids[[1L]],
                    variants_table = listed_in))
    }
    features_used <- usable_features(X, "the table")
    A <- FLARE::flare_graph(X, k = k, method = "exact")
    source <- list(file = spec$graph$file, sha256 = sha256_file(path),
                   variants_listed = read$listed, columns = read$columns)
  } else {
    reference <- open_reference(ctx$reference_root, spec$panel$ancestry)
    path <- reference_file(reference, "baselineLD")
    k <- spec$graph$k
    X <- panel_features(path, ids)
    if (nrow(X) <= k) {
      stage_failure("graph_too_few_variants", paste0(
        "Only ", nrow(X), " of the ", N, " panel variants have features in the ",
        "reference package; a graph with ", k, " neighbours per variant needs more."),
        data = list(variants = N, with_features = nrow(X)))
    }
    features_used <- ncol(FLARE::flare_normalize_annotation(X))
    A <- FLARE::flare_graph(X, k = k, method = "exact")
    source <- c(reference_label(reference),
                list(file = reference_entry(reference, "baselineLD")$path,
                     sha256 = reference_entry(reference, "baselineLD")$sha256))
  }

  check <- FLARE::flare_check_graph(A, ids)
  if (!isTRUE(check$ok)) {
    stage_failure("graph_invalid", paste0(
      "The graph cannot be used: ", paste(check$problems, collapse = " ")),
      data = list(problems = check$problems))
  }
  for (text in check$notes) ctx$note("info", "graph_note", text)
  if (check$coverage < 0.5) {
    ctx$note("warning", "graph_low_coverage", paste0(
      "The graph names ", check$in_graph, " of the ", N, " panel variants (",
      format(100 * check$coverage, digits = 3), "%); the others enter the fit without edges."),
      list(in_graph = check$in_graph, variants = N, coverage = check$coverage))
  }

  # Neighbours of every panel variant, in panel order.
  edges <- align_to_panel(A, ids)
  edges <- edges[order(edges$row, edges$col), , drop = FALSE]
  degree <- tabulate(edges$row, nbins = N)
  write_tsv(data.frame(variant = ids[edges$row], neighbour = ids[edges$col],
                       weight = edges$weight, stringsAsFactors = FALSE),
            file.path(ctx$dir, "neighbours.tsv.gz"))
  write_tsv(data.frame(variant = ids, edges = as.integer(degree), stringsAsFactors = FALSE),
            file.path(ctx$dir, "degree.tsv"))

  counts <- table(degree)
  report <- list(
    type = type,
    source = source,
    k = k,
    features = features_used,
    variants = N,
    in_graph = check$in_graph,
    coverage = check$coverage,
    without_edges = check$isolated,
    edges = check$edges,
    neighbours = as.list(check$degree),
    neighbour_counts = as.list(stats::setNames(as.integer(counts), names(counts))),
    weight_range = I(as.numeric(check$weight_range)),
    without_edges_rule = "ridge",
    notes = I(as.character(check$notes))
  )
  write_json(report, file.path(ctx$dir, "graph_check.json"))
  saveRDS(A, file.path(ctx$dir, "graph.rds"))
  ctx$note("info", "graph_built", paste0(
    "Graph (", type, "): ", check$in_graph, " of ", N, " variants named, ",
    check$isolated, " without edges, ", check$edges, " edges."),
    list(coverage = check$coverage, without_edges = check$isolated, edges = check$edges))
  list(outputs = list(graph = "graph.rds", check = "graph_check.json",
                      neighbours = "neighbours.tsv.gz", degree = "degree.tsv"),
       data = list(type = type, coverage = check$coverage, without_edges = check$isolated,
                   edges = check$edges))
}
