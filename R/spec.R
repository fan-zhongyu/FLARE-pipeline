# The run specification: reading, default values, validation, writing back.
#
# A run specification is one YAML file and the whole input of a run. Fields
# that are left out take the defaults below; the report carries the filled
# version. Validation is strict about unknown fields: a misspelt threshold
# that silently fell back to its default would be worse than an error.

SPEC_VERSION <- 1L
ANCESTRIES <- c("EUR", "EAS")
GRAPH_TYPES <- c("baselineLD", "text_embedding", "annotation", "custom")
# Graph types that read a file of the user (graph.file).
GRAPH_FILE_TYPES <- c("annotation", "custom")
GENE_SET_COLLECTIONS <- c("GO", "Reactome")
TRAIT_TYPES <- c("binary", "quantitative")
TRAIT_BUILDS <- c("auto", "GRCh37", "GRCh38")
TRAIT_INCLUDE <- c("auto", "force_keep", "force_drop")
TRAIT_COLUMNS <- c("snp", "chr", "pos", "effect_allele", "other_allele", "beta",
                   "se", "p", "eaf", "info", "n")

# Defaults of the sections that hold thresholds. Three of them are starting
# values that have not been checked against data: the smallest number of
# traits and of panel variants at which the pipeline goes on, and how many
# times smaller than the median of its trait a standard error may be before
# the pipeline asks about it (checks.se_ratio). They are fields so that they
# can be changed without touching code.
spec_defaults <- function() {
  list(
    selection = list(min_neff = 5000, min_hm3_snps = 200000L, duplicate_rg = 0.95,
                     flag_h2_z = 4, flag_rg = 0.7, min_traits = 3L),
    variants = list(min_p = 1e-5, clump_r2 = 0.2, clump_kb = 250, min_variants = 500L),
    checks = list(se_ratio = 10),
    graph = list(type = "baselineLD", k = 5L, file = NULL),
    # The penalties are the defaults of FLARE 4.0.0. They go with the extra
    # variance per trait that 4.0.0 adds to the noise; with alpha 0.1,
    # lambda 10 and extra_variance false the package gives the fits of 3.3.2.
    fit = list(flare_version = "4.0.0", K = "auto", alpha = 1, lambda = 3, gamma = 5,
               extra_variance = TRUE),
    validation = list(gene_sets = GENE_SET_COLLECTIONS, screen_level = 0.001,
                      top_loci = 100L, max_q = 0.05)
  )
}

DEFAULT_SEED <- 20261203L

# The oldest FLARE a run specification may name.
FLARE_MIN_VERSION <- "4.0.0"

# YAML ---------------------------------------------------------------------------

# YAML 1.1 reads yes, no, on, off, y and n as booleans. A trait called "NO" or
# a cohort called "Y" must stay text, so only true and false are booleans here.
yaml_handlers <- function() {
  keep_text <- function(x) {
    if (tolower(x) == "true") TRUE else if (tolower(x) == "false") FALSE else x
  }
  list("bool#yes" = keep_text, "bool#no" = keep_text)
}

read_yaml_file <- function(path) {
  text <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  yaml::yaml.load(text, handlers = yaml_handlers())
}

to_yaml <- function(x) {
  yaml::as.yaml(
    x, indent = 2L, indent.mapping.sequence = TRUE, precision = 15L,
    handlers = list(logical = function(v) {
      out <- ifelse(v, "true", "false")
      class(out) <- "verbatim"
      out
    })
  )
}

# Validation ---------------------------------------------------------------------

# The checks collect every problem before reporting, so that a user fixes the
# file once rather than one field per attempt.
new_problems <- function() {
  found <- character()
  list(add = function(path, text) found <<- c(found, paste0(path, ": ", text)),
       get = function() found)
}

is_scalar <- function(x) is.atomic(x) && length(x) == 1L && !is.na(x)
is_number <- function(x) is_scalar(x) && is.numeric(x) && is.finite(x)
is_whole <- function(x) is_number(x) && x == round(x)
is_string <- function(x) is_scalar(x) && is.character(x) && nzchar(x)

check_unknown <- function(section, allowed, path, problems) {
  if (!is.list(section) && !is.null(section)) {
    problems$add(path, "must be a mapping of fields.")
    return(FALSE)
  }
  if (length(section) && (is.null(names(section)) || any(!nzchar(names(section))))) {
    problems$add(path, "must be a mapping of fields.")
    return(FALSE)
  }
  for (name in setdiff(names(section), allowed)) {
    problems$add(paste0(path, ".", name), "unknown field.")
  }
  duplicated_names <- names(section)[duplicated(names(section))]
  for (name in unique(duplicated_names)) {
    problems$add(paste0(path, ".", name), "given more than once.")
  }
  TRUE
}

check_number <- function(value, path, problems, lower = -Inf, upper = Inf,
                         lower_open = FALSE, upper_open = FALSE, whole = FALSE) {
  ok <- if (whole) is_whole(value) else is_number(value)
  if (!ok) {
    problems$add(path, if (whole) "must be one whole number." else "must be one number.")
    return(invisible(FALSE))
  }
  below <- if (lower_open) value <= lower else value < lower
  above <- if (upper_open) value >= upper else value > upper
  if (below || above) {
    problems$add(path, paste0(
      "must be ", if (lower_open) "above " else "at least ", lower,
      if (is.finite(upper)) paste0(" and ", if (upper_open) "below " else "at most ", upper) else "",
      " (it is ", format(value), ")."
    ))
    return(invisible(FALSE))
  }
  invisible(TRUE)
}

check_choice <- function(value, choices, path, problems) {
  if (!is_string(value) || !value %in% choices) {
    problems$add(path, paste0("must be one of ", paste(choices, collapse = ", "), "."))
    return(invisible(FALSE))
  }
  invisible(TRUE)
}

NAME_PATTERN <- "^[A-Za-z0-9][A-Za-z0-9._-]*$"

# Fill defaults and validate. Returns list(spec, problems); `spec` is the
# filled specification in the fixed field order in which it is written out.
resolve_spec <- function(raw) {
  problems <- new_problems()
  if (!is.list(raw) || is.null(names(raw))) {
    problems$add("(file)", "the run specification must be a YAML mapping.")
    return(list(spec = NULL, problems = problems$get()))
  }
  top <- c("spec_version", "run", "panel", "traits", "selection", "variants",
           "bundle", "checks", "graph", "fit", "validation", "answers")
  check_unknown(raw, top, "(top level)", problems)
  defaults <- spec_defaults()
  out <- list()

  # spec_version
  version <- raw$spec_version %||% SPEC_VERSION
  if (!is_whole(version) || version != SPEC_VERSION) {
    problems$add("spec_version", paste0("this version of the pipeline reads spec_version ",
                                        SPEC_VERSION, "."))
  }
  out$spec_version <- SPEC_VERSION

  # run
  run <- raw$run %||% list()
  if (check_unknown(run, c("name", "seed"), "run", problems)) {
    if (!is_string(run$name) || !grepl(NAME_PATTERN, run$name)) {
      problems$add("run.name", "is required: letters, digits, dot, dash and underscore, starting with a letter or digit.")
    }
    seed <- run$seed %||% DEFAULT_SEED
    check_number(seed, "run.seed", problems, lower = 0, upper = .Machine$integer.max, whole = TRUE)
    out$run <- list(name = run$name, seed = if (is_whole(seed)) as.integer(seed) else seed)
  }

  # panel
  panel <- raw$panel %||% list()
  if (check_unknown(panel, c("ancestry", "cohort"), "panel", problems)) {
    check_choice(panel$ancestry, ANCESTRIES, "panel.ancestry", problems)
    cohort <- panel$cohort %||% ""
    if (!(is.character(cohort) && length(cohort) == 1L && !is.na(cohort))) {
      problems$add("panel.cohort", "must be a text label.")
    }
    out$panel <- list(ancestry = panel$ancestry, cohort = cohort)
  }

  # Entry: summary statistics files, or a prepared bundle.
  has_bundle <- !is.null(raw$bundle)
  has_traits <- !is.null(raw$traits)
  if (has_bundle && has_traits) {
    problems$add("bundle", "give either `traits` (summary statistics files) or `bundle` (prepared matrices), not both.")
  }
  if (!has_bundle && !has_traits) {
    problems$add("traits", "give `traits` (summary statistics files) or `bundle` (prepared matrices).")
  }
  if (has_bundle) {
    if (!is_string(raw$bundle)) problems$add("bundle", "must be the path of one bundle file.")
    for (name in c("selection", "variants")) {
      if (!is.null(raw[[name]])) {
        problems$add(name, "does not apply to a run that starts from a bundle; remove it.")
      }
    }
    out$bundle <- raw$bundle
  } else if (has_traits) {
    out$traits <- resolve_traits(raw$traits, problems)
    out$selection <- resolve_section(raw$selection, defaults$selection, "selection", problems)
    out$variants <- resolve_section(raw$variants, defaults$variants, "variants", problems)
    s <- out$selection
    check_number(s$min_neff, "selection.min_neff", problems, lower = 0)
    check_number(s$min_hm3_snps, "selection.min_hm3_snps", problems, lower = 1, whole = TRUE)
    check_number(s$duplicate_rg, "selection.duplicate_rg", problems, lower = 0, upper = 1, lower_open = TRUE)
    check_number(s$flag_h2_z, "selection.flag_h2_z", problems, lower = 0)
    check_number(s$flag_rg, "selection.flag_rg", problems, lower = 0, upper = 1, lower_open = TRUE)
    check_number(s$min_traits, "selection.min_traits", problems, lower = 2, whole = TRUE)
    if (is_number(s$flag_rg) && is_number(s$duplicate_rg) && s$flag_rg > s$duplicate_rg) {
      problems$add("selection.flag_rg", "must not exceed selection.duplicate_rg.")
    }
    v <- out$variants
    check_number(v$min_p, "variants.min_p", problems, lower = 0, upper = 1, lower_open = TRUE)
    check_number(v$clump_r2, "variants.clump_r2", problems, lower = 0, upper = 1, lower_open = TRUE)
    check_number(v$clump_kb, "variants.clump_kb", problems, lower = 0, lower_open = TRUE)
    check_number(v$min_variants, "variants.min_variants", problems, lower = 2, whole = TRUE)
    out$selection <- real_fields(out$selection, c("min_neff", "duplicate_rg", "flag_h2_z", "flag_rg"))
    out$selection <- integer_fields(out$selection, c("min_hm3_snps", "min_traits"))
    out$variants <- real_fields(out$variants, c("min_p", "clump_r2", "clump_kb"))
    out$variants <- integer_fields(out$variants, "min_variants")
  }

  # checks of the matrices (stage 6); they apply to a bundle from either entry
  checks <- resolve_section(raw$checks, defaults$checks, "checks", problems)
  # A ratio of 1 or less would question half of every trait.
  check_number(checks$se_ratio, "checks.se_ratio", problems, lower = 1, lower_open = TRUE)
  out$checks <- real_fields(checks, "se_ratio")

  # graph
  graph <- resolve_section(raw$graph, defaults$graph, "graph", problems)
  check_choice(graph$type, GRAPH_TYPES, "graph.type", problems)
  check_number(graph$k, "graph.k", problems, lower = 1, whole = TRUE)
  if (isTRUE(graph$type %in% GRAPH_FILE_TYPES)) {
    if (!is_string(graph$file)) {
      problems$add("graph.file", paste0("is required when graph.type is ", graph$type, "."))
    }
  } else if (!is.null(graph$file)) {
    problems$add("graph.file", paste0("is only read when graph.type is annotation or custom; ",
                                      "remove it or set the type."))
  }
  out$graph <- integer_fields(graph, "k")

  # fit
  fit <- resolve_section(raw$fit, defaults$fit, "fit", problems)
  if (!is_string(fit$flare_version) ||
      !grepl("^[0-9]+(\\.[0-9]+){1,3}$", fit$flare_version)) {
    problems$add("fit.flare_version", "must be a version such as \"4.0.0\" (quote it).")
  } else if (utils::compareVersion(fit$flare_version, FLARE_MIN_VERSION) < 0) {
    # The fit stage hands flare_fit() the extra_variance argument, and the
    # screen judges the factors against the noise the fit returns with it.
    # Both came with 4.0.0.
    problems$add("fit.flare_version", paste0(
      "this version of the pipeline fits with FLARE ", FLARE_MIN_VERSION, " or later. For the noise model and ",
      "penalties of 3.3.2, name FLARE ", FLARE_MIN_VERSION, " or later here and set fit.extra_variance: false, ",
      "fit.alpha: 0.1 and fit.lambda: 10."))
  }
  if (identical(fit$K, "auto")) {
    # the count from the package's parallel analysis
  } else if (is_whole(fit$K) && fit$K >= 1) {
    fit$K <- as.integer(fit$K)
  } else {
    problems$add("fit.K", "must be auto or a whole number of at least 1.")
  }
  check_number(fit$alpha, "fit.alpha", problems, lower = 0)
  check_number(fit$lambda, "fit.lambda", problems, lower = 0)
  # Every fit of this pipeline is guided by a graph. A graph penalty of zero
  # would be a fit without one under another name.
  check_number(fit$gamma, "fit.gamma", problems, lower = 0, lower_open = TRUE)
  # The extra variance is estimated by the package or left out. A vector of
  # supplied variances, which flare_fit() also takes, is not offered here.
  if (!is.logical(fit$extra_variance) || length(fit$extra_variance) != 1L || is.na(fit$extra_variance)) {
    problems$add("fit.extra_variance", "must be true or false.")
  }
  out$fit <- real_fields(fit, c("alpha", "lambda", "gamma"))

  # validation
  validation <- resolve_section(raw$validation, defaults$validation, "validation", problems)
  sets <- unlist(validation$gene_sets)
  if (!is.character(sets) || !length(sets) || anyNA(sets) ||
      any(!sets %in% GENE_SET_COLLECTIONS) || anyDuplicated(sets)) {
    problems$add("validation.gene_sets", paste0(
      "must list one or more of ", paste(GENE_SET_COLLECTIONS, collapse = ", "), "."))
  }
  validation$gene_sets <- as.list(sets)
  check_number(validation$screen_level, "validation.screen_level", problems,
               lower = 0, upper = 1, lower_open = TRUE, upper_open = TRUE)
  check_number(validation$top_loci, "validation.top_loci", problems, lower = 1, whole = TRUE)
  check_number(validation$max_q, "validation.max_q", problems, lower = 0, upper = 1,
               lower_open = TRUE)
  out$validation <- integer_fields(real_fields(validation, c("screen_level", "max_q")), "top_loci")

  # answers
  answers <- raw$answers %||% structure(list(), names = character())
  if (!is.list(answers) || (length(answers) && is.null(names(answers)))) {
    problems$add("answers", "must be a mapping from question codes to answers.")
    answers <- structure(list(), names = character())
  }
  out$answers <- answers

  list(spec = out, problems = problems$get())
}

integer_fields <- function(section, fields) {
  for (name in fields) {
    if (is_whole(section[[name]])) section[[name]] <- as.integer(section[[name]])
  }
  section
}

# YAML reads `gamma: 5` as an integer and `gamma: 5.0` as a real number. The
# two must give the same specification, so thresholds are stored as real
# numbers.
real_fields <- function(section, fields) {
  for (name in fields) {
    if (is_number(section[[name]])) section[[name]] <- as.numeric(section[[name]])
  }
  section
}

# One section of thresholds: unknown fields are errors, missing ones take the
# default, and the result is in the order of the defaults.
resolve_section <- function(given, defaults, path, problems) {
  given <- given %||% list()
  if (!check_unknown(given, names(defaults), path, problems)) return(defaults)
  out <- defaults
  for (name in intersect(names(given), names(defaults))) out[name] <- list(given[[name]])
  out
}

resolve_traits <- function(traits, problems) {
  if (!is.list(traits) || !length(traits) || !is.null(names(traits))) {
    problems$add("traits", "must be a list with one entry per candidate trait.")
    return(list())
  }
  fields <- c("id", "name", "file", "type", "n", "n_cases", "n_controls", "build",
              "columns", "include", "min_info")
  ids <- character()
  out <- vector("list", length(traits))
  for (i in seq_along(traits)) {
    path <- paste0("traits[", i, "]")
    t <- traits[[i]]
    if (!check_unknown(t, fields, path, problems)) next
    if (!is_string(t$id) || !grepl(NAME_PATTERN, t$id)) {
      problems$add(paste0(path, ".id"), "is required: letters, digits, dot, dash and underscore.")
    } else {
      path <- paste0("traits[", t$id, "]")
      if (t$id %in% ids) problems$add(paste0(path, ".id"), "is used by more than one trait.")
      ids <- c(ids, t$id)
    }
    if (!is_string(t$file)) problems$add(paste0(path, ".file"), "is required.")
    check_choice(t$type, TRAIT_TYPES, paste0(path, ".type"), problems)
    for (name in c("n", "n_cases", "n_controls")) {
      if (!is.null(t[[name]])) check_number(t[[name]], paste0(path, ".", name), problems, lower = 0)
    }
    build <- t$build %||% "auto"
    check_choice(build, TRAIT_BUILDS, paste0(path, ".build"), problems)
    include <- t$include %||% "auto"
    check_choice(include, TRAIT_INCLUDE, paste0(path, ".include"), problems)
    # Imputation quality above which a variant is kept. 0.9 unless the study
    # released its results at another cut-off and the user says so.
    min_info <- t$min_info %||% 0.9
    check_number(min_info, paste0(path, ".min_info"), problems, lower = 0, upper = 1)
    columns <- t$columns %||% "auto"
    if (!identical(columns, "auto")) {
      if (check_unknown(columns, TRAIT_COLUMNS, paste0(path, ".columns"), problems)) {
        for (name in names(columns)) {
          if (!is_string(columns[[name]])) {
            problems$add(paste0(path, ".columns.", name), "must be the name of a column of the file.")
          }
        }
      }
    }
    out[[i]] <- list(id = t$id, name = t$name %||% t$id, file = t$file, type = t$type,
                     # [[ ]]: `t$n` would pick up `name` when a trait has a name and no n
                     n = t[["n"]], n_cases = t$n_cases, n_controls = t$n_controls,
                     build = build, columns = columns, include = include,
                     min_info = if (is_number(min_info)) as.numeric(min_info) else 0.9)
  }
  out
}

# Reading a file -----------------------------------------------------------------

# Returns list(spec, problems, file, dir). A file that cannot be read or
# parsed is reported as a problem of the specification, not as a crash.
load_spec <- function(path) {
  if (!file.exists(path) || dir.exists(path)) {
    return(list(spec = NULL, problems = paste0("(file): no such file: ", path),
                file = path, dir = dirname(path)))
  }
  file <- normalizePath(path)
  raw <- tryCatch(read_yaml_file(file), error = function(e) e)
  if (inherits(raw, "error")) {
    return(list(spec = NULL, problems = paste0("(file): not valid YAML: ", conditionMessage(raw)),
                file = file, dir = dirname(file)))
  }
  resolved <- resolve_spec(raw)
  list(spec = resolved$spec, problems = resolved$problems, file = file,
       dir = dirname(file))
}

# Files named by the specification that must exist before a run.
spec_files <- function(spec, dir) {
  files <- list()
  if (!is.null(spec$bundle)) files$bundle <- resolve_path(spec$bundle, dir)
  for (t in spec$traits) {
    if (is_string(t$file)) files[[paste0("traits[", t$id, "].file")]] <- resolve_path(t$file, dir)
  }
  if (isTRUE(spec$graph$type %in% GRAPH_FILE_TYPES) && is_string(spec$graph$file)) {
    files[["graph.file"]] <- resolve_path(spec$graph$file, dir)
  }
  files
}

missing_files <- function(spec, dir) {
  files <- spec_files(spec, dir)
  absent <- !vapply(files, function(f) file.exists(f) && !dir.exists(f), logical(1L))
  if (!any(absent)) return(character())
  paste0(names(files)[absent], ": file not found: ", unlist(files[absent]))
}

spec_entry <- function(spec) if (!is.null(spec$bundle)) "bundle" else "files"

# The filled specification as text. This text is what the report stores and
# what the checksum of the run specification is taken from.
spec_text <- function(spec) to_yaml(spec)

# Fields that differ from the defaults, for the report ("changes to the
# thresholds are recorded").
spec_changes <- function(spec) {
  defaults <- spec_defaults()
  changes <- list()
  for (section in names(defaults)) {
    if (is.null(spec[[section]])) next
    for (name in names(defaults[[section]])) {
      given <- spec[[section]][[name]]
      default <- defaults[[section]][[name]]
      same <- isTRUE(all.equal(unlist(given), unlist(default), check.attributes = FALSE)) ||
        (is.null(given) && is.null(default))
      if (!same) {
        changes[[paste0(section, ".", name)]] <- list(value = given, default = default)
      }
    }
  }
  changes
}
