# Stage 8, fit: FLARE::flare_fit() with the graph of stage 7.
#
# There is no way to fit without a graph here: the stage needs the output of
# the graph stage and stops if that graph has no edge.
#
# The noise of the fit. Since FLARE 4.0.0 the package adds an extra variance
# per trait to the sampling noise, for effects of a variant on one trait
# alone, and estimates it before the fit (fit.extra_variance: true, the
# default). What it found is written to extra_variance.tsv: per trait the
# extra variance on the scale of squared Z-scores and the number its standard
# errors were multiplied by. When the number of factors is close to the
# number of traits the package cannot tell the extra variance from the shared
# factors and fits with the sampling noise alone; the stage says so.
#
# A fit that does not converge is not a result. flare_fit() raises a
# condition of class flare_nonconvergence in that case; the stage then keeps
# the convergence record and the trace of the objective for diagnosis, writes
# no fit, and fails. The driver turns that into exit code 3 and a diagnostics
# bundle in place of a report.
#
# The factor screen is not run here. It belongs to the validation stage, so
# that changing its level does not refit the model. The simulated noise
# reference that both the default number of factors and the screen compare
# against is drawn once here, with the seed of the run, and handed on.

fit_stage <- function() {
  list(
    name = "fit",
    available = function(spec) TRUE,
    questions = character(),
    params = function(spec) {
      list(flare_version = spec$fit$flare_version, K = spec$fit$K, alpha = spec$fit$alpha,
           lambda = spec$fit$lambda, gamma = spec$fit$gamma,
           extra_variance = spec$fit$extra_variance, seed = spec$run$seed,
           # the level enters the fit only through the default number of factors
           rank_level = if (identical(spec$fit$K, "auto")) spec$validation$screen_level else NULL)
    },
    inputs = function(ctx) {
      list(bundle = ctx$upstream("bundle", "bundle.rds"),
           graph = ctx$upstream("graph", "graph.rds"))
    },
    output_base = function(ctx) ctx$dir,
    run = run_fit_stage
  )
}

convergence_table <- function(fit) {
  stages <- fit$convergence$stages
  data.frame(
    stage = as.integer(stages$stage), converged = as.logical(stages$converged),
    reason = as.character(stages$reason), sweeps = as.integer(stages$sweeps),
    objective = as.numeric(stages$objective), u_steps = as.integer(stages$u_steps),
    u_stop = as.character(stages$u_stop), u_residual = as.numeric(stages$u_residual),
    stringsAsFactors = FALSE
  )
}

convergence_summary <- function(fit) {
  record <- fit$convergence
  list(converged = isTRUE(record$converged), certified = record$certified,
       u_solver = record$u_solver, kkt_tol = record$kkt_tol,
       problems = I(as.character(record$problems)), notes = I(as.character(record$notes)))
}

# The noise a fit was made with: the standard errors of the bundle multiplied
# by the fit's factor per trait, and the correlation matrix that goes with
# them. The screen has to judge the factors against this noise, as the
# package does when it runs the screen itself.
fit_noise <- function(fit, SE) {
  noise <- fit[["extra_variance"]]
  if (is.null(noise) || is.null(noise[["se_factor"]]) || is.null(noise[["C"]])) {
    stage_failure("fit_without_noise_model", paste0(
      "The fit does not say which noise it was made with (no extra_variance element). ",
      "Fits of FLARE ", FLARE_MIN_VERSION, " or later carry it."))
  }
  factor <- as.numeric(noise[["se_factor"]][colnames(SE)])
  if (anyNA(factor) || any(factor < 1)) {
    stage_failure("fit_without_noise_model", "The multipliers of the standard errors in the fit do not match the traits of the bundle.")
  }
  list(SE = if (all(factor == 1)) SE else sweep(SE, 2L, factor, "*"), C = noise[["C"]])
}

extra_variance_table <- function(fit) {
  noise <- fit[["extra_variance"]]
  traits <- rownames(fit$V)
  data.frame(trait = traits, extra_variance = as.numeric(noise[["d"]][traits]),
             se_factor = as.numeric(noise[["se_factor"]][traits]), stringsAsFactors = FALSE)
}

run_fit_stage <- function(ctx) {
  spec <- ctx$spec
  installed <- as.character(utils::packageVersion("FLARE"))
  if (!identical(installed, spec$fit$flare_version)) {
    stage_failure("flare_version", paste0(
      "The run specification asks for FLARE ", spec$fit$flare_version,
      " but this environment has FLARE ", installed, "."))
  }
  bundle <- readRDS(ctx$from("bundle", "bundle.rds"))
  graph <- readRDS(ctx$from("graph", "graph.rds"))
  if (is.null(graph) || Matrix::nnzero(graph) == 0) {
    stage_failure("graph_required", "The fit needs a graph with at least one edge.")
  }
  N <- nrow(bundle[["B"]])
  M <- ncol(bundle[["B"]])
  K <- if (identical(spec$fit$K, "auto")) NULL else as.integer(spec$fit$K)
  if (!is.null(K) && K > min(N, M)) {
    stage_failure("K_out_of_range", paste0(
      "fit.K = ", K, " exceeds what a panel of ", N, " variants and ", M,
      " traits allows (", min(N, M), ")."))
  }

  noise_reference <- FLARE::flare_noise_reference(N, M, seed = spec$run$seed)
  saveRDS(noise_reference, file.path(ctx$dir, "noise_reference.rds"))

  outcome <- tryCatch(
    FLARE::flare_fit(
      bundle[["B"]], bundle[["SE"]], bundle[["C"]], C_se = bundle[["C_se"]], sample_sd = bundle[["sample_sd"]],
      graph = graph, K = K, alpha = spec$fit$alpha, lambda = spec$fit$lambda,
      gamma = spec$fit$gamma, extra_variance = spec$fit$extra_variance,
      mask = bundle[["mask"]], screen = FALSE,
      screen_level = spec$validation$screen_level, noise_reference = noise_reference,
      control = FLARE::flare_control(), verbose = TRUE
    ),
    flare_nonconvergence = function(e) e
  )

  if (inherits(outcome, "flare_nonconvergence")) {
    attempted <- outcome$fit
    write_tsv(convergence_table(attempted), file.path(ctx$dir, "convergence.tsv"))
    write_json(convergence_summary(attempted), file.path(ctx$dir, "convergence.json"))
    write_tsv(as.data.frame(attempted$trace), file.path(ctx$dir, "trace.tsv"))
    stage_failure("fit_not_converged", paste0(
      "FLARE did not converge: ", paste(attempted$convergence$problems, collapse = "; "),
      ". No factors are reported."),
      data = list(problems = attempted$convergence$problems, K = attempted$K),
      diagnostics = c("convergence.tsv", "convergence.json", "trace.tsv"))
  }

  fit <- outcome
  if (!isTRUE(fit$converged) || !isTRUE(fit$has_graph)) {
    # flare_fit() raises on non-convergence by default; this guards against a
    # change of that default.
    stage_failure("fit_not_converged", "The fit is not marked as converged with a graph.")
  }
  noise <- fit_noise(fit, bundle[["SE"]])   # stops here if the fit carries no noise model
  saveRDS(fit, file.path(ctx$dir, "fit.rds"))
  write_tsv(convergence_table(fit), file.path(ctx$dir, "convergence.tsv"))
  write_json(convergence_summary(fit), file.path(ctx$dir, "convergence.json"))
  extra <- extra_variance_table(fit)
  write_tsv(extra, file.path(ctx$dir, "extra_variance.tsv"))
  widened <- sum(extra$se_factor > 1)

  summary <- list(
    K = fit$K,
    K_source = if (is.null(K)) "auto" else "fixed",
    rank = if (is.null(fit$rank)) NULL else list(
      threshold = fit$rank$threshold, level = fit$rank$level,
      above_threshold = sum(fit$rank$singular_values_sq > fit$rank$threshold)),
    penalties_base = as.list(fit$penalties_base),
    penalties_used = as.list(fit$penalties),
    penalty_normalization = fit$penalty_normalization,
    # source: "estimated", "not identified" (too many factors for the number
    # of traits; sampling noise alone) or "none" (switched off)
    extra_variance = list(
      asked = isTRUE(spec$fit$extra_variance), source = fit$extra_variance[["source"]],
      traits_widened = widened, se_factor_median = stats::median(extra$se_factor),
      se_factor_max = max(extra$se_factor)),
    scale = fit$scale, b_ref = fit$b_ref, unit_source = fit$unit_source,
    units = as.list(fit$unit),
    graph = list(in_graph = fit$graph_info$in_graph, without_edges = fit$graph_info$without_edges,
                 edges = fit$graph_info$edges, without_edges_rule = fit$graph_info$isolated),
    flare_version = installed
  )
  write_json(summary, file.path(ctx$dir, "fit_summary.json"))
  stages <- fit$convergence$stages
  ctx$note("info", "fit_converged", paste0(
    "FLARE converged with K = ", fit$K, " (", summary$K_source, "); stage 2 ended after ",
    stages$sweeps[[2L]], " sweeps with optimality residual ",
    signif(stages$u_residual[[2L]], 3), "."),
    list(K = fit$K, sweeps = stages$sweeps[[2L]], u_residual = stages$u_residual[[2L]]))
  noise_source <- summary$extra_variance$source
  if (identical(noise_source, "not identified")) {
    ctx$note("warning", "extra_variance_not_identified", paste0(
      "The extra variance per trait could not be estimated: ", fit$K, " factors on ", nrow(extra),
      " traits leave nothing to tell it from the shared factors. The fit uses the sampling noise alone, ",
      "so an effect of a variant on a single trait can pull a factor towards that trait."),
      list(K = fit$K, traits = nrow(extra)))
  } else if (identical(noise_source, "none")) {
    ctx$note("info", "extra_variance_off", paste0(
      "The fit uses the sampling noise alone (fit.extra_variance: false in the run specification)."))
  } else if (widened == 0L) {
    ctx$note("info", "extra_variance_estimated", paste0(
      "Extra variance per trait: none of the ", nrow(extra), " traits needed any; the fit uses the ",
      "standard errors as they are."), list(traits_widened = 0L, se_factor_max = 1))
  } else {
    widest <- extra$trait[[which.max(extra$se_factor)]]
    ctx$note("info", "extra_variance_estimated", paste0(
      "Extra variance per trait: the standard errors of ", widened, " of ", nrow(extra),
      " traits were multiplied by more than 1 (largest factor ", signif(max(extra$se_factor), 3),
      ", trait ", widest, ")."),
      list(traits_widened = widened, se_factor_max = max(extra$se_factor), trait = widest))
  }
  list(outputs = list(fit = "fit.rds", noise_reference = "noise_reference.rds",
                      convergence = "convergence.tsv", convergence_summary = "convergence.json",
                      extra_variance = "extra_variance.tsv", summary = "fit_summary.json"),
       data = list(K = fit$K, K_source = summary$K_source, converged = TRUE,
                   certified = fit$convergence$certified, extra_variance = noise_source))
}
