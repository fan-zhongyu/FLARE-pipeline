# Helpers shared by the unit tests.

quiet <- function(expr) {
  out <- NULL
  utils::capture.output(out <- force(expr))
  out
}

new_dir <- function() {
  dir <- tempfile("flare-run-test-")
  dir.create(dir, recursive = TRUE)
  normalizePath(dir)
}

write_lines <- function(lines, path) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(lines, con, sep = "\n")
  invisible(path)
}

# A run specification that starts from a bundle. `more` are extra lines.
bundle_spec <- function(dir, bundle = "bundle.rds", name = "unit", more = character()) {
  write_lines(c(
    "run:", paste0("  name: ", name),
    "panel:", "  ancestry: EUR",
    paste0("bundle: ", bundle),
    more
  ), file.path(dir, "spec.yaml"))
}

benchmark_file <- function(...) file.path(PIPELINE_HOME, "tests", "benchmark", ...)
reference_root <- function() file.path(PIPELINE_HOME, "tests", "reference")

# Stand-in stages for testing the framework and the driver. Each writes one
# small text file that depends on its parameters and on the files it reads,
# so that a change travels downstream the way it does between real stages.
# `counter` counts how often each stage really ran.
standin_stages <- function(counter) {
  make <- function(name, params, reads, before = NULL, questions = character(),
                   base = function(ctx) ctx$dir, file = "out.txt") {
    list(
      name = name,
      available = function(spec) TRUE,
      questions = questions,
      params = params,
      inputs = function(ctx) {
        lapply(stats::setNames(reads, reads), function(s) ctx$upstream(s, "out.txt"))
      },
      output_base = base,
      run = function(ctx) {
        counter[[name]] <- (counter[[name]] %||% 0L) + 1L
        if (!is.null(before)) before(ctx)
        upstream <- unlist(lapply(reads, function(s) readLines(ctx$from(s, "out.txt"))))
        text <- c(name, canonical_json(params(ctx$spec)), upstream)
        write_lines(text, file.path(ctx$dir, "out.txt"))
        outputs <- list(out = "out.txt")
        if (identical(name, "report")) {
          ensure_dir(file.path(ctx$workdir, "report"))
          write_lines(text, file.path(ctx$workdir, "report", "manifest.json"))
        }
        list(outputs = outputs, data = if (identical(name, "fit")) list(K = 2L, converged = TRUE) else list())
      }
    )
  }
  list(
    bundle = make("bundle", function(spec) list(entry = "bundle"), character()),
    graph = make("graph", function(spec) list(k = spec$graph$k), "bundle"),
    fit = make("fit", function(spec) list(K = spec$fit$K, alpha = spec$fit$alpha), "graph",
               questions = "demo_question",
               before = function(ctx) {
                 # alpha = 99 stands for a fit that does not converge;
                 # lambda = 99 for a stage that has to ask first.
                 if (identical(ctx$spec$fit$alpha, 99)) {
                   write_lines("stage\tconverged\n2\tFALSE", file.path(ctx$dir, "convergence.tsv"))
                   stage_failure("fit_not_converged", "stand-in: did not converge",
                                 diagnostics = "convergence.tsv")
                 }
                 if (identical(ctx$spec$fit$lambda, 99) &&
                     is.null(spec_answer(ctx$spec, "demo_question"))) {
                   stage_question(question_record("demo_question", "Go on?", c("yes", "no")))
                 }
               }),
    validate = make("validate", function(spec) list(max_q = spec$validation$max_q), "fit"),
    report = make("report", function(spec) list(), "validate")
  )
}

run_standin <- function(spec_file, counter, ...) {
  stages <- standin_stages(counter)
  quiet(run_command(spec_file, home = PIPELINE_HOME, stages = stages,
                    runner = run_stage_inprocess(stages), check_flare = FALSE, ...))
}

have_flare <- function() requireNamespace("FLARE", quietly = TRUE)

# What a stage hands to flare_fit(), as the list standin_fit() takes.
fit_call <- function(B, SE, C, ...) {
  more <- list(...)
  list(B = B, SE = SE, C = C, C_se = more$C_se, sample_sd = more$sample_sd,
       extra_variance = more$extra_variance)
}

# The extra_variance element of a fit, as flare_fit() of 4.0.0 returns it.
# `asked` is the argument of the same name: TRUE has the package estimate the
# extra variance (the real flare_extra_variance(), which is cheap), FALSE or
# nothing leaves the sampling noise alone, a vector is taken as the variances.
standin_noise <- function(asked, B, SE, C, K) {
  traits <- colnames(B)
  from_d <- function(d) {
    d <- stats::setNames(as.numeric(d), traits)
    if (all(d == 0)) return(list(d = d, se_factor = stats::setNames(rep(1, length(d)), traits), C = C))
    total <- C + diag(d, length(d))
    s <- sqrt(diag(total))
    r <- sqrt(diag(C))
    list(d = d, se_factor = stats::setNames(s / r, traits), C = (total * outer(r, r)) / outer(s, s))
  }
  if (is.numeric(asked)) return(c(from_d(asked), list(identified = NA, source = "supplied")))
  if (!isTRUE(asked)) return(c(from_d(numeric(length(traits))), list(identified = NA, source = "none")))
  found <- FLARE::flare_extra_variance(B, SE, C, K)
  found$source <- if (isTRUE(found$identified)) "estimated" else "not identified"
  found
}

# An object shaped like the result of FLARE::flare_fit(), built from the
# planted factors of benchmark case B1 instead of from a fit.
standin_fit <- function(bundle, truth) {
  traits <- colnames(bundle$B)
  covariance <- FLARE::flare_covariance(bundle$C, bundle$C_se, bundle$sample_sd,
                                        traits = traits, verbose = FALSE)
  K <- ncol(truth$V)
  noise <- standin_noise(bundle$extra_variance, bundle$B, bundle$SE, covariance$C, K)
  stages <- data.frame(
    stage = 1:2, converged = c(TRUE, TRUE), reason = c("converged", "fixed_point"),
    sweeps = c(40L, 12L), objective = c(1234.56789, 1200.12345), u_steps = c(0L, 35L),
    u_stop = c("converged", "converged"), u_residual = c(1.5e-14, 3.2e-7),
    stringsAsFactors = FALSE)
  structure(list(
    U = truth$U, V = truth$V, keep = seq_len(K), screen = NULL, K = K, rank = NULL,
    converged = TRUE,
    convergence = list(converged = TRUE, certified = TRUE, stages = stages,
                       problems = character(), notes = character(),
                       u_solver = "rowstep", kkt_tol = 1e-4),
    covariance = covariance, extra_variance = noise,
    # the unit of a trait comes from the standard errors the fit used
    unit = stats::setNames(apply(bundle$SE, 2L, stats::median) * noise$se_factor / 0.00484, traits),
    scale = "reference", b_ref = 0.00484, unit_source = "reference",
    penalties = c(alpha = 6.25, lambda = 18.75, gamma = 31.25),
    penalty_normalization = "fixed_prior",
    penalties_base = c(alpha = 1, lambda = 3, gamma = 5),
    control = FLARE::flare_control(),
    has_graph = TRUE,
    graph_info = list(in_graph = 960L, without_edges = 40L, edges = 3000, isolated = "ridge"),
    trace = data.frame(stage = c(1L, 2L), cycle = c(1L, 1L), objective = c(1300, 1200.12345),
                       status = c("converged", "fixed_point"), u_steps = c(0L, 35L),
                       u_residual = c(1.5e-14, 3.2e-7), stringsAsFactors = FALSE)
  ), class = "flare_fit")
}

# The same object marked as a fit that did not converge, wrapped in the
# condition flare_fit() raises for it.
standin_nonconvergence <- function(fit) {
  fit$converged <- FALSE
  fit$convergence$converged <- FALSE
  fit$convergence$stages$converged[[2L]] <- FALSE
  fit$convergence$stages$reason[[2L]] <- "line_search_stalled"
  fit$convergence$problems <- "stage 2 stopped after 3 sweeps (line_search_stalled)"
  structure(class = c("flare_nonconvergence", "error", "condition"),
            list(message = "FLARE did not converge", call = NULL, fit = fit))
}

# A HapMap3-like reference table of made-up variants, for the tests of the
# stages that start from summary statistics files.
make_hm3 <- function(n = 3000L) {
  set.seed(11)
  a1 <- sample(c("A", "C", "G", "T"), n, replace = TRUE)
  other <- list(A = c("C", "G"), C = c("A", "T"), G = c("A", "T"), T = c("C", "G"))   # never the complement
  a2 <- vapply(a1, function(a) sample(other[[a]], 1L), "")
  pos37 <- sort(sample(1e6:4e7, n))
  hm3 <- data.frame(variant = paste0("rs", 100000L + seq_len(n)), chr = sample(1:22, n, replace = TRUE),
                    pos_grch37 = pos37, pos_grch38 = pos37 + sample(2000:90000, n, replace = TRUE),
                    a1 = unname(a1), a2 = unname(a2), freq = round(stats::runif(n, 0.05, 0.95), 4),
                    stringsAsFactors = FALSE)
  hm3$chr[hm3$pos_grch37 >= 25e6 & hm3$pos_grch37 <= 34e6 & hm3$chr == 6] <- 7L   # nothing in the MHC by chance
  hm3
}

# The generators below write the files of a run that starts from summary
# statistics. They are here, and not in the test files that use them most,
# because tests/agent/make_fixtures.R builds its sessions with them as well.

# Summary statistics for the reference variants. `truth` is the effect of
# the reference's a1; in the file every other variant reports the effect of
# a2, and every fifth is written on the other strand.
make_sumstats <- function(hm3, path, build = "GRCh37", swap_labels = FALSE, frequency = hm3$freq, binary = FALSE,
                          layout = c("plain", "bolt", "saige", "odd"), with_frequency = TRUE, comments = character()) {
  layout <- match.arg(layout)
  set.seed(23)
  n <- nrow(hm3)
  truth <- round(stats::rnorm(n, 0, 0.02), 5)
  flip <- seq_len(n) %% 2L == 0L
  strand <- seq_len(n) %% 5L == 0L
  ea <- ifelse(flip, hm3$a2, hm3$a1)
  oa <- ifelse(flip, hm3$a1, hm3$a2)
  ea[strand] <- complement(ea[strand])
  oa[strand] <- complement(oa[strand])
  beta <- ifelse(flip, -truth, truth)
  se <- rep(0.005, n)
  table <- data.frame(
    rsid = hm3$variant, chromosome = hm3$chr,
    base_pair_location = if (build == "GRCh38") hm3$pos_grch38 else hm3$pos_grch37,
    effect_allele = if (swap_labels) oa else ea, other_allele = if (swap_labels) ea else oa,
    beta = beta, standard_error = se, p_value = signif(2 * stats::pnorm(-abs(beta / se)), 6),
    effect_allele_frequency = round(ifelse(flip, 1 - frequency, frequency), 4),
    info = 0.98, n = 50000L, stringsAsFactors = FALSE)
  # rows the filters must remove, and one variant the reference does not know
  table$standard_error[1] <- 0
  table$effect_allele_frequency[2] <- 0.001
  table$info[3] <- 0.5
  table$effect_allele[4] <- "I"
  table <- rbind(table, transform(table[5, ], rsid = "rs555", base_pair_location = 99))
  if (!with_frequency) table$effect_allele_frequency <- NULL
  if (layout == "bolt") {
    names(table) <- c("SNP", "CHR", "BP", "ALLELE1", "ALLELE0", "BETA", "SE", "P_BOLT_LMM_INF", "A1FREQ", "INFO", "N")
    table$P_LINREG <- table$P_BOLT_LMM_INF
    table$N <- NULL
  } else if (layout == "saige") {
    names(table) <- c("SNPID", "CHR", "POS", "Allele2", "Allele1", "BETA", "SE", "p.value", "AF_Allele2", "imputationInfo", "N")
    table$Is.SPA.converge <- 1L
    table$Is.SPA.converge[6] <- 0L
  } else if (layout == "odd") {
    names(table)[names(table) %in% c("beta", "standard_error")] <- c("EFFECT", "STDERR")
    table$BETA <- table$EFFECT
  }
  con <- if (grepl("\\.gz$", path)) gzfile(path, "wb") else file(path, "wb")
  writeLines(c(comments, paste(names(table), collapse = "\t"), do.call(paste, c(table, sep = "\t"))), con, sep = "\n")
  close(con)
  truth
}

# A plain summary statistics file: the effect is that of the reference's a1.
write_panel_file <- function(hm3, z, path, n = 50000L, rows = seq_len(nrow(hm3)), build = "GRCh37") {
  se <- 0.004 + 0.002 * (seq_len(nrow(hm3)) %% 3L)
  beta <- z * se
  table <- data.frame(rsid = hm3$variant, chromosome = hm3$chr,
                      base_pair_location = if (build == "GRCh38") hm3$pos_grch38 else hm3$pos_grch37,
                      effect_allele = hm3$a1, other_allele = hm3$a2,
                      beta = formatC(beta, digits = 17, format = "g"), standard_error = se,
                      p_value = formatC(2 * stats::pnorm(-abs(z)), digits = 17, format = "g"),
                      effect_allele_frequency = hm3$freq, info = 0.99, n = n, stringsAsFactors = FALSE)[rows, ]
  con <- gzfile(path, "wb")
  writeLines(c(paste(names(table), collapse = "\t"), do.call(paste, c(table, sep = "\t"))), con, sep = "\n")
  close(con)
  list(beta = beta, se = se)
}

# A program file that runs one of the stand-ins.
stand_in <- function(dir, name) {
  path <- file.path(dir, name)
  write_lines(c("#!/bin/sh", paste0("exec ", shQuote(file.path(R.home("bin"), "Rscript")), " --vanilla ",
                                    shQuote(file.path(PIPELINE_HOME, "tests", "unit", "stubs", paste0(name, ".R"))), " \"$@\"")), path)
  Sys.chmod(path, "755")
  path
}

with_programs <- function(values, code) {
  old <- Sys.getenv(names(values), unset = NA, names = TRUE)   # named also for a single variable
  on.exit({
    for (name in names(old)) if (is.na(old[[name]])) Sys.unsetenv(name) else do.call(Sys.setenv, as.list(old[name]))
  })
  do.call(Sys.setenv, as.list(values))
  force(code)
}
