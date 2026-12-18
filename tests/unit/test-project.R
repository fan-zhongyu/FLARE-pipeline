# The projection of a new trait: flare-run project and the tool project_trait.
#
# These tests run with the FLARE of the fits loaded, which need not have
# flare_project(). So the projection is always started as a process of its
# own, the way the tool starts it; with the library FLARE_RUN_PROJECT_RLIB
# names, that process has a FLARE that projects. Tests that need one are
# skipped where there is none. Which FLARE will do is asked of the function
# (does it give the new trait an extra variance), never of a version number.
#
# Nothing is fitted. The report projected on is made with the stand-in fit
# of helper.R, whose scores and loadings are the planted factors of benchmark
# case B1, and the "new" trait is a trait of that bundle written out as a
# summary statistics file. Projected back, it has to land on its own factor.

project_library <- function() Sys.getenv("FLARE_RUN_PROJECT_RLIB", "")

# The FLARE flare-run project finds in this environment: its version,
# whether it can project (flare_project() is there and gives the new trait an
# extra variance of its own) and whether it is a build between two releases.
# The command's own projection_flare() is asked, in a process of its own so
# that nothing is loaded into this one, and once for all tests.
projecting_flare <- local({
  found <- NULL
  function() {
    if (!is.null(found)) return(found)
    ask <- paste0(
      "source(", deparse(file.path(PIPELINE_HOME, "R", "load.R")), "); load_pipeline(", deparse(PIPELINE_HOME), "); ",
      "f <- tryCatch(projection_flare(), condition = function(e) NULL); ",
      "cat(if (is.null(f)) \"none\" else paste(f$version, f$projects && f$extra_variance, f$development))")
    said <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", shQuote(ask)),
                                     stdout = TRUE, stderr = FALSE))
    parts <- strsplit(paste(utils::tail(said, 1L), collapse = ""), " ", fixed = TRUE)[[1L]]
    found <<- if (length(parts) == 3L) {
      list(version = parts[[1L]], projects = identical(parts[[2L]], "TRUE"), development = identical(parts[[3L]], "TRUE"))
    } else list(version = NA_character_, projects = FALSE, development = FALSE)
    found
  }
})
have_projection <- function() projecting_flare()$projects

# The extra variance of a trait that is projected, written out here
# independently of the package: what flare_project() reports is held to it
# below, and it is held to the answers the projection page of the site
# records for its cases.
#
# A fit of FLARE 4.0.0 takes the Z-scores of a trait to be
#
#     z_i = (shared factors)_i + s_i + e_i,    s_i ~ (0, d),    e_i ~ (0, 1),
#
# with s_i the effects of variant i on this trait alone. For a trait of the
# panel the fit estimates d from the whole panel before it solves for the
# factors. For a projected trait the scores are there already, which makes
# the estimate simple: the Z-scores are regressed, without a penalty, on the
# scores of the factors that passed the screen, every row divided by the
# standard error of the trait at that variant as in the projection itself.
# Under the model what the regression leaves has variance 1 + d, so
#
#     d = max(0, RSS / (n - r) - 1),
#
# with n the variants of the fit at which the trait has an estimate and r
# the rank of the scores there. d is estimated once, before the projection;
# the jackknife and the permutations of the projection keep it.
#
# U           scores at the variants where the trait has an estimate, one
#             column per factor that passed the screen (all of them, also
#             when the projection is on fewer)
# b, se       estimates and standard errors of the trait at those variants
# fit_source  extra_variance$source of the fit, NULL for a fit that has none
#
# The rule applies whenever the fit was made with the extra variance
# ("estimated", "supplied", "not identified"; in the last case the fit could
# not estimate one for its own traits, the estimate here exists all the
# same). This is the definition the projection page of the site follows, and
# the two are held to the same answers by tests/unit/fixtures.
projection_extra_variance <- function(U, b, se, fit_source = "estimated") {
  without <- function(why) list(d = 0, se_factor = 1, source = why)
  if (is.null(fit_source) || identical(fit_source, "none")) return(without("fit without extra variance"))
  z <- b / se
  A <- as.matrix(U) / se
  A <- A[, colSums(A^2) > 0, drop = FALSE]
  decomposition <- qr(A)
  left <- length(z) - decomposition$rank
  if (left < 1L) return(without("too few variants"))
  rss <- if (decomposition$rank > 0L) sum(qr.resid(decomposition, z)^2) else sum(z^2)
  d <- max(0, rss / left - 1)
  list(d = d, se_factor = sqrt(1 + d), source = "residual")
}

# The rule applied to a trait as the command has it: `b` and `se` are
# named by variant, `U` holds the scores of the fit and `keep` names its
# factors that passed the screen. Only the variants of the fit at which the
# trait has a usable estimate count; how many they were is returned with the
# estimate.
trait_extra_variance <- function(U, keep, b, se, fit_source) {
  usable <- is.finite(b) & is.finite(se) & se > 0
  at <- match(rownames(U), names(b)[usable])
  matched <- which(!is.na(at))
  found <- projection_extra_variance(U[matched, keep, drop = FALSE], b[usable][at[matched]],
                                     se[usable][at[matched]], fit_source)
  c(found, list(variants = length(matched)))
}

# flare-run project as a process of its own. `library` is what
# FLARE_RUN_PROJECT_RLIB is for that process; "" leaves it with the released
# FLARE. No reference package reaches it unless --reference is among the
# arguments.
run_project <- function(..., library = project_library()) {
  log <- tempfile("project-", fileext = ".log")
  code <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(file.path(PIPELINE_HOME, "R", "main.R")), "project", shQuote(c(...))),
    stdout = log, stderr = log,
    env = c(paste0("FLARE_RUN_PROJECT_RLIB=", shQuote(library)), "FLARE_RUN_REFERENCE=")))
  list(code = code, printed = readLines(log, warn = FALSE))
}

# A session whose run b1 has a report: the bundle of B1 with the stand-in
# fit. Made once and used by every test of this file.
project_world <- local({
  world <- NULL
  function() {
    if (!is.null(world)) return(world)
    truth <- readRDS(benchmark_file("data", "B1_truth.rds"))
    testthat::local_mocked_bindings(.package = "FLARE", flare_fit = function(B, SE, C, ...) {
      standin_fit(fit_call(B, SE, C, ...), truth)
    })
    stages <- pipeline_stages()
    session <- open_session(new_dir(), PIPELINE_HOME, reference = reference_root(), stages = stages,
                            runner = run_stage_inprocess(stages))
    file.copy(benchmark_file("data", "B1.rds"), file.path(session$files, "bundle.rds"))
    spec <- paste(c("run:", "  name: b1", "panel:", "  ancestry: EUR", "bundle: files/bundle.rds"), collapse = "\n")
    stopifnot(call_tool(session, "check_inputs", list(spec = spec))$ok,
              call_tool(session, "make_report", list(run = "b1"))$ok)
    report <- file.path(session$dir, "b1.run", "report")
    world <<- list(session = session, report = report, truth = truth,
                   bundle = readRDS(benchmark_file("data", "B1.rds")),
                   panel = read_tsv(file.path(report, "tables", "variants.tsv"), colClasses = "character"))
    world
  }
})

# Trait `j` of the bundle as a summary statistics file. Every third variant
# is written with its alleles the other way round and the effect counted for
# the other allele, and the rows are shuffled, so the reading has work to
# do. `change` alters the table before it is written.
write_project_trait <- function(path, j = 1L, build = "GRCh37", change = identity) {
  world <- project_world()
  panel <- world$panel
  table <- data.frame(SNP = panel$variant, CHR = panel$chr,
                      BP = panel[[if (build == "GRCh37") "pos_grch37" else "pos_grch38"]],
                      A1 = panel$effect_allele, A2 = panel$other_allele,
                      BETA = world$bundle$B[, j], SE = world$bundle$SE[, j], stringsAsFactors = FALSE)
  turned <- seq(3L, nrow(table), by = 3L)
  table[turned, c("A1", "A2")] <- table[turned, c("A2", "A1")]
  table$BETA[turned] <- -table$BETA[turned]
  set.seed(5)
  table <- change(table[sample.int(nrow(table)), ])
  data.table::fwrite(table, path, sep = "\t", quote = FALSE, na = "NA")
  path
}

project_record <- function(out) read_json(file.path(out, "projection.json"))
project_loadings <- function(out) {
  read_tsv(file.path(out, "loadings.tsv"), colClasses = c(factor = "character", label = "character"))
}
message_codes <- function(record) vapply(record$messages, function(m) m$code, "")

# The variants of the fit of project_world() a file can be paired with. The
# simulated panel of B1 draws its alleles at random, so 341 of its 1000
# variants are palindromic (A/T or C/G); those take no part in a projection.
usable_in_world <- function() {
  panel <- project_world()$panel
  !paste0(panel$effect_allele, panel$other_allele) %in% c("AT", "TA", "CG", "GC")
}

test_that("the command checks its arguments before it reads anything", {
  nothing <- run_project()
  expect_identical(nothing$code, EXIT_SPEC)
  expect_match(nothing$printed, "--report <report bundle> and --trait", all = FALSE)
  expect_match(nothing$printed, "flare-run project --report", all = FALSE)
  dir <- new_dir()
  write_lines("SNP\tBETA", file.path(dir, "trait.tsv"))
  wrong <- run_project("--report", file.path(dir, "nowhere"), "--trait", file.path(dir, "trait.tsv"),
                       "--build", "hg19", "--allele-direction", "sideways", "--columns", "weight=W",
                       "--min-info", "2")
  expect_identical(wrong$code, EXIT_SPEC)
  for (text in c("--report: there is no directory", "--build takes", "--allele-direction takes",
                 "--columns takes role=column", "--min-info takes")) {
    expect_match(wrong$printed, text, all = FALSE, fixed = TRUE)
  }
  expect_false(dir.exists(file.path(dir, "trait.tsv.projection")))
})

test_that("with a FLARE that has no flare_project() the projection says so and writes no result", {
  skip_if_not(have_flare())
  skip_if("flare_project" %in% getNamespaceExports("FLARE"), "the FLARE of the fits has flare_project() itself")
  world <- project_world()
  dir <- new_dir()
  file <- write_project_trait(file.path(dir, "trait.tsv"))
  out <- file.path(dir, "out")
  ended <- run_project("--report", world$report, "--trait", file, "--out", out, library = "")
  expect_identical(ended$code, EXIT_FAILED)
  record <- project_record(out)
  expect_identical(record$state, "failed")
  expect_identical(record$failure$code, "projection_unavailable")
  expect_match(record$failure$text, "has no flare_project(). Set FLARE_RUN_PROJECT_RLIB", fixed = TRUE)
  expect_identical(record$software$FLARE, as.character(utils::packageVersion("FLARE")))
  expect_false(record$software$FLARE_development_build)
  expect_identical(list.files(out), "projection.json")

  # the tool gives the same failure back as a return
  file.copy(file, file.path(world$session$files, "trait.tsv"))
  old <- project_library()
  on.exit(Sys.setenv(FLARE_RUN_PROJECT_RLIB = old))
  Sys.setenv(FLARE_RUN_PROJECT_RLIB = "")
  refused <- call_tool(world$session, "project_trait", list(fit = "run/b1", file = "files/trait.tsv"))
  expect_false(refused$ok)
  expect_identical(refused$error$code, "projection_unavailable")
  expect_identical(refused$state, "failed")
})

test_that("a trait of the fit, written as a file, is projected back on its own factor", {
  skip_if_not(have_flare())
  skip_if_not(have_projection(), "no FLARE that projects with an extra variance of the trait in this environment")
  world <- project_world()
  dir <- new_dir()
  file <- write_project_trait(file.path(dir, "trait.tsv"))

  # The file has no allele frequencies and the synthetic reference none
  # either, so the effect allele is asked before anything is computed.
  out <- file.path(dir, "asked")
  asked <- run_project("--report", world$report, "--trait", file, "--out", out)
  expect_identical(asked$code, EXIT_QUESTION)
  record <- project_record(out)
  expect_identical(record$state, "question")
  expect_identical(record$questions[[1]]$code, "allele_direction")
  expect_identical(unlist(record$questions[[1]]$options), c("keep", "swap"))
  expect_identical(record$questions[[1]]$data, list(effect_allele = "A1", other_allele = "A2"))
  expect_match(record$how_to_answer, "--allele-direction", fixed = TRUE)
  expect_identical(list.files(out), "projection.json")

  out <- file.path(dir, "kept")
  kept <- run_project("--report", world$report, "--trait", file, "--out", out, "--allele-direction", "keep")
  expect_identical(kept$code, EXIT_OK)
  expect_setequal(list.files(out), c("projection.json", PROJECTION_TABLES))
  record <- project_record(out)
  expect_identical(record$state, "done")
  expect_identical(record$fit[c("run", "ancestry", "variants", "factors")],
                   list(run = "b1", ancestry = "EUR", variants = 1000L, factors = 3L))
  # of the 1000 variants of the fit the 341 palindromic ones are not used
  usable <- usable_in_world()
  expect_identical(sum(usable), 659L)
  expect_identical(record$fit$variants_usable, 659L)
  expect_identical(record$fit$variants_left_out,
                   list(without_alleles = 0L, palindromic = 341L, named_twice = 0L, position_twice = 0L))
  told <- record$messages[[match("variants_not_used", message_codes(record))]]
  expect_identical(told$level, "info")
  expect_match(told$text, "uses 659 of the 1000 variants of the fit. Left out: 341 palindromic (A/T or C/G).", fixed = TRUE)
  expect_identical(record$fit$manifest_sha256, sha256_file(file.path(world$report, "manifest.json")))
  expect_identical(record$trait[c("file", "sha256", "rows", "paired_by", "build", "allele_direction")],
                   list(file = "trait.tsv", sha256 = sha256_file(file), rows = 1000L, paired_by = "position",
                        build = "GRCh37", allele_direction = "keep"))
  expect_identical(record$trait$counts$alleles_match, 659L)
  expect_identical(record$result$overlap, list(panel = 659L, matched = 659L, share = 1L))
  expect_identical(record$settings[c("min_overlap", "blocks", "blocks_along", "permutations", "similar")],
                   list(min_overlap = 0.8, blocks = 200L, blocks_along = "genome", permutations = 1000L, similar = 10L))

  # the projection names the FLARE it was made with, and says so when that
  # is a build between two releases
  between_releases <- projecting_flare()$development
  expect_identical(record$software$FLARE, projecting_flare()$version)
  expect_identical(record$software$FLARE_development_build, between_releases)
  expect_true(all(c("ancestry_not_checked", "variants_not_used", "shared_samples") %in% message_codes(record)))
  expect_identical("unreleased_flare" %in% message_codes(record), between_releases)
  expect_identical(any(grepl("a development build", kept$printed, fixed = TRUE)), between_releases)
  # The fit of the report widened the standard errors of some of its traits
  # (the extra variance of FLARE 4.0.0, here the package's own estimate on
  # the bundle), so flare_project() gives the new trait an extra variance of
  # its own, and the result says what it was.
  expect_identical(record$fit$extra_variance$source, "estimated")
  expect_gt(record$fit$extra_variance$traits_widened, 0L)
  expect_gt(record$fit$extra_variance$se_factor_max, 1)
  extra <- record$result$extra_variance
  expect_identical(extra[c("source", "variants")], list(source = "residual", variants = 659L))
  expect_gte(extra$d, 0)
  expect_equal(extra$se_factor, sqrt(1 + extra$d), tolerance = 1e-5)
  # trait 1 of the bundle has next to no effects of its own
  expect_lt(extra$d, 0.2)
  said <- record$messages[[match("extra_variance_of_trait", message_codes(record))]]
  expect_identical(said$level, "info")
  expect_match(said$text, "This is the rule of flare_project()", fixed = TRUE)
  expect_false("extra_variance_not_estimated" %in% message_codes(record))

  # what went into the projection is the trait of the bundle at the usable
  # variants, every effect counted for the effect allele of the fit again
  on_panel <- read_tsv(file.path(out, "trait_on_panel.tsv.gz"), colClasses = c(variant = "character"))
  expect_identical(on_panel$variant, rownames(world$bundle$B)[usable])
  expect_lt(max(abs(on_panel$beta - world$bundle$B[usable, 1])), 1e-12)
  expect_lt(max(abs(on_panel$se - world$bundle$SE[usable, 1])), 1e-12)

  # The trait lands on the factor it was planted on, with the planted sign
  # and close to the planted size. The stand-in fit carries the planted
  # factors as they were simulated, not on the scale a fit gives its scores,
  # so the penalty of the fit does not bring the two other loadings to
  # exactly zero here; they stay below 2% of the first. (The test below does
  # the same on a fitted report, where they are zero.)
  planted <- world$truth$V[1, ]
  expect_identical(unname(planted != 0), c(TRUE, FALSE, FALSE))
  loadings <- project_loadings(out)
  expect_identical(loadings$factor, paste0("F", 1:3))
  expect_lt(abs(loadings$loading[[1]] / planted[[1]] - 1), 0.1)
  expect_true(all(abs(loadings$loading[2:3]) < 0.02 * abs(loadings$loading[[1]])))
  expect_gt(loadings$jackknife_se[[1]], 0)
  expect_lt(loadings$jackknife_se[[1]], 0.05 * abs(loadings$loading[[1]]))
  expect_equal(loadings$sign_agreement[[1]], 1)   # a whole number or a real one, as the column was read
  expect_equal(loadings$loading_unit / loadings$loading, rep(1 / record$result$unit, 3), tolerance = 1e-5)
  expect_true(record$result$converged)
  expect_true(record$result$on_factors)
  expect_identical(record$result$permutation[c("count", "reaching_observed")], list(count = 1000L, reaching_observed = 0L))
  expect_gt(record$result$explained, 10 * record$result$permutation$largest)
  similar <- read_tsv(file.path(out, "similar_traits.tsv"))
  expect_identical(nrow(similar), 10L)
  # traits 1 and 2 were planted on the first factor alone, with the same sign
  expect_setequal(similar$trait[1:2], c("trait01", "trait02"))
  expect_setequal(similar$name[1:2], paste("Simulated trait", c("01", "02")))
  expect_true(all(similar$cosine[1:2] > 0.999))
  expect_identical(similar$cosine, sort(similar$cosine, decreasing = TRUE))

  # the same file projected again gives the same files
  again <- file.path(dir, "again")
  expect_identical(run_project("--report", world$report, "--trait", file, "--out", again,
                               "--allele-direction", "keep")$code, EXIT_OK)
  for (name in c("projection.json", PROJECTION_TABLES)) {
    expect_identical(sha256_file(file.path(again, name)), sha256_file(file.path(out, name)), info = name)
  }

  # the allele columns the other way round: the same loading with the other sign
  swapped <- file.path(dir, "swapped")
  expect_identical(run_project("--report", world$report, "--trait", file, "--out", swapped,
                               "--allele-direction", "swap")$code, EXIT_OK)
  expect_equal(project_loadings(swapped)$loading, -loadings$loading, tolerance = 1e-9)

  # positions in the other build are recognised and give the same result
  file38 <- write_project_trait(file.path(dir, "trait38.tsv"), build = "GRCh38")
  out38 <- file.path(dir, "b38")
  expect_identical(run_project("--report", world$report, "--trait", file38, "--out", out38,
                               "--allele-direction", "keep")$code, EXIT_OK)
  expect_identical(project_record(out38)$trait$build, "GRCh38")
  expect_identical(sha256_file(file.path(out38, "loadings.tsv")), sha256_file(file.path(out, "loadings.tsv")))
  # a stated build that the positions contradict ends the projection
  contradicted <- run_project("--report", world$report, "--trait", file, "--out", out38,
                              "--allele-direction", "keep", "--build", "GRCh38")
  expect_identical(contradicted$code, EXIT_FAILED)
  expect_identical(project_record(out38)$failure$code, "build_contradicted")
  expect_identical(list.files(out38), "projection.json")   # the tables of the earlier result are gone
})

test_that("a build between two releases is told from a release", {
  expect_false(is_development_version("4.0.0"))
  expect_false(is_development_version(package_version("5.2.1")))
  expect_true(is_development_version("4.0.0.9000"))
  expect_true(is_development_version("3.3.2.9001"))
  expect_false(is_development_version("4.0.0.1"))
})

test_that("the extra variance of a projected trait is what the factors leave of its Z-scores", {
  # the rule by itself, on made-up numbers
  set.seed(31)
  n <- 600L
  U <- matrix(stats::rnorm(n * 3L), n, 3L, dimnames = list(paste0("v", seq_len(n)), paste0("F", 1:3)))
  se <- 0.005 * exp(stats::rnorm(n, 0, 0.2))
  shared <- drop(U %*% c(0.004, -0.002, 0))
  plain <- shared + se * stats::rnorm(n)
  own <- shared + se * sqrt(1 + 3) * stats::rnorm(n)

  # against a regression written out the long way
  by_hand <- function(b) {
    z <- b / se
    A <- U / se
    left <- z - A %*% solve(crossprod(A), crossprod(A, z))
    sum(left^2) / (n - 3L) - 1
  }
  found <- projection_extra_variance(U, own, se, "estimated")
  expect_identical(names(found), c("d", "se_factor", "source"))
  expect_identical(found$source, "residual")
  expect_equal(found$d, by_hand(own), tolerance = 1e-10)
  expect_equal(found$se_factor, sqrt(1 + found$d), tolerance = 1e-14)
  # the planted extra variance is 3; with 600 variants the estimate is within 1 of it
  expect_gt(found$d, 2)
  expect_lt(found$d, 4)
  # a trait without effects of its own: nothing or next to nothing, never below zero
  quiet <- projection_extra_variance(U, plain, se, "estimated")
  expect_gte(quiet$d, 0)
  expect_lt(quiet$d, 0.2)
  expect_identical(quiet$d, max(0, by_hand(plain)))
  expect_identical(projection_extra_variance(U, se * 0.5 * stats::rnorm(n), se, "estimated")[c("d", "se_factor")],
                   list(d = 0, se_factor = 1))

  # the length of a column of scores does not matter, nor a column of zeros
  rescaled <- U %*% diag(c(100, 0.01, 7))
  expect_equal(projection_extra_variance(rescaled, own, se, "estimated")$d, found$d, tolerance = 1e-9)
  with_empty <- cbind(U, F4 = 0)
  expect_equal(projection_extra_variance(with_empty, own, se, "estimated")$d, found$d, tolerance = 1e-12)

  # how the fit treated extra variance decides whether the rule applies
  for (applies in c("estimated", "supplied", "not identified")) {
    expect_identical(projection_extra_variance(U, own, se, applies), found, info = applies)
  }
  off <- list(d = 0, se_factor = 1, source = "fit without extra variance")
  expect_identical(projection_extra_variance(U, own, se, "none"), off)
  expect_identical(projection_extra_variance(U, own, se, NULL), off)   # a fit of a FLARE before 4.0.0

  # as many factors as variants leave nothing to estimate from
  three <- 1:3
  expect_identical(projection_extra_variance(U[three, ], own[three], se[three], "estimated"),
                   list(d = 0, se_factor = 1, source = "too few variants"))

  # the trait as the projection has it: named by variant, in any order, with
  # variants the fit does not have and estimates that cannot be used
  named <- stats::setNames(own, rownames(U))
  named_se <- stats::setNames(se, rownames(U))
  shuffled <- sample.int(n)
  messy <- c(named[shuffled], other = 1)
  messy_se <- c(named_se[shuffled], other = 0.01)
  expect_equal(trait_extra_variance(U, colnames(U), messy, messy_se, "estimated"), c(found, list(variants = n)),
               tolerance = 1e-12)
  messy[["v7"]] <- NA
  messy_se[["v8"]] <- 0
  fewer <- trait_extra_variance(U, colnames(U), messy, messy_se, "estimated")
  expect_identical(fewer$variants, n - 2L)
  rest <- !rownames(U) %in% c("v7", "v8")
  expect_equal(fewer$d, projection_extra_variance(U[rest, ], own[rest], se[rest], "estimated")$d, tolerance = 1e-12)
  # only the factors that passed the screen are regressed on
  expect_equal(trait_extra_variance(U, c("F1", "F2"), named, named_se, "estimated")$d,
               projection_extra_variance(U[, 1:2], own, se, "estimated")$d, tolerance = 1e-12)
})

# The cases the projection page of the site is tested against, as far as they
# concern the extra variance (see fixtures/make_projection_extra_variance.R).
site_cases <- function() readRDS(file.path(PIPELINE_HOME, "tests", "unit", "fixtures", "projection_extra_variance.rds"))

test_that("the rule gives the extra variance the site records for its cases", {
  site <- site_cases()
  expect_identical(length(site$cases), 12L)
  sources <- character()
  for (case in site$cases) {
    input <- site$inputs[[case$input]]
    U <- site$U[input$panel %||% rownames(site$U), , drop = FALSE]
    found <- trait_extra_variance(U, site$keep, stats::setNames(input$b, input$variant),
                                  stats::setNames(input$se, input$variant), case$fit_source)
    expected <- case$expected$extra_variance
    expect_identical(found$source, expected$source, info = case$name)
    expect_equal(found$d, expected$d, tolerance = 1e-10, info = case$name)
    expect_equal(found$se_factor, expected$se_factor, tolerance = 1e-10, info = case$name)
    sources <- c(sources, found$source)
  }
  # the cases cover every way the rule can end, and a trait that is widened
  expect_setequal(sources, c("residual", "fit without extra variance", "too few variants"))
  expect_gt(max(vapply(site$cases, function(case) case$expected$extra_variance$d, 0)), 7)
})

test_that("a trait with effects of its own is projected with widened standard errors", {
  skip_if_not(have_flare())
  skip_if_not(have_projection(), "no FLARE that projects with an extra variance of the trait in this environment")
  world <- project_world()
  truth <- world$truth
  # a second run of the same session, with the extra variance switched off:
  # the same scores, and a fit that widened no standard errors
  testthat::local_mocked_bindings(.package = "FLARE", flare_fit = function(B, SE, C, ...) {
    standin_fit(fit_call(B, SE, C, ...), truth)
  })
  spec <- paste(c("run:", "  name: plain", "panel:", "  ancestry: EUR", "bundle: files/bundle.rds",
                  "fit:", "  extra_variance: false"), collapse = "\n")
  expect_true(call_tool(world$session, "check_inputs", list(spec = spec))$ok)
  expect_true(call_tool(world$session, "make_report", list(run = "plain"))$ok)
  plain <- file.path(world$session$dir, "plain.run", "report")
  dir <- new_dir()

  # Trait 1 of the bundle with effects of its own at every variant, eight
  # times the sampling variance; `widen` multiplies the standard errors
  # written to the file.
  own_effects <- function(widen = 1) function(table) {
    set.seed(8)
    table$BETA <- table$BETA + table$SE * sqrt(8) * stats::rnorm(nrow(table))
    table$SE <- table$SE * widen
    table
  }
  project <- function(report, name, widen = 1) {
    file <- write_project_trait(file.path(dir, paste0(name, ".tsv")), change = own_effects(widen))
    out <- file.path(dir, name)
    done <- run_project("--report", report, "--trait", file, "--out", out, "--allele-direction", "keep")
    expect_identical(done$code, EXIT_OK, info = name)
    list(out = out, record = project_record(out), loadings = project_loadings(out), printed = done$printed)
  }

  # on the fit made with the extra variance
  widened <- project(world$report, "widened")
  extra <- widened$record$result$extra_variance
  expect_identical(extra$source, "residual")
  expect_gt(extra$d, 6)
  expect_lt(extra$d, 10)
  # the estimate is the rule applied to the trait as it was read
  on_panel <- read_tsv(file.path(widened$out, "trait_on_panel.tsv.gz"), colClasses = c(variant = "character"))
  fit <- readRDS(file.path(world$report, "fit", "fit.rds"))
  rule <- trait_extra_variance(fit$U, fit$keep, stats::setNames(on_panel$beta, on_panel$variant),
                               stats::setNames(on_panel$se, on_panel$variant), fit$extra_variance$source)
  expect_equal(extra$d, rule$d, tolerance = 1e-5)
  expect_equal(extra$se_factor, rule$se_factor, tolerance = 1e-5)
  # the file's standard errors are written as they were read, not multiplied
  expect_lt(max(abs(on_panel$se - world$bundle$SE[on_panel$variant, 1])), 1e-12)
  said <- widened$record$messages[[match("extra_variance_of_trait", message_codes(widened$record))]]
  expect_match(said$text, "its standard errors were multiplied by", fixed = TRUE)
  expect_equal(said$data[c("variants", "factors")], list(variants = 659L, factors = 3L))
  expect_match(widened$printed, "extra variance of the trait: standard errors multiplied by", all = FALSE, fixed = TRUE)

  # on the fit made with the sampling noise alone: no extra variance for the
  # trait either, and no remark about it
  as_read <- project(plain, "as_read")
  expect_identical(as_read$record$fit$extra_variance$source, "none")
  expect_identical(as_read$record$fit$extra_variance$traits_widened, 0L)
  expect_equal(as_read$record$result$extra_variance[c("d", "se_factor", "source")],
               list(d = 0, se_factor = 1, source = "fit without extra variance"))
  expect_false(any(c("extra_variance_of_trait", "extra_variance_not_estimated") %in% message_codes(as_read$record)))
  expect_identical("unreleased_flare" %in% message_codes(as_read$record), projecting_flare()$development)
  expect_false(any(grepl("extra variance of the trait", as_read$printed, fixed = TRUE)))
  # with its standard errors as they are the trait gets larger loadings
  expect_gt(sum(as_read$loadings$loading^2), sum(widened$loadings$loading^2))

  # The projection with the extra variance is the projection of the same
  # trait with its standard errors multiplied by hand: on the fit without
  # extra variance, whose scores and penalty are the same, a file that
  # carries the multiplied standard errors gives the same loadings.
  by_hand <- project(plain, "by_hand", widen = rule$se_factor)
  expect_equal(by_hand$loadings$loading, widened$loadings$loading, tolerance = 1e-8)
  expect_equal(by_hand$loadings$loading_unit, widened$loadings$loading_unit, tolerance = 1e-8)
  expect_equal(by_hand$loadings$jackknife_se, widened$loadings$jackknife_se, tolerance = 1e-8)
  expect_equal(by_hand$record$result$unit, widened$record$result$unit, tolerance = 1e-5)
  expect_equal(by_hand$record$result$explained, widened$record$result$explained, tolerance = 1e-5)
})

test_that("on a fitted report a trait of the fit comes back with the pattern of its fitted loadings", {
  # The report of benchmark case B1 as the benchmark run left it: a real fit.
  # It is written by the benchmark job and not kept in the repository, so the
  # test runs only where that job has run.
  report <- benchmark_file("work", "B1", "report")
  bundle_file <- benchmark_file("data", "B1.rds")
  skip_if_not(file.exists(file.path(report, "fit", "fit.rds")), "no fitted report of B1 in tests/benchmark/work")
  skip_if_not(have_projection(), "no FLARE that projects with an extra variance of the trait in this environment")
  bundle <- readRDS(bundle_file)
  panel <- read_tsv(file.path(report, "tables", "variants.tsv"), colClasses = "character")
  fitted <- read_tsv(file.path(report, "tables", "loadings.tsv"))
  skip_if_not(identical(panel$variant, rownames(bundle$B)), "the fitted report is not that of the bundle in tests/benchmark/data")
  dir <- new_dir()
  for (j in c(1L, 4L, 10L)) {
    trait <- colnames(bundle$B)[[j]]
    file <- file.path(dir, paste0(trait, ".tsv"))
    data.table::fwrite(data.frame(SNP = panel$variant, CHR = panel$chr, BP = panel$pos_grch37,
                                  A1 = panel$effect_allele, A2 = panel$other_allele,
                                  BETA = bundle$B[, j], SE = bundle$SE[, j]), file, sep = "\t", quote = FALSE)
    out <- file.path(dir, trait)
    expect_identical(run_project("--report", report, "--trait", file, "--out", out,
                                 "--allele-direction", "keep")$code, EXIT_OK, info = trait)
    loadings <- project_loadings(out)
    of_fit <- unlist(fitted[fitted$trait == trait, loadings$factor])
    # the same factors, the same signs and the same direction; the sizes are
    # near those of the fit and not equal to them, since the fit solved this
    # column together with all the others
    expect_identical(loadings$loading != 0, unname(of_fit != 0), info = trait)
    expect_identical(sign(loadings$loading), unname(sign(of_fit)), info = trait)
    cosine <- sum(loadings$loading * of_fit) / sqrt(sum(loadings$loading^2) * sum(of_fit^2))
    expect_gt(cosine, 0.999)
    expect_lt(max(abs(loadings$loading / of_fit - 1)[of_fit != 0]), 0.15)
    expect_true(project_record(out)$result$on_factors, info = trait)
  }
})

test_that("the example trait of the site is projected as the page projects it", {
  # The example file of the projection page, projected onto the fit of
  # benchmark case B1 (FLARE 4.0.0) the page shows. Where the benchmark has
  # left that very fit on disk, the command reads the file as it is (effects
  # for either allele, alleles on either strand, variants missing, variants
  # reported twice, variants the fit does not have) and has to arrive where
  # the page does: the same variants, the same extra variance, the same
  # loadings. The site computed with the scores of the report (six
  # significant digits) and the command reads the fit, which moves a loading
  # by a few parts in ten million.
  report <- benchmark_file("work", "B1", "report")
  fit_file <- file.path(report, "fit", "fit.rds")
  skip_if_not(file.exists(fit_file), "no fitted report of B1 in tests/benchmark/work")
  skip_if_not(have_projection(), "no FLARE that projects with an extra variance of the trait in this environment")
  site <- site_cases()
  skip_if_not(identical(sha256_file(fit_file), site$fit_sha256), "the fitted report of B1 is not the fit of the site's cases")
  example <- file.path(PIPELINE_HOME, "tests", "unit", "fixtures", "site_example_trait.tsv.gz")
  expect_identical(sha256_file(example), site$example$sha256)
  case <- site$cases[[1]]
  expect_match(case$name, "example trait", fixed = TRUE)
  input <- site$inputs[[case$input]]
  expected <- case$expected

  out <- file.path(new_dir(), "example")
  done <- run_project("--report", report, "--trait", example, "--out", out, "--allele-direction", "keep")
  expect_identical(done$code, EXIT_OK)
  record <- project_record(out)
  # the variants: those of the fit a file can be paired with, and of them
  # the ones the file has an estimate at
  expect_identical(record$fit$variants_usable, length(input$panel))
  expect_identical(record$result$overlap[c("panel", "matched")],
                   list(panel = length(input$panel), matched = length(input$variant)))
  on_panel <- read_tsv(file.path(out, "trait_on_panel.tsv.gz"), colClasses = c(variant = "character"))
  expect_setequal(on_panel$variant, input$variant)
  at <- match(input$variant, on_panel$variant)
  expect_equal(on_panel$beta[at], input$b, tolerance = 1e-12)
  expect_equal(on_panel$se[at], input$se, tolerance = 1e-12)
  # the extra variance and the loadings
  expect_identical(record$result$extra_variance$source, expected$extra_variance$source)
  expect_equal(record$result$extra_variance$d, expected$extra_variance$d, tolerance = 1e-5)
  expect_equal(record$result$extra_variance$se_factor, expected$extra_variance$se_factor, tolerance = 1e-5)
  expect_gt(record$result$extra_variance$se_factor, 1.4)
  loadings <- project_loadings(out)
  expect_identical(loadings$factor, expected$factors)
  expect_identical(loadings$loading != 0, expected$loadings != 0)
  expect_equal(loadings$loading, expected$loadings, tolerance = 1e-5)
  expect_equal(record$result$unit, expected$unit, tolerance = 1e-5)
})

test_that("the variants of a fit a file can be paired with", {
  panel <- data.frame(
    variant = c("v1", "v2", "v3", "v4", "v5", "v5", "v7", "v8", "v9", "v10", "v11"),
    chr = c(1L, 1L, 1L, 1L, 2L, 2L, 3L, 3L, 4L, NA, NA),
    pos_grch37 = c(100, 200, 300, 400, 500, 600, 700, 700, 900, 5, 5),
    pos_grch38 = c(110, 210, 310, 410, 510, 610, 710, 720, 310, NA, NA),
    a1 = c("A", "A", "C", "G", "A", "A", "A", "C", "G", "A", "T"),
    a2 = c("G", "T", "G", NA, "C", "C", "G", "T", "T", "C", "G"),
    stringsAsFactors = FALSE)
  found <- usable_variants(panel)
  # v1 is plain; v2 (A/T) and v3 (C/G) are palindromic; v4 has one allele;
  # v5 is named twice; v7 and v8 share a GRCh37 position; v9 shares nothing
  # (its GRCh38 position is that of v3 on another chromosome); v10 and v11
  # have no chromosome, so their positions are not compared
  expect_identical(found$usable, c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE))
  expect_identical(found$left_out, list(without_alleles = 1L, palindromic = 2L, named_twice = 2L, position_twice = 2L))
  # a position that occurs twice in one build only is enough
  later <- panel[c(1, 9), ]
  later$pos_grch38 <- c(42, 42)
  later$chr <- c(1L, 1L)
  expect_identical(usable_variants(later)$usable, c(FALSE, FALSE))
  # a palindromic variant still makes the position of another one occur twice
  shared <- panel[c(1, 2), ]
  shared$pos_grch37 <- c(100, 100)
  expect_identical(usable_variants(shared)$left_out[c("palindromic", "position_twice")],
                   list(palindromic = 1L, position_twice = 1L))
  # the panel of a fit of stage 1 has nothing to leave out
  clean <- panel[c(1, 9), ]
  expect_identical(usable_variants(clean), list(usable = c(TRUE, TRUE), left_out = list(
    without_alleles = 0L, palindromic = 0L, named_twice = 0L, position_twice = 0L)))
})

test_that("too few variants, the other strand and unknown columns are handled as stated", {
  skip_if_not(have_flare())
  skip_if_not(have_projection(), "no FLARE that projects with an extra variance of the trait in this environment")
  world <- project_world()
  dir <- new_dir()
  project <- function(file, out, ...) {
    run_project("--report", world$report, "--trait", file, "--out", out, "--allele-direction", "keep", ...)
  }

  usable <- world$panel$variant[usable_in_world()]

  # half of the rows: below 80% of the usable variants, nothing is imputed
  # and nothing is projected
  half <- write_project_trait(file.path(dir, "half.tsv"), change = function(t) t[seq_len(500), ])
  matched <- sum(data.table::fread(half)$SNP %in% usable)
  expect_lt(matched / length(usable), 0.8)
  out <- file.path(dir, "half")
  ended <- project(half, out)
  expect_identical(ended$code, EXIT_FAILED)
  record <- project_record(out)
  expect_identical(record$failure$code, "low_overlap")
  expect_identical(record$failure$data[c("panel", "matched")], list(panel = 659L, matched = matched))
  expect_equal(record$failure$data$share, matched / 659, tolerance = 1e-5)
  expect_match(record$failure$text, paste0(matched, " of the 659 variants of the fit that a file can be paired with"),
               fixed = TRUE)
  expect_identical(list.files(out), "projection.json")

  # The overlap is counted among the usable variants: a file with every
  # usable variant and none of the 341 palindromic ones covers the fit in full.
  plain <- file.path(dir, "plain")
  expect_identical(project(write_project_trait(file.path(dir, "plain.tsv")), plain)$code, EXIT_OK)
  only_usable <- write_project_trait(file.path(dir, "only_usable.tsv"), change = function(t) t[t$SNP %in% usable, ])
  out <- file.path(dir, "only_usable")
  expect_identical(project(only_usable, out)$code, EXIT_OK)
  expect_identical(project_record(out)$result$overlap, list(panel = 659L, matched = 659L, share = 1L))
  expect_identical(sha256_file(file.path(out, "loadings.tsv")), sha256_file(file.path(plain, "loadings.tsv")))
  # Palindromic variants take no part whatever the file says at them.
  garbled <- write_project_trait(file.path(dir, "garbled.tsv"), change = function(t) {
    t$BETA[!t$SNP %in% usable] <- 40 * t$BETA[!t$SNP %in% usable]
    t
  })
  out <- file.path(dir, "garbled")
  expect_identical(project(garbled, out)$code, EXIT_OK)
  expect_identical(sha256_file(file.path(out, "loadings.tsv")), sha256_file(file.path(plain, "loadings.tsv")))

  # Variants named on the other strand are read: after the complement their
  # alleles are those of the fit. The result is that of the file as it was.
  strand <- write_project_trait(file.path(dir, "strand.tsv"), change = function(t) {
    rows <- t$SNP %in% usable[c(1, 50, 300)]
    t$A1[rows] <- chartr("ACGT", "TGCA", t$A1[rows])
    t$A2[rows] <- chartr("ACGT", "TGCA", t$A2[rows])
    t
  })
  out <- file.path(dir, "strand")
  expect_identical(project(strand, out)$code, EXIT_OK)
  record <- project_record(out)
  expect_identical(record$trait$counts$alleles_match, 659L)
  expect_identical(record$result$overlap, list(panel = 659L, matched = 659L, share = 1L))
  expect_identical(sha256_file(file.path(out, "loadings.tsv")), sha256_file(file.path(plain, "loadings.tsv")))

  # columns under names the reading does not know are asked, then taken from the answer
  renamed <- write_project_trait(file.path(dir, "renamed.tsv"), change = function(t) {
    names(t)[match(c("A1", "A2", "BETA", "SE"), names(t))] <- c("ALLELE_X", "ALLELE_Y", "EST", "ERR")
    t
  })
  out <- file.path(dir, "renamed")
  expect_identical(project(renamed, out)$code, EXIT_QUESTION)
  question <- project_record(out)$questions[[1]]
  expect_identical(question$code, "columns_ambiguous")
  expect_setequal(unlist(question$data$unsettled), c("effect_allele", "other_allele", "beta", "se"))
  expect_identical(unlist(question$data$columns), c("SNP", "CHR", "BP", "ALLELE_X", "ALLELE_Y", "EST", "ERR"))
  named <- "effect_allele=ALLELE_X,other_allele=ALLELE_Y,beta=EST,se=ERR"
  expect_identical(project(renamed, out, "--columns", named)$code, EXIT_OK)
  expect_lt(abs(project_loadings(out)$loading[[1]] / world$truth$V[1, 1] - 1), 0.1)
  expect_identical(project(renamed, out, "--columns", sub("EST", "ESTIMATE", named))$code, EXIT_FAILED)
  expect_identical(project_record(out)$failure$code, "column_unknown")
})

test_that("allele frequencies settle the effect allele and refuse a file of another ancestry", {
  skip_if_not(have_flare())
  skip_if_not(have_projection(), "no FLARE that projects with an extra variance of the trait in this environment")
  world <- project_world()
  panel <- world$panel
  # a reference package whose HapMap3 table holds the variants of the fit
  set.seed(8)
  freq <- stats::setNames(round(stats::runif(nrow(panel), 0.05, 0.95), 4), panel$variant)
  root <- new_dir()
  dir.create(file.path(root, "EUR"))
  write_tsv(data.frame(variant = panel$variant, chr = panel$chr, pos_grch37 = panel$pos_grch37,
                       pos_grch38 = panel$pos_grch38, a1 = panel$effect_allele, a2 = panel$other_allele,
                       freq = unname(freq), stringsAsFactors = FALSE), file.path(root, "EUR", "hm3.tsv.gz"))
  expect_identical(write_reference_record(file.path(root, "EUR"), "unit-reference", "1", "EUR"), "hm3")
  # the frequency of the allele the file calls A1; `spoil` changes it
  with_frequency <- function(spoil = identity) {
    function(t) {
      of_fit <- t$A1 == panel$effect_allele[match(t$SNP, panel$variant)]
      t$EAF <- spoil(ifelse(of_fit, freq[t$SNP], 1 - freq[t$SNP]))
      t
    }
  }
  dir <- new_dir()
  project <- function(file, out, ...) {
    run_project("--report", world$report, "--trait", file, "--out", out, "--reference", root, ...)
  }

  # frequencies that agree: nothing is asked
  good <- write_project_trait(file.path(dir, "good.tsv"), change = with_frequency())
  out <- file.path(dir, "good")
  expect_identical(project(good, out)$code, EXIT_OK)
  record <- project_record(out)
  expect_gt(record$trait$frequency_correlation, 0.999)
  expect_identical(record$trait$frequency_reference$name, "unit-reference")
  expect_true("frequencies_agree" %in% message_codes(record))
  expect_false("ancestry_not_checked" %in% message_codes(record))
  expect_null(record$trait$allele_direction)
  positive <- project_loadings(out)$loading[[1]]
  expect_gt(positive, 0)

  # frequencies of the other allele: the columns are probably the wrong way
  # round; that is asked, and with the answer the frequencies agree
  turned <- write_project_trait(file.path(dir, "turned.tsv"), change = with_frequency(function(f) 1 - f))
  out <- file.path(dir, "turned")
  expect_identical(project(turned, out)$code, EXIT_QUESTION)
  question <- project_record(out)$questions[[1]]
  expect_identical(question$code, "allele_direction")
  expect_identical(unlist(question$options), c("swap", "keep"))
  expect_lt(question$data$correlation, -0.999)
  expect_identical(project(turned, out, "--allele-direction", "swap")$code, EXIT_OK)
  expect_true("frequencies_agree" %in% message_codes(project_record(out)))
  expect_equal(project_loadings(out)$loading[[1]], -positive, tolerance = 1e-9)

  # frequencies that only half follow the reference: another ancestry, refused
  set.seed(9)
  other <- write_project_trait(file.path(dir, "other.tsv"),
                               change = with_frequency(function(f) 0.5 * f + 0.5 * stats::runif(length(f), 0.05, 0.95)))
  out <- file.path(dir, "other")
  expect_identical(project(other, out)$code, EXIT_FAILED)
  record <- project_record(out)
  expect_identical(record$failure$code, "ancestry_mismatch")
  expect_identical(record$failure$data$ancestry, "EUR")
  expect_gt(record$failure$data$correlation, 0.5)
  expect_lt(record$failure$data$correlation, ANCESTRY_MIN_CORRELATION)
  # an answer about the allele columns does not get a file of another ancestry through
  expect_identical(project(other, out, "--allele-direction", "keep")$code, EXIT_FAILED)
  expect_identical(project_record(out)$failure$code, "ancestry_mismatch")
})

test_that("the tool project_trait asks, takes the user's answer and returns the result with its source", {
  skip_if_not(have_flare())
  skip_if_not(have_projection(), "no FLARE that projects with an extra variance of the trait in this environment")
  world <- project_world()
  session <- world$session
  write_project_trait(file.path(session$files, "new_trait.tsv"))
  write_project_trait(file.path(session$files, "half.tsv"), change = function(t) t[seq_len(500), ])
  call <- function(...) call_tool(session, "project_trait", list(...))

  asked <- call(fit = "run/b1", file = "files/new_trait.tsv")
  expect_true(asked$ok)
  expect_identical(asked$state, "question")
  expect_identical(asked$questions[[1]]$code, "allele_direction")
  expect_match(asked$how_to_answer, "`answers`", fixed = TRUE)

  done <- call(fit = "run/b1", file = "files/new_trait.tsv", answers = list(allele_direction = "keep"))
  expect_true(done$ok)
  expect_identical(done$state, "done")
  where <- file.path(session$dir, "projections", "run-b1--new_trait.tsv")
  expect_identical(done$source, list(fit = "run/b1", file = "files/new_trait.tsv",
                                     projection = "projections/run-b1--new_trait.tsv",
                                     files = list("projection.json", "loadings.tsv", "similar_traits.tsv")))
  expect_identical(vapply(done$loadings, function(row) row$factor, ""), paste0("F", 1:3))
  expect_identical(vapply(done$loadings, function(row) row$loading, 0), project_loadings(where)$loading)
  expect_identical(names(done$loadings[[1]]), c("factor", "label", "loading", "loading_unit", "jackknife_se", "sign_agreement"))
  expect_length(done$similar_traits, 10)
  expect_true(done$similar_traits[[1]]$trait %in% c("trait01", "trait02"))
  expect_true(done$result$on_factors)
  expect_identical(done$result$overlap$share, 1L)
  expect_identical(done$software$FLARE_development_build, projecting_flare()$development)
  expect_identical("unreleased_flare" %in% vapply(done$messages, function(m) m$code, ""), projecting_flare()$development)
  # the return is plain JSON
  seen <- jsonlite::fromJSON(tool_json(done), simplifyVector = FALSE)
  expect_identical(seen$loadings[[1]]$loading, done$loadings[[1]]$loading)

  # a projection that fails comes back as a return with the reason
  short <- call(fit = "run/b1", file = "files/half.tsv", answers = list(allele_direction = "keep"))
  expect_false(short$ok)
  expect_identical(short$error$code, "low_overlap")
  expect_identical(short$error$data$matched,
                   sum(data.table::fread(file.path(session$files, "half.tsv"))$SNP %in% world$panel$variant[usable_in_world()]))
  expect_identical(short$state, "failed")

  # answers are those of the questions of a projection and nothing else
  for (answers in list(list(min_overlap = 0.1), list(allele_direction = "sideways"), list(build_unknown = "hg19"),
                       list(columns_ambiguous = "BETA"), list(columns_ambiguous = list(weight = "W")))) {
    expect_identical(call(fit = "run/b1", file = "files/new_trait.tsv", answers = answers)$error$code, "answer_invalid")
  }
  expect_identical(call(fit = "run/b1", file = "../b1.yaml")$error$code, "file_outside_session")
  expect_identical(call(fit = "run/other", file = "files/new_trait.tsv")$error$code, "run_unknown")
  expect_identical(call(fit = "run/b1", file = "files/new_trait.tsv", min_overlap = 0.1)$error$code, "arguments_invalid")
})
