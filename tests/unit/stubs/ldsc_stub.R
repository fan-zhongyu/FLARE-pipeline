# Stand-in for LD score regression in the unit tests. It takes the same job
# description as python/ldsc_job.py and writes the same two tables, with
# numbers that follow from the Z scores by simple rules, so that a test knows
# what to expect:
#   heritability  0.1 x (mean chi-square - 1) with standard error 0.01; twice
#                 that on the liability scale
#   rg            the correlation of the Z scores over the shared variants;
#                 not defined when a heritability is not positive
#   intercept     the same correlation over the variants where both |Z| < 1.5
# The trait named `broken` fails, as a regression can.
job <- jsonlite::fromJSON(commandArgs(TRUE)[[1L]], simplifyVector = FALSE)
exclude <- if (is.null(job$exclude)) character() else readLines(job$exclude)
ids <- vapply(job$traits, function(t) t$id, "")
tables <- lapply(job$traits, function(t) {
  x <- utils::read.delim(gzfile(t$sumstats), stringsAsFactors = FALSE, colClasses = c(SNP = "character", A1 = "character", A2 = "character"))
  stopifnot(identical(names(x), c("SNP", "A1", "A2", "N", "Z")))
  x[!x$SNP %in% exclude, ]
})
names(tables) <- ids
write <- function(table, file) {
  utils::write.table(table, file.path(job$out, file), sep = "\t", quote = FALSE, row.names = FALSE, na = "NA")
}
h2 <- do.call(rbind, lapply(job$traits, function(t) {
  z <- tables[[t$id]]$Z
  if (identical(t$id, "broken")) {
    return(data.frame(trait = t$id, status = "failed", h2_observed = NA, h2_observed_se = NA, h2_liability = NA,
                      h2_liability_se = NA, intercept = NA, intercept_se = NA, mean_chisq = NA, lambda_gc = NA,
                      ratio = NA, ratio_se = NA, snps = NA, error = "stand-in failure"))
  }
  observed <- 0.1 * (mean(z^2) - 1)
  binary <- !is.null(t$prevalence)
  data.frame(trait = t$id, status = "ok", h2_observed = observed, h2_observed_se = 0.01,
             h2_liability = if (binary) 2 * observed else NA, h2_liability_se = if (binary) 0.02 else NA,
             intercept = 1, intercept_se = 0.01, mean_chisq = mean(z^2), lambda_gc = stats::median(z^2) / 0.4549,
             ratio = NA, ratio_se = NA, snps = length(z), error = NA)
}))
if ("h2" %in% unlist(job$tasks)) write(h2, "h2.tsv")
if ("pairs" %in% unlist(job$tasks)) {
  rows <- list()
  for (i in seq_len(length(ids) - 1L)) for (j in (i + 1L):length(ids)) {
    a <- tables[[i]]
    b <- tables[[j]]
    shared <- intersect(a$SNP, b$SNP)
    za <- a$Z[match(shared, a$SNP)]
    zb <- b$Z[match(shared, b$SNP)]
    row <- data.frame(trait_1 = ids[[i]], trait_2 = ids[[j]], status = "ok", rg = stats::cor(za, zb), rg_se = 0.05,
                      rg_status = "ok", intercept = NA, intercept_se = 0.01, snps = length(shared), error = NA)
    quiet <- abs(za) < 1.5 & abs(zb) < 1.5
    row$intercept <- stats::cor(za[quiet], zb[quiet])
    if ("broken" %in% c(ids[[i]], ids[[j]])) {
      row[c("status", "rg", "rg_se", "rg_status", "intercept", "intercept_se")] <- list("failed", NA, NA, "failed", NA, NA)
      row$error <- "stand-in failure"
    } else if (any(h2$h2_observed[match(c(ids[[i]], ids[[j]]), h2$trait)] <= 0)) {
      row[c("rg", "rg_se", "rg_status")] <- list(NA, NA, "negative_h2")
    }
    rows[[length(rows) + 1L]] <- row
  }
  write(do.call(rbind, rows), "pairs.tsv")
}
