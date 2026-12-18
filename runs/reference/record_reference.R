# Write reference.json for a reference package directory:
#   Rscript runs/reference/record_reference.R <root>/<ancestry> --name <name> --version <version>
#                                             [--genes-build GRCh37|GRCh38]
# The files must already lie in the directory in the layout described in
# R/reference.R. The ancestry is the name of the directory.
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]])))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  args <- commandArgs(TRUE)
  value <- function(flag, default = NULL) {
    at <- match(flag, args)
    if (is.na(at)) default else args[[at + 1L]]
  }
  if (!length(args) || is.null(value("--name")) || is.null(value("--version")) || !dir.exists(args[[1L]])) {
    cat("usage: record_reference.R <root>/<ancestry> --name <name> --version <version> [--genes-build <build>]\n")
    quit(save = "no", status = 1L)
  }
  dir <- normalizePath(args[[1L]])
  entries <- write_reference_record(dir, value("--name"), value("--version"), basename(dir),
                                    genes_build = value("--genes-build", "GRCh37"))
  cat("reference.json written for", basename(dir), "with the entries:", paste(entries, collapse = ", "), "\n")
  needed <- c("variants", "baselineLD", "genes", "gene_sets", "hm3", "ld_scores", "ld_weights", "genotypes")
  if (length(setdiff(needed, entries))) cat("not in the package:", paste(setdiff(needed, entries), collapse = ", "), "\n")
})
