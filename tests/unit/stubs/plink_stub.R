# Stand-in for PLINK 2 clumping in the unit tests. It reads the arguments the
# pipeline passes and thins by distance alone: the variant with the smallest P
# leads, and every other variant within the window of a lead is removed, as if
# all variants that close were in strong linkage disequilibrium.
args <- commandArgs(TRUE)
value <- function(flag) args[[match(flag, args) + 1L]]
bim <- utils::read.table(paste0(value("--bfile"), ".bim"), stringsAsFactors = FALSE,
                         colClasses = c("character", "character", "numeric", "numeric", "character", "character"))
wanted <- readLines(value("--extract"))
p <- utils::read.delim(value("--clump"), stringsAsFactors = FALSE, colClasses = c(SNP = "character"))
stopifnot(identical(value("--clump-id-field"), "SNP"), identical(value("--clump-p-field"), "P"),
          "--clump-unphased" %in% args, all(p$SNP %in% wanted))
use <- p[p$SNP %in% bim$V2, ]
use$pos <- bim$V4[match(use$SNP, bim$V2)]
use <- use[order(use$P, use$pos), ]
window <- 1000 * as.numeric(value("--clump-kb"))
lead <- logical(nrow(use))
gone <- logical(nrow(use))
for (i in seq_len(nrow(use))) {
  if (gone[[i]]) next
  lead[[i]] <- TRUE
  gone <- gone | abs(use$pos - use$pos[[i]]) <= window
}
out <- value("--out")
writeLines("stand-in for PLINK 2", paste0(out, ".log"))
if (!nrow(use)) quit(status = 13L)
kept <- use[lead, ]
table <- data.frame(`#CHROM` = bim$V1[match(kept$SNP, bim$V2)], POS = kept$pos, ID = kept$SNP, P = kept$P,
                    TOTAL = 0L, NONSIG = 0L, S0.05 = 0L, S0.01 = 0L, S0.001 = 0L, S0.0001 = 0L, SP2 = ".",
                    check.names = FALSE)
utils::write.table(table, paste0(out, ".clumps"), sep = "\t", quote = FALSE, row.names = FALSE)
