# Compare every analytical object recursively, including nested 2024 snapshots.
# Usage from analysis/: Rscript R/cmp_bundle.R [reference.rds]
suppressPackageStartupMessages(library(bit64))
args <- commandArgs(TRUE)
existing <- "--existing" %in% args
args <- setdiff(args, "--existing")
ref_path <- if (length(args)) args[1] else "_archive_oldfiles/asthma_jkn_aggregates.rds"
if (existing) {
  A <- readRDS("outputs/asthma_jkn_aggregates.rds")
  RK <- readRDS("outputs/asthma_riskesdas.rds")
} else {
  source("R/01_clean.R")
  source("R/02_tables.R")
  source("R/03_community.R")
}
ref <- readRDS(ref_path)
normalise <- function(x) {
  if (inherits(x, "integer64")) {
    return(as.numeric(x))
  }
  if (is.factor(x)) {
    return(as.character(x))
  }
  if (is.data.frame(x)) {
    x <- as.data.frame(x)
    x[] <- lapply(x, normalise)
    rownames(x) <- NULL
    return(x)
  }
  if (is.list(x)) {
    return(lapply(x, normalise))
  }
  if (is.integer(x)) {
    return(as.numeric(x))
  }
  x
}
keys <- union(setdiff(names(ref), "meta"), setdiff(names(A), "meta"))
rows <- lapply(keys, function(k) {
  a <- normalise(A[[k]])
  b <- normalise(ref[[k]])
  eq <- all.equal(a, b, check.attributes = FALSE, tolerance = 1e-9)
  data.frame(object = k, status = if (isTRUE(eq)) "SAME" else "DIFF", detail = if (isTRUE(eq)) "" else paste(eq, collapse = "; "))
})
community_ref <- readRDS("_archive_oldfiles/asthma_riskesdas.rds")
for (k in c("r2018", "r2023")) {
  eq <- all.equal(normalise(RK[[k]]), normalise(community_ref[[k]]), check.attributes = FALSE, tolerance = 1e-9)
  rows[[length(rows) + 1]] <- data.frame(object = paste0("RK$", k), status = if (isTRUE(eq)) "SAME" else "DIFF", detail = if (isTRUE(eq)) "" else paste(eq, collapse = "; "))
}
result <- do.call(rbind, rows)
write.csv(result, "outputs/bundle_comparison.csv", row.names = FALSE)
print(table(result$status))
print(result[result$status != "SAME", ], row.names = FALSE)
a <- A$meta
b <- ref$meta
a$built <- b$built <- NULL
stopifnot(isTRUE(all.equal(normalise(a), normalise(b), check.attributes = FALSE)))
if (any(result$status != "SAME")) quit(status = 1)
cat(nrow(result), "objects compared, all SAME; deterministic metadata SAME.\n")
