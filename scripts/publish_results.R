# Copies the small, human-readable results the demo app reads into results/published/,
# which is tracked by git (the large run folders in results/benchmarks/ and results/holdout/ are not).
#   results/published/benchmark/        timing, memory and correctness of the five algorithms
#   results/published/dataset/          headline dataset numbers and the cleaning steps
#   results/published/recommendations/  one- and two-product rules with product names (full data, lowest support)
#   results/published/holdout/          2009-10 rules re-measured on 2010-11, with product names
# Usage: Rscript scripts/publish_results.R [path/to/benchmark-run-folder]
source("global.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
latest_run <- function(kind) {
  runs <- list.files(mba_path("results", kind, "research"), "^result\\.rds$", recursive = TRUE, full.names = TRUE)
  runs <- runs[!grepl("/(cache|discovery)/", runs)]
  if (!length(runs)) stop("No ", kind, " run found. Run the lab scripts first.")
  dirname(runs[which.max(file.mtime(runs))])
}
fresh_dir <- function(...) {
  target <- make_dir(mba_path("results", "published", ...))
  unlink(list.files(target, full.names = TRUE))
  target
}
source_dir <- if (length(args)) args[[1L]] else latest_run("benchmarks")
holdout_dir <- latest_run("holdout")
data <- readRDS(prepared_path())
names_of <- stats::setNames(data$catalog$description, data$catalog$stock_code)
product_names <- function(keys) vapply(split_keys(keys), function(codes) paste(names_of[codes], collapse = " + "), character(1))

# Benchmark: copy the summary files as they are.
target <- fresh_dir("benchmark")
files <- c("metadata.json", "summary.csv", "runs.csv", "correctness.csv", "configurations.csv", "discrepancies.csv")
files <- files[file.exists(file.path(source_dir, files))]
stopifnot(all(file.copy(file.path(source_dir, files), target, overwrite = TRUE)))
writeLines(c(paste("Source run:", basename(source_dir)), paste("Published:", format(Sys.time(), tz = "UTC", usetz = TRUE))),
           file.path(target, "SOURCE.txt"))

# Dataset: headline numbers for the Overview page.
target <- fresh_dir("dataset")
write_json(list(source = data$source, raw = data$overview, baskets = data$transaction_count,
  products = data$product_count, lines = nrow(data$lines), median_basket = stats::median(data$basket_sizes),
  periods = data$dates), file.path(target, "overview.json"))
write_csv(data$report, file.path(target, "cleaning.csv"))
write_csv(head(data$frequency[order(-count)], 10L), file.path(target, "top-products.csv"))

# Recommendations: one or two products -> one product, from the full data at the lowest support.
# A two-product rule has product_code "A|B" (sorted codes) and product "NAME A + NAME B".
benchmark <- readRDS(file.path(source_dir, "result.rds"))
support <- min(benchmark$config$supports)
rules <- benchmark$analysis[[config_key(1, support)]]$rules
if (is.null(rules)) stop("The benchmark run has no rules for 100% of the data at ", support * 100, "% support.")
rules <- rules[lhs_size <= 2L & rhs_size == 1L & lift > 1]
recs <- rules[, .(product_code = lhs, product = product_names(lhs), with_code = rhs, with_product = names_of[rhs],
  baskets_with_product = lhs_count, baskets_together = count, support, confidence, lift)]
data.table::setorder(recs, product, -confidence)
target <- fresh_dir("recommendations")
write_csv(recs, file.path(target, "rules.csv"))
write_json(list(source_run = basename(source_dir), fraction = 1, support = support, baskets = data$transaction_count,
  products = data.table::uniqueN(recs[!grepl("|", product_code, fixed = TRUE), product_code]), rules = nrow(recs)), file.path(target, "metadata.json"))

# Hold-out: frozen 2009-10 rules re-measured on 2010-11.
holdout <- data.table::fread(file.path(holdout_dir, "stability.csv"), encoding = "UTF-8")
holdout[, `:=`(if_bought = product_names(lhs), then_bought = product_names(rhs))]
target <- fresh_dir("holdout")
write_csv(holdout, file.path(target, "stability.csv"))
stopifnot(file.copy(file.path(holdout_dir, "metadata.json"), target))
writeLines(c(paste("Source run:", basename(holdout_dir)), paste("Published:", format(Sys.time(), tz = "UTC", usetz = TRUE))),
           file.path(target, "SOURCE.txt"))

published <- list.files(mba_path("results", "published"), recursive = TRUE, full.names = TRUE)
cat(sprintf("Published %d files (%.0f KB) to results/published\n", length(published), sum(file.size(published)) / 1024))
