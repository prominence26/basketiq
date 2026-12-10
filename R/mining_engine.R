backend_method <- function(method) {
  if (!method %in% names(MBA_ALGORITHMS)) stop("Unknown mining algorithm: ", method, call. = FALSE)
  assert_packages(c("arules", "fim4r"))
  miner <- getExportedValue("fim4r", paste0("fim4r.", method))
  expected <- c("tracts", "target", "supp", "zmin", "zmax", "report")
  if (!all(expected %in% names(formals(miner)))) stop("Unsupported fim4r interface for ", method, call. = FALSE)
  miner
}

mine_itemsets <- function(tx, method, support, min_length = 1L, max_length = 3L,
                         before = function() NULL, after = function() NULL) {
  if (!inherits(tx, "transactions")) stop("Expected an arules transactions object.", call. = FALSE)
  count <- minimum_count(support, length(tx))
  one_number(min_length, "Minimum itemset length", 1, .Machine$integer.max, integer = TRUE)
  one_number(max_length, "Maximum itemset length", min_length, .Machine$integer.max, integer = TRUE)
  miner <- backend_method(method)
  # Shared setup, kept outside the timed window: every algorithm gets identical input.
  # Items are passed as text labels. fim4r 1.8 on Windows crashed (access violation)
  # in about 4% of runs when given integer item codes, and never with text labels.
  labels <- arules::itemLabels(tx)
  encoded <- arules::LIST(tx, decode = TRUE)
  # An isolated sentinel encodes empty rows without co-occurring with any product.
  # Stock codes never start with ".", so this label cannot collide with a product.
  sentinel <- ".empty-basket"
  encoded[lengths(encoded) == 0L] <- list(sentinel)
  gc(verbose = FALSE)
  baseline <- before()
  started <- Sys.time()
  raw <- miner(tracts = encoded, target = "frequent", supp = -as.double(count),
               zmin = min_length, zmax = max_length, report = "a")
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  peak <- after()
  if (!is.finite(elapsed) || elapsed < 0) stop("Wall-clock time was invalid during this run.")
  items <- lapply(raw, function(row) as.character(row[[1L]]))
  counts <- vapply(raw, function(row) as.numeric(row[[2L]][[1L]]), numeric(1))
  sizes <- lengths(items)
  known <- vapply(items, function(ids) all(ids %in% labels), logical(1))
  if (any(!is.finite(counts) | counts != floor(counts) | counts > length(tx))) stop("Invalid backend support counts.")
  keep <- known & sizes >= min_length & sizes <= max_length & counts >= count
  items <- lapply(items[keep], function(ids) sort(ids, method = "radix"))
  keys <- vapply(items, key_for, character(1))
  if (anyDuplicated(keys)) stop("The backend returned duplicate itemsets.")
  index <- order(keys, method = "radix")
  result <- data.table::data.table(itemset = keys[index], size = sizes[keep][index],
                                   count = as.integer(counts[keep][index]), support = counts[keep][index] / length(tx))
  list(itemsets = result, elapsed_sec = elapsed, baseline = baseline, peak = peak, minimum_count = count)
}

compare_itemsets <- function(reference, candidate) {
  if (is.null(reference) || is.null(candidate)) return(list(matches = NA, support_consistent = NA,
    missing = NA_integer_, additional = NA_integer_, count_mismatches = NA_integer_, differences = data.table::data.table()))
  keys <- union(reference$itemset, candidate$itemset)
  a <- reference$count[match(keys, reference$itemset)]
  b <- candidate$count[match(keys, candidate$itemset)]
  missing <- is.na(b)
  additional <- is.na(a)
  differs <- !missing & !additional & a != b
  bad <- missing | additional | differs
  list(matches = !any(missing | additional), support_consistent = !any(differs) && !any(missing | additional),
       missing = sum(missing), additional = sum(additional), count_mismatches = sum(differs),
       differences = data.table::data.table(itemset = keys[bad], apriori_count = a[bad], candidate_count = b[bad]))
}
