memory_reading <- function() {
  info <- tryCatch(ps::ps_memory_info(), error = function(e) numeric())
  hwm <- if ("peak_wset" %in% names(info)) unname(info[["peak_wset"]]) else {
    value <- tryCatch(ps::ps_memory_full_info()["maxrss"], error = function(e) NA_real_)
    unname(value)
  }
  c(rss = unname(info["rss"])[1L], hwm = hwm[1L])
}

begin_memory <- function() {
  reset <- FALSE
  if (identical(Sys.info()[["sysname"]], "Linux") && file.exists("/proc/self/clear_refs")) {
    reset <- tryCatch({
      suppressWarnings(cat("5\n", file = "/proc/self/clear_refs"))
      TRUE
    }, error = function(e) FALSE)
  }
  c(memory_reading(), reset = as.numeric(reset))
}

mining_memory <- function(baseline, final) {
  all_values <- c(baseline[c("rss", "hwm")], final[c("rss", "hwm")])
  known <- all(is.finite(all_values)) && (isTRUE(baseline[["reset"]] == 1) ||
    final[["hwm"]] > baseline[["hwm"]] || baseline[["rss"]] == baseline[["hwm"]])
  list(baseline_mib = unname(baseline["rss"]) / 2^20,
       peak_mib = if (known) unname(final["hwm"]) / 2^20 else NA_real_,
       lifetime_peak_mib = unname(final["hwm"]) / 2^20,
       method = if (known && isTRUE(baseline[["reset"]] == 1)) "Reset OS high-water mark" else
         if (known) "OS process high-water mark established in interval" else "Mining high-water mark unavailable")
}

# Memory one algorithm adds on top of the worker's own footprint (R, packages, the
# loaded baskets), in MiB. Windows cannot reset a process's peak, so:
# - if the OS peak rose while mining, that new peak came from the mining call and
#   "added" is exact (peak minus the memory in use just before mining);
# - otherwise mining stayed under the setup peak, and "added" is the highest value
#   seen (parent samples every 25 ms, plus the reading right after mining), with the
#   setup peak as an upper bound.
attributable_memory <- function(baseline, final, sampled_mib = NA_real_) {
  mib <- function(x) unname(x) / 2^20
  empty <- list(added_mib = NA_real_, added_upper_mib = NA_real_, added_method = "Unavailable")
  if (is.null(baseline) || is.null(final)) return(empty)
  before <- mib(baseline[["rss"]])
  if (!all(is.finite(c(before, baseline[["hwm"]], final[["hwm"]])))) return(empty)
  if (isTRUE(baseline[["reset"]] == 1) || final[["hwm"]] > baseline[["hwm"]]) {
    added <- max(0, mib(final[["hwm"]]) - before)
    return(list(added_mib = added, added_upper_mib = added, added_method = "Exact: OS peak rose during mining"))
  }
  seen <- max(c(mib(final[["rss"]]), sampled_mib), na.rm = TRUE)
  list(added_mib = max(0, seen - before), added_upper_mib = max(0, mib(baseline[["hwm"]]) - before),
       added_method = "Sampled: mining stayed below the setup peak")
}
