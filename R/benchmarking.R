benchmark_config <- function(path = mba_path("config", "benchmark_config.yml"), overrides = list()) {
  if (!file.exists(path)) stop("Benchmark configuration not found: ", path)
  config <- utils::modifyList(yaml::read_yaml(path), overrides)
  if (!length(config$fractions) || !all(config$fractions %in% c(.25, .5, .75, 1))) stop("Choose 25%, 50%, 75% or 100%.")
  if (!is.numeric(config$supports) || !length(config$supports) || any(!is.finite(config$supports) | config$supports <= 0 | config$supports > 1)) {
    stop("Minimum support values must be proportions in (0, 1].")
  }
  config$fractions <- sort(unique(config$fractions))
  config$supports <- sort(unique(config$supports), decreasing = TRUE)
  one_number(config$repetitions, "Repetitions", 1, 100, integer = TRUE)
  one_number(config$seed, "Seed", 0, .Machine$integer.max, integer = TRUE)
  one_number(config$min_length, "Minimum itemset length", 1, 10, integer = TRUE)
  one_number(config$max_length, "Maximum itemset length", config$min_length, 10, integer = TRUE)
  # "auto" removes every product that cannot be frequent in any run (see safe_universe).
  if (!identical(config$rare_count, "auto")) one_number(config$rare_count, "Rare item count", 1, .Machine$integer.max, integer = TRUE)
  one_number(config$timeout_sec, "Timeout (seconds)", .01, 86400)
  one_number(config$memory_mib, "RSS guard (MiB)", 0)
  one_number(config$dev_invoices, "Development invoice cap", 1, .Machine$integer.max, integer = TRUE)
  config$mode <- match.arg(config$mode, c("research", "development"))
  config$algorithms <- config$algorithms %||% names(MBA_ALGORITHMS)
  if (!length(config$algorithms) || !all(config$algorithms %in% names(MBA_ALGORITHMS))) stop("Unknown or missing mining algorithms.")
  config$algorithms <- intersect(names(MBA_ALGORITHMS), config$algorithms)
  config
}

hardware_metadata <- function() {
  sys <- Sys.info()
  cpu <- Sys.getenv("PROCESSOR_IDENTIFIER", unset = NA_character_)
  if (.Platform$OS.type == "windows") {
    registry <- tryCatch(suppressWarnings(utils::readRegistry("HARDWARE\\DESCRIPTION\\System\\CentralProcessor\\0", hive = "HLM")),
                         error = function(e) list())
    cpu <- registry$ProcessorNameString %||% cpu
  } else if (file.exists("/proc/cpuinfo")) {
    model <- grep("^model name", readLines("/proc/cpuinfo", warn = FALSE), value = TRUE)
    cpu <- if (length(model)) trimws(sub("^[^:]*:", "", model[[1L]])) else sys[["machine"]]
  }
  ram <- tryCatch(as.numeric(ps::ps_system_memory()[["total"]]) / 2^30, error = function(e) NA_real_)
  packages <- unique(c(MBA_PACKAGES, "fim4r", "renv", "testthat"))
  versions <- vapply(packages, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), character(1))
  list(os = paste(sys[c("sysname", "release", "version", "machine")], collapse = " "), cpu = cpu, ram_gib = ram,
       logical_cores = parallel::detectCores(), mining_threads = 1L, R = R.version.string, packages = as.list(versions))
}

worker_entry <- function(root, libraries, function_name, arguments) {
  .libPaths(libraries)
  options(mba.root = root)
  source(file.path(root, "global.R"), local = .GlobalEnv)
  do.call(get(function_name, envir = .GlobalEnv, inherits = FALSE), arguments)
}

start_worker <- function(function_name, arguments, log = NULL) {
  callr::r_bg(worker_entry, args = list(MBA_ROOT, .libPaths(), function_name, arguments),
               supervise = TRUE, stdout = log %||% "|", stderr = if (is.null(log)) "|" else "2>&1",
               env = c(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1"))
}

mining_worker <- function(tx_path, method, support, min_length, max_length, marker) {
  tx <- readRDS(tx_path)
  result <- mine_itemsets(tx, method, support, min_length, max_length, before = function() {
    begin <- begin_memory()
    file.create(marker)
    begin
  }, after = function() {
    peak <- memory_reading()
    file.create(paste0(marker, ".ended"))
    peak
  })
  result$memory <- mining_memory(result$baseline, result$peak)
  result$memory_raw <- list(baseline = result$baseline, final = result$peak)
  result
}

guard_worker <- function(process, timeout_sec, memory_mib = 0, marker = NULL,
                         cancelled = function() FALSE, startup_sec = 120, started = proc.time()[["elapsed"]]) {
  handle <- tryCatch(ps::ps_handle(process$get_pid()), error = function(e) NULL)
  window <- if (is.null(marker)) started else NA_real_
  finished <- NA_real_
  sampled <- NA_real_
  status <- "success"
  detail <- ""
  while (process$is_alive()) {
    now <- proc.time()[["elapsed"]]
    if (is.na(window) && file.exists(marker)) window <- now
    if (!is.null(marker) && is.na(finished) && file.exists(paste0(marker, ".ended"))) finished <- now
    rss <- if (is.null(handle)) NA_real_ else tryCatch(unname(ps::ps_memory_info(handle)["rss"]) / 2^20, error = function(e) NA_real_)
    if (!is.na(window) && is.na(finished) && is.finite(rss)) sampled <- if (is.na(sampled)) rss else max(sampled, rss)
    if (cancelled()) {
      status <- "cancelled"
      detail <- "Cancelled by researcher"
    } else if ((is.na(window) && now - started > startup_sec) ||
               (!is.na(window) && is.na(finished) && now - window > timeout_sec) ||
               (!is.na(finished) && now - finished > startup_sec)) {
      status <- "timeout"
      detail <- if (is.na(window)) "Worker startup exceeded its deadline" else if (!is.na(finished)) {
        "Worker result transfer exceeded its deadline"
      } else "Mining worker exceeded its deadline"
    } else if (memory_mib > 0 && is.finite(rss) && rss > memory_mib) {
      status <- "memory_limit"
      detail <- "Worker RSS exceeded the configured guard"
    }
    if (status != "success") {
      process$kill()
      process$wait(1000)
      break
    }
    process$wait(25)
  }
  result <- NULL
  if (status == "success") {
    result <- tryCatch(process$get_result(), error = identity)
    if (inherits(result, "error")) {
      status <- "error"
      detail <- if (inherits(result$parent, "condition")) conditionMessage(result$parent) else conditionMessage(result)
      code <- tryCatch(process$get_exit_status(), error = function(e) NA_integer_)
      # -1073741819 is 0xC0000005, a Windows access violation inside native code.
      if (!is.null(code) && !is.na(code) && code != 0L) detail <- sprintf("%s [exit code %d]", detail, code)
      result <- NULL
    } else if (!is.null(result$elapsed_sec) && result$elapsed_sec > timeout_sec) {
      status <- "timeout"
      detail <- "Measured mining time exceeded its deadline"
      result <- NULL
    } else if (memory_mib > 0 && isTRUE(result$memory$lifetime_peak_mib > memory_mib)) {
      status <- "memory_limit"
      detail <- "OS process high-water mark exceeded the configured guard"
      result <- NULL
    }
  }
  list(status = status, message = detail, result = result, sampled_rss_mib = sampled)
}

config_key <- function(fraction, support) sprintf("%.17g@%.17g", fraction, support)

benchmark_summary <- function(runs) {
  # Always return doubles: median() of an integer vector is an integer for odd lengths
  # and a double for even ones, which made data.table reject the grouped result.
  stat <- function(x, f) if (any(is.finite(x))) as.numeric(f(x[is.finite(x)])) else NA_real_
  runs[, {
    ok <- status == "success"
    time <- elapsed_sec[ok]
    memory <- peak_mib[ok]
    added <- added_mib[ok]
    list(successful = sum(ok), attempted = sum(status != "not_run"), planned = .N,
         median_sec = stat(time, stats::median), mean_sec = stat(time, mean), sd_sec = stat(time, stats::sd),
         min_sec = stat(time, min), max_sec = stat(time, max), peak_observations = sum(is.finite(memory)),
         median_peak_mib = stat(memory, stats::median), mean_peak_mib = stat(memory, mean), sd_peak_mib = stat(memory, stats::sd),
         min_peak_mib = stat(memory, min), max_peak_mib = stat(memory, max),
         median_added_mib = stat(added, stats::median), max_added_mib = stat(added, max),
         added_exact = sum(ok & grepl("^Exact", added_method)), itemset_count = stat(itemset_count[ok], stats::median),
         matched_speedup = stat(speedup, stats::median))
  }, by = .(fraction, support, method, algorithm)][order(fraction, -support, match(method, names(MBA_ALGORITHMS)))]
}

verify_runs <- function(runs, itemsets) {
  rows <- vector("list", nrow(runs))
  diagnostics <- list()
  for (i in seq_len(nrow(runs))) {
    run <- runs[i, ]
    ref <- runs[fraction == run$fraction & support == run$support & repetition == run$repetition & method == "apriori", index]
    sample <- itemsets[[i]]
    reference <- if (length(ref)) itemsets[[ref[[1L]]]] else NULL
    comparison <- compare_itemsets(reference, sample)
    details <- comparison$differences
    if (nrow(details)) diagnostics[[length(diagnostics) + 1L]] <- cbind(run[, .(index, fraction, support, repetition, algorithm)], details)
    status <- if (is.null(sample)) run$status else if (is.null(reference)) "Apriori unavailable" else
      if (!comparison$matches || !comparison$support_consistent) "Discrepancy" else if (run$method == "apriori") "Reference" else "Match"
    rows[[i]] <- cbind(run[, .(index, fraction, support, repetition, method, algorithm, itemset_count)],
                       as.data.frame(comparison[setdiff(names(comparison), "differences")]), verification = status)
  }
  table <- data.table::rbindlist(rows)
  table[, fully_validated := .N == length(MBA_ALGORITHMS) && all(verification %in% c("Reference", "Match")),
        by = .(fraction, support, repetition)]
  configurations <- table[, .(fully_validated = all(fully_validated), repetitions = data.table::uniqueN(repetition)), by = .(fraction, support)]
  # Catch repeat-to-repeat variation, even if all five agree within each repetition.
  for (i in seq_len(nrow(configurations))) {
    config <- configurations[i, ]
    if (!config$fully_validated) next
    refs <- runs[fraction == config$fraction & support == config$support & method == "apriori", index]
    for (ref in refs[-1L]) {
      matches <- compare_itemsets(itemsets[[refs[[1L]]]], itemsets[[ref]])
      if (!matches$matches || !matches$support_consistent) {
        configurations[i, fully_validated := FALSE]
        table[fraction == config$fraction & support == config$support, fully_validated := FALSE]
        table[index == ref, verification := "Apriori changed across repetitions"]
        diagnostics[[length(diagnostics) + 1L]] <- cbind(runs[ref, .(index, fraction, support, repetition, algorithm)], matches$differences)
      }
    }
  }
  list(table = table, configurations = configurations, differences = data.table::rbindlist(diagnostics, fill = TRUE))
}

run_benchmark <- function(data_path, config, directory, cancel_file = file.path(directory, "cancel"), force = FALSE) {
  make_dir(directory)
  cancelled <- function() file.exists(cancel_file)
  message("Preparing shared transaction inputs")
  data <- readRDS(data_path)
  hardware <- hardware_metadata()
  code <- tools::md5sum(mba_path("R", c("transformation.R", "mining_engine.R", "memory_monitor.R", "benchmarking.R", "rule_analysis.R")))
  signature <- digest::digest(list(data$id, config, hardware, unname(code)), algo = "sha256")
  cache <- mba_path("results", "benchmarks", config$mode, "cache", paste0(signature, ".rds"))
  if (!force && file.exists(cache) && !cancelled()) {
    # Point the new job at the original measured run without duplicating its exports.
    message("Using cached measured results")
    return(readRDS(cache))
  }
  inputs <- transaction_inputs(data, config)
  grid <- data.table::CJ(fraction = config$fractions, support = config$supports, repetition = seq_len(config$repetitions),
                         method = config$algorithms, sorted = FALSE)
  grid <- grid[with_fixed_seed(config$seed, sample.int(nrow(grid)))]
  grid[, `:=`(index = .I, algorithm = unname(MBA_ALGORITHMS[method]), transactions = unname(inputs$counts[as.character(fraction)]),
              status = "not_run", message = "", elapsed_sec = NA_real_, baseline_mib = NA_real_, peak_mib = NA_real_,
              lifetime_peak_mib = NA_real_, sampled_rss_mib = NA_real_, memory_method = NA_character_, added_mib = NA_real_, added_upper_mib = NA_real_,
              added_method = NA_character_, attempts = 0L, first_error = "", itemset_count = NA_integer_, speedup = NA_real_)]
  grid[, minimum_count := vapply(seq_len(.N), function(i) minimum_count(support[[i]], transactions[[i]]), integer(1))]
  results <- vector("list", nrow(grid))
  write_json(list(workbook_sha256 = data$checksum, data_id = data$id, configuration = config, hardware = hardware,
                  filter = inputs$universe[setdiff(names(inputs$universe), "items")], seed = config$seed), file.path(directory, "metadata.json"))
  for (i in seq_len(nrow(grid))) {
    if (cancelled()) break
    row <- grid[i, ]
    msg <- sprintf("[%d/%d] %s | %.0f%% dataset | %.3g%% support | replicate %d", i, nrow(grid), row$algorithm,
                   100 * row$fraction, 100 * row$support, row$repetition)
    message(msg)
    marker <- tempfile("mining-start-", tmpdir = directory)
    log <- file.path(directory, sprintf("worker-%03d.log", i))
    # A worker that crashes is retried once in a fresh process; both attempts are recorded.
    failures <- character()
    for (attempt in 1:2) {
      measured <- tryCatch({
        process <- start_worker("mining_worker", list(unname(inputs$paths[[as.character(row$fraction)]]), row$method, row$support,
                                                      config$min_length, config$max_length, marker), log)
        guard_worker(process, config$timeout_sec, config$memory_mib, marker, cancelled)
      }, error = function(e) list(status = "error", message = conditionMessage(e), sampled_rss_mib = NA_real_))
      unlink(c(marker, paste0(marker, ".ended")))
      if (measured$status != "error" || cancelled()) break
      failures <- c(failures, measured$message)
      if (attempt == 1L) message("  error — ", measured$message, "; retrying once")
    }
    grid[i, `:=`(attempts = attempt, first_error = if (length(failures)) failures[[1L]] else "")]
    grid[i, `:=`(status = measured$status, message = measured$message, sampled_rss_mib = measured$sampled_rss_mib)]
    if (measured$status == "success") {
      run <- measured$result
      results[i] <- list(run$itemsets)
      added <- attributable_memory(run$memory_raw$baseline, run$memory_raw$final, measured$sampled_rss_mib)
      grid[i, `:=`(elapsed_sec = run$elapsed_sec, baseline_mib = run$memory$baseline_mib, peak_mib = run$memory$peak_mib,
                   lifetime_peak_mib = run$memory$lifetime_peak_mib, memory_method = run$memory$method,
                   added_mib = added$added_mib, added_upper_mib = added$added_upper_mib, added_method = added$added_method,
                   itemset_count = nrow(run$itemsets))]
      publish_rds(run$itemsets, file.path(directory, "frequent_itemsets", sprintf("%03d.rds", i)))
    }
    message("  ", measured$status, if (nzchar(measured$message)) paste0(" \u2014 ", measured$message))
    if (cancelled()) break
  }
  baseline <- grid[method == "apriori" & status == "success", .(fraction, support, repetition, baseline_sec = elapsed_sec)]
  grid[baseline, on = .(fraction, support, repetition), speedup := data.table::fifelse(status == "success" & elapsed_sec > 0 & i.baseline_sec > 0,
                                                                                     i.baseline_sec / elapsed_sec, NA_real_)]
  verification <- verify_runs(grid, results)
  analysis <- list()
  for (i in which(verification$configurations$fully_validated)) {
    if (cancelled()) break
    group <- verification$configurations[i, ]
    found <- grid[fraction == group$fraction & support == group$support & method == "apriori", index][[1L]]
    key <- config_key(group$fraction, group$support)
    tx <- readRDS(inputs$paths[[as.character(group$fraction)]])
    rules <- generate_rules(results[[found]], tx, confidence = 0, max_length = config$max_length)
    analysis[[key]] <- list(itemsets = results[[found]], rules = rules, stats = transaction_stats(tx), path = inputs$paths[[as.character(group$fraction)]])
    write_csv(rules, file.path(directory, "rules", paste0("configuration-", i, ".csv")))
  }
  summary <- benchmark_summary(grid)
  write_csv(grid, file.path(directory, "runs.csv"))
  write_csv(summary, file.path(directory, "summary.csv"))
  write_csv(verification$table, file.path(directory, "correctness.csv"))
  write_csv(verification$configurations, file.path(directory, "configurations.csv"))
  if (nrow(verification$differences)) write_csv(verification$differences, file.path(directory, "discrepancies.csv"))
  output <- file.path(directory, "result.rds")
  result <- list(config = config, hardware = hardware, runs = grid, summary = summary, verification = verification,
                 analysis = analysis, filter = inputs$universe, cancelled = cancelled(), data_id = data$id, path = output)
  publish_rds(result, output)
  if (!result$cancelled && all(grid$status == "success")) publish_rds(output, cache)
  message("Saved results to ", output)
  output
}
