default_workbook <- function() mba_path("data", "raw", "online_retail_II.xlsx")
default_csv <- function() mba_path("data", "raw", "online_retail_II.csv")
is_csv <- function(path) grepl("\\.csv$", path, ignore.case = TRUE)

# Rows in the first worksheet ("Year 2009-2010") of the UCI workbook. The Kaggle CSV
# mirror (mashlyn/online-retail-ii-uci) is both worksheets stacked in this order.
MBA_CSV_FIRST_SHEET_ROWS <- 525461L

prepare_from_app <- function(path = NULL) {
  if (is.null(path)) path <- download_dataset()
  prepare_dataset(path)
}

# Accepts the two-sheet UCI workbook or the single Kaggle CSV.
check_workbook <- function(path) {
  if (!file.exists(path)) stop("Workbook not found: ", path, call. = FALSE)
  if (file.size(path) == 0) stop("Dataset file is empty (0 bytes), probably an interrupted download: ", path, call. = FALSE)
  if (is_csv(path)) {
    headers <- normalize_headers(names(data.table::fread(path, nrows = 0L)))
    expected <- c("invoice", "stock_code", "description", "quantity", "invoice_date", "price", "customer_id", "country")
    if (!all(expected %in% headers)) stop("Unexpected columns in ", path, call. = FALSE)
    return(invisible(path))
  }
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) stop("Not a readable Excel workbook (", conditionMessage(e), "): ", path, call. = FALSE))
  if (!all(MBA_SHEETS %in% sheets)) stop("Expected worksheets: ", paste(MBA_SHEETS, collapse = ", "), call. = FALSE)
  invisible(path)
}

valid_dataset <- function(path) file.exists(path) && !inherits(tryCatch(check_workbook(path), error = identity), "error")

# Moves a broken file aside so it is never mistaken for the dataset again.
discard_broken <- function(path) {
  if (!file.exists(path) || valid_dataset(path)) return(invisible(FALSE))
  if (file.size(path) == 0) unlink(path) else file.rename(path, paste0(path, ".broken"))
  message("Removed a broken dataset file at ", path)
  invisible(TRUE)
}

download_dataset <- function(path = default_workbook(), csv = default_csv()) {
  discard_broken(path)
  discard_broken(csv)
  if (file.exists(path)) return(invisible(path))
  # A Kaggle CSV placed in data/raw is used as is: no network needed.
  if (file.exists(csv)) return(invisible(csv))
  make_dir(dirname(path))
  # Everything is downloaded into a temporary folder and only moved into place once it
  # has been checked, so a failed or interrupted download never leaves a 0-byte file.
  temporary <- tempfile("uci-502-", tmpdir = dirname(path))
  dir.create(temporary)
  on.exit(unlink(temporary, recursive = TRUE), add = TRUE)
  archive <- file.path(temporary, "uci.zip")
  old_options <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old_options), add = TRUE)
  fetch <- function(url, destination) {
    status <- tryCatch(utils::download.file(url, destination, mode = "wb", method = "libcurl", quiet = TRUE), error = function(e) 1L)
    if (status != 0L || !file.exists(destination) || file.size(destination) == 0) stop("download from ", url, " failed")
    destination
  }
  tryCatch({
    extracted <- tryCatch({
      fetch(MBA_URL, archive)
      filenames <- utils::unzip(archive, list = TRUE)$Name
      workbook <- grep("^[^/\\\\]+\\.xlsx$", filenames, value = TRUE, ignore.case = TRUE)
      if (length(workbook) != 1L) stop("Expected one workbook in the UCI archive")
      utils::unzip(archive, files = workbook, exdir = temporary)
      check_workbook(file.path(temporary, workbook))
    }, error = function(e) {
      message(conditionMessage(e), ". Retrying with the direct UCI workbook URL.")
      check_workbook(fetch(MBA_WORKBOOK_URL, file.path(temporary, "online_retail_II.xlsx")))
    })
    if (!file.rename(extracted, path) && !file.copy(extracted, path)) stop("Could not save the workbook")
    invisible(path)
  }, error = function(e) stop(conditionMessage(e), ". UCI can be slow or unreachable. Either download the workbook from ", MBA_SOURCE,
    " and save it as ", path, ", or download the CSV from https://www.kaggle.com/datasets/mashlyn/online-retail-ii-uci",
    " and save it as ", csv, ". You can also pass either file to scripts/prepare_dataset.R.", call. = FALSE))
}

normalize_headers <- function(x) {
  keys <- tolower(gsub("[^a-zA-Z0-9]", "", x))
  lookup <- c(invoice = "invoice", invoiceno = "invoice", stockcode = "stock_code", description = "description",
              quantity = "quantity", invoicedate = "invoice_date", unitprice = "price", price = "price",
              customerid = "customer_id", country = "country")
  unname(lookup[keys])
}

# Parses the CSV's date text. The Kaggle export may write ISO or month-first dates.
parse_invoice_dates <- function(x) {
  if (inherits(x, "POSIXct")) return(as.POSIXct(format(x, "%Y-%m-%d %H:%M:%S"), tz = "UTC"))
  x <- trimws(as.character(x))
  for (format in c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%m/%d/%Y %H:%M", "%d/%m/%Y %H:%M", "%m/%d/%Y %H:%M:%S")) {
    parsed <- as.POSIXct(x, format = format, tz = "UTC")
    if (!anyNA(parsed[!is.na(x) & nzchar(x)])) return(parsed)
  }
  stop("Could not read the InvoiceDate column of the CSV.", call. = FALSE)
}

load_retail_csv <- function(path) {
  x <- data.table::fread(path, colClasses = "character", na.strings = c("", "NA"), encoding = "UTF-8")
  headers <- normalize_headers(names(x))
  x <- x[, which(!is.na(headers)), with = FALSE]
  data.table::setnames(x, headers[!is.na(headers)])
  x[, `:=`(quantity = as.numeric(quantity), price = as.numeric(price), invoice_date = parse_invoice_dates(invoice_date))]
  # Find where the second worksheet starts: the one point where dates jump back by days.
  backwards <- which(diff(as.numeric(x$invoice_date)) < -86400)
  first <- if (length(backwards) == 1L) backwards else if (nrow(x) > MBA_CSV_FIRST_SHEET_ROWS) MBA_CSV_FIRST_SHEET_ROWS else
    stop("Could not find where the 2009-2010 rows end in the CSV.", call. = FALSE)
  if (length(backwards) == 1L && first != MBA_CSV_FIRST_SHEET_ROWS) {
    message("CSV worksheet boundary found at row ", first, " (expected ", MBA_CSV_FIRST_SHEET_ROWS, ")")
  }
  x[, period := rep(names(MBA_SHEETS), c(first, .N - first))]
  x[, c("invoice", "stock_code", "description", "customer_id", "country") :=
      lapply(.SD, function(v) { v <- trimws(v); v[!nzchar(v)] <- NA_character_; v }),
    .SDcols = c("invoice", "stock_code", "description", "customer_id", "country")]
  # readxl reads whole-number customer IDs from the workbook as "13085"; the CSV may say "13085.0".
  x[, customer_id := sub("\\.0+$", "", customer_id)]
  x[]
}

load_retail <- function(path = default_workbook()) {
  check_workbook(path)
  if (is_csv(path)) return(load_retail_csv(path))
  expected <- c("invoice", "stock_code", "description", "quantity", "invoice_date", "price", "customer_id", "country")
  parts <- lapply(names(MBA_SHEETS), function(period) {
    sheet <- MBA_SHEETS[[period]]
    headers <- normalize_headers(names(readxl::read_excel(path, sheet, n_max = 0)))
    if (!all(expected %in% headers) || anyDuplicated(headers[!is.na(headers)])) stop("Unexpected columns in ", sheet)
    types <- c(invoice = "text", stock_code = "text", description = "text", quantity = "numeric", invoice_date = "date",
               price = "numeric", customer_id = "text", country = "text")
    col_types <- ifelse(is.na(headers), "skip", unname(types[headers]))
    x <- data.table::as.data.table(readxl::read_excel(path, sheet, col_types = col_types, trim_ws = TRUE))
    data.table::setnames(x, headers[!is.na(headers)])
    x[, period := period]
    x
  })
  data.table::rbindlist(parts, use.names = TRUE)
}

date_bounds <- function(x) {
  valid <- x[!is.na(x)]
  if (!length(valid)) return(rep(NA_character_, 2L))
  format(range(valid), "%Y-%m-%d %H:%M:%S", tz = "UTC")
}

raw_overview <- function(x, policy = MBA_CLEANING) {
  ids <- toupper(trimws(x$invoice))
  valid_ids <- ids[!is.na(ids) & nzchar(ids)]
  cancellation <- grepl(policy$cancellation, ids)
  dates <- date_bounds(x$invoice_date)
  list(lines = nrow(x), invoices = data.table::uniqueN(valid_ids), products = data.table::uniqueN(x$stock_code, na.rm = TRUE),
       customers = data.table::uniqueN(x$customer_id, na.rm = TRUE), countries = data.table::uniqueN(x$country, na.rm = TRUE),
       start = dates[[1L]], end = dates[[2L]], cancellation_rows = sum(cancellation),
       cancelled_invoices = data.table::uniqueN(ids[cancellation]), mean_lines = if (length(valid_ids)) mean(table(valid_ids)) else NA_real_)
}
