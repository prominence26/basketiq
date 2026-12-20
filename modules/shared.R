# Read-only data and small UI helpers shared by the four pages.

# Loads the published result files once when the app starts. Nothing here is ever modified,
# so every visitor sees the same data while all of their choices stay in their own session.
iq_load_published <- function(root = file.path(MBA_ROOT, "results", "published")) {
  path <- function(...) file.path(root, ...)
  needed <- c(path("dataset", "overview.json"), path("recommendations", "rules.csv"),
    path("benchmark", "summary.csv"), path("holdout", "stability.csv"))
  missing <- needed[!file.exists(needed)]
  if (length(missing)) stop("Published results are missing: ", paste(basename(missing), collapse = ", "),
    ". Run Rscript scripts/publish_results.R first.")
  read <- function(...) data.table::fread(path(...), encoding = "UTF-8", colClasses = list(character = c("product_code", "with_code", "stock_code", "lhs", "rhs")))
  quiet_read <- function(...) suppressWarnings(read(...))
  holdout <- quiet_read("holdout", "stability.csv")
  holdout[, result := iq_holdout_label(stability)]
  rules <- quiet_read("recommendations", "rules.csv")
  rules[, pair := grepl("|", product_code, fixed = TRUE)] # "A|B": a rule with two products on the "if" side
  list(
    dataset = jsonlite::read_json(path("dataset", "overview.json"), simplifyVector = TRUE),
    cleaning = quiet_read("dataset", "cleaning.csv"),
    top_products = quiet_read("dataset", "top-products.csv"),
    rules = rules,
    rules_meta = jsonlite::read_json(path("recommendations", "metadata.json")),
    summary = quiet_read("benchmark", "summary.csv"),
    correctness = quiet_read("benchmark", "correctness.csv"),
    benchmark_meta = jsonlite::read_json(path("benchmark", "metadata.json")),
    holdout = holdout,
    holdout_meta = jsonlite::read_json(path("holdout", "metadata.json"), simplifyVector = TRUE))
}

iq_holdout_label <- function(stability) {
  ifelse(stability == "Stable", "Held up", ifelse(stability == "Unstable", "Weakened", "Not enough data"))
}

iq_empty <- function(title, detail) {
  shiny::div(class = "iq-empty", iq_icon("layers", 24), shiny::strong(title), shiny::p(detail))
}

iq_badge <- function(label, tone = "neutral") shiny::span(class = paste("iq-badge", paste0("iq-badge-", tone)), label)
iq_result_badge <- function(label) iq_badge(label, switch(label, "Held up" = "good", "Weakened" = "warn", "neutral"))

iq_card <- function(title, ..., class = NULL) bslib::card(class = class, bslib::card_header(title), bslib::card_body(..., fillable = FALSE, fill = FALSE))

section_intro <- function(title, subtitle) {
  shiny::div(class = "section-intro", shiny::h1(title), shiny::p(subtitle))
}

kpi <- function(label, value, caption = NULL, icon = NULL) { # icon kept for old callers; stat tiles carry no icons
  shiny::div(class = "metric-card",
    shiny::div(class = "metric-label", label),
    shiny::div(class = "metric-value", value),
    if (!is.null(caption)) shiny::div(class = "metric-caption", caption))
}
iq_metric_grid <- function(...) shiny::div(class = "metric-grid", ...)

fmt_number <- function(value, digits = 0L) {
  if (!length(value) || is.na(value)) return("—")
  formatC(value, digits = digits, format = "f", big.mark = ",")
}
fmt_pct <- function(value, digits = 1L) {
  if (!length(value) || is.na(value)) "—" else paste0(fmt_number(value * 100, digits), "%")
}
fmt_times <- function(value) paste0(fmt_number(value, if (value < 10) 1L else 0L), "×")
fmt_date <- function(value) format(as.Date(substr(value, 1, 10)), "%d %b %Y")
# Product names are stored in capitals; show them in title case.
iq_name <- function(x) gsub("(^|[ (/-])([a-z])", "\\1\\U\\2", tolower(trimws(x)), perl = TRUE)

# Plain-word explanations used on every page.
IQ_GLOSSARY <- c(
  Support = "How common a combination is: the share of all baskets that contain it. 1% support means 1 basket in 100.",
  Confidence = "How likely the second product is, given the first: of the baskets that have product A, the share that also have product B.",
  Lift = "How much more often two products are bought together than if shoppers picked them independently. 1× means no link; 10× means ten times more often than chance.",
  "Baskets together" = "How many real invoices contained both products. More baskets means stronger evidence.",
  "Mining time" = "Seconds an algorithm spent finding the frequent combinations, the median of 5 repeats. Loading the data is not counted.",
  "Memory added" = "Extra working memory (MiB) the R process needed while the algorithm ran, on top of what was already in use.",
  "Held up" = "A rule found in 2009-10 that still met the same bar in 2010-11: support at least 0.5%, confidence at least 30%, lift above 1.")

iq_glossary <- function(terms = names(source), source = IQ_GLOSSARY) {
  shiny::tags$dl(class = "iq-glossary", lapply(terms, function(term) {
    shiny::tagList(shiny::tags$dt(term), shiny::tags$dd(source[[term]]))
  }))
}

# Progressive disclosure: extra charts, tables and definitions start folded away.
iq_details <- function(title, ...) {
  shiny::tags$details(class = "iq-details", shiny::tags$summary(iq_icon("chevron", 18), title),
    shiny::div(class = "iq-details-body", ...))
}

iq_facts <- function(labels, values) shiny::div(class = "iq-list", Map(function(label, value) {
  shiny::div(class = "iq-fact", shiny::span(label), shiny::strong(value))
}, labels, values))

# A plain, read-only table. `columns` maps data column -> display header.
iq_table <- function(data, columns, page = 10L, percent = character(), times = character(), counts = character(), search = TRUE) {
  display <- as.data.frame(data)[, names(columns), drop = FALSE]
  widget <- DT::datatable(display, rownames = FALSE, selection = "none", colnames = unname(columns),
    options = list(pageLength = page, scrollX = TRUE, paging = search, order = list(), lengthMenu = c(5, 10, 25, 50),
      dom = if (search) "<'iq-dt-tools'lf>rt<'iq-dt-footer'ip>" else "rt",
      language = list(search = "Search", emptyTable = "Nothing matches this view.")))
  if (length(percent)) widget <- DT::formatPercentage(widget, percent, digits = 1L)
  if (length(counts)) widget <- DT::formatRound(widget, counts, digits = 0L)
  if (length(times)) widget <- DT::formatCurrency(widget, times, currency = "×", before = FALSE, digits = 1L)
  widget
}

chart_card <- function(ns, id, title, height = "320px", note = NULL) {
  bslib::card(full_screen = TRUE, bslib::card_header(title),
    bslib::card_body(if (!is.null(note)) shiny::p(class = "help-copy", note),
      shiny::div(role = "group", `aria-label` = title, plotly::plotlyOutput(ns(id), height = height))))
}

iq_chart_theme <- function() {
  ggplot2::theme_minimal(base_size = 12, base_family = "sans") +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e2e8f0", linewidth = .35),
      legend.position = "bottom", plot.margin = ggplot2::margin(8, 10, 8, 8))
}

iq_plotly <- function(plot, dark = FALSE) {
  text <- if (dark) "#cbd5e1" else "#475569"
  grid <- if (dark) "#253044" else "#e2e8f0"
  family <- "Inter, Segoe UI, Arial, sans-serif"
  widget <- suppressWarnings(plotly::plotly_build(plotly::ggplotly(plot, tooltip = "text")))
  for (axis in grep("^[xy]axis[0-9]*$", names(widget$x$layout), value = TRUE)) {
    current <- widget$x$layout[[axis]]
    current$gridcolor <- grid
    current$zerolinecolor <- grid
    current$linecolor <- grid
    current$tickfont <- list(color = text, size = 11, family = family)
    if (is.list(current$title)) current$title$font <- list(color = text, family = family)
    widget$x$layout[[axis]] <- current
  }
  widget <- plotly::layout(widget, autosize = TRUE, paper_bgcolor = "transparent", plot_bgcolor = "transparent",
    font = list(family = family, color = text, size = 12),
    legend = list(orientation = "h", x = 0, y = 1.12, yanchor = "bottom", font = list(family = family, color = text), title = list(text = "")),
    hoverlabel = list(bgcolor = if (dark) "#182131" else "#ffffff", font = list(color = text, family = family)))
  plotly::config(widget, displayModeBar = FALSE, responsive = TRUE) # no toolbar: the charts are for reading, not editing
}

bind_chart <- function(output, id, chart, empty = "Nothing to show for this choice.") {
  force(chart)
  session <- shiny::getDefaultReactiveDomain()
  output[[id]] <- plotly::renderPlotly({
    plot <- chart()
    shiny::validate(shiny::need(!is.null(plot), empty))
    iq_plotly(plot, identical(session$userData$iq_theme(), "dark"))
  })
}
