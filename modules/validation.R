IQ_RESULT_COLORS <- c("Held up" = "#059669", "Weakened" = "#D97706", "Not enough data" = "#64748B")

# Asymmetrical: the big result on the left, real example rules on the right, the evidence below.
mod_validation_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "section-intro", shiny::h1(class = "iq-title", shiny::HTML("Do the patterns <span class=\"iq-nowrap\"><em>last</em>?</span>")),
      shiny::p(class = "iq-lede", "We found the rules using only the first year of orders, froze them, then checked each one against the next year. A rule that still holds is a real habit, not a fluke.")),
    shiny::div(class = "iq-valid",
      shiny::tags$section(class = "iq-panel iq-valid-hero", shiny::uiOutput(ns("hero"))),
      shiny::tags$section(class = "iq-panel", shiny::h2("Examples from the data"), shiny::uiOutput(ns("examples")))),
    shiny::uiOutput(ns("timeline")),
    shiny::tags$section(class = "iq-panel iq-panel-flat", shiny::h2("What counts as “held up”"), shiny::uiOutput(ns("criteria"))),
    shiny::div(class = "iq-bench iq-bench-even",
      shiny::tags$section(class = "iq-panel", shiny::h2("Confidence: first year vs second year"),
        shiny::p(class = "help-copy", "Each dot is one rule. Dots on the dashed line kept the same confidence; dots below it got weaker."),
        plotly::plotlyOutput(ns("confidence"), height = "320px")),
      shiny::tags$section(class = "iq-panel", shiny::h2("Lift: first year vs second year"),
        shiny::p(class = "help-copy", "Log scale, because lift ranges from about 1× to over 100×."),
        plotly::plotlyOutput(ns("lift"), height = "320px"))),
    shiny::tags$section(class = "iq-panel iq-panel-flat", shiny::h2("Every frozen rule"),
      shiny::div(class = "form-row", shiny::selectInput(ns("result"), "Show", c("All rules" = "All", "Held up", "Weakened", "Not enough data"))),
      DT::DTOutput(ns("table"))))
}

mod_validation_server <- function(id, published) {
  shiny::moduleServer(id, function(input, output, session) {
    h <- published$holdout
    meta <- published$holdout_meta
    output$timeline <- shiny::renderUI({
      dates <- meta$dates
      counts <- c(training = meta$training_stats$transactions, holdout = meta$holdout_stats$transactions)
      shiny::div(class = "iq-timeline", lapply(seq_len(nrow(dates)), function(i) {
        train <- dates$period[[i]] == "training"
        shiny::div(shiny::strong(if (train) "1. Find the rules: 2009-10" else "2. Check them: 2010-11"),
          shiny::span(paste(fmt_date(dates$start_selected[[i]]), "to", fmt_date(dates$end_selected[[i]]))),
          shiny::p(class = "help-copy", paste(fmt_number(counts[[dates$period[[i]]]]), "baskets")))
      }))
    })
    output$hero <- shiny::renderUI({
      counts <- vapply(names(IQ_RESULT_COLORS), function(label) sum(h$result == label), integer(1))
      share <- counts / nrow(h)
      shiny::tagList(
        shiny::div(class = "iq-valid-figure", fmt_pct(share[["Held up"]], 0)),
        shiny::p(class = "iq-valid-claim", sprintf("of the %s patterns found in 2009-10 still held in 2010-11.", fmt_number(nrow(h)))),
        shiny::div(class = "iq-split-bar", role = "img",
          `aria-label` = paste(sprintf("%s %s", names(counts), counts), collapse = ", "),
          lapply(names(counts), function(label) if (counts[[label]] > 0) shiny::span(
            style = sprintf("width:%.2f%%;background:%s", 100 * share[[label]], IQ_RESULT_COLORS[[label]])))),
        shiny::tags$ul(class = "iq-split-legend", lapply(names(counts), function(label) shiny::tags$li(
          shiny::span(class = "iq-dot", style = sprintf("background:%s", IQ_RESULT_COLORS[[label]])),
          shiny::strong(fmt_number(counts[[label]])), shiny::span(c("Held up" = "held up", "Weakened" = "weakened",
            "Not enough data" = "had too little data")[[label]])))))
    })
    output$examples <- shiny::renderUI({
      pairs <- h[lhs_size == 1L]
      held <- head(pairs[result == "Held up"][order(-holdout_count)], 3L)
      weak <- head(pairs[result == "Weakened"][order(holdout_confidence - training_confidence)], 1L)
      rows <- data.table::rbindlist(list(held, weak))
      shiny::tags$ul(class = "iq-examples", lapply(seq_len(nrow(rows)), function(i) {
        r <- rows[i]
        shiny::tags$li(
          shiny::div(class = "iq-example-rule", shiny::span(iq_name(r$if_bought)), shiny::span(class = "iq-example-arrow", "→"),
            shiny::span(iq_name(r$then_bought))),
          shiny::div(class = "iq-example-meta",
            shiny::span(sprintf("%s then, %s a year later", fmt_pct(r$training_confidence, 0), fmt_pct(r$holdout_confidence, 0))),
            iq_result_badge(r$result)))
      }))
    })
    output$criteria <- shiny::renderUI({
      c <- meta$criteria
      shiny::tagList(shiny::p(sprintf(paste("A rule “if a basket has A, it also has B” held up when, in the 2010-11 baskets,",
          "A and B were together in at least %s of all baskets (support), B was in at least %s of the baskets with A (confidence),",
          "and they were bought together more often than chance (lift above %s)."),
          fmt_pct(c$support, 1), fmt_pct(c$confidence, 0), c$lift)),
        shiny::p(class = "help-copy", "Rules with two products on the “if” side are included. Products bought in only one of the two years can not be checked and are counted as “not enough data”."))
    })
    rows <- shiny::reactive({
      if (identical(input$result %||% "All", "All")) h else h[result == input$result]
    })
    scatter <- function(metric, log = FALSE) function() {
      d <- data.table::copy(h)[, `:=`(x = get(paste0("training_", metric)), y = get(paste0("holdout_", metric)))]
      d <- d[is.finite(x) & is.finite(y) & (!log | (x > 0 & y > 0))]
      d[, text := paste0(iq_name(if_bought), " → ", iq_name(then_bought), "<br>", result)]
      p <- ggplot2::ggplot(d, ggplot2::aes(x, y, colour = result, text = text)) +
        ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#64748B") +
        ggplot2::geom_point(alpha = .6, size = 1.8) + ggplot2::scale_colour_manual(values = IQ_RESULT_COLORS) +
        ggplot2::labs(x = "2009-10", y = "2010-11", colour = NULL) + iq_chart_theme()
      if (log) p + ggplot2::scale_x_log10() + ggplot2::scale_y_log10()
      else p + ggplot2::scale_x_continuous(labels = scales::label_percent()) + ggplot2::scale_y_continuous(labels = scales::label_percent())
    }
    bind_chart(output, "confidence", scatter("confidence"))
    bind_chart(output, "lift", scatter("lift", log = TRUE))
    output$table <- DT::renderDT({
      d <- data.table::copy(rows())[, `:=`(if_bought = iq_name(if_bought), then_bought = iq_name(then_bought))]
      iq_table(d, c(if_bought = "If a basket has", then_bought = "it also has", training_confidence = "Confidence 2009-10",
        holdout_confidence = "Confidence 2010-11", training_lift = "Lift 2009-10", holdout_lift = "Lift 2010-11",
        holdout_count = "Baskets together 2010-11", result = "Result"),
        percent = c("training_confidence", "holdout_confidence"), times = c("training_lift", "holdout_lift"), counts = "holdout_count")
    })
  })
}
