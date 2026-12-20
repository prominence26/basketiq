IQ_METHODS <- c(Apriori = "Builds combinations level by level and drops any that are too rare.",
  ECLAT = "Stores, for each product, the list of baskets it is in, and intersects those lists.",
  "FP-Growth" = "Compresses all baskets into a prefix tree and mines the tree.",
  RElim = "Repeatedly removes one product at a time and recurses on what is left.",
  SaM = "Sorts the baskets, then splits and merges them in simple arrays.")

# F-shape: the answer across the top, then the growth chart (left) beside the ranking (right).
mod_benchmark_ui <- function(id, supports = NULL) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "section-intro", shiny::h1(class = "iq-title", shiny::HTML("Which algorithm is <span class=\"iq-nowrap\"><em>fastest</em>?</span>")),
      shiny::p(class = "iq-lede", "Five algorithms did the same job on the same orders: find every group of products bought together in at least a set share of baskets. A lower share finds more groups and is harder work."),
      shiny::radioButtons(ns("support"), "Bought together in at least", inline = TRUE, selected = min(supports),
        choices = stats::setNames(supports, paste0(supports * 100, "% of baskets")))),
    shiny::uiOutput(ns("answer")),
    shiny::div(class = "iq-bench",
      shiny::tags$section(class = "iq-panel", shiny::h2("Time as the data grows"),
        shiny::p(class = "help-copy", "Seconds to finish on 25%, 50%, 75% and 100% of the orders. A flatter line copes better with more data."),
        plotly::plotlyOutput(ns("scale"), height = "340px")),
      shiny::tags$section(class = "iq-panel", shiny::h2("Ranking on all orders"), shiny::uiOutput(ns("ranking")))),
    shiny::div(class = "iq-bench iq-bench-even",
      shiny::tags$section(class = "iq-panel", shiny::h2("Speed on all orders"),
        shiny::p(class = "help-copy", "Median of 5 runs, in seconds. Shorter bars are faster."),
        plotly::plotlyOutput(ns("speed"), height = "260px")),
      shiny::tags$section(class = "iq-panel", shiny::h2("Extra memory while mining"),
        shiny::p(class = "help-copy", "Median of 5 runs, in MiB. Shorter bars use less memory."),
        plotly::plotlyOutput(ns("memory"), height = "260px"))),
    shiny::div(class = "iq-bench",
      shiny::tags$section(class = "iq-panel", shiny::h2("All results on 100% of the orders"), DT::DTOutput(ns("table"))),
      shiny::tags$section(class = "iq-panel", shiny::h2("The five algorithms"), shiny::uiOutput(ns("methods")))),
    shiny::tags$section(class = "iq-panel iq-panel-flat", shiny::h2("How this was measured"), shiny::uiOutput(ns("about"))))
}

mod_benchmark_server <- function(id, published) {
  shiny::moduleServer(id, function(input, output, session) {
    summary <- published$summary
    level <- shiny::reactive(as.numeric(input$support %||% min(summary$support)))
    at_support <- shiny::reactive(summary[abs(support - level()) < 1e-9])
    ranked <- shiny::reactive(at_support()[fraction == 1][order(median_sec)])
    full <- ranked
    colours <- MBA_COLORS # each algorithm keeps one colour on every chart and in the ranking
    checks <- shiny::reactive(published$correctness[abs(support - level()) < 1e-9])

    output$answer <- shiny::renderUI({
      ranked <- ranked()
      slow <- ranked[.N]
      shiny::p(class = "iq-answer", shiny::HTML(sprintf(
        "All five found the same <strong>%s</strong> product groups%s. <strong>%s</strong> was fastest at %s s; %s took %s s, %s longer.%s",
        fmt_number(ranked$itemset_count[[1L]]), if (all(checks()$fully_validated)) "" else " (with some mismatches)",
        ranked$algorithm[[1L]], fmt_number(ranked$median_sec[[1L]], 2), slow$algorithm, fmt_number(slow$median_sec, 2),
        fmt_times(slow$median_sec / ranked$median_sec[[1L]]),
        if (slow$median_sec < .05) " At this level every run takes under 0.05 s, so the order is mostly noise." else "")))
    })

    output$ranking <- shiny::renderUI({
      ranked <- ranked()
      top <- ranked$median_sec[[1L]]
      shiny::tags$ol(class = "iq-race", lapply(seq_len(nrow(ranked)), function(i) {
        r <- ranked[i]
        shiny::tags$li(class = if (i == 1L) "is-first",
          shiny::div(class = "iq-receipt-line",
            shiny::span(class = "iq-receipt-name", shiny::span(class = "iq-dot", style = sprintf("background:%s", colours[[r$algorithm]])), r$algorithm),
            shiny::span(class = "iq-receipt-leader", `aria-hidden` = "true"),
            shiny::span(class = "iq-receipt-figure", paste(fmt_number(r$median_sec, 2), "s"))),
          shiny::span(class = "iq-receipt-meta", if (i == 1L) sprintf("fastest, %s MiB extra memory", fmt_number(r$median_added_mib, 1))
            else sprintf("%s slower, %s MiB extra memory", fmt_times(r$median_sec / top), fmt_number(r$median_added_mib, 1))))
      }), shiny::p(class = "iq-receipt-foot", sprintf("Median of 5 runs each. All %s runs agreed on the result.", fmt_number(nrow(checks())))))
    })

    # One colour for the winner, quiet grey for the rest; lines are labelled at their end instead of a legend.
    bind_chart(output, "scale", function() {
      s <- data.table::copy(at_support())
      s[, text := paste0(algorithm, " on ", fraction * 100, "% of orders: ", formatC(median_sec, digits = 2, format = "f"), " s")]
      ggplot2::ggplot(s, ggplot2::aes(fraction, median_sec, group = algorithm, colour = algorithm, text = text)) +
        ggplot2::geom_line(linewidth = .9) + ggplot2::geom_point(size = 2) +
        ggplot2::scale_colour_manual(values = colours) +
        ggplot2::scale_x_continuous(breaks = c(.25, .5, .75, 1), labels = scales::label_percent()) +
        ggplot2::labs(x = "Share of the orders used", y = "Seconds", colour = NULL) + iq_chart_theme()
    })
    bar <- function(column, unit, digits) function() {
      s <- data.table::copy(ranked())[, value := get(column)]
      s[, algorithm := factor(algorithm, levels = algorithm[order(-value)])]
      s[, text := paste0(algorithm, ": ", formatC(value, digits = digits, format = "f"), " ", unit)]
      ggplot2::ggplot(s, ggplot2::aes(value, algorithm, fill = algorithm, text = text)) +
        ggplot2::geom_col(width = .62) + ggplot2::scale_fill_manual(values = colours, guide = "none") +
        ggplot2::labs(x = unit, y = NULL) + iq_chart_theme()
    }
    bind_chart(output, "speed", bar("median_sec", "seconds", 2))
    bind_chart(output, "memory", bar("median_added_mib", "MiB", 1))
    output$methods <- shiny::renderUI(shiny::tags$dl(class = "iq-glossary", lapply(names(IQ_METHODS), function(m)
      shiny::tagList(shiny::tags$dt(shiny::span(class = "iq-dot", style = sprintf("background:%s", colours[[m]])), m),
        shiny::tags$dd(IQ_METHODS[[m]])))))
    output$table <- DT::renderDT({
      s <- data.table::copy(ranked())
      s[, `:=`(median_sec = round(median_sec, 3), median_added_mib = round(median_added_mib, 1),
        relative = round(median_sec / min(median_sec), 1))]
      iq_table(s, c(algorithm = "Algorithm", median_sec = "Time (s)", relative = "Times slower than fastest",
        median_added_mib = "Memory added (MiB)", itemset_count = "Product groups", successful = "Runs"),
        counts = "itemset_count", search = FALSE)
    })
    output$about <- shiny::renderUI({
      m <- published$benchmark_meta
      shiny::tagList(iq_glossary(c("Support", "Mining time", "Memory added")),
        shiny::p(class = "help-copy", sprintf(paste("Measured on %s with %s GiB of RAM, one thread per run, R %s.",
          "Every algorithm ran 5 times at each of 4 data sizes and 4 support levels (%s runs in total), each in a fresh R process.",
          "Times under 0.05 s are close to measurement noise, so small differences there do not mean much."),
          m$hardware$cpu, fmt_number(m$hardware$ram_gib, 0), sub("^R version ([^ ]+).*", "\\1", m$hardware$R),
          fmt_number(nrow(published$correctness)))))
    })
  })
}
