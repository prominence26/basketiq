mod_recommendations_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(class = "iq-rec",
      shiny::div(class = "iq-rec-ask",
        shiny::h1(class = "iq-title", shiny::HTML("What do people buy <em>with</em> <span class=\"iq-nowrap\"><em>it</em>?</span>")),
        shiny::p(class = "iq-lede", "Choose a product to see what else ends up in the same basket. Every number comes from real orders."),
        shiny::div(class = "iq-picker", iq_icon("search", 20),
          shiny::selectizeInput(ns("product"), "Product", choices = NULL, width = "100%",
            options = list(placeholder = "Search, e.g. lunch bag"))),
        shiny::uiOutput(ns("popular")),
        shiny::uiOutput(ns("howto"))),
      shiny::div(class = "iq-rec-result", shiny::uiOutput(ns("receipt")))),
    iq_details("Show all matches and what the numbers mean",
      DT::DTOutput(ns("table")),
      shiny::h2(class = "iq-details-title", "What the numbers mean"),
      iq_glossary(c("Confidence", "Lift", "Baskets together", "Support")),
      shiny::uiOutput(ns("coverage"))))
}

mod_recommendations_server <- function(id, published) {
  shiny::moduleServer(id, function(input, output, session) {
    rules <- published$rules
    total <- published$rules_meta$baskets
    products <- unique(rules[, .(product_code, product, baskets_with_product)])[order(-baskets_with_product)]
    choices <- stats::setNames(products$product_code, iq_name(products$product))
    shiny::updateSelectizeInput(session, "product", choices = choices, selected = products$product_code[[1L]], server = TRUE)

    # Quick picks for people who do not know a product name yet.
    popular <- head(products, 4L)
    output$popular <- shiny::renderUI(shiny::div(class = "iq-popular", shiny::span("Popular:"),
      lapply(seq_len(nrow(popular)), function(i) shiny::tags$button(type = "button", class = "iq-chip",
        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", session$ns("pick"), popular$product_code[[i]]),
        iq_name(popular$product[[i]])))))
    shiny::observeEvent(input$pick, {
      if (input$pick %in% products$product_code)
        shiny::updateSelectizeInput(session, "product", choices = choices, selected = input$pick, server = TRUE)
    })

    # Ranked by confidence: the share of this product's baskets that also held the other item.
    matches <- shiny::reactive(rules[product_code == shiny::req(input$product)][order(-confidence, -baskets_together)])
    selected <- shiny::reactive(products[product_code == shiny::req(input$product)])

    output$receipt <- shiny::renderUI({
      rows <- head(matches(), 20L)
      p <- selected()
      shiny::req(nrow(p) == 1L)
      if (!nrow(rows)) return(iq_empty("No matches yet", "Nothing is bought with this product often enough to show."))
      top <- rows[1L]
      rest <- rows[-1L]
      shiny::tags$section(class = "iq-receipt", `aria-label` = paste("Bought with", iq_name(p$product)),
        shiny::div(class = "iq-receipt-head",
          shiny::h2(paste(fmt_number(p$baskets_with_product), "orders had"), shiny::strong(iq_name(p$product)))),
        shiny::div(class = "iq-receipt-top",
          shiny::div(class = "iq-receipt-top-line",
            shiny::span(class = "iq-receipt-rank", "1"),
            shiny::span(class = "iq-receipt-top-figure", fmt_pct(top$confidence, 0)),
            shiny::span(class = "iq-receipt-top-name", shiny::span("of them also had"), iq_name(top$with_product))),
          shiny::p(class = "iq-receipt-note", sprintf("%s orders had both, %s more often than if shoppers chose at random.",
            fmt_number(top$baskets_together), fmt_times(top$lift)))),
        if (nrow(rest)) shiny::tags$ol(start = 2, tabindex = "0", `aria-label` = "More items bought with it", lapply(seq_len(nrow(rest)), function(i) {
          r <- rest[i]
          shiny::tags$li(
            shiny::div(class = "iq-receipt-line",
              shiny::span(class = "iq-receipt-name", iq_name(r$with_product)),
              shiny::span(class = "iq-receipt-leader", `aria-hidden` = "true"),
              shiny::span(class = "iq-receipt-figure", fmt_pct(r$confidence, 0))),
            shiny::span(class = "iq-receipt-meta", paste(fmt_number(r$baskets_together), "orders had both")))
        })),
        NULL)
    })
    # Explains the receipt with the numbers on screen, so the example is always the real one.
    output$howto <- shiny::renderUI({
      top <- head(matches(), 1L)
      shiny::req(nrow(top) == 1L)
      pct <- round(100 * top$confidence)
      shiny::tags$section(class = "iq-howto-card", shiny::h2("How to read the receipt"), shiny::tags$dl(class = "iq-howto",
        shiny::tags$dt(paste0(pct, "%")), shiny::tags$dd(sprintf("Out of every 100 orders with %s, %d also had %s.",
          iq_name(top$product), pct, iq_name(top$with_product))),
        shiny::tags$dt(fmt_number(top$baskets_together)), shiny::tags$dd("Real orders that had both. More orders, more reason to trust it."),
        shiny::tags$dt(fmt_times(top$lift)), shiny::tags$dd("How much more often they are bought together than if shoppers picked at random.")))
    })
    output$table <- DT::renderDT({
      rows <- data.table::copy(matches())[, with_product := iq_name(with_product)]
      iq_table(rows, c(with_product = "Also bought", confidence = "Share of baskets", lift = "Times more than chance",
        baskets_together = "Baskets together", support = "Share of all baskets"),
        percent = c("confidence", "support"), times = "lift", counts = "baskets_together", page = 5L)
    })
    output$coverage <- shiny::renderUI({
      m <- published$rules_meta
      shiny::p(class = "help-copy", sprintf(paste("The search covers %s products: those bought together with another product",
        "in at least %s of all %s orders. Rarer pairs have too few orders to trust."),
        fmt_number(m$products), fmt_pct(m$support), fmt_number(total)))
    })
  })
}
