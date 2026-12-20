IQ_RANKS <- c("How often" = "confidence", "Times more than chance" = "lift", "Most orders" = "baskets_together")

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
        shiny::div(class = "iq-picker iq-picker-second",
          shiny::selectizeInput(ns("second"), "Also in the basket? (optional)", choices = NULL, width = "100%",
            options = list(placeholder = "Add a second product"))),
        shiny::div(class = "form-row iq-rec-controls",
          shiny::radioButtons(ns("rank"), "Rank by", inline = TRUE, choices = IQ_RANKS),
          shiny::sliderInput(ns("min_orders"), "Orders together, at least", min = 0, max = 1000, value = 0, step = 50, ticks = FALSE)),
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
    products <- unique(rules[pair == FALSE, .(product_code, product, baskets_with_product)])[order(-baskets_with_product)]
    names_of <- c(stats::setNames(rules$with_product, rules$with_code), stats::setNames(products$product, products$product_code))
    pairs <- data.table::as.data.table(do.call(rbind, strsplit(unique(rules[pair == TRUE, product_code]), "|", fixed = TRUE)))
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

    # The slider starts at the smallest count in the data, so its first position hides nothing.
    lowest <- floor(min(rules$baskets_together) / 50) * 50
    shiny::updateSliderInput(session, "min_orders", min = lowest, value = lowest)

    # The second picker only offers products that have a two-product rule with the first one.
    shiny::observeEvent(input$product, {
      partners <- if (nrow(pairs)) sort(unique(c(pairs[V1 == input$product, V2], pairs[V2 == input$product, V1]))) else character()
      partners <- partners[!is.na(names_of[partners])]
      shiny::updateSelectizeInput(session, "second", server = TRUE, selected = "",
        options = list(placeholder = if (length(partners)) "Add a second product" else "No common combos for this product"),
        choices = c("None" = "", stats::setNames(partners, iq_name(names_of[partners]))))
    })

    # Same key as the mining code: codes sorted in C (radix) order, joined by "|".
    basket <- shiny::reactive(paste(sort(c(shiny::req(input$product), input$second[nzchar(input$second)]), method = "radix"), collapse = "|"))
    matches <- shiny::reactive({
      rows <- rules[product_code == basket() & baskets_together >= (input$min_orders %||% 0)]
      data.table::setorderv(rows, c(input$rank %||% "confidence", "baskets_together"), -1L)[]
    })

    output$receipt <- shiny::renderUI({
      rows <- head(matches(), 20L)
      if (!nrow(rows)) return(iq_empty("No matches", "Nothing is bought with this often enough to show. Try a lower minimum."))
      rank <- input$rank %||% "confidence"
      figure <- switch(rank, lift = function(r) fmt_times(r$lift),
        baskets_together = function(r) fmt_number(r$baskets_together), function(r) fmt_pct(r$confidence, 0))
      lead <- switch(rank, lift = "more often than chance:", baskets_together = "orders also had", "of them also had")
      both <- if (grepl("|", rows$product_code[[1L]], fixed = TRUE)) "all three" else "both"
      top <- rows[1L]
      rest <- rows[-1L]
      shiny::tags$section(class = "iq-receipt", `aria-label` = paste("Bought with", iq_name(top$product)),
        shiny::div(class = "iq-receipt-head",
          shiny::h2(paste(fmt_number(top$baskets_with_product), "orders had"), shiny::strong(iq_name(top$product)))),
        shiny::div(class = "iq-receipt-top",
          shiny::div(class = "iq-receipt-top-line",
            shiny::span(class = "iq-receipt-rank", "1"),
            shiny::span(class = "iq-receipt-top-figure", figure(top)),
            shiny::span(class = "iq-receipt-top-name", shiny::span(lead), iq_name(top$with_product))),
          shiny::p(class = "iq-receipt-note", sprintf("%s orders had %s, %s of them, %s more often than if shoppers chose at random.",
            fmt_number(top$baskets_together), both, fmt_pct(top$confidence, 0), fmt_times(top$lift)))),
        if (nrow(rest)) shiny::tags$ol(start = 2, tabindex = "0", `aria-label` = "More items bought with it", lapply(seq_len(nrow(rest)), function(i) {
          r <- rest[i]
          shiny::tags$li(
            shiny::div(class = "iq-receipt-line",
              shiny::span(class = "iq-receipt-name", iq_name(r$with_product)),
              shiny::span(class = "iq-receipt-leader", `aria-hidden` = "true"),
              shiny::span(class = "iq-receipt-figure", figure(r))),
            shiny::span(class = "iq-receipt-meta", paste(fmt_number(r$baskets_together), "orders had", both)))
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
