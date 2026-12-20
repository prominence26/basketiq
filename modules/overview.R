IQ_KDD <- list(
  list("Selection", "Two years of invoices from a UK online gift shop, split into 2009-10 and 2010-11."),
  list("Cleaning", "Removed cancelled orders, returns, postage and fee lines, blank names and repeats."),
  list("Transformation", "Turned each invoice into a basket: the set of products bought together."),
  list("Mining", "Found products often bought together, with Apriori, ECLAT, FP-Growth, RElim and SaM."),
  list("Evaluation", "Scored the rules, timed the algorithms and checked the rules on the next year."))

mod_overview_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$section(class = "iq-feature",
      shiny::div(class = "iq-feature-text",
        shiny::h1(class = "iq-title", shiny::HTML("Which products do customers buy <span class=\"iq-nowrap\"><em>together</em>?</span>")),
        shiny::p(class = "iq-lede", "A shop that knows this can suggest the right add-on, build bundles and put related items side by side. BasketIQ finds those pairs in two years of real online orders."),
        shiny::div(class = "iq-feature-actions", iq_nav_button("recommendations", "Look up a product", "btn btn-primary")),
        shiny::uiOutput(ns("facts"))),
      shiny::uiOutput(ns("example"), class = "iq-feature-visual")),
    shiny::uiOutput(ns("cards")),
    shiny::tags$section(class = "iq-steps-wrap",
      shiny::h2(class = "iq-section-title", "How we got there"),
      shiny::tags$ol(class = "iq-steps", lapply(IQ_KDD, function(step) shiny::tags$li(class = "iq-reveal",
        shiny::strong(step[[1]]), shiny::span(step[[2]]))))),
    iq_details("Show the cleaning steps, top products and word list",
      shiny::div(class = "iq-card-grid",
        shiny::div(shiny::h2(class = "iq-details-title", "Cleaning steps"), DT::DTOutput(ns("cleaning"))),
        shiny::div(shiny::h2(class = "iq-details-title", "Most common products"), shiny::uiOutput(ns("top")))),
      shiny::h2(class = "iq-details-title", "Words used in this app"), iq_glossary()))
}

mod_overview_server <- function(id, published) {
  shiny::moduleServer(id, function(input, output, session) {
    d <- published$dataset
    rules <- published$rules
    # The featured example is the strongest common pair in the data, not a made-up one.
    example <- rules[!pair & confidence >= .6][order(-baskets_together)][1L]
    full <- published$summary[fraction == 1 & support == min(support)][order(median_sec)]
    held <- published$holdout[, mean(result == "Held up")]

    output$facts <- shiny::renderUI(shiny::tags$dl(class = "iq-facts-row",
      shiny::div(shiny::tags$dt(fmt_number(d$baskets)), shiny::tags$dd("orders")),
      shiny::div(shiny::tags$dt(fmt_number(d$products)), shiny::tags$dd("products")),
      shiny::div(shiny::tags$dt(paste0(format(as.Date(d$raw$start), "%Y"), "–", format(as.Date(d$raw$end), "%Y"))),
        shiny::tags$dd(paste(format(as.Date(d$raw$start), "%b %Y"), "to", format(as.Date(d$raw$end), "%b %Y"))))))

    output$example <- shiny::renderUI(shiny::tags$figure(class = "iq-receipt iq-receipt-mini",
      `aria-label` = "An example from the data",
      shiny::div(class = "iq-receipt-head", shiny::h2(paste(fmt_number(example$baskets_with_product), "orders had"),
        shiny::strong(iq_name(example$product)))),
      shiny::div(class = "iq-receipt-top",
        shiny::div(class = "iq-receipt-top-line",
          shiny::span(class = "iq-receipt-top-figure", `data-count` = round(100 * example$confidence), fmt_pct(example$confidence, 0)),
          shiny::span(class = "iq-receipt-top-name", shiny::span("of them also had"), iq_name(example$with_product))),
        shiny::p(class = "iq-receipt-note", sprintf("%s orders had both, %s more often than chance.",
          fmt_number(example$baskets_together), fmt_times(example$lift))))))

    output$cards <- shiny::renderUI({
      card <- function(page, figure, title, text) shiny::tags$button(type = "button", class = "iq-card iq-reveal",
        `data-iq-page` = page, shiny::span(class = "iq-card-figure", figure), shiny::strong(title), shiny::span(text),
        shiny::span(class = "iq-card-link", paste("Open", tolower(IQ_PAGES[[page]])), iq_icon("arrow", 16)))
      shiny::div(class = "iq-cards",
        card("recommendations", fmt_number(published$rules_meta$products), "products to look up",
          "Pick one and see what customers bought with it, ranked by real orders."),
        card("benchmark", full$algorithm[[1L]], "was the fastest of 5",
          sprintf("All five found the same %s combinations. %s was %s slower.", fmt_number(full$itemset_count[[1L]]),
            full$algorithm[[nrow(full)]], fmt_times(full$median_sec[[nrow(full)]] / full$median_sec[[1L]]))),
        card("validation", fmt_pct(held, 0), "still held a year later",
          sprintf("%s of %s patterns found in 2009-10 were still true in 2010-11.",
            fmt_number(sum(published$holdout$result == "Held up")), fmt_number(nrow(published$holdout)))))
    })

    output$cleaning <- DT::renderDT({
      steps <- data.table::copy(published$cleaning)[removed > 0 | step == "Original invoice lines"]
      iq_table(steps, c(step = "Step", removed = "Lines removed", remaining = "Lines left"), page = 10L,
        counts = c("removed", "remaining"), search = FALSE)
    })
    output$top <- shiny::renderUI({
      top <- published$top_products
      shiny::div(class = "iq-list", lapply(seq_len(nrow(top)), function(i) {
        shiny::div(class = "iq-list-row", shiny::span(iq_name(top$description[i])),
          shiny::span(shiny::strong(fmt_pct(top$support[i])), shiny::tags$small(paste(fmt_number(top$count[i]), "orders"))))
      }))
    })
  })
}
