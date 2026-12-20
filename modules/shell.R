IQ_PAGES <- c(overview = "Overview", recommendations = "Recommendations",
  benchmark = "Benchmark", validation = "Validation")

iq_icon <- function(name, size = 18L) {
  paths <- c(
    overview = "M4 5h16M4 12h16M4 19h10",
    recommendations = "M3 10h18l-2 10H5zM7 10l5-7 5 7",
    benchmark = "M5 20V10m7 10V4m7 16v-7",
    validation = "M4 6h16v14H4zM4 10h16M9 15l2 2 4-4",
    moon = "M20 15a8.5 8.5 0 0 1-11-11 8.5 8.5 0 1 0 11 11z",
    search = "M10.5 4a6.5 6.5 0 1 0 0 13 6.5 6.5 0 0 0 0-13zm4.5 11 5 5",
    arrow = "M4 12h15m-6-6 6 6-6 6",
    chevron = "M9 6l6 6-6 6",
    layers = "M12 3l9 5-9 5-9-5zm-9 9 9 5 9-5m-18 4 9 5 9-5")
  path <- if (name %in% names(paths)) paths[[name]] else paths[["layers"]]
  htmltools::tag("svg", list(width = size, height = size, viewBox = "0 0 24 24", fill = "none",
    stroke = "currentColor", `stroke-width` = 1.5, `stroke-linecap` = "round", `stroke-linejoin` = "round",
    `aria-hidden` = "true", htmltools::tag("path", list(d = path))))
}

iq_nav_button <- function(page, label, class = "btn btn-outline-secondary") {
  shiny::tags$button(type = "button", class = class, `data-iq-page` = page, label, iq_icon("arrow", 16))
}

# One set of page links. On laptops it sits in the header; on phones CSS pins it to the bottom of the screen.
iq_shell <- function(pages) {
  tabs <- lapply(names(IQ_PAGES), function(page) shiny::actionLink(paste0("nav_", page),
    shiny::tagList(iq_icon(page, 20), shiny::span(IQ_PAGES[[page]])), class = "iq-tab", href = paste0("#", page)))
  bslib::page_fluid(title = IQ_NAME, lang = "en",
    theme = bslib::bs_theme(version = 5, primary = "#0A0A0A", base_font = bslib::font_collection("Instrument Sans", "Segoe UI", "system-ui", "sans-serif")),
    shiny::tags$head(shiny::tags$meta(name = "description", content = IQ_DESCRIPTION),
      shiny::tags$meta(name = "theme-color", content = "#f4f4f5"),
      shiny::tags$link(rel = "icon", href = IQ_LOGO, type = "image/svg+xml"),
      shiny::tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      shiny::tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
      shiny::tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=IBM+Plex+Mono:wght@400;500&family=Instrument+Sans:wght@400;500;600&display=swap"),
      shiny::tags$link(rel = "stylesheet", href = "https://cdn.jsdelivr.net/npm/lenis@1.3.30/dist/lenis.css"),
      shiny::tags$link(rel = "stylesheet", href = "styles.css?v=28"),
      # Motion libraries (pinned). The app works without them: motion.js checks they loaded.
      shiny::tags$script(src = "https://cdn.jsdelivr.net/npm/gsap@3.15.1/dist/gsap.min.js", defer = NA),
      shiny::tags$script(src = "https://cdn.jsdelivr.net/npm/gsap@3.15.1/dist/ScrollTrigger.min.js", defer = NA),
      shiny::tags$script(src = "https://cdn.jsdelivr.net/npm/gsap@3.15.1/dist/SplitText.min.js", defer = NA),
      shiny::tags$script(src = "https://cdn.jsdelivr.net/npm/lenis@1.3.30/dist/lenis.min.js", defer = NA),
      shiny::tags$script(src = "basketiq.js?v=13"),
      shiny::tags$script(src = "motion.js?v=2", defer = NA)),
    shiny::tags$a(class = "iq-skip", href = "#iq-main", "Skip to content"),
    shiny::tags$header(class = "iq-header",
      shiny::div(class = "iq-header-row",
        shiny::tags$a(class = "iq-brand", href = "#overview", `data-iq-page` = "overview",
          shiny::tags$img(src = IQ_LOGO, width = 28, height = 28, alt = ""), shiny::span(IQ_NAME)),
        shiny::tags$nav(class = "iq-tabs", `aria-label` = "Pages", tabs),
        shiny::tags$button(id = "iq-theme", type = "button", class = "iq-icon-button", title = "Dark mode",
          `aria-label` = "Dark mode", `aria-pressed` = "false", iq_icon("moon")))),
    shiny::tags$main(id = "iq-main", tabindex = "-1", class = "iq-main",
      do.call(shiny::tabsetPanel, c(list(id = "workspaces", type = "hidden", selected = "overview"), pages))),
    shiny::tags$footer(class = "iq-footer", shiny::tags$nav(`aria-label` = "Project links",
      Map(function(label, url) shiny::tags$a(href = url, target = "_blank", rel = "noopener", label), names(IQ_LINKS), IQ_LINKS))))
}
