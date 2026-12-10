# BasketIQ demo app. It only reads the small files in results/published/ (made by
# scripts/publish_results.R) and never mines, uploads or writes anything, so it can be
# hosted as is. All per-visitor state lives inside `server`.
MBA_ROOT <- normalizePath(getOption("mba.root", "."), winslash = "/", mustWork = TRUE)
local_library <- file.path(MBA_ROOT, ".runtime", "library")
if (dir.exists(local_library)) .libPaths(c(local_library, .libPaths()))
source(file.path(MBA_ROOT, "config", "settings.R"), local = TRUE, encoding = "UTF-8")
source(file.path(MBA_ROOT, "config", "branding.R"), local = TRUE, encoding = "UTF-8")
for (file in c("shell", "shared", "overview", "recommendations", "benchmark", "validation")) {
  source(file.path(MBA_ROOT, "modules", paste0(file, ".R")), local = TRUE, encoding = "UTF-8")
}

published <- iq_load_published()
pages <- names(IQ_PAGES)

ui <- iq_shell(list(
  shiny::tabPanel("Overview", value = "overview", mod_overview_ui("overview")),
  shiny::tabPanel("Product Recommendations", value = "recommendations", mod_recommendations_ui("recommendations")),
  shiny::tabPanel("Algorithm Benchmark", value = "benchmark", mod_benchmark_ui("benchmark", sort(unique(published$summary$support)))),
  shiny::tabPanel("Rule Validation", value = "validation", mod_validation_ui("validation"))))

server <- function(input, output, session) {
  for (id in pages) local({
    page <- id
    shiny::observeEvent(input[[paste0("nav_", page)]], {
      shiny::updateTabsetPanel(session, "workspaces", selected = page)
      session$sendCustomMessage("iq-page", page)
    })
  })
  session$userData$iq_theme <- shiny::reactive(input$iq_theme %||% "light")
  mod_overview_server("overview", published)
  mod_recommendations_server("recommendations", published)
  mod_benchmark_server("benchmark", published)
  mod_validation_server("validation", published)
}

shiny::shinyApp(ui, server)
