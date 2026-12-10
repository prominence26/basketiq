# Tests for the demo app. It must run from the published files alone.
iq_test_modules <- function() {
  env <- new.env(parent = globalenv())
  for (name in c("shell", "shared"))
    sys.source(mba_path("modules", paste0(name, ".R")), envir = env, keep.source = FALSE)
  env
}

test_that("hold-out outcomes get plain-word labels", {
  ui <- iq_test_modules()
  expect_equal(ui$iq_holdout_label(c("Stable", "Unstable", "Unevaluable: consequent absent")),
    c("Held up", "Weakened", "Not enough data"))
})

test_that("a missing published folder gives a clear message", {
  ui <- iq_test_modules()
  expect_error(ui$iq_load_published(tempfile()), "publish_results.R")
})

test_that("the published results load and are consistent", {
  skip_if_not(file.exists(mba_path("results", "published", "recommendations", "rules.csv")), "Results are not published")
  ui <- iq_test_modules()
  p <- ui$iq_load_published(mba_path("results", "published"))
  expect_true(is.character(p$rules$product_code))
  expect_true(all(p$rules$lift > 1 & p$rules$confidence <= 1))
  expect_false(anyNA(p$rules$product))
  expect_setequal(unique(p$summary$algorithm), unname(MBA_ALGORITHMS))
  expect_true(all(p$correctness$fully_validated))
  expect_setequal(unique(p$holdout$result), c("Held up", "Weakened", "Not enough data"))
  expect_false(anyNA(p$holdout$if_bought))
})

test_that("every page renders from the published results without errors", {
  skip_if_not(file.exists(mba_path("results", "published", "recommendations", "rules.csv")), "Results are not published")
  suppressWarnings(library(shiny)) # testServer attaches shiny; ignore its "built under R 4.6.2" note
  env <- new.env(parent = globalenv())
  for (name in c("shell", "shared", "overview", "recommendations", "benchmark", "validation"))
    sys.source(mba_path("modules", paste0(name, ".R")), envir = env, keep.source = FALSE)
  p <- env$iq_load_published(mba_path("results", "published"))
  theme <- function(session) session$userData$iq_theme <- shiny::reactive("light")
  shiny::testServer(env$mod_overview_server, args = list(published = p), {
    expect_match(as.character(output$facts$html), "39,734")
    expect_match(as.character(output$cards$html), "ECLAT")
  })
  shiny::testServer(env$mod_recommendations_server, args = list(published = p), {
    session$setInputs(product = "22386")
    expect_equal(matches()$with_product[[1L]], "JUMBO BAG RED RETROSPOT")
    expect_true(all(diff(matches()$confidence) <= 0))
    expect_match(as.character(output$receipt$html), "Jumbo Bag Red Retrospot")
    expect_match(as.character(output$receipt$html), "64%")
  })
  shiny::testServer(env$mod_benchmark_server, args = list(published = p), {
    theme(session)
    expect_equal(nrow(full()), 5L)
    expect_match(as.character(output$answer$html), "ECLAT")
    expect_match(as.character(output$ranking$html), "SaM")
    expect_true(length(output$scale) > 0)
  })
  shiny::testServer(env$mod_validation_server, args = list(published = p), {
    theme(session)
    session$setInputs(result = "Held up")
    expect_true(all(rows()$result == "Held up"))
    expect_true(length(output$lift) > 0)
    expect_match(as.character(output$hero$html), "86%")
    expect_match(as.character(output$examples$html), "Weakened")
  })
})
