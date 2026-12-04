test_that("the app object and UI build", {
  app <- stratorient_app()
  expect_s3_class(app, "shiny.appobj")
  html <- as.character(app_ui(NULL))
  for (tab in c("Data", "Index", "Configurations", "Dominance", "Effects", "Results", "Map", "Copula", "About"))
    expect_match(html, paste0(">", tab, "<"), fixed = TRUE)
  expect_match(html, "Natural Earth", fixed = TRUE)
  expect_match(html, "10.1109/GCET68529.2025.11450624", fixed = TRUE)
  expect_true(file.exists(system.file("app", "app.R", package = "StratOrientapp")))
  ## every input and output id is unique (a shared id silently breaks the page)
  ids <- regmatches(html, gregexpr(" id=\"[^\"]+\"", html))[[1]]
  dup <- unique(ids[duplicated(ids)])
  expect_equal(dup, character(0))
})

test_that("the full server starts with initial data", {
  ex <- app_demo_data("wbes")
  testServer(function(input, output, session) { state <- app_server(input, output, session, initial = ex) }, {
    expect_equal(nrow(state$data), nrow(ex$data))
    expect_equal(state$roles$cluster, "survey")
  })
})

test_that("background estimation with mirai returns the same fit", {
  skip_on_cran()
  ## the background process must find the installed package (true when the app runs)
  probe <- mirai::call_mirai(mirai::mirai(requireNamespace("StratOrientapp", quietly = TRUE)))$data
  skip_if_not(isTRUE(probe), "StratOrientapp is not installed in a library the background process sees")
  sm <- app_demo_data("sim", n = 1200, seed = 8)
  args <- list(data = sm$data, spec = sm$spec, outcomes = "y", controls = c("x1", "x2", "x3"), weights = "w",
               cluster = "country")
  m <- mirai::mirai(do.call(fun, args), fun = app_run_effects, args = args)
  r <- mirai::call_mirai(m)$data
  expect_s3_class(r, "so_ate")
  expect_equal(r$results, do.call(app_run_effects, args)$results)
})
