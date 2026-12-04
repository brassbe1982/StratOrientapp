## Module tests with shiny::testServer(); estimations run synchronously here.
withr_async_off <- function() { old <- options(stratorientapp.async = FALSE); old }

loaded_state <- function(kind = "wbes", spec = NULL) {
  st <- app_state()
  ex <- app_demo_data(kind, n = 1500)
  shiny::isolate({
    st$data <- ex$data; st$roles <- ex$roles; st$label <- ex$label; st$sim_spec <- ex$spec
    if (!is.null(spec %||% ex$spec)) {
      b <- app_build_index(ex$data, spec %||% ex$spec, ex$roles$weights)
      st$spec <- b$spec; st$built <- b$data; st$cells <- b$cells; st$design <- b$design
    }
  })
  st
}

test_that("data module loads the examples and records column roles", {
  st <- app_state()
  testServer(mod_data_server, args = list(state = st), {
    session$setInputs(source = "wbes")
    session$setInputs(load = 1)
    expect_equal(nrow(state$data), nrow(app_demo_data("wbes")$data))
    expect_equal(state$roles$cluster, "survey")
    expect_match(output$label, "WBES example")
    session$setInputs(cluster = "iso3")
    expect_equal(state$roles$cluster, "iso3")
    session$setInputs(source = "sim", sim_n = 900, sim_seed = 2)
    session$setInputs(load = 2)
    expect_equal(nrow(state$data), 900L)
    expect_s3_class(state$sim_spec, "so_index")
    expect_null(state$spec)
  })
})

test_that("data module reads an uploaded file", {
  st <- app_state()
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(firm_id = 1:6, w = 1, a = c(0, 1, 0, 1, 1, 0), b = c(1, 1, 0, 0, 1, 0)), f,
                   row.names = FALSE)
  testServer(mod_data_server, args = list(state = st), {
    session$setInputs(source = "upload", prepare = FALSE,
                      file = data.frame(name = "firms.csv", size = file.size(f), type = "text/csv", datapath = f))
    session$setInputs(load = 1)
    expect_equal(nrow(state$data), 6L)
    expect_equal(state$label, "firms.csv")
    expect_equal(state$roles$id, "firm_id")
  })
})

test_that("index module builds catalogue, custom and simulated indices", {
  st <- loaded_state("wbes")
  testServer(mod_index_server, args = list(state = st), {
    session$setInputs(type = "catalogue", catalogue = "S-FIN")
    session$setInputs(build = 1)
    expect_equal(state$spec$name, "S_FIN")
    expect_s3_class(state$design, "so_design")
    expect_equal(nrow(state$built) + state$n_dropped, nrow(state$data))
    session$setInputs(type = "custom", name = "Mkt", components = c("iCert", "web"), labels = "CERT, WEB")
    session$setInputs(build = 2)
    expect_equal(state$spec$name, "Mkt")
    expect_equal(names(state$spec$components), c("CERT", "WEB"))
    ## the simulated index needs simulated data: error notification, state unchanged
    session$setInputs(type = "sim")
    session$setInputs(build = 3)
    expect_equal(state$spec$name, "Mkt")
  })
})

test_that("configurations and dominance modules", {
  st <- loaded_state("wbes", StratOrient::so_catalogue_index("S-FIN"))
  testServer(mod_cells_server, args = list(state = st), {
    session$setInputs(by = "", small = 50, trend_by = "year")
    expect_equal(sum(cells()$n), nrow(state$built))
    session$setInputs(by = "wb_region")
    expect_true(length(unique(cells()$group)) > 1L)
  })
  testServer(mod_dominance_server, args = list(state = st), {
    session$setInputs(outcomes = c("lnSales_usd", "sales_growth"))
    session$setInputs(go = 1)
    expect_s3_class(res()$dom, "so_dominance")
    expect_equal(names(res()$dom), c("lnSales_usd", "sales_growth"))
    expect_true(length(res()$pareto$frontier) >= 1L)
  })
})

test_that("effects module estimates, clusters and stores the fit", {
  old <- withr_async_off(); on.exit(options(old))
  st <- loaded_state("wbes", StratOrient::so_catalogue_index("S-FIN"))
  testServer(mod_causal_server, args = list(state = st), {
    session$setInputs(method = "dr", panel = "interaction", outcomes = "lnSales_usd",
                      controls = c("firm_age", "log_emp"), sector = "sector", country = "iso3", learner = "lm",
                      folds = 3, trim = 0, seed = 42, cluster = "survey", label = "DR interaction")
    session$setInputs(run = 1)
    expect_true("DR interaction" %in% names(state$fits))
    f <- state$fits[["DR interaction"]]
    expect_equal(f$baseline, state$design$interaction$baseline)
    expect_true(all(!is.na(f$results$SE_cluster)))
    expect_match(output$status, "DR interaction")
    session$setInputs(method = "joint", label = "")
    session$setInputs(run = 2)
    expect_equal(length(state$fits), 2L)
    expect_equal(state$fits[[2]]$method, "aipw_joint")
  })
})

test_that("results module compares fits and exports tables", {
  old <- withr_async_off(); on.exit(options(old))
  st <- loaded_state("sim")
  sm <- shiny::isolate(st$built)
  a <- app_run_effects(sm, shiny::isolate(st$spec), "y", controls = c("x1", "x2", "x3"), weights = "w",
                       cluster = "country", label = "A")
  b <- app_run_effects(sm, shiny::isolate(st$spec), "y", method = "dml", controls = c("x1", "x2", "x3"),
                       weights = "w", label = "B")
  shiny::isolate(st$fits <- list(A = a, B = b))
  dir <- tempfile("results"); dir.create(dir)
  utils::write.csv(data.frame(x = 1:2), file.path(dir, "tab.csv"), row.names = FALSE)
  saveRDS(a, file.path(dir, "saved_fit.rds"))
  testServer(mod_results_server, args = list(state = st, results_dir = dir), {
    session$setInputs(fits = c("A", "B"), se = "auto", wide = TRUE, format = "md")
    expect_equal(attr(tab(), "se_type"), c(A = "SE_cluster", B = "SE_design"))
    expect_match(output$note, "A = SE_cluster")
    path <- output$dl_table
    expect_true(any(grepl("cluster-robust", readLines(path))))
    session$setInputs(saved_rds = file.path(dir, "saved_fit.rds"))
    session$setInputs(load_rds = 1)
    expect_equal(length(state$fits), 2L)   # same label "A": replaced, not duplicated
    f <- tempfile(fileext = ".rds"); saveRDS(list(C = b), f)
    session$setInputs(upload = data.frame(name = "c.rds", size = file.size(f), type = "", datapath = f))
    expect_true("C" %in% names(state$fits))
  })
})

test_that("map module computes statistics from the roles", {
  st <- loaded_state("wbes", StratOrient::so_catalogue_index("S-FIN"))
  testServer(mod_map_server, args = list(state = st), {
    session$setInputs(stat = "share", configuration = "1_1_1", outcome = "lnSales_usd", kind = "static")
    expect_true(all(stat()$value <= 1))
    expect_s3_class(static_map(), "ggplot")
    session$setInputs(stat = "mean")
    expect_true(all(stat()$value > 5))
    session$setInputs(stat = "n")
    expect_equal(sum(stat()$n), nrow(state$data))
    expect_true(file.exists(output$dl_png))
  })
})

test_that("copula module fits through TriCopula", {
  skip_if_not_installed("TriCopula"); skip_on_cran()
  old <- withr_async_off(); on.exit(options(old))
  st <- loaded_state("wbes", StratOrient::so_catalogue_index("S-FIN"))
  testServer(mod_copula_server, args = list(state = st), {
    session$setInputs(outcomes = c("lnSales_usd", "sales_growth", "emp_growth"), controls = c("firm_age", "log_emp"),
                      arms = c("1_0_0", "1_1_1"), margins = "gaussian", copula = "gaussian", dependence = "constant")
    session$setInputs(run = 1)
    expect_s3_class(cp(), "so_copula")
    expect_match(output$status, "gaussian copula")
  })
})
