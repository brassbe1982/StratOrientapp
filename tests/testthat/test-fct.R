test_that("example data sets load with roles", {
  ex <- app_demo_data("wbes")
  expect_s3_class(ex$data, "data.frame")
  expect_equal(ex$roles$weights, "w"); expect_equal(ex$roles$cluster, "survey"); expect_equal(ex$roles$iso3, "iso3")
  sm <- app_demo_data("sim", n = 800, seed = 3)
  expect_equal(nrow(sm$data), 800L)
  expect_s3_class(sm$spec, "so_index")
  expect_true(sm$spec$name %in% names(sm$data))
  sm_tab <- app_data_summary(ex$data, ex$roles)
  expect_equal(sm_tab$value[sm_tab$item == "Clusters"], "12 (survey)")
})

test_that("files are read by extension; bad files are rejected", {
  d <- data.frame(a = 1:4, b = c(0, 1, 1, 0), s = c("x", "y", "x", "y"))
  for (ext in c("csv", "rds", "rda")) {
    f <- tempfile(fileext = paste0(".", ext))
    switch(ext, csv = utils::write.csv(d, f, row.names = FALSE), rds = saveRDS(d, f), rda = save(d, file = f))
    r <- app_read_data(f)
    expect_equal(dim(r), c(4L, 3L)); expect_equal(r$b, d$b)
  }
  ## the original name sets the reader (shiny datapaths keep the extension)
  f <- tempfile(fileext = ".csv"); utils::write.csv(d, f, row.names = FALSE)
  expect_equal(nrow(app_read_data(f, "upload.csv")), 4L)
  f2 <- tempfile(fileext = ".xyz"); writeLines("a", f2)
  expect_error(app_read_data(f2), "Unsupported file type")
  f3 <- tempfile(fileext = ".rds"); saveRDS(1:3, f3)
  expect_error(app_read_data(f3), "does not contain a data frame")
  skip_if_not_installed("haven")
  f4 <- tempfile(fileext = ".dta"); haven::write_dta(d, f4)
  expect_equal(app_read_data(f4)$b, d$b)
})

test_that("roles and column types are guessed", {
  d <- data.frame(idstd = 1:5, wt_rs = 1, survey = "A", iso3 = c("FRA", "DEU", "FRA", "XKX", NA),
                  year = 2019L, b = c(0, 1, 0, 1, NA), x = rnorm(5), stringsAsFactors = FALSE)
  r <- app_guess_roles(d)
  expect_equal(r[c("weights", "id", "cluster", "iso3", "year")],
               list(weights = "wt_rs", id = "idstd", cluster = "survey", iso3 = "iso3", year = "year"))
  expect_null(app_guess_roles(transform(d, iso3 = "France"))$iso3)
  expect_equal(app_binary_columns(d), "b")
  expect_equal(app_numeric_columns(d), c("idstd", "x"))
  expect_true("survey" %in% app_factor_columns(transform(d, survey = c("A", "B", "A", "B", "A"))))
})

test_that("custom and catalogue indices build with a design", {
  ex <- app_demo_data("wbes")
  spec <- app_custom_index("my-fin", c("ChecAndORSavAccOwnshp", "OverDraftFacility", "k8"), c("ACC", "OVD", "LOAN"))
  expect_equal(spec$name, "my_fin"); expect_equal(spec$K, 3L)
  b <- app_build_index(ex$data, spec, weights = "w")
  expect_equal(nrow(b$data) + b$n_dropped, nrow(ex$data))
  expect_s3_class(b$design, "so_design")
  expect_identical(b$spec$design, b$design)
  expect_equal(sum(b$cells$n), nrow(b$data))
  expect_error(app_custom_index("x", "k8"), "2 to 5")
  cat_b <- app_build_index(ex$data, StratOrient::so_catalogue_index("S-FIN"), weights = NULL)
  expect_true("S_FIN" %in% names(cat_b$data))
  expect_true(length(app_index_choices()) >= 5L)
  ## a simulated index keeps its own design
  sm <- app_demo_data("sim", n = 800)
  expect_silent(bs <- app_build_index(sm$data, sm$spec, "w"))
})

test_that("effects, clustered SEs and contrasts", {
  sm <- app_demo_data("sim", n = 1500, seed = 5)
  f <- app_run_effects(sm$data, sm$spec, "y", controls = c("x1", "x2", "x3"), sector = "sector",
                       country = "country", learner = "lm", cluster = "country", id = "firm_id", weights = "w",
                       label = "DR test")
  expect_s3_class(f, "so_ate")
  expect_true("SE_cluster" %in% names(f$results))
  expect_equal(f$label, "DR test")
  f0 <- app_run_effects(sm$data, sm$spec, "y", controls = c("x1", "x2", "x3"), learner = "lm", weights = "w",
                        trim = 0)
  expect_false("SE_cluster" %in% names(f0$results)); expect_null(f0$settings$trim)
  ct <- app_contrasts(f)
  expect_true("Superadditivity (all components)" %in% ct$Contrast)
  expect_true("SE_cluster" %in% names(ct))
  j <- app_run_effects(sm$data, sm$spec, "y", method = "joint", controls = c("x1", "x2", "x3"), learner = "lm",
                       weights = "w")
  cj <- app_contrasts(j)
  ## re-based "given" contrasts equal the contrast computed with the package's own algebra
  given1 <- StratOrient::so_contrast_superadditivity(3, given = 1)
  manual <- StratOrient::so_contrast(c(given1$coef, stats::setNames(-sum(given1$coef), given1$baseline)), "0_0_0")
  ref <- StratOrient::so_contrast_test(j, manual)
  nm <- sprintf("Superadditivity given %s", names(sm$spec$components)[1])
  expect_equal(cj$Surplus[cj$Contrast == nm], ref$Surplus)
  expect_equal(cj$SE_design[cj$Contrast == nm], ref$SE_design)
  for (k in c("lm", "forest", "deep", "stack")) expect_s3_class(app_learner(k), "so_learner")
})

test_that("report table helpers", {
  sm <- app_demo_data("sim", n = 1500, seed = 6)
  a <- app_run_effects(sm$data, sm$spec, "y", controls = c("x1", "x2", "x3"), weights = "w", cluster = "country")
  b <- app_run_effects(sm$data, sm$spec, "y", method = "dml", controls = c("x1", "x2", "x3"), weights = "w")
  t1 <- app_effects_table(list(A = a, B = b))
  expect_equal(attr(t1, "se_type"), c(A = "SE_cluster", B = "SE_design"))
  t2 <- app_effects_table(list(A = a, B = b), se = "SE_cluster", wide = TRUE)  # B falls back, no warning shown
  expect_equal(names(t2), c("outcome", "target", "A", "B"))
  f <- tempfile(fileext = ".rds"); saveRDS(list(A = a, B = b, junk = 1), f)
  expect_equal(names(app_read_fits(f)), c("A", "B"))
  saveRDS(a, f); expect_length(app_read_fits(f, "one.rds"), 1L)
})

test_that("figures build without warnings", {
  ex <- app_demo_data("wbes")
  b <- app_build_index(ex$data, StratOrient::so_catalogue_index("S-FIN"), "w")
  expect_no_warning(ggplot2::ggplot_build(app_plot_cells(b$cells)))
  wm <- StratOrient::so_wmeans(b$data, b$spec, c("lnSales_usd", "sales_growth"))
  dom <- StratOrient::so_dominance(wm)
  expect_no_warning(ggplot2::ggplot_build(app_plot_dominance(dom, "sales_growth")))
  f <- app_run_effects(b$data, b$spec, "lnSales_usd", controls = c("firm_age", "log_emp"), weights = "w",
                       cluster = "survey", id = "idstd")
  expect_no_warning(ggplot2::ggplot_build(app_plot_effects(app_effects_table(list(DR = f)))))
})

test_that("maps: country statistics, Natural Earth join, static and interactive maps", {
  ly <- app_map_layers()
  expect_s3_class(ly$countries, "sf")
  expect_true(all(c("FRA", "NOR", "XKX", "PSE", "SOM") %in% ly$countries$iso3))
  expect_match(ly$source, "Natural Earth")
  ## every WBES economy but Cabo Verde has a polygon or a point
  miss <- setdiff(unique(StratOrient::wbes_countries$iso3), c(ly$countries$iso3, ly$points$iso3))
  expect_equal(miss, "CPV")
  ex <- app_demo_data("wbes")
  b <- app_build_index(ex$data, StratOrient::so_catalogue_index("S-FIN"), "w")
  s1 <- app_country_stat(b$data, "iso3", "share", spec = b$spec, configuration = "1_1_1", weights = "w")
  expect_true(all(s1$value >= 0 & s1$value <= 1))
  i <- b$data$iso3 == s1$iso3[1]
  expect_equal(s1$value[1], stats::weighted.mean(b$data$S_FIN[i] == "1_1_1", b$data$w[i]))
  s2 <- app_country_stat(ex$data, "iso3", "n")
  expect_equal(sum(s2$n), sum(!is.na(ex$data$iso3)))
  expect_error(app_country_stat(ex$data, "iso3", "share", configuration = "1_1_1"), "Build an index")
  j <- app_map_join(rbind(s2, data.frame(iso3 = c("CPV", "LCA"), value = 1, n = 1L)))
  expect_equal(j$unmapped, "CPV")
  expect_true("LCA" %in% j$points$iso3)
  expect_no_warning(ggplot2::ggplot_build(app_map_plot(j, "Firms")))
  m <- app_map_leaflet(j, "Firms")
  expect_s3_class(m, "leaflet")
  ## no tile layer: only polygons, markers, legend and the credit control
  calls <- vapply(m$x$calls, `[[`, "", "method")
  expect_false(any(grepl("Tile", calls)))
})

test_that("copula model runs through TriCopula", {
  skip_if_not_installed("TriCopula")
  skip_on_cran()
  ex <- app_demo_data("wbes")
  b <- app_build_index(ex$data, StratOrient::so_catalogue_index("S-FIN"), "w")
  cp <- app_run_copula(b$data, b$spec, c("lnSales_usd", "sales_growth", "emp_growth"),
                       controls = c("firm_age", "log_emp"), arms = c("1_0_0", "1_1_1"), weights = "w")
  expect_s3_class(cp, "so_copula")
  expect_equal(nrow(cp$effects), 6L)
  expect_error(app_run_copula(b$data, b$spec, c("lnSales_usd", "sales_growth"), controls = "firm_age"),
               "exactly three")
})

test_that("about information", {
  expect_length(app_citations(), 4L)
  expect_match(app_citations()[1], "10.1016/j.joitmc.2024.100354", fixed = TRUE)
  v <- app_versions()
  expect_equal(v$version[v$package == "StratOrient"], as.character(utils::packageVersion("StratOrient")))
})
