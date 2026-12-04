# StratOrientapp 0.0.0.9003

* Stata files are read with `haven::zap_meta()` when 'haven' has it (2.6.0 or
  later, where `zap_formats()` is deprecated) and with `zap_formats()` otherwise,
  so neither version warns.

# StratOrientapp 0.0.0.9002

* Stata files uploaded in the Data tab are read as plain columns with 'haven'
  2.6.0 or later, which attaches a `haven_meta` object to every column (this
  failed one test on GitHub Actions). Tested against StratOrient 0.1.1.

# StratOrientapp 0.0.0.9001

* Requires StratOrient >= 0.1.0 (CRAN release candidate); all 129 tests pass against it.

# StratOrientapp 0.0.0.9000

First version (WP-8 of the StratOrient project), built on StratOrient
0.0.0.9008 (plug-in contract version 2).

* Tabs: Data, Index, Configurations, Dominance, Effects, Results, Map, Copula,
  About ('bslib' `page_navbar`; one module per tab, logic in tested `app_*()`
  functions).
* Effects and copula models run in a background R process ('mirai' with
  `shiny::ExtendedTask`), so long forest estimations do not block the app.
* Survey-clustered standard errors (`SE_cluster`) are offered and used by
  default in report tables when available.
* Maps with bundled Natural Earth boundaries (public domain) and no tile
  layer; publication maps as PNG or PDF.
* No microdata are bundled or stored.
