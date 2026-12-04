# StratOrientapp

Interactive 'shiny' platform for **StratOrient**: configurational analysis of
firm strategic orientation and its implications for firm performance, with
World Bank Enterprise Surveys (WBES) data.

## Install and run

```r
# install.packages("remotes")
remotes::install_github("brassbe1982/StratOrient")
remotes::install_github("brassbe1982/TriCopula")      # optional: Copula tab
remotes::install_github("brassbe1982/StratOrientapp")
StratOrientapp::run_stratorient_app()
```

Options: `options(stratorientapp.results_dir = "<folder>")` offers saved
`.rds` effect fits and `.csv` tables in the Results tab;
`options(stratorientapp.async = FALSE)` runs estimations in the app process
(by default they run in a background R process with 'mirai').
For deployment (Posit Connect, shinyapps.io) use `inst/app/app.R`.

## Tabs

| Tab | What it does |
|---|---|
| Data | WBES example (simulated), simulated configurations, or your own file (CSV, Stata, RDS, RData); optional preparation of a Standardized Dataset extract; column roles (weights, firm id, cluster, ISO3, year) |
| Index | catalogue index (S-FIN, S-MKT, S-TECH, S-GOV, S-MGT, S-GRN), your own 2 to 5 binary components, or the simulated index; configurations and the causal design chosen from cell sizes |
| Configurations | cell audit (weighted shares, small cells), by group, trends |
| Dominance | weighted means, dominance matrices, Pareto frontier, multidimensional dominance score |
| Effects | cross-fitted DR, DML or joint multi-valued AIPW; linear, forest, deep-forest or stacked learners; trimming; **survey-clustered standard errors**; complementarity contrasts; propensity overlap |
| Results | compare fits, publication tables (CSV, LaTeX, Markdown, HTML, Word) with a note naming the standard errors, effect plots, saved fits and tables |
| Map | share in a configuration, mean outcome or number of firms by economy; publication map (PNG/PDF) and interactive map |
| Copula | trivariate copula regression of three outcomes with 'TriCopula' |
| About | author, funder, citations, versions |

## Data and maps

WBES microdata are licensed by the World Bank and are **not** included. Load
your own copy: uploaded files stay in the R session's memory and are never
written elsewhere. The built-in example data are simulated.

Maps use **Natural Earth** boundaries (public domain) bundled with the
package (`inst/extdata`, built by `data-raw/ne_countries.R`), with **no
third-party map tiles**, so maps can be published without licence
restrictions. 180 of the 181 WBES economies are drawn (Cabo Verde has no
boundary at this scale).

## Citation

- Niankara, I. (2024). Evaluating the influence of digital strategy on the
  interplay between quality certification and sales performance using data
  science and machine learning algorithms. *Journal of Open Innovation:
  Technology, Market, and Complexity*, 10(3), 100354.
  <https://doi.org/10.1016/j.joitmc.2024.100354>
- Niankara, I., et al. (2025). GCET 2025, IEEE.
  <https://doi.org/10.1109/GCET68529.2025.11450624>

Author and maintainer: Ibrahim Niankara. Funder: BRASS Digital Lab. Part of
the Strategic Orientation Economics research programme; supports the doctoral
course *Advanced Economics of Strategy* (0501750) at Al Ain University.
License: MIT.
