# JABBA3 Shiny app

A step-by-step Shiny app for the JABBA3 Bayesian surplus production model (Henning Winker, github.com/Henning-Winker/JABBA3).

## Run

Open `app.R` in RStudio and click **Run App**, or in the R console:

```r
shiny::runApp("JABBA3App")
```

Packages needed: JABBA3, shiny, shinydashboard, ggplot2 (and patchwork, which some JABBA3 plots use).

## Files

- `app.R`: entry point.
- `R/`: one file per part, loaded automatically by Shiny: `ui.R` (layout), `helpers.R` (shared functions), `setup.R`, `explore.R`, `priors.R`, `model.R`, `run.R`, `results.R`, `checks.R`, `compare.R`, and `forecast.R`.
- `templates/`: data and life-history templates and the bigeye example files offered for download in Setup.

## Example data

Atlantic bigeye tuna (ICCAT), from the `iccat` dataset in JABBA3. Life-history values are the approximate bigeye biology given in the JABBA3 user guide (Selex chapter), which the guide describes as illustrative.
