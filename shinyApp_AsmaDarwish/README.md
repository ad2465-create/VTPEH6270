# COVID-19 Paxlovid Access Explorer — Shiny App
### VTPEH 6270 Check Point 07 · Asma Darwish

---

## Files
```
shiny_app/
├── app.R                            # Complete Shiny application
├── COVID-19_Treatments_20260127.csv # HHS Treatment Locator dataset
└── README.md                        # This file
```

## Required R packages

Install once from the R console:

```r
install.packages(c("shiny", "dplyr", "ggplot2", "scales", "broom"))
```

## Run locally

```r
# Option A — from RStudio
# Open app.R and click "Run App"

# Option B — from R console
setwd("path/to/shiny_app")
shiny::runApp()

# Option C — one-liner
shiny::runApp("path/to/shiny_app")
```

## Deploy to shinyapps.io

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(
  name   = "YOUR_ACCOUNT",
  token  = "YOUR_TOKEN",
  secret = "YOUR_SECRET"
)
rsconnect::deployApp("path/to/shiny_app")
```

Credentials are at: https://www.shinyapps.io → Account → Tokens

## App structure

| Tab | Content | Interactivity |
|-----|---------|--------------|
| Overview | 4 metric cards, two summary charts, key finding | Static |
| Data Exploration | Antiviral availability charts | Dropdown (antiviral), radio (chart type), dropdown (state filter) |
| Statistical Results | Contingency table, test summary, forest plot, logistic regression | Static |
| Power Simulation | Histogram + power curve | 4 sliders + Run button |
| About | Data source, methods, references | Static |

## Research question
Are sites that offer telehealth services more likely to stock Paxlovid (nirmatrelvir/ritonavir)
than sites that do not offer telehealth, among U.S. COVID-19 treatment providers?

**Result:** OR ≈ 34 (95% CI [24.8, 47.1], p < 0.001) — telehealth sites are ~34× more likely
to stock Paxlovid.
