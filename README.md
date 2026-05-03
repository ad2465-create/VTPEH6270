# Telehealth Status and Paxlovid Availability at U.S. COVID-19 Treatment Sites

## Author
Asma Darwish  
VTPEH 6270 — Final Project, 2026

## Project Description
This project investigates whether telehealth status is independently associated 
with Paxlovid availability among U.S. COVID-19 treatment provider sites, after 
adjusting for pharmacist prescribing authority and PAP site enrolment. The 
analysis uses the HHS COVID-19 Treatment Locator dataset (n = 64,237 sites, 
January 2026) and includes logistic regression, chi-squared testing, Fisher's 
exact test, and simulation-based power analysis.

## Repository Structure
- `FinalReport_AsmaDarwish/` — R Markdown source, PDF report, and data file
- `shinyApp_AsmaDarwish/` — Interactive Shiny application and data file

## Data
- `COVID-19_Treatments_20260127.csv` — U.S. HHS COVID-19 Treatment Locator 
  dataset downloaded from HealthData.gov. Contains binary indicators for 
  antiviral availability, telehealth capability, pharmacist prescribing 
  authority, and PAP enrolment across 64,237 provider locations.

## Required R Packages
- `shiny`
- `dplyr`
- `ggplot2`
- `scales`
- `broom`

## How to Run

### Final Report
1. Open `Final_Report_AsmaDarwish.Rmd` in RStudio
2. Ensure `COVID-19_Treatments_20260127.csv` is in the same folder
3. Click **Knit** to reproduce the PDF report

### Shiny App
1. Open `app.R` in RStudio
2. Ensure `COVID-19_Treatments_20260127.csv` is in the same folder
3. Click **Run App**

## Shiny App Link
[https://5he57l-asma-darwish.shinyapps.io/shiny_app/]

## Key Findings
- Telehealth sites are ~34× more likely to stock Paxlovid than non-telehealth 
  sites (OR = 33.80, 95% CI [24.77, 47.08], p < 0.001)
- This association persists after adjustment for pharmacist prescribing 
  authority and PAP enrolment

## AI Use Disclosure
Claude was used to assist in troubleshooting and debugging R code for 
visualisations and logistic regression output formatting. All analytical 
decisions, including choice of covariates, model specifications, and 
interpretation, were made by the author and verified manually.
