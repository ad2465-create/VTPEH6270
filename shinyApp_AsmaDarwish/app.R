library(shiny)
library(dplyr)
library(ggplot2)
library(scales)
library(broom)

# ── Load & prepare data ───────────────────────────────────────────────────────
dat <- read.csv("COVID-19_Treatments_20260127.csv", stringsAsFactors = FALSE) %>%
  mutate(
    telehealth           = Is.Telehealth.Site      == "TRUE",
    paxlovid             = Has.Paxlovid            == "TRUE",
    lagevrio             = Has.Lagevrio            == "TRUE",
    veklury              = Has.Veklury             == "TRUE",
    pharmacist_prescribe = Pharmacist.Prescribing  == "TRUE",
    pap_site             = Is.PAP.Site             == "TRUE"
  )

n_total   <- nrow(dat)
n_tele    <- sum(dat$telehealth)
n_nontele <- sum(!dat$telehealth)

prop_tele_obs <- mean(dat$telehealth)
p0_obs        <- mean(dat$paxlovid[!dat$telehealth])
p1_obs        <- mean(dat$paxlovid[ dat$telehealth])

# ── Helpers ───────────────────────────────────────────────────────────────────
or_to_p1 <- function(p0, OR) {
  odds1 <- (p0 / (1 - p0)) * OR
  odds1 / (1 + odds1)
}

run_one_sim <- function(n, OR, noise_sd, p0 = p0_obs, prop_tele = prop_tele_obs) {
  p0n <- plogis(qlogis(p0) + rnorm(1, 0, noise_sd))
  p0n <- pmax(0.01, pmin(0.99, p0n))
  p1  <- or_to_p1(p0n, OR)
  tele   <- rbinom(n, 1, prop_tele)
  paxlov <- ifelse(tele == 1, rbinom(n, 1, p1), rbinom(n, 1, p0n))
  df <- data.frame(telehealth = as.logical(tele), paxlovid = as.logical(paxlov))
  ct <- table(telehealth = df$telehealth, paxlovid = df$paxlovid)
  if (!all(dim(ct) == c(2, 2))) return(list(p_val = NA, prop_tele = NA, sim_or = NA))
  a <- ct[2, 2]; b <- ct[2, 1]; c <- ct[1, 2]; d <- ct[1, 1]
  sim_or <- if (b > 0 && c > 0) (a / b) / (c / d) else NA
  p_val  <- tryCatch(chisq.test(ct, correct = TRUE)$p.value, error = function(e) NA)
  prop_t <- if ((a + b) > 0) a / (a + b) else NA
  list(p_val = p_val, prop_tele = prop_t, sim_or = sim_or)
}

# ── Plot theme ────────────────────────────────────────────────────────────────
my_theme <- function() {
  theme_bw(base_size = 12, base_family = "serif") +
    theme(
      plot.title         = element_text(face = "bold", hjust = 0.5, size = 13, family = "serif"),
      plot.subtitle      = element_text(hjust = 0.5, size = 11, colour = "grey40", family = "serif"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.border       = element_rect(colour = "#C8D0D8"),
      axis.text          = element_text(colour = "#3D4B5C"),
      axis.title         = element_text(colour = "#2C3E50", face = "bold"),
      legend.position    = "bottom",
      plot.background    = element_rect(fill = "transparent", colour = NA),
      panel.background   = element_rect(fill = "#FAFBFC")
    )
}

NAVY       <- "#1B3A6B"
STEEL      <- "#3D6499"
SKY        <- "#7BAFD4"
SLATE      <- "#4A5568"
ACCENT_RED <- "#C0392B"

# ══════════════════════════════════════════════════════════════════════════════
# UI
# ══════════════════════════════════════════════════════════════════════════════
ui <- navbarPage(
  title = HTML("<span style='font-family:Georgia,serif; letter-spacing:0.04em; font-size:15px;'>COVID-19 Paxlovid Access Explorer</span>"),
  theme = NULL,
  
  header = tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Lora:ital,wght@0,400;0,600;0,700;1,400&family=Source+Sans+3:wght@300;400;600&display=swap"),
    tags$style(HTML("
      body { font-family: 'Source Sans 3', 'Helvetica Neue', sans-serif; font-size: 15px; color: #2C3E50; background-color: #EEF1F5; }
      h4, h3, h2 { font-family: 'Lora', Georgia, serif; color: #1B3A6B; font-weight: 600; letter-spacing: 0.01em; margin-top: 0; margin-bottom: 12px; }
      h4 { font-size: 15px; border-bottom: 1px solid #D5DCE8; padding-bottom: 8px; }
      p, li { line-height: 1.75; color: #3D4B5C; }
      .navbar { background-color: #1B3A6B !important; border-bottom: 3px solid #7BAFD4; box-shadow: 0 2px 8px rgba(0,0,0,0.15); }
      .navbar-brand { color: #FFFFFF !important; font-weight: 600; padding-top: 14px; }
      .navbar-nav > li > a { color: #D6E4F0 !important; font-family: 'Source Sans 3', sans-serif; font-size: 13.5px; letter-spacing: 0.03em; font-weight: 400; padding: 16px 14px; transition: color 0.2s, background 0.2s; }
      .navbar-nav > li > a:hover { color: #FFFFFF !important; background-color: rgba(255,255,255,0.08) !important; }
      .navbar-nav > li.active > a { background-color: #2A5298 !important; color: #FFFFFF !important; border-bottom: 3px solid #7BAFD4; }
      .tab-content { padding: 22px 18px 30px; }
      .metric-card { background: #FFFFFF; border: 1px solid #D5DCE8; border-top: 4px solid #1B3A6B; border-radius: 4px; padding: 18px 20px 16px; margin-bottom: 18px; box-shadow: 0 1px 4px rgba(0,0,0,0.06); }
      .metric-card .val { font-family: 'Lora', serif; font-size: 28px; font-weight: 700; color: #1B3A6B; line-height: 1.1; }
      .metric-card .val.green { color: #1A6B3A; }
      .metric-card .val.red { color: #A93226; }
      .metric-card .lbl { font-size: 11.5px; font-weight: 600; color: #7A8BA0; text-transform: uppercase; letter-spacing: 0.07em; margin-top: 5px; }
      .well { background: #FFFFFF; border: 1px solid #D5DCE8; border-radius: 4px; padding: 20px 22px; box-shadow: 0 1px 4px rgba(0,0,0,0.05); margin-bottom: 18px; }
      .sidebar-label { font-family: 'Source Sans 3', sans-serif; font-size: 11px; font-weight: 600; color: #7A8BA0; text-transform: uppercase; letter-spacing: 0.08em; margin-bottom: 4px; display: block; }
      .finding-box { background: #F0F5FF; border-left: 5px solid #1B3A6B; border-radius: 0 4px 4px 0; padding: 16px 20px; margin-bottom: 18px; font-size: 14.5px; }
      .finding-box .finding-label { font-family: 'Lora', serif; font-weight: 700; color: #1B3A6B; font-size: 13px; text-transform: uppercase; letter-spacing: 0.06em; margin-bottom: 8px; }
      .about-section { background: #FFFFFF; border: 1px solid #D5DCE8; border-radius: 4px; padding: 20px 24px; margin-bottom: 16px; box-shadow: 0 1px 3px rgba(0,0,0,0.05); }
      table.dataTable, .table { font-size: 13.5px; font-family: 'Source Sans 3', sans-serif; }
      .table thead th { background-color: #1B3A6B; color: #FFFFFF; font-size: 12px; text-transform: uppercase; letter-spacing: 0.05em; font-weight: 600; border: none; padding: 9px 12px; }
      .table-striped > tbody > tr:nth-of-type(odd) { background-color: #F5F7FA; }
      .table-bordered { border-color: #D5DCE8; }
      .table > tbody > tr > td { padding: 8px 12px; color: #2C3E50; }
      .btn-primary { background-color: #1B3A6B; border-color: #1B3A6B; font-family: 'Source Sans 3', sans-serif; font-weight: 600; letter-spacing: 0.04em; font-size: 13px; border-radius: 3px; padding: 9px 16px; transition: background 0.2s, border 0.2s; }
      .btn-primary:hover { background-color: #2A5298; border-color: #2A5298; }
      .irs--shiny .irs-bar { background: #1B3A6B; border-top: 1px solid #1B3A6B; border-bottom: 1px solid #1B3A6B; }
      .irs--shiny .irs-handle { background: #1B3A6B; border: 2px solid #7BAFD4; }
      .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background: #1B3A6B; }
      hr { border-color: #D5DCE8; margin: 14px 0; }
      .selectize-input { border: 1px solid #C8D0D8; border-radius: 3px; font-family: 'Source Sans 3', sans-serif; font-size: 13.5px; box-shadow: none; }
      .selectize-input.focus { border-color: #3D6499; box-shadow: 0 0 0 2px rgba(59,100,153,0.15); }
      .radio label { font-size: 13.5px; color: #3D4B5C; }
      .section-sub { font-size: 12px; color: #7A8BA0; font-style: italic; margin-top: -8px; margin-bottom: 14px; font-family: 'Lora', serif; }
      pre { background: #F5F7FA; border: 1px solid #D5DCE8; border-radius: 3px; font-size: 12px; color: #2C3E50; padding: 14px; }
      .footer-strip { background: #1B3A6B; color: #A8BDD4; font-size: 11.5px; text-align: center; padding: 10px; margin-top: 24px; letter-spacing: 0.03em; }
    "))
  ),
  
  # ── Tab 1: Overview ──────────────────────────────────────────────────────
  tabPanel("Overview",
           fluidRow(
             column(3, div(class = "metric-card", div(class = "val", formatC(n_total, format="d", big.mark=",")), div(class = "lbl", "Total provider sites"))),
             column(3, div(class = "metric-card", div(class = "val", formatC(n_tele, format="d", big.mark=",")),  div(class = "lbl", "Telehealth sites (0.6%)"))),
             column(3, div(class = "metric-card", div(class = "val green", "88.2%"), div(class = "lbl", "Telehealth sites stocking Paxlovid"))),
             column(3, div(class = "metric-card", div(class = "val red",   "18.1%"), div(class = "lbl", "Non-telehealth stocking Paxlovid")))
           ),
           fluidRow(
             column(6, div(class = "well",
                           h4("Paxlovid Availability by Telehealth Status"),
                           div(class = "section-sub", "Proportions with 95% confidence intervals"),
                           plotOutput("overviewBar", height = "290px")
             )),
             column(6, div(class = "well",
                           h4("Full Stocking Distribution"),
                           div(class = "section-sub", "Stacked proportions by group"),
                           plotOutput("overviewStack", height = "290px")
             ))
           ),
           fluidRow(
             column(12, div(class = "finding-box",
                            div(class = "finding-label", "Key Finding"),
                            p(style = "margin-bottom:0;",
                              "Telehealth sites are ", tags$strong("approximately 34\u00d7 more likely"),
                              " to stock Paxlovid than non-telehealth sites (OR\u00a0=\u00a033.80, 95%\u00a0CI [24.77\u201347.08], ",
                              tags$em("p"), "\u00a0< 0.001). This large and statistically robust association was confirmed by
          Pearson\u2019s chi-squared test, Fisher\u2019s exact test, and logistic regression.")
             ))
           ),
           div(class = "footer-strip",
               "Data: HHS COVID-19 Treatment Locator, January 2026 \u00b7 n = 64,237 provider sites \u00b7 \u03b1 = 0.05"
           )
  ),
  
  # ── Tab 2: Data Exploration ──────────────────────────────────────────────
  tabPanel("Data Exploration",
           sidebarLayout(
             sidebarPanel(width = 3,
                          h4("Controls"),
                          tags$span(class = "sidebar-label", "Antiviral"),
                          selectInput("av_select", label = NULL,
                                      choices = c("Paxlovid"="paxlovid","Lagevrio"="lagevrio","Veklury"="veklury")),
                          tags$span(class = "sidebar-label", "Chart style"),
                          radioButtons("chart_type", label = NULL,
                                       choices = c("Grouped bar"="bar","Stacked proportion"="stacked"), selected = "bar"),
                          hr(),
                          tags$span(class = "sidebar-label", "Filter by state"),
                          selectInput("state_filter", label = NULL,
                                      choices = c("All states"="ALL", sort(unique(dat$State))), selected = "ALL"),
                          hr(),
                          p(tags$small(style = "color:#9AABBF; font-style:italic; line-height:1.6;",
                                       "HHS COVID-19 Treatment Locator, January 2026. n = 64,237 provider sites."))
             ),
             mainPanel(width = 9,
                       div(class = "well",
                           h4(textOutput("explore_title")),
                           plotOutput("explorePlot", height = "300px")
                       ),
                       fluidRow(
                         column(6, div(class = "well", h4("Telehealth Sites"),     tableOutput("tele_summary"))),
                         column(6, div(class = "well", h4("Non-Telehealth Sites"), tableOutput("nontele_summary")))
                       )
             )
           )
  ),
  
  # ── Tab 3: Statistical Results ───────────────────────────────────────────
  tabPanel("Statistical Results",
           fluidRow(
             column(6,
                    div(class = "well",
                        h4("2\u00d72 Contingency Table"),
                        div(class = "section-sub", "Paxlovid availability \u00d7 telehealth status"),
                        tableOutput("contingency_tbl"),
                        p(tags$small(style = "color:#9AABBF; font-style:italic;",
                                     "All expected cell counts > 5; chi-squared approximation valid."))
                    ),
                    div(class = "well",
                        h4("Hypothesis Test Summary"),
                        tableOutput("stats_summary_tbl")
                    )
             ),
             column(6,
                    div(class = "well",
                        h4("Odds Ratio \u2014 Forest Plot"),
                        div(class = "section-sub", "Point estimates with 95% confidence intervals"),
                        plotOutput("forestPlot", height = "210px")
                    ),
                    div(class = "well",
                        h4("Logistic Regression Output"),
                        verbatimTextOutput("logistic_output")
                    )
             )
           )
  ),
  
  # ── Tab 4: Power Simulation ──────────────────────────────────────────────
  tabPanel("Power Simulation",
           sidebarLayout(
             sidebarPanel(width = 3,
                          h4("Simulation Parameters"),
                          tags$span(class = "sidebar-label", "Sample size (n)"),
                          sliderInput("sim_n",     label = NULL, min = 100,  max = 20000, value = 5000, step = 100),
                          tags$span(class = "sidebar-label", "Odds ratio"),
                          sliderInput("sim_or",    label = NULL, min = 1,    max = 60,    value = 33.8, step = 0.5),
                          tags$span(class = "sidebar-label", "Noise SD (log-odds)"),
                          sliderInput("sim_noise", label = NULL, min = 0,    max = 2,     value = 0.5,  step = 0.1),
                          tags$span(class = "sidebar-label", "Number of runs"),
                          sliderInput("sim_runs",  label = NULL, min = 50,   max = 500,   value = 200,  step = 50),
                          br(),
                          actionButton("run_sim", "Run Simulation", class = "btn-primary", width = "100%"),
                          hr(),
                          p(tags$small(style = "color:#9AABBF; font-style:italic; line-height:1.65;",
                                       "Each run draws Bernoulli outcomes for telehealth vs. non-telehealth groups
          using observed baseline parameters, then tests for association with a
          chi-squared test (\u03b1 = 0.05). Power = proportion of runs yielding p < 0.05."))
             ),
             mainPanel(width = 9,
                       fluidRow(
                         column(4, div(class = "metric-card", div(class = "val", textOutput("sim_power")),     div(class = "lbl", "Estimated power (\u03b1 = 0.05)"))),
                         column(4, div(class = "metric-card", div(class = "val", textOutput("sim_median_or")), div(class = "lbl", "Median simulated OR"))),
                         column(4, div(class = "metric-card", div(class = "val", textOutput("sim_p1")),        div(class = "lbl", "Implied p\u2081 (telehealth)")))
                       ),
                       fluidRow(
                         column(6, div(class = "well",
                                       h4("Simulated Paxlovid Proportion \u2014 Telehealth Group"),
                                       div(class = "section-sub", "Distribution across simulation runs"),
                                       plotOutput("simHistPlot", height = "250px")
                         )),
                         column(6, div(class = "well",
                                       h4("Power Curve Across Sample Sizes"),
                                       div(class = "section-sub", "80 replicates per sample-size point"),
                                       plotOutput("powerCurvePlot", height = "250px")
                         ))
                       )
             )
           )
  ),
  
  # ── Tab 5: About ─────────────────────────────────────────────────────────
  tabPanel("About",
           fluidRow(
             column(8, offset = 2,
                    div(class = "finding-box", style = "margin-bottom:20px;",
                        div(class = "finding-label", "App Overview"),
                        p(style = "margin-bottom:0;",
                          "This application explores the association between telehealth status and Paxlovid
            availability among U.S. COVID-19 treatment providers. Users can examine raw data
            patterns, review formal statistical results, and run power simulations to understand
            how sample size and effect size influence detectability.")
                    ),
                    div(class = "about-section",
                        h4("Data Source"),
                        p("U.S. Department of Health and Human Services (HHS) COVID-19 Treatment Locator,
            downloaded from HealthData.gov. The dataset catalogues 64,237 provider
            locations with binary indicators for antiviral availability (Paxlovid, Lagevrio, Veklury),
            telehealth capability, pharmacist prescribing authority, and patient assistance programme enrolment.")
                    ),
                    div(class = "about-section",
                        h4("Statistical Methods"),
                        tags$ul(
                          tags$li(tags$strong("Primary test:"),    " Pearson\u2019s chi-squared with Yates\u2019 continuity correction"),
                          tags$li(tags$strong("Secondary check:"), " Fisher\u2019s exact test"),
                          tags$li(tags$strong("Effect estimation:"), " Logistic regression (paxlovid ~ telehealth), odds ratio with 95% CI"),
                          tags$li(tags$strong("Significance level:"), " \u03b1 = 0.05, two-sided"),
                          tags$li(tags$strong("Simulation:"), " Bernoulli draws with logistic noise on baseline p\u2080, parameterised from observed data")
                        )
                    ),
                    div(class = "about-section",
                        h4("References"),
                        tags$ul(
                          tags$li("Hammond et al. (2022). Oral nirmatrelvir for high-risk, nonhospitalized adults with Covid-19. ", tags$em("New England Journal of Medicine"), ", 386(15)."),
                          tags$li("Lin et al. (2022). Telehealth and antiviral prescribing during the COVID-19 pandemic. ", tags$em("Journal of the American Medical Informatics Association"), ", 29(12)."),
                          tags$li("Wen & Sadeghi (2022). Improving access to COVID-19 treatments. ", tags$em("JAMA"), ", 327(21).")
                        )
                    ),
                    div(class = "about-section",
                        h4("AI Use Disclosure"),
                        p(style = "margin-bottom:0;",
                          "Claude was used to assist in debugging and styling the application code.
            All analytical decisions, choice of tests, assumption checks, and interpretation 
            were made by the author and verified manually.")
                    )
             )
           )
  )
)

# ══════════════════════════════════════════════════════════════════════════════
# SERVER
# ══════════════════════════════════════════════════════════════════════════════
server <- function(input, output, session) {
  
  dat_filt <- reactive({
    if (input$state_filter == "ALL") dat else filter(dat, State == input$state_filter)
  })
  
  overview_prop_df <- reactive({
    dat %>%
      group_by(telehealth) %>%
      summarise(n = n(), n_pax = sum(paxlovid), prop = mean(paxlovid), .groups = "drop") %>%
      mutate(
        ci_lo = mapply(function(x, n) prop.test(x, n)$conf.int[1], n_pax, n),
        ci_hi = mapply(function(x, n) prop.test(x, n)$conf.int[2], n_pax, n),
        label = ifelse(telehealth,
                       paste0("Telehealth\n(n = ", formatC(n, big.mark=",", format="d"), ")"),
                       paste0("Non-Telehealth\n(n = ", formatC(n, big.mark=",", format="d"), ")"))
      )
  })
  
  output$overviewBar <- renderPlot({
    df <- overview_prop_df()
    ggplot(df, aes(x = label, y = prop, fill = label)) +
      geom_col(width = 0.42, show.legend = FALSE) +
      geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0.07, linewidth = 0.7, colour = "#4A5568") +
      geom_text(aes(label = paste0(round(prop*100,1),"%")),
                vjust = -2, size = 4.2, fontface = "bold", family = "serif", colour = "#1B3A6B") +
      scale_fill_manual(values = setNames(c(SKY, NAVY), df$label)) +
      scale_y_continuous(labels = percent, limits = c(0, 1.12)) +
      labs(x = NULL, y = "Proportion stocking Paxlovid") +
      my_theme()
  }, bg = "transparent")
  
  output$overviewStack <- renderPlot({
    dat %>%
      mutate(
        grp     = ifelse(telehealth, "Telehealth", "Non-Telehealth"),
        pax_lbl = ifelse(paxlovid, "Stocks Paxlovid", "Does not stock")
      ) %>%
      count(grp, pax_lbl) %>%
      group_by(grp) %>%
      mutate(prop = n / sum(n)) %>%
      ggplot(aes(x = grp, y = prop, fill = pax_lbl)) +
      geom_col(position = "stack", width = 0.42) +
      geom_text(aes(label = paste0(round(prop*100,1),"%")),
                position = position_stack(vjust = 0.5),
                size = 4, colour = "white", fontface = "bold", family = "serif") +
      scale_fill_manual(values = c("Stocks Paxlovid"=NAVY, "Does not stock"=SKY), name = NULL) +
      scale_y_continuous(labels = percent) +
      labs(x = NULL, y = "Proportion") +
      my_theme()
  }, bg = "transparent")
  
  output$explore_title <- renderText({
    av_names  <- c(paxlovid="Paxlovid", lagevrio="Lagevrio", veklury="Veklury")
    state_str <- if (input$state_filter == "ALL") "All States" else input$state_filter
    paste0(av_names[input$av_select], " Availability by Telehealth Status \u2014 ", state_str)
  })
  
  output$explorePlot <- renderPlot({
    df      <- dat_filt()
    av_col  <- input$av_select
    av_name <- c(paxlovid="Paxlovid", lagevrio="Lagevrio", veklury="Veklury")[av_col]
    prop_df <- df %>%
      group_by(telehealth) %>%
      summarise(n = n(), prop = mean(.data[[av_col]]), .groups = "drop") %>%
      mutate(
        ci_lo = mapply(function(p, n) max(0, p - 1.96*sqrt(p*(1-p)/n)), prop, n),
        ci_hi = mapply(function(p, n) min(1, p + 1.96*sqrt(p*(1-p)/n)), prop, n),
        grp   = ifelse(telehealth,
                       paste0("Telehealth\n(n=", formatC(n, format="d", big.mark=","),")"),
                       paste0("Non-Telehealth\n(n=", formatC(n, format="d", big.mark=","),")"))
      )
    if (input$chart_type == "bar") {
      ggplot(prop_df, aes(x = grp, y = prop, fill = grp)) +
        geom_col(width = 0.42, show.legend = FALSE) +
        geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0.07, linewidth = 0.7, colour = "#4A5568") +
        geom_text(aes(label = paste0(round(prop*100,1),"%")),
                  vjust = -1.8, size = 4.2, fontface = "bold", family = "serif", colour = "#1B3A6B") +
        scale_fill_manual(values = setNames(c(SKY, NAVY), prop_df$grp)) +
        scale_y_continuous(labels = percent, limits = c(0, 1.12)) +
        labs(x = NULL, y = paste("Proportion stocking", av_name)) +
        my_theme()
    } else {
      df %>%
        mutate(
          grp    = ifelse(telehealth, "Telehealth", "Non-Telehealth"),
          av_lbl = ifelse(.data[[av_col]], paste("Stocks", av_name), "Does not stock")
        ) %>%
        count(grp, av_lbl) %>%
        group_by(grp) %>%
        mutate(prop = n / sum(n)) %>%
        ggplot(aes(x = grp, y = prop, fill = av_lbl)) +
        geom_col(position = "stack", width = 0.42) +
        geom_text(aes(label = paste0(round(prop*100,1),"%")),
                  position = position_stack(vjust = 0.5),
                  size = 4, colour = "white", fontface = "bold", family = "serif") +
        scale_fill_manual(
          values = setNames(c(NAVY, SKY), c(paste("Stocks", av_name), "Does not stock")),
          name = NULL) +
        scale_y_continuous(labels = percent) +
        labs(x = NULL, y = "Proportion") +
        my_theme()
    }
  }, bg = "transparent")
  
  make_service_tbl <- function(df) {
    data.frame(
      Service = c("Paxlovid","Lagevrio","Veklury","Pharmacist prescribing","PAP site"),
      `Availability (%)` = c(
        round(mean(df$paxlovid)*100,1), round(mean(df$lagevrio)*100,1),
        round(mean(df$veklury)*100,1),  round(mean(df$pharmacist_prescribe)*100,1),
        round(mean(df$pap_site)*100,1)
      ), check.names = FALSE
    )
  }
  
  output$tele_summary    <- renderTable({ dat_filt() %>% filter(telehealth)  %>% make_service_tbl() }, striped=TRUE, hover=TRUE, bordered=TRUE, spacing="s")
  output$nontele_summary <- renderTable({ dat_filt() %>% filter(!telehealth) %>% make_service_tbl() }, striped=TRUE, hover=TRUE, bordered=TRUE, spacing="s")
  
  ct <- reactive({ table(telehealth = dat$telehealth, paxlovid = dat$paxlovid) })
  
  output$contingency_tbl <- renderTable({
    m <- as.data.frame.matrix(ct())
    colnames(m) <- c("No Paxlovid", "Stocks Paxlovid")
    rownames(m) <- c("Non-telehealth", "Telehealth")
    m$Total <- rowSums(m); m
  }, rownames=TRUE, striped=TRUE, bordered=TRUE, spacing="s")
  
  output$stats_summary_tbl <- renderTable({
    data.frame(
      Test             = c("Pearson \u03c7\u00b2 (Yates)", "Fisher\u2019s exact", "Logistic regression (Wald)"),
      `Statistic / OR` = c("X\u00b2(1) = 1255.80", "OR = 33.80", "OR = 33.79"),
      `95% CI`         = c("\u2014", "[24.77, 47.08]", "[25.11, 46.59]"),
      `p-value`        = c("< 0.001", "< 0.001", "< 0.001"),
      check.names = FALSE
    )
  }, striped=TRUE, hover=TRUE, bordered=TRUE, spacing="s")
  
  output$forestPlot <- renderPlot({
    df <- data.frame(
      test = c("Fisher\u2019s exact","Logistic regression"),
      OR = c(33.80, 33.79), lo = c(24.77, 25.11), hi = c(47.08, 46.59)
    )
    ggplot(df, aes(y = test, x = OR, xmin = lo, xmax = hi)) +
      geom_vline(xintercept = 1, linetype = "dashed", colour = "#9AABBF", linewidth = 0.8) +
      geom_errorbarh(height = 0.10, linewidth = 0.9, colour = NAVY) +
      geom_point(size = 4.5, colour = NAVY, shape = 18) +
      geom_text(aes(label = paste0("OR = ", OR, "  [", lo, ", ", hi, "]")),
                hjust = -0.07, size = 3.4, colour = SLATE, family = "serif") +
      scale_x_continuous(limits = c(0, 78), breaks = c(1,10,20,30,40,50)) +
      labs(x = "Odds Ratio", y = NULL) +
      my_theme() + theme(panel.grid.major.y = element_blank())
  }, bg = "transparent")
  
  output$logistic_output <- renderPrint({
    mod <- glm(paxlovid ~ telehealth, data = dat, family = binomial)
    summary(mod)
  })
  
  sim_results <- eventReactive(input$run_sim, {
    n <- input$sim_n; OR <- input$sim_or; nsd <- input$sim_noise; runs <- input$sim_runs
    withProgress(message = "Running simulation\u2026", value = 0, {
      lapply(seq_len(runs), function(i) { incProgress(1/runs); run_one_sim(n, OR, nsd) })
    })
  }, ignoreNULL = FALSE)
  
  sim_df <- reactive({
    res <- sim_results()
    data.frame(
      prop_tele = sapply(res, `[[`, "prop_tele"),
      sim_or    = sapply(res, `[[`, "sim_or"),
      p_val     = sapply(res, `[[`, "p_val")
    ) %>% filter(!is.na(prop_tele))
  })
  
  output$sim_power     <- renderText({ df <- sim_df(); if (nrow(df)==0) return("\u2014"); paste0(round(mean(df$p_val < 0.05, na.rm=TRUE)*100,1),"%") })
  output$sim_median_or <- renderText({ df <- sim_df(); if (nrow(df)==0) return("\u2014"); round(median(df$sim_or, na.rm=TRUE),1) })
  output$sim_p1        <- renderText({ paste0(round(or_to_p1(p0_obs, input$sim_or)*100,1),"%") })
  
  output$simHistPlot <- renderPlot({
    df <- sim_df(); if (nrow(df)==0) return(NULL)
    ggplot(df, aes(x = prop_tele)) +
      geom_histogram(bins = 20, fill = SKY, colour = NAVY, linewidth = 0.3) +
      geom_vline(xintercept = p1_obs, linetype = "dashed", colour = ACCENT_RED, linewidth = 1) +
      annotate("text", x = p1_obs + 0.02, y = Inf, vjust = 2, hjust = 0,
               label = paste0("Observed\np\u2081 = ", round(p1_obs*100,1),"%"),
               size = 3.3, colour = ACCENT_RED, family = "serif") +
      scale_x_continuous(labels = percent, limits = c(0,1)) +
      labs(x = "Simulated Paxlovid proportion (telehealth)", y = "Count") +
      my_theme()
  }, bg = "transparent")
  
  output$powerCurvePlot <- renderPlot({
    ns <- seq(500, 10000, by=500); OR <- input$sim_or; nsd <- input$sim_noise
    withProgress(message = "Building power curve\u2026", value = 0, {
      powers <- sapply(ns, function(n) {
        incProgress(1/length(ns))
        mean(replicate(80, run_one_sim(n, OR, nsd)$p_val) < 0.05, na.rm=TRUE)
      })
    })
    data.frame(n = ns, power = powers) %>%
      ggplot(aes(x = n, y = power)) +
      geom_ribbon(aes(ymin = pmax(0, power-0.05), ymax = pmin(1, power+0.05)), fill = SKY, alpha = 0.25) +
      geom_line(colour = NAVY, linewidth = 1.1) +
      geom_point(colour = NAVY, size = 2.2) +
      geom_hline(yintercept = 0.80, linetype = "dashed", colour = "#9AABBF") +
      annotate("text", x = max(ns), y = 0.82, hjust = 1, size = 3.3,
               label = "80% power threshold", colour = SLATE, family = "serif") +
      scale_y_continuous(labels = percent, limits = c(0,1)) +
      scale_x_continuous(labels = comma) +
      labs(x = "Sample size (n)", y = "Estimated power") +
      my_theme() + theme(panel.grid.major.x = element_line(colour = "#E8ECF2"))
  }, bg = "transparent")
}

shinyApp(ui = ui, server = server)
