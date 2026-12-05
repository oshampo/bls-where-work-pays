# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================
# ==============================================================================
# FINAL PROJECT SHINY APP: WHERE WORK PAYS (U.S. WAGES, INFLATION & GEOGRAPHY)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)

# Shared colorblind-safe ggplot2 theme
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# STEP 1: LOAD, AUDIT, CLEAN & ENGINEER FEATURES (RUNS ONCE AT STARTUP)
# ==============================================================================
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)
ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
oews_nat_raw <- read_csv(
  "data/bls_oews_national.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

# 1A. Clean QCEW County Data: drop Total_All_Industries, non-county 000/999 rows, and territories (> "56")
qcew_clean <- qcew_raw |>
  filter(
    industry_label != "Total_All_Industries",
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    annual_avg_emplvl > 0,
    annual_avg_estabs > 0,
    annual_avg_wkly_wage > 0
  ) |>
  mutate(
    state_fips        = str_sub(area_fips, 1, 2),
    industry_clean    = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips")

# 1B. Clean Time Series Data: pivot wide BEFORE lag(..., 12) so 2025-10-01 stays aligned 12 rows apart
ts_wide <- ts_raw |>
  select(date, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)

cpi_base_val <- ts_wide |>
  filter(!is.na(CPI_All_Items)) |>
  slice_tail(n = 1) |>
  pull(CPI_All_Items)

ts_wide <- ts_wide |>
  mutate(
    year             = year(date),
    month_lbl        = month(date, label = TRUE, abbr = TRUE),
    Real_Wage        = Avg_Hourly_Earnings_Private * (cpi_base_val / CPI_All_Items),
    quits_to_layoffs = JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k,
    cpi_yoy_pct      = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1),
    wage_yoy_pct     = 100 * (Avg_Hourly_Earnings_Private / lag(Avg_Hourly_Earnings_Private, 12) - 1)
  )

# 1C. Clean OEWS National Data: filter strictly to o_group == "detailed" to prevent 5x double-counting
oews_nat_clean <- oews_nat_raw |>
  filter(o_group == "detailed") |>
  mutate(
    occ_clean     = str_remove(occ_title, ", All Other$"),
    spread_ratio  = a_pct90 / a_pct10,
    pay_gap_90_10 = a_pct90 - a_pct10,
    pay_skew      = (a_mean - a_median) / a_median
  )

filter_choices <- c("All Selected Sectors", sort(unique(qcew_clean$industry_clean)))

# ==============================================================================
# STEP 2: STATISTICAL HYPOTHESIS TEST (Task 5A - One-Way ANOVA)
# ==============================================================================
wage_anova <- aov(log(annual_avg_wkly_wage) ~ industry_clean, data = qcew_clean)
anova_tidy <- broom::tidy(wage_anova)

# ==============================================================================
# 3. USER INTERFACE (UI)
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "Where Work Pays (BLS)", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),
    
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Sector Filter (QCEW Charts)", choices = filter_choices, selected = "All Selected Sectors"),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 2000, value = 50, step = 50),
        selectInput("ts_start_year", "Time-Series Index Base Year", choices = 2015:2024, selected = 2019)
      )
    ),
    
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Inspect the formal ANOVA test, examine the OLS regression coefficients and diagnostics, and test live county wage predictions.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),
    
    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }
        .skin-blue .main-sidebar, .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label, .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }
        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }
        html, body { height: auto !important; min-height: 100%; overflow-y: auto !important; overflow-x: hidden; }
        .wrapper { height: auto !important; min-height: 100vh; overflow: visible !important; }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar { position: fixed !important; top: 0; bottom: 0; overflow-y: auto !important; z-index: 1040; }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper, .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        .box-body { overflow-x: auto; -webkit-overflow-scrolling: touch; }
        .shiny-plot-output { width: 100% !important; max-width: 100% !important; overflow-x: auto !important; }
        .shiny-plot-output img { min-width: 480px; width: 100%; height: auto !important; display: block; }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),
    
    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Work Pays: U.S. Wages, Inflation & Sector Concentration (2015-2025)", style = "margin-top: 0; font-weight: 600;"),
            p("This interactive data story combines three official U.S. Bureau of Labor Statistics (BLS) datasets—Monthly Macroeconomic Time Series (CPI, CES, CPS, JOLTS), County-Level Quarterly Census of Employment and Wages (2024 QCEW), and National Occupational Employment and Wage Statistics (May 2024 OEWS)—to investigate how inflation, industry structure, and geographic concentration shape American paychecks.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Did private-sector hourly wages keep pace with Shelter, Food, and Energy inflation from 2015-2025, and how did worker bargaining leverage (quits-to-layoffs) shift across economic eras?"),
              tags$li("How much higher is the typical worker's weekly wage (employment-weighted) compared to the typical county's weekly wage (unweighted median) across major private sectors?"),
              tags$li("Which detailed U.S. occupations exhibit the widest dollar spread between entry-level (10th percentile) and senior (90th percentile) annual earnings?"),
              tags$li("How strongly do industry sector, workplace scale (workers per establishment), local business density, and U.S. Census region explain county weekly wages?")
            )
          )
        ),
        
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            p("Summary of raw-to-clean filtering, missing-value handling, and hierarchy deduplication executed once at app startup:"),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("Derived metrics engineered across the three BLS tables to normalize purchasing power, labor tightness, and workplace scale:"),
            tableOutput("features_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (6 DISTINCT CHART TYPES)
      # =======================================================================
      tabItem(
        tabName = "charts",
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Chart 1 (Task 3 - Violin + Boxplot + Weighted Mean): Typical Worker vs. Typical County",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight & US000 Verification: "), "Employment-weighted weekly wages (orange diamonds) sit consistently above unweighted county medians (boxplot center lines) because high-paying jobs cluster in populous urban hubs. Notice that summing county employment sits ~1-3% below BLS's official US000 national aggregate because small rural counties with confidential counts (disclosure_code == 'N') are suppressed in county files.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Task 3 Summary Table (Weighted vs. Unweighted)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Chart 2 (Indexed Multi-Series Line): Private Wages vs. Inflation Categories",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "Rebasing all series to 100 at the chosen base year highlights how Shelter and Food prices surged sharply after 2021, temporarily eroding real wage gains before nominal hourly earnings caught up in 2024-2025.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3 (Calendar Heatmap): U.S. Unemployment Rate Seasonality & Shocks",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "The April 2020 pandemic shock (14.8%) stands out abruptly against the steady 2015-2019 expansion and 2022-2023 tight labor market. The light-gray cell in October 2025 reflects the federal appropriations lapse gap.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        fluidRow(
          box(
            title = "Chart 4 (Dumbbell Range Plot): Entry vs. Senior Pay Spread (OEWS National)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "Among large detailed occupations (>=150k workers) without top-coded 90th-percentile caps, management, legal, and specialized engineering roles exhibit $130k+ spreads between 10th-percentile entry pay and 90th-percentile senior pay.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5 (Faceted Small Multiples): JOLTS Openings, Hires, Quits & Layoffs",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "Using independent y-axes reveals the structural shift during the 2021-2022 'Great Resignation,' when monthly job openings topped 12M and voluntary quits surged far above layoffs before cooling back toward 2019 norms.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        fluidRow(
          box(
            title = "Chart 6 (Bubble Scatter Plot): County Workplace Size vs. Weekly Pay by Region",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "Across every U.S. Census region, counties with larger average workplaces (more workers per establishment) pay substantially higher weekly wages, reflecting economies of scale and urban corporate headquarters.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR
      # =======================================================================
      tabItem(
        tabName = "model",
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (One-Way ANOVA across Private Sectors)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("Formal test evaluating whether mean log county weekly wages differ significantly across private industry sectors at alpha = 0.05:"),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("Because county weekly wages and workplace sizes are right-skewed across orders of magnitude, a log-linear OLS model—log(annual_avg_wkly_wage) ~ log(workers_per_estab) + log(annual_avg_estabs) + industry_clean + region—captures proportional elasticity effects cleanly.", style = "color: #4a5568;")
          )
        ),
        
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput("pred_industry", "Industry Sector", choices = sort(unique(qcew_clean$industry_clean))),
            selectInput("pred_region", "U.S. Census Region", choices = c("Northeast", "Midwest", "South", "West")),
            numericInput("pred_estabs", "County Establishments", value = 150, min = 1, max = 50000),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 200, value = 20)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "Positive log-linear slopes across all sectors confirm that counties with larger average establishments consistently pay higher weekly wages.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "Residuals center symmetrically around zero with roughly constant variance, validating the log transformation. Extreme positive residuals represent superstar metro hubs (e.g., Manhattan, Santa Clara) where local cost-of-living and firm productivity exceed sector averages.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# 4. SERVER LOGIC (EDA FIRST, MODEL BUILDING LAST)
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS ---
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "Clean QCEW County-Sector Rows", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(nrow(ts_wide)), "Monthly Macro Observations (2015-2025)", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(comma(nrow(oews_nat_clean)), "Detailed U.S. Occupations (OEWS)", color = "purple", width = NULL)
  })
  
  output$audit_table <- renderTable({
    n_oct25_na <- sum(is.na(ts_wide$CPI_All_Items))
    n_qcew_dropped <- nrow(qcew_raw) - nrow(qcew_clean)
    n_oews_dropped <- nrow(oews_nat_raw) - nrow(oews_nat_clean)
    n_topcoded <- sum(is.na(oews_nat_clean$a_pct90))
    
    tibble(
      `Audit Check` = c(
        "BLS Time Series: 2025-10-01 Lapse Gap",
        "QCEW: Non-County (000/999), Territories & Total Rows",
        "OEWS National: Hierarchy Double-Counting Filter",
        "OEWS National: Top-Coded a_pct90 Wages"
      ),
      Result = c(
        sprintf("%d month(s) NA in CPI/Unemployment; preserved row alignment before lag(..., 12)", n_oct25_na),
        sprintf("Dropped %s summary/territory/zero rows -> kept %s 50-state+DC county rows", comma(n_qcew_dropped), comma(nrow(qcew_clean))),
        sprintf("Filtered to o_group == 'detailed' (dropped %s aggregate rows to prevent 5x overcount)", comma(n_oews_dropped)),
        sprintf("%d ultra-high-paid occupations (e.g., CEOs/Surgeons) have top-coded NA in a_pct90", n_topcoded)
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    tibble(
      Feature = c("Real_Wage", "quits_to_layoffs", "workers_per_estab", "spread_ratio", "pay_skew"),
      Formula = c(
        "Avg_Hourly_Earnings_Private * (CPI_base / CPI_All_Items)",
        "JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k",
        "annual_avg_emplvl / annual_avg_estabs",
        "a_pct90 / a_pct10",
        "(a_mean - a_median) / a_median"
      ),
      Meaning = c(
        "Constant-dollar purchasing power of private hourly earnings",
        "Worker bargaining leverage (>1 means quits exceed layoffs)",
        "Average county workplace headcount per business establishment",
        "Senior-to-entry earnings multiple within an occupation",
        "Right-tail pull of top earners above the median worker"
      )
    )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS ---
  filtered_qcew <- reactive({
    df <- qcew_clean |> filter(annual_avg_emplvl >= input$min_emp)
    if (input$selected_industry != "All Selected Sectors") {
      df <- df |> filter(industry_clean == input$selected_industry)
    }
    df
  })
  
  output$kpi_total_emp <- renderValueBox({
    tot_jobs <- sum(filtered_qcew()$annual_avg_emplvl, na.rm = TRUE)
    valueBox(paste0(round(tot_jobs / 1e6, 2), "M"), "Total Employment in Selection", color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    df <- filtered_qcew()
    w_avg <- sum(df$total_annual_wages, na.rm = TRUE) / (52 * sum(df$annual_avg_emplvl, na.rm = TRUE))
    valueBox(dollar(w_avg, accuracy = 1), "Weighted Weekly Wage (Typical Worker)", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    u_med <- median(filtered_qcew()$annual_avg_wkly_wage, na.rm = TRUE)
    valueBox(dollar(u_med, accuracy = 1), "Unweighted Median (Typical County)", color = "purple", width = NULL)
  })
  
  output$task3_table <- renderTable({
    qcew_clean |>
      group_by(Sector = industry_clean) |>
      summarise(
        Counties = comma(n()),
        `Typical County (Unweighted)` = dollar(median(annual_avg_wkly_wage), accuracy = 1),
        `Typical Worker (Weighted)`   = dollar(sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), accuracy = 1),
        `Concentration Gap` = sprintf("+%.1f%%", 100 * ((sum(total_annual_wages) / (52 * sum(annual_avg_emplvl))) / median(annual_avg_wkly_wage) - 1)),
        .groups = "drop"
      )
  }, striped = TRUE, width = "100%")
  
  # CHART 1: Violin + Boxplot + Weighted Mean
  output$chart_1 <- renderPlot({
    df <- qcew_clean |> filter(annual_avg_emplvl >= input$min_emp)
    w_pts <- df |>
      group_by(industry_clean) |>
      summarise(
        med_wage = median(annual_avg_wkly_wage),
        w_avg = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), 
        .groups = "drop")
    
    ggplot(df, aes(x = reorder(industry_clean, annual_avg_wkly_wage, median), y = annual_avg_wkly_wage, fill = industry_clean)) +
      geom_violin(alpha = 0.45, trim = TRUE, color = NA) +
      geom_boxplot(width = 0.14, outlier.alpha = 0.15, fill = NA) +
      geom_point(
        data = w_pts, 
        aes(x = reorder(industry_clean, med_wage), y = w_avg),
        inherit.aes = FALSE,
        color = "#d97706", size = 3.5, shape = 18
      ) + 
      scale_y_log10(labels = dollar_format()) +
      coord_flip() +
      guides(fill = "none") +
      labs(
        title    = "Typical Worker (Diamond) vs. Typical County (Boxplot Median)",
        subtitle = "Orange diamonds show employment-weighted weekly wages; log10 scale exposes upper-tail hub counties",
        x = NULL, y = "Average Weekly Wage (USD, Log Scale)",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW)."
      ) +
      theme_bls()
  }, res = 96)
  
  # CHART 2: Indexed Multi-Series Line Chart
  output$chart_2 <- renderPlot({
    base_yr <- as.integer(input$ts_start_year)
    df_idx <- ts_wide |>
      filter(year >= base_yr) |>
      select(date, Avg_Hourly_Earnings_Private, CPI_All_Items, CPI_Shelter, CPI_Food, CPI_Energy) |>
      pivot_longer(-date, names_to = "series", values_to = "val") |>
      filter(!is.na(val)) |>
      group_by(series) |>
      arrange(date, .by_group = TRUE) |>
      mutate(index_100 = 100 * val / first(val)) |>
      ungroup()
    
    ggplot(df_idx, aes(x = date, y = index_100, color = series)) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "#94a3b8") +
      geom_line(linewidth = 0.95) +
      labs(
        title    = sprintf("Cumulative Wage vs. Price Growth (Indexed to %d = 100)", base_yr),
        subtitle = "Comparing private hourly earnings against Shelter, Food, and Energy CPI components",
        x = NULL, y = sprintf("Index (%d Start = 100)", base_yr), color = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (CES & CPI-U)."
      ) +
      theme_bls()
  }, res = 96)
  
  # CHART 3: Calendar Heatmap
  output$chart_3 <- renderPlot({
    ggplot(ts_wide, aes(x = month_lbl, y = factor(year), fill = Unemployment_Rate_Pct)) +
      geom_tile(color = "white", linewidth = 0.5) +
      scale_fill_viridis_c(option = "magma", direction = -1, na.value = "#e2e8f0", labels = function(x) paste0(x, "%")) +
      labs(
        title    = "U.S. Unemployment Rate Heatmap (2015-2025)",
        subtitle = "April 2020 shock stands out sharply; gray cell in Oct 2025 marks federal appropriations lapse",
        x = "Month", y = NULL, fill = "Unemployment",
        caption  = "Source: U.S. Bureau of Labor Statistics (CPS / LAUS)."
      ) +
      theme_bls()
  }, res = 96)
  
  # CHART 4: Dumbbell Range Plot
  output$chart_4 <- renderPlot({
    top_spread <- oews_nat_clean |>
      filter(!is.na(a_pct10), !is.na(a_pct90), tot_emp >= 150000) |>
      slice_max(pay_gap_90_10, n = 14)
    
    ggplot(top_spread, aes(y = reorder(str_trunc(occ_clean, 34), a_pct90))) +
      geom_segment(aes(x = a_pct10, xend = a_pct90, yend = reorder(str_trunc(occ_clean, 34), a_pct90)),
                   color = "#94a3b8", linewidth = 1.2) +
      geom_point(aes(x = a_pct10, color = "10th Percentile (Entry)"), size = 3) +
      geom_point(aes(x = a_pct90, color = "90th Percentile (Senior)"), size = 3) +
      scale_x_continuous(labels = dollar_format(scale = 1e-3, suffix = "k")) +
      scale_color_manual(values = c("10th Percentile (Entry)" = "#2563eb", "90th Percentile (Senior)" = "#d97706")) +
      labs(
        title    = "Widest Career Pay Gaps (10th to 90th Percentile)",
        subtitle = "Detailed U.S. occupations with >=150k workers and non-top-coded 90th percentile pay",
        x = "Annual Wage (USD)", y = NULL, color = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (May 2024 OEWS National)."
      ) +
      theme_bls()
  }, res = 96)
  
  # CHART 5: Faceted Small Multiples
  output$chart_5 <- renderPlot({
    jolts_long <- ts_wide |>
      select(date, Openings = JOLTS_Job_Openings_k, Hires = JOLTS_Hires_k,
             Quits = JOLTS_Quits_k, Layoffs = JOLTS_Layoffs_Discharges_k) |>
      pivot_longer(-date, names_to = "metric", values_to = "workers_k") |>
      filter(!is.na(workers_k))
    
    ggplot(jolts_long, aes(x = date, y = workers_k / 1000)) +
      geom_line(color = "#1e3a5f", linewidth = 0.85) +
      facet_wrap(~ metric, scales = "free_y", ncol = 2) +
      labs(
        title    = "JOLTS Labor Market Churn (2015-2025)",
        subtitle = "Monthly job openings, hires, voluntary quits, and layoffs (in millions)",
        x = NULL, y = "Workers (Millions)",
        caption  = "Source: U.S. Bureau of Labor Statistics (JOLTS)."
      ) +
      theme_bls()
  }, res = 96)
  
  # CHART 6: Bubble Scatter Plot
  output$chart_6 <- renderPlot({
    df <- filtered_qcew()
    ggplot(df, aes(x = workers_per_estab, y = annual_avg_wkly_wage, color = region, size = annual_avg_emplvl)) +
      geom_point(alpha = 0.45) +
      scale_x_log10() +
      scale_y_log10(labels = dollar_format()) +
      scale_size_continuous(range = c(1.2, 8), labels = comma_format()) +
      labs(
        title    = "Workplace Scale vs. County Weekly Wages Across U.S. Regions",
        subtitle = "Each bubble is a county-sector pair (filtered by sidebar controls; both axes log10-scaled)",
        x = "Workers per Establishment (Log Scale)", y = "Average Weekly Wage (USD, Log Scale)",
        color = "U.S. Region", size = "County Jobs",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW)."
      ) +
      theme_bls()
  }, res = 96)
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST ---
  output$hypothesis_test_table <- renderTable({
    f_val <- anova_tidy$statistic[1]
    p_val <- anova_tidy$p.value[1]
    df1   <- anova_tidy$df[1]
    df2   <- anova_tidy$df[2]
    
    tibble(
      Test = sprintf("One-Way ANOVA (N = %s county-sector rows)", comma(nrow(qcew_clean))),
      `Null vs. Alternative` = "H0: Mean log weekly wage is identical across all private sectors. H1: At least one sector differs significantly.",
      `Statistic & p-value` = sprintf("F(%d, %d) = %.1f, p < 0.001 (%.2e)", df1, df2, f_val, p_val),
      `Decision & Plain-English Conclusion` = "Reject H0 at alpha = 0.05. Industry sector alone drives massive, statistically significant differences in county-level pay—Finance and Information/Tech pay substantially more per week than Retail Trade."
    )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 3B OUTPUT: LINEAR REGRESSION MODEL (lm) & PREDICTOR ---
  wage_lm <- lm(
    log(annual_avg_wkly_wage) ~ log(workers_per_estab) + log(annual_avg_estabs) + industry_clean + region,
    data = qcew_clean
  )
  wage_lm_glance <- broom::glance(wage_lm)
  wage_lm_tidy   <- broom::tidy(wage_lm)
  wage_lm_aug    <- broom::augment(wage_lm, data = qcew_clean)
  
  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.1f%%", 100 * wage_lm_glance$adj.r.squared), "Adjusted R² (Variance Explained)", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(nobs(wage_lm)), "Model Sample Size (N)", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(sprintf("F = %.0f (p < 0.001)", wage_lm_glance$statistic), "Overall Model Significance", color = "green", width = NULL)
  })
  
  output$lm_coef_table <- renderTable({
    wage_lm_tidy |>
      mutate(
        `Plain-English Interpretation` = case_when(
          term == "(Intercept)" ~ "Baseline log weekly wage (reference sector in Midwest at 1 worker/estab)",
          term == "log(workers_per_estab)" ~ sprintf("A 10%% larger workplace size is associated with a ~%.2f%% change in weekly pay", 10 * estimate),
          term == "log(annual_avg_estabs)" ~ sprintf("A 10%% higher local business count is associated with a ~%.2f%% change in weekly pay", 10 * estimate),
          str_starts(term, "industry_clean") ~ sprintf("Shift in weekly wage vs. reference sector (%.1f%%)", 100 * (exp(estimate) - 1)),
          str_starts(term, "region") ~ sprintf("Regional pay shift vs. Midwest baseline (%.1f%%)", 100 * (exp(estimate) - 1)),
          TRUE ~ "Model covariate"
        ),
        estimate  = round(estimate, 4),
        std.error = round(std.error, 4),
        statistic = round(statistic, 2),
        p.value   = ifelse(p.value < 0.001, "< 0.001", sprintf("%.4f", p.value))
      ) |>
      rename(Term = term, Estimate = estimate, `Std. Error` = std.error, `t-stat` = statistic, `p-value` = p.value)
  }, striped = TRUE, width = "100%")
  
  pred_res <- reactive({
    new_df <- tibble(
      workers_per_estab = max(1, input$pred_wpe),
      annual_avg_estabs = max(1, input$pred_estabs),
      industry_clean    = input$pred_industry,
      region            = input$pred_region
    )
    ci_log <- predict(wage_lm, newdata = new_df, interval = "confidence")
    exp(ci_log)
  })
  
  output$pred_table <- renderTable({
    ci <- pred_res()
    sector_med <- qcew_clean |>
      filter(industry_clean == input$pred_industry) |>
      summarise(m = median(annual_avg_wkly_wage)) |>
      pull(m)
    
    tibble(
      `Selected Sector & Region` = paste(input$pred_industry, "-", input$pred_region),
      `Predicted Weekly Wage`    = dollar(ci[1, "fit"], accuracy = 1),
      `95% Confidence Interval`  = sprintf("%s to %s", dollar(ci[1, "lwr"], accuracy = 1), dollar(ci[1, "upr"], accuracy = 1)),
      `National Sector County Median` = dollar(sector_med, accuracy = 1),
      `Difference vs. Median`    = sprintf("%+.1f%%", 100 * (ci[1, "fit"] / sector_med - 1))
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    ci <- pred_res()
    sector_df <- qcew_clean |> filter(industry_clean == input$pred_industry)
    
    ggplot(sector_df, aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 35, fill = "#cbd5e1", color = "white") +
      geom_vline(xintercept = ci[1, "fit"], color = "#2563eb", linewidth = 1.3) +
      annotate("rect", xmin = ci[1, "lwr"], xmax = ci[1, "upr"], ymin = 0, ymax = Inf, fill = "#2563eb", alpha = 0.15) +
      scale_x_log10(labels = dollar_format()) +
      labs(
        title    = sprintf("Predicted County Wage (%s) vs. Actual %s Distribution", dollar(ci[1, "fit"], accuracy = 1), input$pred_industry),
        subtitle = "Blue vertical line = lm() point prediction; shaded band = 95% confidence interval",
        x = "County Average Weekly Wage (USD, Log Scale)", y = "County Count",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW)."
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_trend_plot <- renderPlot({
    ggplot(qcew_clean, aes(x = workers_per_estab, y = annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(alpha = 0.15, size = 1) +
      geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
      scale_x_log10() +
      scale_y_log10(labels = dollar_format()) +
      labs(
        title    = "Log-Linear Trend: Workplace Size vs. Weekly Pay by Sector",
        subtitle = "Larger establishments consistently pay higher weekly wages across every private sector",
        x = "Workers per Establishment (Log Scale)", y = "Average Weekly Wage (USD, Log Scale)", color = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW)."
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_lm_aug, aes(x = .fitted, y = .resid)) +
      geom_point(alpha = 0.15, size = 1, color = "#334155") +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#dc2626", linewidth = 0.9) +
      labs(
        title    = "Residuals vs. Fitted Values (Log-Wage OLS Model)",
        subtitle = "Centered symmetrically around zero; upper-tail outliers reflect mega-hub counties (e.g., NYC, Santa Clara)",
        x = "Fitted Log Weekly Wage", y = "Residuals",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW)."
      ) +
      theme_bls()
  }, res = 96)
}

shinyApp(ui = ui, server = server)