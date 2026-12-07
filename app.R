# Final project Shiny app
#
# To run the app:
# 1. Install shiny, shinydashboard, tidyverse, scales, and broom.
# 2. From the project folder, run `Rscript fetch_bls_data.R` to download the BLS data.
# 3. Open app.R in RStudio and click Run App, or run shiny::runApp() from R.
#
# Keep app.R next to the data folder so the app can find the files.
# The data is read from data/ and the dashboard is built below.

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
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

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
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

# Load and clean the BLS data
#
# This code runs once when the app starts. Data made here is available to the server below.
# Read the files you need from data/ and clean them before using them in the app.
# Do not install packages or call the live BLS API from app.R.
#
# Load the data files
qcew_raw <- read_csv(
   "data/bls_qcew_county.csv",
   col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
   show_col_types = FALSE
)
ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
oews_nat_raw <- read_csv(
   "data/bls_oews_national.csv",
   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
   show_col_types = FALSE
)
oews_msa_raw <- read_csv(
   "data/bls_oews_msa.csv",
   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
   show_col_types = FALSE
)


# --- END STEP 1a -------------------------------------------------------------

# Task 2: Check and prepare the data. The steps below keep missing values visible, remove non-county records and duplicate occupation groups, and create measures used in the app.
# Data checks, filters, and derived measures.

# Step 2.1
ts_na_summary <- colSums(is.na(ts_raw))
ts_oct2025_na <- ts_raw |>
  filter(date == as.Date("2025-10-01"), is.na(value)) |>
  nrow()

# Step 2.2
oews_nat_na <- colSums(is.na(oews_nat_raw))
oews_msa_na <- colSums(is.na(oews_msa_raw))

# Step 2.3
qcew_clean <- qcew_raw |>
  filter(
    industry_label %in% c("Information_Tech_Media", "Retail_Trade", "Healthcare_Social_Assistance"),
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    annual_avg_emplvl > 0,
    annual_avg_estabs > 0,
    annual_avg_wkly_wage > 0
  ) |>
  mutate(
    state_fips     = str_sub(area_fips, 1, 2),
    industry_clean = case_match(
      industry_label,
      "Information_Tech_Media"       ~ "Information & Tech",
      "Retail_Trade"                 ~ "Retail Trade",
      "Healthcare_Social_Assistance" ~ "Healthcare & Social Assistance"
    ),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips")

qcew_sector_counts <- qcew_clean |>
  count(industry_clean, name = "reported_counties")

# Step 2.4
oews_nat_clean <- oews_nat_raw |>
  filter(o_group == "detailed") |>
  mutate(
    is_tech      = str_starts(occ_code, "15-"),
    spread_ratio = a_pct90 / a_pct10,
    pay_skew     = (a_mean - a_median) / a_median
  )

nat_tech_bench <- oews_nat_clean |>
  filter(is_tech) |>
  select(occ_code, a_median_nat = a_median)

# Step 2.5
oews_msa_tech <- oews_msa_raw |>
  filter(
    o_group == "detailed",
    str_starts(occ_code, "15-"),
    !is.na(a_median),
    !is.na(loc_quotient),
    !is.na(tot_emp),
    tot_emp >= 500
  ) |>
  left_join(nat_tech_bench, by = "occ_code") |>
  mutate(
    area_short        = str_replace(area_title, "^([^-]+)-[^,]+(,\\s*[A-Z]{2}).*$", "\\1\\2"),
    metro_pay_premium = 100 * (a_median - a_median_nat) / a_median_nat
  )

# Step 2.6
cpi_latest <- ts_raw |>
  filter(metric == "CPI_All_Items", !is.na(value)) |>
  arrange(desc(date)) |>
  slice(1) |>
  pull(value)

ts_wide <- ts_raw |>
  select(date, year, month, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date) |>
  mutate(
    month_label      = month(date, label = TRUE, abbr = TRUE),
    Real_Wage        = Avg_Hourly_Earnings_Private * (cpi_latest / CPI_All_Items),
    real_wage_yoy    = 100 * (Real_Wage / lag(Real_Wage, 12) - 1),
    cpi_yoy          = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1),
    quits_to_layoffs = JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k
  )

ts_indexed_long <- ts_wide |>
  select(date, Avg_Hourly_Earnings_Private, Real_Wage, CPI_All_Items, JOLTS_Hires_k, JOLTS_Quits_k) |>
  pivot_longer(-date, names_to = "metric", values_to = "raw_value") |>
  group_by(metric) |>
  arrange(date, .by_group = TRUE) |>
  mutate(
    first_val = first(na.omit(raw_value)),
    index_100 = 100 * raw_value / first_val
  ) |>
  ungroup()

# Step 2.7
audit_summary_tbl <- tibble(
  `Cleaning Step` = c(
    "Missing October 2025 Data",
    "Hidden & Capped Wage Data",
    "County & Territory Filtering",
    "Removing Duplicate Job Groups",
    "Filtering Out Small Cities",
    "Matching Different Time-Series Units"
  ),
  `What We Found & Fixed` = c(
    paste0(ts_oct2025_na, " series had blank values in Oct 2025 due to a government funding gap. We kept those blank rows in place so year-over-year comparisons still match the right month."),
    paste0("Some jobs don't have hourly pay or hit a pay cap (", sum(is.na(oews_nat_clean$a_pct90)), " jobs had capped top-10% pay, and ", oews_msa_na[["tot_emp"]], " city rows were missing job counts), so we used annual salaries."),
    paste0("Removed statewide totals, unknown counties, and U.S. territories (like Puerto Rico), leaving ", comma(nrow(qcew_clean)), " county rows (Retail: ", qcew_sector_counts$reported_counties[qcew_sector_counts$industry_clean == "Retail Trade"], ", Healthcare: ", qcew_sector_counts$reported_counties[qcew_sector_counts$industry_clean == "Healthcare & Social Assistance"], ", Tech: ", qcew_sector_counts$reported_counties[qcew_sector_counts$industry_clean == "Information & Tech"], ")."),
    paste0("Kept only specific, individual jobs so workers aren't counted multiple times inside broader job categories (narrowing national rows from ", comma(nrow(oews_nat_raw)), " to ", comma(nrow(oews_nat_clean)), ")."),
    paste0("Removed metro areas with fewer than 500 tech workers so small towns wouldn't skew our averages, leaving ", comma(nrow(oews_msa_tech)), " rows across ", n_distinct(oews_msa_tech$area), " metro areas."),
    "Rescaled dollars, inflation points, and job counts to start at 100 in Jan 2015 so they can be compared fairly on the same chart."
  )
)

features_summary_tbl <- tibble(
  `New Metric` = c(
    "Average Business Size",
    "City Pay Bonus (%)",
    "Inflation-Adjusted Wage",
    "Quits-to-Layoffs Ratio",
    "Pay Growth & Pay Gap"
  ),
  Dataset = c(
    "County Industry Data",
    "City & National Job Data",
    "Monthly Economic Data",
    "Monthly Economic Data",
    "National Job Data"
  ),
  Formula = c(
    "Total Employees / Number of Businesses",
    "100 * (City Median Pay - U.S. Median Pay) / U.S. Median Pay",
    "Hourly Pay * (Latest Inflation / Month's Inflation)",
    "Voluntary Quits / Layoffs",
    "Top 10% Pay / Bottom 10% Pay  &  (Average Pay - Median Pay) / Median Pay"
  ),
  `What It Tells Us` = c(
    "How many people work at a typical business location in that county and industry.",
    "How much more (or less) a city pays for the exact same tech job compared to the national average.",
    "What hourly pay is actually worth in today's dollars after accounting for rising prices.",
    "Whether quits outnumber layoffs. Values above 1 mean more workers quit than were laid off.",
    "How much pay grows from entry-level to senior roles, and whether a few top earners pull the average up."
  )
)

filter_choices <- c("All 3 Sectors", sort(unique(qcew_clean$industry_clean)))

# Task 4
tech_job_choices <- c("All Tech Jobs", sort(unique(oews_msa_tech$occ_title)))

# Task 5
model_industry_choices <- sort(unique(qcew_clean$industry_clean))

# Task 5, Part A
tech_cor_test <- cor.test(oews_msa_tech$loc_quotient, oews_msa_tech$a_median, method = "pearson")
tech_cor_tidy <- broom::tidy(tech_cor_test)

# Task 3
# Step 3.1
task3_summary <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(
    Counties          = n(),
    Total_Workers     = sum(annual_avg_emplvl),
    Unweighted_Median = median(annual_avg_wkly_wage),
    Weighted_Average  = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
    Concentration_Gap = 100 * (Weighted_Average / Unweighted_Median - 1),
    .groups = "drop"
  )

# Step 3.2: Verify Against Official BLS US000 National Totals
us000_check <- task3_summary |>
  mutate(
    BLS_National_Weekly_Pay = case_match(
      industry_clean,
      "Information & Tech"             ~ 3022,
      "Healthcare & Social Assistance" ~ 1255,
      "Retail Trade"                   ~ 764
    ),
    Difference_vs_US000 = Weighted_Average - BLS_National_Weekly_Pay,
    Why_They_Differ = "Small counties with private or hidden data are left out of our county file, while the official U.S. total includes every worker nationwide."
  )


# --- END STEP 1b -------------------------------------------------------------

# The correlation test is calculated with the cleaned data above and shown on Tab 3.


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "Where Work Pays", titleWidth = 260),

  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),

    # --- Sidebar Filters for Tab 2 (Charts) ---
    # Filters for the charts on Tab 2.
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Industry Filter (Charts 1–2)", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Workers (Charts 1–2)", min = 0, max = 5000, value = 50, step = 50),
        selectInput("selected_tech_job", "Tech Job Filter (Charts 3–4)", choices = tech_job_choices),
        sliderInput("year_range", "Years Shown (Charts 5–6)", min = 2015, max = 2025, value = c(2015, 2025), sep = "")
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Use this tab to review the test, model results, diagnostics, and pay predictions.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),

    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),

  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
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

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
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
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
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
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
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
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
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

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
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
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),

    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # Project focus and questions.
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Tech Work Pays: Comparing Sectors, Cities & Job Stability", style = "margin-top: 0; font-weight: 600;"),
            p("Using four U.S. Bureau of Labor Statistics (BLS) datasets, this project explores how Information & Tech pay, business sizes, city job centers, and national job stability have changed across the United States.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("How do pay and workplace size compare across tech, retail, and healthcare?"),
              tags$li("Which metro areas have the most tech jobs, and how is tech job concentration related to median pay?"),
              tags$li("How have wages and prices changed since 2015, and how has the quits-to-layoffs ratio changed?")
            )
          )
        ),

        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),

        fluidRow(
          box(
            title = "Data checks",
            status = "warning", solidHeader = TRUE, width = 6,
            p("We checked missing values, kept one row per detailed occupation, and left out metro areas with fewer than 500 tech workers."),
            tableOutput("audit_table")
          ),
          box(
            title = "Added measures",
            status = "success", solidHeader = TRUE, width = 6,
            p("These measures describe business size, metro pay, inflation-adjusted wages, and the ratio of quits to layoffs."),
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: Charts and notes
      # Each chart has a short note.
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Key numbers
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),

        # Weekly pay chart and summary
        fluidRow(
          box(
            title = "Weekly Pay by Industry",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), "The box shows the middle half of county pay values; the line marks the median. The orange diamond marks the employment-weighted average.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "County and Worker Pay Summary",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Workplace Size by Industry",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "The curves show how common different workplace sizes are in each industry. The x-axis uses a log scale.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Top 12 Metro Areas by Tech Job Concentration",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "These 12 metro areas have the highest tech job concentration. A score above 1 means tech jobs make up a larger share of local jobs than they do nationwide.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Tech Job Concentration and Pay by Metro Area",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "The points show a positive relationship between tech job concentration and median pay. The line summarizes that pattern; it does not show cause and effect.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Pay and Prices Over Time",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "The indexed lines compare changes from the selected start year. When prices rise faster than pay, inflation-adjusted pay falls.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Monthly Quits and Layoffs",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "The colors show the ratio of quits to layoffs. Values above 1 mean more people quit than were laid off.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),

      # =======================================================================
      # TAB 3: Wage test and model
      # Set the labels and inputs for the wage model.
      # =======================================================================
      tabItem(
        tabName = "model",
        fluidRow(
          box(
            title = "Hypothesis Test: Is Tech Job Concentration Related to Pay?",
            status = "warning", solidHeader = TRUE, width = 12,
            p(
              tags$b("Null hypothesis: "),
              "Tech job concentration and median tech pay are not related across metro areas.",
              tags$br(),
              tags$b("Alternative hypothesis: "),
              "Tech job concentration and median tech pay are related across metro areas."
            ),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Predicting County Weekly Pay with Linear Regression", style = "margin-top: 0; font-weight: 600;"),
            p("This model estimates a county’s average weekly pay using its industry, number of business locations, and average workers per location.", style = "color: #4a5568;"),
            uiOutput("model_equation_text")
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
            title = "Test Your Own County Scenario",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput("pred_industry", "Industry", choices = model_industry_choices, selected = "Information & Tech"),
            numericInput("pred_estabs", "Number of Businesses in County", value = 200, min = 1, max = 50000),
            sliderInput("pred_wpe", "Average Workers per Business", min = 2, max = 250, value = 25)
          ),
          box(
            title = "Predicted Weekly Pay vs. Industry Average",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        fluidRow(
          box(
            title = "What Drives Weekly Pay? (Model Results)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Business Size vs. Weekly Pay Trend",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "Across all three industries, counties with larger workplaces tend to pay higher weekly wages, with Information & Tech sitting well above Healthcare and Retail at every business size.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Prediction Error Check (Residuals vs. Predicted Pay)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Model Limits: "), "Most counties cluster closely around the red zero-error line, showing our model captures the main pay differences between sectors. However, a few major tech hubs earn far more than predicted because this simple model does not include local cost of living or worker education levels.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# Server outputs: filters, charts, test results, model, and predictions.
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  # Tab 1 Outputs
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "Clean County-Sector Rows", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(nrow(oews_msa_tech)), "City Tech Job Rows", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(paste0(n_distinct(oews_msa_tech$area), " Cities / 2015–2025"), "Metro Areas & Years Covered", color = "purple", width = NULL)
  })
  
  output$audit_table <- renderTable({
    audit_summary_tbl
  }, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    features_summary_tbl
  }, striped = TRUE, width = "100%")
  
  # Tab 2 Outputs (Task 3)
  filtered_qcew <- reactive({
    df <- qcew_clean |>
      filter(annual_avg_emplvl >= input$min_emp)
    if (input$selected_industry != "All 3 Sectors") {
      df <- df |> filter(industry_clean == input$selected_industry)
    }
    validate(need(nrow(df) > 0, "No counties match this filter. Try lowering Minimum County Workers."))
    df
  })
  
  output$kpi_total_emp <- renderValueBox({
    valueBox(
      comma(sum(filtered_qcew()$annual_avg_emplvl)),
      "Total Workers in Selection",
      color = "light-blue",
      width = NULL
    )
  })
  output$kpi_weighted_avg <- renderValueBox({
    w_avg <- sum(filtered_qcew()$total_annual_wages) / (52 * sum(filtered_qcew()$annual_avg_emplvl))
    valueBox(
      dollar(round(w_avg, 0)),
      "Typical Worker Weekly Pay (Weighted)",
      color = "teal",
      width = NULL
    )
  })
  output$kpi_unweighted_med <- renderValueBox({
    u_med <- median(filtered_qcew()$annual_avg_wkly_wage)
    valueBox(
      dollar(round(u_med, 0)),
      "Typical County Weekly Pay (Unweighted)",
      color = "purple",
      width = NULL
    )
  })
  
  output$task3_table <- renderTable({
    us000_check |>
      transmute(
        Industry            = industry_clean,
        `Typical County`    = dollar(round(Unweighted_Median, 0)),
        `Typical Worker`    = dollar(round(Weighted_Average, 0)),
        `Pay Gap (%)`       = paste0("+", round(Concentration_Gap, 1), "%"),
        `Official U.S. Avg` = dollar(BLS_National_Weekly_Pay),
        `Difference`        = dollar(round(Difference_vs_US000, 0))
      )
  }, striped = TRUE, width = "100%")
  
  output$chart_1 <- renderPlot({
    plot_df <- filtered_qcew()
    summary_pts <- plot_df |>
      group_by(industry_clean) |>
      summarise(
        weighted_pay = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
        .groups = "drop"
      )
    
    ggplot(plot_df, aes(x = industry_clean, y = annual_avg_wkly_wage, fill = industry_clean)) +
      geom_violin(alpha = 0.2, color = NA) +
      geom_boxplot(width = 0.28, fill = "white", color = "#334155", linewidth = 0.8, outlier.alpha = 0.15, outlier.size = 1.2) +
      geom_point(
        data = summary_pts,
        aes(x = industry_clean, y = weighted_pay),
        color = "#d97706",
        size = 4,
        shape = 18
      ) +
      scale_y_continuous(labels = dollar_format()) +
      coord_cartesian(ylim = range(c(
        quantile(plot_df$annual_avg_wkly_wage, c(0.05, 0.95), na.rm = TRUE),
        summary_pts$weighted_pay
      ), na.rm = TRUE)) +
      scale_fill_brewer(palette = "Set2") +
      labs(
        title    = "Typical County vs. Typical Worker Weekly Pay by Industry",
        subtitle = "Boxes show county pay; line = median; whiskers = spread; orange diamond = worker average. Some counties fall off the y-axis.",
        x        = NULL,
        y        = "Average Weekly Pay ($)",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Data)"
      ) +
      theme_bls() +
      theme(legend.position = "none")
  }, res = 96)

  # Task 4: Six interactive charts, with filters where they apply.
  filtered_msa_tech <- reactive({
    df <- if (input$selected_tech_job == "All Tech Jobs") {
      oews_msa_tech |>
        group_by(area, area_short) |>
        summarise(
          loc_quotient = weighted.mean(loc_quotient, tot_emp),
          a_median     = weighted.mean(a_median, tot_emp),
          tot_emp      = sum(tot_emp),
          .groups      = "drop"
        )
    } else {
      oews_msa_tech |>
        filter(occ_title == input$selected_tech_job)
    }
    validate(need(nrow(df) > 0, "No metro areas match this selection."))
    df
  })
  
  # Step 4.7: Histogram with Density (bls_qcew_county.csv)
  output$chart_2 <- renderPlot({
    ggplot(filtered_qcew(), aes(x = workers_per_estab, fill = industry_clean)) +
      geom_histogram(aes(y = after_stat(density)), bins = 30, alpha = 0.35, position = "identity") +
      geom_density(alpha = 0.45, linewidth = 0.8) +
      scale_x_log10(labels = comma_format()) +
      scale_fill_brewer(palette = "Set2") +
      labs(
        title    = "Distribution of Workplace Size by Industry",
        subtitle = "County distribution of workers per business location (log scale)",
        x        = "Workers per Business Location",
        y        = "Density",
        fill     = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Data)"
      ) +
      theme_bls()
  }, res = 96)
  
  # Step 4.2: Bar Chart (bls_oews_msa.csv)
  output$chart_3 <- renderPlot({
    top_metros <- filtered_msa_tech() |>
      arrange(desc(loc_quotient)) |>
      slice_head(n = 12)
    
    ggplot(top_metros, aes(x = reorder(area_short, loc_quotient), y = loc_quotient)) +
      geom_col(fill = "#2563eb", width = 0.7) +
      geom_text(aes(label = paste0(round(loc_quotient, 2), "x")), hjust = -0.15, size = 3.5, color = "#1e293b") +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
      labs(
        title    = "Top 12 Metro Areas by Tech Job Concentration",
        subtitle = "A score of 1 means the same tech job share as the U.S.; above 1 means a larger local share.",
        x        = NULL,
        y        = "Tech Job Share vs. U.S. Average",
        caption  = "Source: U.S. Bureau of Labor Statistics (May 2024 OEWS Metro Data)"
      ) +
      theme_bls()
  }, res = 96)
  
  # Step 4.5: Scatter / Bubble Plot (bls_oews_msa.csv)
  output$chart_4 <- renderPlot({
    msa_df <- filtered_msa_tech()
    label_df <- msa_df |>
      arrange(desc(loc_quotient * a_median)) |>
      slice_head(n = 8)
    
    ggplot(msa_df, aes(x = loc_quotient, y = a_median, size = tot_emp)) +
      geom_point(alpha = 0.55, color = "#0d9488") +
      geom_smooth(method = "lm", se = FALSE, color = "#d97706", linetype = "dashed", linewidth = 0.9, show.legend = FALSE) +
      geom_text(
        data = label_df,
        aes(label = area_short),
        size = 3.1,
        vjust = -0.8,
        check_overlap = TRUE,
        color = "#1e293b",
        show.legend = FALSE
      ) +
      scale_y_continuous(labels = dollar_format()) +
      scale_size_continuous(labels = comma_format(), range = c(2, 10)) +
      labs(
        title    = "Tech Job Share and Median Pay by Metro Area",
        subtitle = "Each bubble is a metro area. Larger bubbles have more tech workers.",
        x        = "Tech Job Share vs. U.S. Average",
        y        = "Median Annual Salary ($)",
        size     = "Tech Workers",
        caption  = "Source: U.S. Bureau of Labor Statistics (May 2024 OEWS Metro Data)"
      ) +
      theme_bls()
  }, res = 96)
  
  # Step 4.1: Indexed Multi-Series Line Chart (bls_timeseries.csv)
  output$chart_5 <- renderPlot({
    line_df <- ts_wide |>
      filter(year >= input$year_range[1], year <= input$year_range[2]) |>
      select(
        date,
        `Dollar Hourly Pay`             = Avg_Hourly_Earnings_Private,
        `Consumer Prices (Inflation)`   = CPI_All_Items,
        `Inflation-Adjusted Hourly Pay` = Real_Wage
      ) |>
      pivot_longer(-date, names_to = "series", values_to = "val") |>
      group_by(series) |>
      arrange(date, .by_group = TRUE) |>
      mutate(index_val = 100 * val / first(na.omit(val))) |>
      ungroup()
    
    ggplot(line_df, aes(x = date, y = index_val, color = series)) +
      geom_hline(yintercept = 100, linetype = "dotted", color = "#94a3b8") +
      geom_line(linewidth = 1, na.rm = TRUE) +
      scale_color_manual(values = c(
        "Dollar Hourly Pay"             = "#2563eb",
        "Consumer Prices (Inflation)"   = "#dc2626",
        "Inflation-Adjusted Hourly Pay" = "#059669"
      )) +
      labs(
        title    = "Paychecks vs. Inflation Over Time",
        subtitle = paste0("All lines start at 100 in ", input$year_range[1], " to show percentage growth"),
        x        = NULL,
        y        = "Index (Start Year = 100)",
        color    = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics (2015–2025 CES & CPI)"
      ) +
      theme_bls()
  }, res = 96)
  
  # Step 4.6: Calendar Heatmap (bls_timeseries.csv)
  output$chart_6 <- renderPlot({
    heat_df <- ts_wide |>
      filter(year >= input$year_range[1], year <= input$year_range[2])
    
    ggplot(heat_df, aes(x = month_label, y = factor(year), fill = quits_to_layoffs)) +
      geom_tile(color = "white", linewidth = 0.6) +
      scale_fill_viridis_c(option = "viridis", na.value = "#e2e8f0") +
      labs(
        title = paste0("Monthly quits and layoffs (", input$year_range[1], "–", input$year_range[2], ")"),
        subtitle = "Monthly ratio of voluntary quits to layoffs; values above 1 mean quits outnumber layoffs.",
        x        = NULL,
        y        = NULL,
        fill     = "Quits / Layoffs",
        caption  = "Source: U.S. Bureau of Labor Statistics (2015–2025 JOLTS)"
      ) +
      theme_bls() +
      theme(panel.grid = element_blank())
  }, res = 96)

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    r_val <- round(tech_cor_tidy$estimate, 3)
    t_val <- round(tech_cor_tidy$statistic, 2)
    p_val <- ifelse(tech_cor_tidy$p.value < 0.001, "< 0.001", round(tech_cor_tidy$p.value, 4))
    n_obs <- nrow(oews_msa_tech)
    decision <- ifelse(tech_cor_tidy$p.value < 0.05, "Evidence of a relationship (p < 0.05)", "No clear evidence of a relationship")
    
    tibble(
      `Test Used`               = "Pearson Correlation Test (cor.test)",
      `Sample Size`             = paste0(comma(n_obs), " metro-occupation rows"),
      `Correlation (r)`         = as.character(r_val),
      `Test Stat & p-value`     = paste0("t = ", t_val, ", p ", p_val),
      Decision                  = decision,
      `Plain-English Takeaway`  = paste0(
        "The estimated relationship is ", ifelse(r_val >= 0, "positive", "negative"),
        " (r = ", r_val, ") between tech job concentration and median tech pay. This is an association, not proof that one causes the other."
      )
    )
  }, striped = TRUE, width = "100%")
  
  # Part B: Required Linear Regression Modeling (lm()) & Live Prediction Tab
  wage_lm <- lm(annual_avg_wkly_wage ~ industry_clean + annual_avg_estabs + workers_per_estab, data = qcew_clean)
  wage_lm_glance <- broom::glance(wage_lm)
  wage_lm_tidy   <- broom::tidy(wage_lm)
  wage_lm_aug    <- broom::augment(wage_lm, data = qcew_clean)
  
  output$model_equation_text <- renderUI({
    b <- coef(wage_lm)
    eq <- sprintf(
      "Predicted Weekly Pay = %s + (%s × Tech) + (%s × Retail) + (%s × Businesses) + (%s × Workers per Business)",
      dollar(round(b[["(Intercept)"]], 0)),
      dollar(round(b[["industry_cleanInformation & Tech"]], 0)),
      dollar(round(b[["industry_cleanRetail Trade"]], 0)),
      dollar(round(b[["annual_avg_estabs"]], 2)),
      dollar(round(b[["workers_per_estab"]], 2))
    )
    p(tags$b("Fitted Equation: "), tags$code(eq), style = "margin-bottom: 0; color: #1e293b;")
  })
  
  output$kpi_r2 <- renderValueBox({
    adj_r2 <- paste0(round(100 * wage_lm_glance$adj.r.squared, 1), "%")
    valueBox(adj_r2, "Pay Variation Explained (Adjusted R²)", color = "light-blue", width = NULL)
  })
  
  output$kpi_n <- renderValueBox({
    valueBox(comma(nobs(wage_lm)), "Counties Used in Model (N)", color = "teal", width = NULL)
  })
  
  output$kpi_fstat <- renderValueBox({
    f_val <- round(wage_lm_glance$statistic, 1)
    p_txt <- ifelse(wage_lm_glance$p.value < 0.001, "p < 0.001", paste0("p = ", round(wage_lm_glance$p.value, 4)))
    valueBox(paste0("F = ", comma(f_val), " (", p_txt, ")"), "Overall Model Strength", color = "green", width = NULL)
  })
  
  output$lm_coef_table <- renderTable({
    wage_lm_tidy |>
      mutate(
        `Model Factor` = case_match(
          term,
          "(Intercept)"                        ~ "Baseline (Healthcare & Social Assistance)",
          "industry_cleanInformation & Tech"   ~ "Industry: Information & Tech (vs. Healthcare)",
          "industry_cleanRetail Trade"         ~ "Industry: Retail Trade (vs. Healthcare)",
          "annual_avg_estabs"                  ~ "Number of Businesses in County",
          "workers_per_estab"                  ~ "Average Workers per Business"
        ),
        `Weekly Pay Impact` = dollar(round(estimate, 2)),
        `Std. Error`        = dollar(round(std.error, 2)),
        `t-Stat`            = round(statistic, 2),
        `p-value`           = ifelse(p.value < 0.001, "< 0.001", as.character(round(p.value, 4))),
        `What This Means in Plain English` = case_match(
          term,
          "(Intercept)"                        ~ "Starting weekly pay for a baseline Healthcare county before adding business size or count.",
          "industry_cleanInformation & Tech"   ~ "Information & Tech pays this much more per week than Healthcare for counties with the same business size and count.",
          "industry_cleanRetail Trade"         ~ "Retail Trade pays this much less per week than Healthcare for counties with the same business size and count.",
          "annual_avg_estabs"                  ~ "This is the estimated pay difference for one more business location, with the other model factors held steady.",
          "workers_per_estab"                  ~ "This is the estimated pay difference for one more worker per location, with the other model factors held steady."
        )
      ) |>
      select(`Model Factor`, `Weekly Pay Impact`, `Std. Error`, `t-Stat`, `p-value`, `What This Means in Plain English`)
  }, striped = TRUE, width = "100%")
  
  pred_result <- reactive({
    new_county <- tibble(
      industry_clean    = input$pred_industry,
      annual_avg_estabs = input$pred_estabs,
      workers_per_estab = input$pred_wpe
    )
    as_tibble(predict(wage_lm, newdata = new_county, interval = "confidence"))
  })
  
  output$pred_table <- renderTable({
    pred <- pred_result()
    ind_avg <- qcew_clean |>
      filter(industry_clean == input$pred_industry) |>
      summarise(avg = mean(annual_avg_wkly_wage)) |>
      pull(avg)
    diff_val <- pred$fit - ind_avg
    diff_label <- ifelse(
      diff_val >= 0,
      paste0(dollar(round(diff_val, 0)), " above the ", input$pred_industry, " county average"),
      paste0(dollar(round(abs(diff_val), 0)), " below the ", input$pred_industry, " county average")
    )
    
    tibble(
      Result = c(
        "Predicted Average Weekly Pay",
        "95% Confidence Range",
        "Comparison to Industry Average"
      ),
      Value = c(
        paste0(dollar(round(pred$fit, 0)), " / week (", dollar(round(pred$fit * 52, 0)), " / year)"),
        paste0(dollar(round(pred$lwr, 0)), " to ", dollar(round(pred$upr, 0)), " per week"),
        diff_label
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    pred <- pred_result()
    ind_df <- qcew_clean |>
      filter(industry_clean == input$pred_industry)
    ind_avg <- mean(ind_df$annual_avg_wkly_wage)
    
    ggplot(ind_df, aes(x = annual_avg_wkly_wage)) +
      geom_histogram(bins = 35, fill = "#93c5fd", color = "white", alpha = 0.85) +
      geom_vline(xintercept = ind_avg, linetype = "dashed", color = "#475569", linewidth = 0.9) +
      geom_vline(xintercept = pred$fit, color = "#d97706", linewidth = 1.3) +
      scale_x_continuous(labels = dollar_format()) +
      labs(
        title    = paste0("Where Your Prediction Sits in ", input$pred_industry),
        subtitle = "Orange line = predicted pay; dashed line = average pay across counties.",
        x        = "Average Weekly Pay ($)",
        y        = "Number of Counties",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Data)"
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_trend_plot <- renderPlot({
    ggplot(qcew_clean, aes(x = workers_per_estab, y = annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(alpha = 0.2, size = 1.5) +
      geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
      scale_x_log10(labels = comma_format()) +
      scale_y_continuous(labels = dollar_format()) +
      coord_cartesian(ylim = c(0, quantile(qcew_clean$annual_avg_wkly_wage, 0.95, na.rm = TRUE))) +
      scale_color_brewer(palette = "Set2") +
      labs(
        title = "Workplace Size and Weekly Pay",
        subtitle = "The y-axis stops at the 95th percentile so the main pattern is easier to see.",
        x        = "Average Workers per Business",
        y        = "Average Weekly Pay ($)",
        color    = NULL,
        caption  = "Source: U.S. Bureau of Labor Statistics, 2024 QCEW county data."
      ) +
      theme_bls()
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_lm_aug, aes(x = .fitted, y = .resid)) +
      geom_point(alpha = 0.25, color = "#475569", size = 1.5) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#dc2626", linewidth = 0.9) +
      scale_x_continuous(labels = dollar_format()) +
      scale_y_continuous(labels = dollar_format()) +
      labs(
        title    = "Residuals vs. Predicted Weekly Pay",
        subtitle = "Points near the red dashed line have small prediction errors",
        x        = "Model Predicted Weekly Pay ($)",
        y        = "Prediction Error (Actual minus Predicted)",
        caption  = "Source: U.S. Bureau of Labor Statistics (2024 QCEW County Data)"
      ) +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
