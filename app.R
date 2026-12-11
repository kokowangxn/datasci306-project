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

# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(
    area_fips = col_character(),
    industry_code = col_character()
  ),
  show_col_types = FALSE
)
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
oews_msa <- read_csv(
  "data/bls_oews_msa.csv",
  col_types = cols(
    area = col_character(),
    occ_code = col_character()
  ),
  show_col_types = FALSE
)


# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------

qcew_audit <- qcew_raw |>
  summarise(
    raw_rows = n(),
    non_county_codes = sum(str_detect(area_fips, "(000|999)$"), na.rm = TRUE),
    territory_rows = sum(str_sub(area_fips, 1, 2) %in% c("72", "78")),
    missing_weekly_wages = sum(is.na(annual_avg_wkly_wage))
  )

qcew_clean <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    industry_label != "Total_All_Industries",
    annual_avg_wkly_wage > 0,
    annual_avg_emplvl > 0,
    annual_avg_estabs > 0
  ) |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  inner_join(state_lookup, by = "state_fips")

manufacturing_counties <- qcew_clean |>
  filter(
    state_abbr %in% c("MI", "OH", "IN"),
    industry_label == "Manufacturing"
  ) |>
  mutate(workers_per_estab = annual_avg_emplvl / annual_avg_estabs)

summarize_manufacturing_wages <- function(counties) {
  counties |>
    group_by(state_abbr) |>
    summarise(
      counties = n(),
      median_county_wage = median(annual_avg_wkly_wage),
      weighted_wage = weighted.mean(
        annual_avg_wkly_wage,
        w = annual_avg_emplvl
      ),
      .groups = "drop"
    ) |>
    mutate(gap_pct = 100 * (weighted_wage / median_county_wage - 1))
}

manufacturing_wage_summary <- summarize_manufacturing_wages(manufacturing_counties)

# BLS QCEW, 2024 annual private manufacturing, national row US000
manufacturing_benchmark <- qcew_clean |>
  filter(industry_label == "Manufacturing") |>
  summarise(
    county_weighted_wage = weighted.mean(
      annual_avg_wkly_wage,
      w = annual_avg_emplvl
    ),
    bls_us_weekly_wage = 1643,
    difference = county_weighted_wage - bls_us_weekly_wage
  )

oews_audit <- oews_msa |>
  filter(o_group == "detailed") |>
  summarise(
    raw_rows = nrow(oews_msa),
    detailed_rows = n(),
    missing_annual_median = sum(is.na(a_median)),
    missing_employment = sum(is.na(tot_emp)),
    missing_location_quotient = sum(is.na(loc_quotient))
  )

oews_clean <- oews_msa |>
  filter(
    o_group == "detailed",
    area %in% c("19820", "18140", "26900"),
    str_starts(occ_code, "51-"),
    a_median > 0
  )

oews_matched <- oews_clean |>
  group_by(occ_code) |>
  filter(n_distinct(area) == 3) |>
  ungroup()
# --- END STEP 1b -------------------------------------------------------------

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------

workplace_wage_test <- cor.test(
  manufacturing_counties$workers_per_estab,
  manufacturing_counties$annual_avg_wkly_wage,
  method = "spearman",
  exact = FALSE
)

# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "BLS Final Project", titleWidth = 260),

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
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput(
          "selected_states",
          "States to compare",
          choices = c(Michigan = "MI", Ohio = "OH", Indiana = "IN"),
          selected = c("MI", "OH", "IN"),
          multiple = TRUE
        ),
        selectInput(
          "selected_occupation",
          "Production occupation",
          choices = with(
            oews_matched |> distinct(occ_code, occ_title) |> arrange(occ_title),
            setNames(occ_code, occ_title)
          ),
          selected = "51-4041"
        ),
        sliderInput(
          "min_emp", "Minimum manufacturing jobs per county",
          min = 0, max = 5000, value = 0, step = 50
        )
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Prediction guide"),
        p("Choose a state and workplace size. The benchmark is the median wage across reporting counties in that state.",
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
        #chart_2 img {
          min-width: 0;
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
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3(
              "Manufacturing Pay Across Michigan, Ohio, and Indiana",
              style = "margin-top: 0; font-weight: 600;"
            ),
            p(
              "This project uses 2024 BLS QCEW data to compare average weekly manufacturing wages across counties in Michigan, Ohio, and Indiana.",
              "It also uses May 2024 BLS OEWS data to compare median annual pay for the same production occupations across Detroit, Columbus, and Indianapolis.",
              style = "color: #4a5568;"
            ),
            tags$ol(
              tags$li("How do county manufacturing wages vary across Michigan, Ohio, and Indiana?"),
              tags$li("In each state, how does the typical county's weekly wage compare with the employment-weighted average?"),
              tags$li("How does median annual pay for the same production jobs vary across Detroit, Columbus, and Indianapolis?"),
              tags$li("Do counties with larger manufacturing workplaces tend to have higher weekly wages?")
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
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            p(
              "For QCEW, we kept county industry records in the 50 states and D.C. with positive pay, employment, and location counts.",
              "The Tab 2 employment filter keeps counties at or above the selected minimum number of manufacturing jobs.",
              "At the default of zero, all eligible counties in the selected states are included."
            ),
            p(
              "The download script converts OEWS suppression and top-coding markers to missing values (NA) when it reads numeric fields.",
              "The wage comparison uses detailed production occupations with reported median pay in all three metros.",
              "The audit counts missing values across detailed occupations before filtering to those metros. Some checks overlap."
            ),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),

        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Weekly Manufacturing Wages by State",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(
              "Michigan had the largest gap in the full three-state comparison. Its employment-weighted wage was 23.6% above its county median.",
              "About 71% of Michigan's reported manufacturing jobs were in the highest-wage quarter of its reporting counties. Giving those counties more weight pulls the statewide average toward their higher wages.",
              style = "margin-top: 8px; color: #4a5568;"
            ),
            p(
              textOutput("manufacturing_benchmark_note", inline = TRUE),
              tags$a(
                "BLS national benchmark data",
                href = "https://data.bls.gov/cew/data/api/2024/a/industry/31_33.csv",
                target = "_blank", rel = "noopener noreferrer"
              ),
              style = "color: #4a5568;"
            )
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Distribution of County Manufacturing Wages",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(
              "Across all three states, 213 of 259 counties had average weekly manufacturing wages between $1,000 and $1,600. Five counties exceeded $2,000: four in Indiana and one in Ohio.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          ),
          box(
            title = "Workplace Size and Weekly Manufacturing Wages",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(
              "Across all 259 counties, those with more manufacturing employees per business location tended to have higher weekly wages. The Spearman correlation was 0.35.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Median Annual Pay by Metro",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(
              "For machinists, the median was $57,240 in Detroit, $52,790 in Columbus, and $47,640 in Indianapolis. The gap between Detroit and Indianapolis was $9,600 per year.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          ),
          box(
            title = "10th to 90th Percentile Pay by Metro",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(
              "For machinists, Detroit had the widest pay range, from $38,600 to $77,330. Indianapolis had the narrowest, from $39,950 to $67,820.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Median Pay Across Related Production Jobs",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 540),
            p(
              "With Machinists selected, Detroit leads for tool and die makers at $72,300 per year. Indianapolis leads for metal-refining furnace operators at $57,340.",
              style = "margin-top: 8px; color: #4a5568;"
            )
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Spearman Test of Workplace Size and Wages",
            status = "warning", solidHeader = TRUE, width = 12,
            p("The test compares average manufacturing workplace size and average weekly manufacturing wages across 259 counties."),
            p(tags$b("H0"), "Workplace size and weekly wages have zero rank correlation across counties."),
            p(tags$b("H1"), "Counties with larger workplaces tend to rank either higher or lower in weekly wages."),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p(
              "The model estimates a county's average weekly manufacturing wage using its state and average number of manufacturing employees per business location.",
              "Workplace sizes vary widely, so we use a base-2 log scale. The slope estimates the difference in weekly wages associated with doubling workplace size within the same state.",
              style = "color: #4a5568;"
            ),
            textOutput("lm_equation")
          )
        ),

        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),

        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput(
              "pred_state",
              "State",
              choices = c(Michigan = "MI", Ohio = "OH", Indiana = "IN"),
              selected = "MI"
            ),
            sliderInput(
              "pred_wpe",
              "Average workers per manufacturing location",
              min = 16, max = 68, value = 25, step = 1
            )
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),

        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),

        fluidRow(
          box(
            title = "State-Adjusted Wage Trend",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(textOutput("lm_trend_note", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(textOutput("lm_resid_note", inline = TRUE), style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# STEP 6: SERVER LOGIC FOR OVERVIEW, INTERACTIVE CHARTS, AND THE HYPOTHESIS TEST
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(nrow(manufacturing_counties), "Manufacturing counties",
             color = "light-blue", width = NULL)
  })
  
  output$kpi_overview_2 <- renderValueBox({
    valueBox(n_distinct(oews_matched$occ_code), "Matched production occupations",
             color = "teal", width = NULL)
  })
  
  output$kpi_overview_3 <- renderValueBox({
    valueBox(n_distinct(oews_matched$area), "Metro areas",
             color = "purple", width = NULL)
  })

  output$audit_table <- renderTable({
    enframe(
      c(
        "QCEW downloaded rows" = qcew_audit$raw_rows,
        "QCEW IDs ending in 000 or 999" = qcew_audit$non_county_codes,
        "QCEW territory rows" = qcew_audit$territory_rows,
        "QCEW rows missing weekly pay" = qcew_audit$missing_weekly_wages,
        "QCEW cleaned county-industry rows" = nrow(qcew_clean),
        "Manufacturing counties in the analysis" = nrow(manufacturing_counties),
        "OEWS downloaded rows" = oews_audit$raw_rows,
        "OEWS detailed-occupation rows" = oews_audit$detailed_rows,
        "OEWS detailed rows missing median pay" = oews_audit$missing_annual_median,
        "OEWS detailed rows missing employment" = oews_audit$missing_employment,
        "OEWS detailed rows missing location quotient" = oews_audit$missing_location_quotient,
        "OEWS matched metro-occupation rows" = nrow(oews_matched)
      ),
      name = "Audit check",
      value = "Records"
    ) |>
      mutate(Records = comma(Records))
  }, striped = TRUE, width = "100%")

  output$features_table <- renderTable({
    tibble(
      Feature = c(
        "Workers per manufacturing location",
        "Employment-weighted weekly wage",
        "Weighted wage gap",
        "Gap from the official U.S. benchmark"
      ),
      Meaning = c(
        "County manufacturing employment divided by the number of manufacturing locations.",
        "Average county wage weighted by the number of manufacturing jobs in each county.",
        "Percentage difference between the weighted wage and the median county wage.",
        "County-based U.S. weighted wage minus the published BLS national figure."
      )
    )
  }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  state_names <- c(MI = "Michigan", OH = "Ohio", IN = "Indiana")
  state_colors <- c(MI = "#176B87", OH = "#A45720", IN = "#40705B")
  metro_names <- c("19820" = "Detroit", "18140" = "Columbus", "26900" = "Indianapolis")
  metro_colors <- setNames(unname(state_colors), unname(metro_names))

  matched_metro_wages <- oews_matched |>
    mutate(metro = factor(unname(metro_names[area]), levels = unname(metro_names)))

  filtered_counties <- reactive({
    validate(need(length(input$selected_states) > 0, "Select at least one state."))
    req(!is.null(input$min_emp))

    counties <- manufacturing_counties |>
      filter(
        state_abbr %in% input$selected_states,
        annual_avg_emplvl >= input$min_emp
      )
    validate(need(nrow(counties) > 0, "No counties match. Lower the minimum employment or select another state."))
    counties
  })

  filtered_wage_summary <- reactive({
    county_rows <- filtered_counties()
    if (input$min_emp == 0) {
      return(manufacturing_wage_summary |> filter(state_abbr %in% county_rows$state_abbr))
    }
    summarize_manufacturing_wages(county_rows)
  })

  selected_metro_wages <- reactive({
    req(input$selected_occupation)
    wages <- matched_metro_wages |>
      filter(occ_code == input$selected_occupation)
    validate(need(nrow(wages) > 0, "Select an occupation with wages reported in all three metros."))
    wages
  })

  output$kpi_total_emp <- renderValueBox({
    valueBox(
      comma(sum(filtered_counties()$annual_avg_emplvl)),
      "Manufacturing jobs in selected counties",
      color = "light-blue", width = NULL
    )
  })

  output$kpi_weighted_avg <- renderValueBox({
    counties <- filtered_counties()
    valueBox(
      dollar(weighted.mean(counties$annual_avg_wkly_wage, w = counties$annual_avg_emplvl), accuracy = 1),
      "Employment-weighted weekly wage",
      color = "teal", width = NULL
    )
  })

  output$kpi_unweighted_med <- renderValueBox({
    valueBox(
      dollar(median(filtered_counties()$annual_avg_wkly_wage), accuracy = 1),
      "Median county weekly wage",
      color = "purple", width = NULL
    )
  })

  output$task3_table <- renderTable({
    filtered_wage_summary() |>
      transmute(
        State = state_abbr,
        Counties = counties,
        `County median` = dollar(median_county_wage, accuracy = 1),
        `Weighted avg.` = dollar(weighted_wage, accuracy = 1),
        Gap = percent(gap_pct / 100, accuracy = 0.1)
      )
  }, striped = TRUE, width = "100%")

  output$manufacturing_benchmark_note <- renderText({
    sprintf(
      paste(
        "Across reporting U.S. counties, the estimate was %s per week.",
        "The official BLS figure was %s and includes confidential county figures."
      ),
      dollar(manufacturing_benchmark$county_weighted_wage, accuracy = 1),
      dollar(manufacturing_benchmark$bls_us_weekly_wage, accuracy = 1)
    )
  })

  output$chart_1 <- renderPlot({
    ggplot(filtered_counties(), aes(state_abbr, annual_avg_wkly_wage)) +
      geom_boxplot(
        width = 0.5, fill = "#e4ecf7", color = "#334155",
        outlier.alpha = 0.5, outlier.size = 1.8
      ) +
      geom_point(
        data = filtered_wage_summary(),
        aes(x = state_abbr, y = weighted_wage),
        inherit.aes = FALSE, shape = 23, size = 3.7,
        fill = "#147d79", color = "#18334a"
      ) +
      scale_x_discrete(labels = state_names) +
      scale_y_continuous(labels = label_dollar()) +
      labs(
        title = "County wage spread and weighted pay",
        subtitle = "Box lines mark medians. Diamonds mark weighted means.",
        x = NULL, y = "Average weekly wage (USD)",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls(11)
  }, res = 96)

  output$chart_2 <- renderPlot({
    ggplot(filtered_counties(), aes(annual_avg_wkly_wage, fill = state_abbr)) +
      geom_histogram(binwidth = 100, boundary = 0, color = "white", linewidth = 0.25) +
      facet_wrap(vars(state_abbr), nrow = 1, labeller = as_labeller(state_names)) +
      scale_fill_manual(values = state_colors, guide = "none") +
      scale_x_continuous(
        labels = label_dollar(scale = 1 / 1000, suffix = "k"),
        breaks = breaks_pretty(n = 2),
        guide = guide_axis(check.overlap = TRUE)
      ) +
      scale_y_continuous(breaks = breaks_pretty(n = 4)) +
      labs(
        title = "Distribution of county wages",
        subtitle = "Each bar counts counties in a $100 wage band.",
        x = "Average weekly wage (USD)", y = "Counties",
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls(11) +
      theme(panel.spacing.x = grid::unit(12, "pt"))
  }, res = 96)

  output$chart_3 <- renderPlot({
    ggplot(
      filtered_counties(),
      aes(workers_per_estab, annual_avg_wkly_wage, color = state_abbr)
    ) +
      geom_point(size = 2.1, alpha = 0.75) +
      scale_color_manual(values = state_colors, labels = state_names) +
      scale_x_continuous(
        transform = "log2", breaks = breaks_log(n = 5, base = 2),
        labels = label_number()
      ) +
      scale_y_continuous(labels = label_dollar()) +
      labs(
        title = "Workplace size and weekly pay",
        subtitle = "Each point represents one county.",
        x = "Workers per location (log base 2 scale)",
        y = "Average weekly wage (USD)", color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls(11)
  }, res = 96)

  output$chart_4 <- renderPlot({
    wages <- selected_metro_wages()

    ggplot(wages, aes(x = a_median, y = metro, fill = metro)) +
      geom_col(width = 0.55, show.legend = FALSE) +
      geom_text(
        aes(label = dollar(a_median, accuracy = 1)),
        hjust = -0.12, size = 3.4, color = "#243347", show.legend = FALSE
      ) +
      scale_y_discrete(limits = rev(levels(wages$metro))) +
      scale_x_continuous(
        labels = label_dollar(scale = 1 / 1000, suffix = "k"),
        expand = expansion(mult = c(0, 0.24))
      ) +
      scale_fill_manual(values = metro_colors) +
      labs(
        title = "Median pay by metro",
        subtitle = str_wrap(wages$occ_title[[1]], width = 45),
        x = "Median annual wage (U.S. dollars)", y = "Metro area",
        caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS"
      ) +
      theme_bls(11) +
      theme(panel.grid.major.y = element_blank())
  }, res = 96)

  output$chart_5 <- renderPlot({
    wages <- selected_metro_wages()
    validate(need(
      all(is.finite(wages$a_pct10) & is.finite(wages$a_pct90) &
            wages$a_pct10 > 0 & wages$a_pct10 <= wages$a_median &
            wages$a_median <= wages$a_pct90),
      "The selected occupation needs valid wage percentiles in each metro."
    ))

    ggplot(wages, aes(y = metro)) +
      geom_segment(
        aes(x = a_pct10, xend = a_pct90, yend = metro, color = metro),
        linewidth = 1.3, show.legend = FALSE
      ) +
      geom_point(aes(x = a_pct10, color = metro), size = 3.1, show.legend = FALSE) +
      geom_point(aes(x = a_pct90, color = metro), size = 3.1, show.legend = FALSE) +
      geom_point(
        aes(x = a_median), shape = 21, size = 3.6, stroke = 1.05,
        fill = "white", color = "#243347"
      ) +
      scale_y_discrete(limits = rev(levels(wages$metro))) +
      scale_x_continuous(labels = label_dollar(scale = 1 / 1000, suffix = "k")) +
      scale_color_manual(values = metro_colors) +
      labs(
        title = "How wide is the pay range?",
        subtitle = paste(
          str_wrap(wages$occ_title[[1]], width = 45),
          "The ring marks the median.",
          sep = "\n"
        ),
        x = "Annual wage (USD)",
        y = "Metro area",
        caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS"
      ) +
      theme_bls(11) +
      theme(panel.grid.major.y = element_blank())
  }, res = 96)

  output$chart_6 <- renderPlot({
    selected_code <- selected_metro_wages()$occ_code[[1]]
    related_wages <- matched_metro_wages |>
      filter(str_sub(occ_code, 1, 4) == str_sub(selected_code, 1, 4))

    jobs <- related_wages |>
      distinct(occ_code, occ_title) |>
      arrange(desc(occ_code == selected_code), occ_title) |>
      mutate(
        label = str_trunc(occ_title, width = 46),
        label = if_else(occ_code == selected_code, paste("*", label), label)
      )

    ggplot(related_wages, aes(metro, occ_code)) +
      geom_tile(aes(fill = a_median), color = "white", linewidth = 0.75) +
      geom_text(
        aes(label = dollar(a_median, accuracy = 1)),
        size = 3.05, color = "#193b36"
      ) +
      scale_y_discrete(
        limits = rev(jobs$occ_code),
        labels = setNames(jobs$label, jobs$occ_code),
        expand = expansion(add = 0.53)
      ) +
      scale_fill_gradient(low = "#edf5f2", high = "#78b3a5", guide = "none") +
      labs(
        title = "Median wages for related jobs",
        subtitle = str_wrap(
          "Tiles show annual wages in U.S. dollars. An asterisk marks the selected occupation.",
          width = 70
        ),
        x = "Metro area", y = "Production occupation",
        caption = "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS"
      ) +
      theme_bls(11) +
      theme(panel.grid = element_blank(), axis.text.y = element_text(size = 8.5))
  }, res = 96)

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    test <- broom::tidy(workplace_wage_test)
    reject_null <- test$p.value < 0.05
    direction <- if (test$estimate > 0) "higher" else "lower"

    enframe(
      c(
        "Test" = "Two-sided Spearman rank correlation",
        "Counties" = comma(nrow(manufacturing_counties)),
        "Spearman rho" = number(unname(test$estimate), accuracy = 0.001),
        "Test statistic (S)" = comma(unname(test$statistic), accuracy = 1),
        "p-value" = format.pval(test$p.value, digits = 3),
        "Decision at alpha = 0.05" = if (reject_null) "Reject H0" else "Fail to reject H0",
        "Conclusion" = if (reject_null) {
          paste("Across the three states, counties with larger manufacturing workplaces tended to have", direction, "weekly manufacturing wages.")
        } else {
          "The data provide insufficient evidence of a rank association between workplace size and weekly wages."
        }
      ),
      name = "Result",
      value = "Value"
    )
  }, striped = TRUE, width = "100%")

  # ============================================================================
  # STEP 7: REGRESSION, DIAGNOSTICS, AND LIVE PREDICTION
  # ============================================================================
  # Fit once per session. The predictor reuses this model for each selection.
  model_counties <- manufacturing_counties |>
    mutate(state_abbr = factor(state_abbr, levels = c("IN", "MI", "OH")))
  wage_model <- lm(
    annual_avg_wkly_wage ~ log2(workers_per_estab) + state_abbr,
    data = model_counties
  )
  model_fit <- broom::glance(wage_model)
  model_terms <- broom::tidy(wage_model)
  model_diagnostics <- broom::augment(wage_model, data = model_counties)

  output$lm_equation <- renderText({
    coefficients <- coef(wage_model)
    sprintf(
      paste(
        "Estimated weekly wage (USD) = %.2f %+.2f × log₂(workers per location)",
        "%+.2f × Michigan %+.2f × Ohio. Each state term is 1 for that state",
        "and 0 otherwise. Indiana is the reference state."
      ),
      coefficients[["(Intercept)"]],
      coefficients[["log2(workers_per_estab)"]],
      coefficients[["state_abbrMI"]],
      coefficients[["state_abbrOH"]]
    )
  })

  output$kpi_r2 <- renderValueBox({
    valueBox(
      paste(number(model_fit$r.squared, accuracy = 0.001),
            number(model_fit$adj.r.squared, accuracy = 0.001),
            sep = " / "),
      "R² / adjusted R²", color = "light-blue", width = NULL
    )
  })

  output$kpi_n <- renderValueBox({
    valueBox(comma(model_fit$nobs), "Counties in the model", color = "teal", width = NULL)
  })

  output$kpi_fstat <- renderValueBox({
    valueBox(
      number(model_fit$statistic, accuracy = 0.01),
      paste("Overall F statistic, p =", format.pval(model_fit$p.value, digits = 3)),
      color = "green", width = NULL
    )
  })

  output$lm_coef_table <- renderTable({
    model_terms |>
      transmute(
        Term = recode(
          term,
          "(Intercept)" = "Intercept (Indiana reference)",
          "log2(workers_per_estab)" = "Doubling workplace size",
          "state_abbrMI" = "Michigan vs. Indiana",
          "state_abbrOH" = "Ohio vs. Indiana"
        ),
        `Estimate (USD)` = number(estimate, accuracy = 0.01),
        `Std. error (USD)` = number(std.error, accuracy = 0.01),
        `t-statistic` = number(statistic, accuracy = 0.01),
        `p-value` = format.pval(p.value, digits = 3),
        Interpretation = recode(
          term,
          "(Intercept)" = "Estimated weekly wage in Indiana at one worker per location, outside the observed range.",
          "log2(workers_per_estab)" = "Estimated change in weekly wage for a doubling of workplace size within the same state.",
          "state_abbrMI" = "Estimated weekly wage difference between Michigan and Indiana at the same workplace size.",
          "state_abbrOH" = "Estimated weekly wage difference between Ohio and Indiana at the same workplace size."
        )
      )
  }, striped = TRUE, width = "100%")

  wage_prediction <- reactive({
    state <- input$pred_state
    workers <- input$pred_wpe
    req(state, !is.null(workers))
    validate(
      need(length(state) == 1L && state %in% wage_model$xlevels$state_abbr,
           "Choose one of the three states."),
      need(is.numeric(workers) && length(workers) == 1L && is.finite(workers) && workers > 0,
           "Enter a positive workplace size.")
    )

    state_counties <- model_counties |> filter(state_abbr == state)
    validate(need(
      between(workers, min(state_counties$workers_per_estab), max(state_counties$workers_per_estab)),
      "Choose a workplace size within the observed range for this state."
    ))

    interval <- predict(
      wage_model,
      newdata = tibble(state_abbr = state, workers_per_estab = workers),
      interval = "confidence", level = 0.95
    )
    tibble(
      state_abbr = state,
      workers_per_estab = workers,
      fit = interval[1, "fit"],
      lwr = interval[1, "lwr"],
      upr = interval[1, "upr"],
      benchmark = median(state_counties$annual_avg_wkly_wage)
    )
  })

  output$pred_table <- renderTable({
    prediction <- wage_prediction()
    enframe(
      c(
        "Estimated mean weekly wage" = dollar(prediction$fit, accuracy = 0.01),
        "95% confidence interval for the mean" = paste(
          dollar(prediction$lwr, accuracy = 0.01),
          "to",
          dollar(prediction$upr, accuracy = 0.01)
        ),
        "Observed median county wage in the state" = dollar(prediction$benchmark, accuracy = 0.01),
        "Estimate minus state benchmark" = dollar(prediction$fit - prediction$benchmark, accuracy = 0.01)
      ),
      name = "Weekly wage measure",
      value = "Value"
    )
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    prediction <- wage_prediction()
    state_code <- as.character(prediction$state_abbr[[1]])
    county_wages <- model_counties |> filter(state_abbr == state_code)
    marker_order <- c("Model prediction", "County median")

    ggplot(county_wages, aes(x = annual_avg_wkly_wage)) +
      annotate(
        "rect", xmin = prediction$lwr, xmax = prediction$upr,
        ymin = 0, ymax = Inf, fill = "#C8DCEC", alpha = 0.65
      ) +
      geom_histogram(
        binwidth = 100, boundary = 0, fill = state_colors[[state_code]],
        alpha = 0.48, color = "white", linewidth = 0.35
      ) +
      geom_vline(
        data = prediction,
        aes(xintercept = benchmark, color = "County median", linetype = "County median"),
        linewidth = 1.2
      ) +
      geom_vline(
        data = prediction,
        aes(xintercept = fit, color = "Model prediction", linetype = "Model prediction"),
        linewidth = 0.85
      ) +
      scale_color_manual(
        values = c("Model prediction" = "#142D4A", "County median" = "#A14326"),
        breaks = marker_order
      ) +
      scale_linetype_manual(
        values = c("Model prediction" = "longdash", "County median" = "solid"),
        breaks = marker_order
      ) +
      scale_x_continuous(labels = label_dollar(scale = 1 / 1000, suffix = "k")) +
      scale_y_continuous(breaks = breaks_pretty(n = 4), expand = expansion(mult = c(0, 0.08))) +
      labs(
        title = paste("Observed wages and predicted pay in", state_names[[state_code]]),
        subtitle = paste0(
          "At ", prediction$workers_per_estab, " workers per manufacturing location\n",
          "Shading shows the 95% confidence interval for the mean."
        ),
        x = "Average weekly manufacturing wage (U.S. dollars)", y = "Counties",
        color = NULL, linetype = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics, 2024 QCEW"
      ) +
      theme_bls(11) +
      theme(legend.margin = margin(0, 0, 0, 0))
  }, res = 96)

  output$lm_trend_plot <- renderPlot({
    # Add each county's residual to its fitted wage on the Indiana baseline.
    trend_data <- model_diagnostics |>
      mutate(
        indiana_wage = predict(
          wage_model,
          newdata = tibble(workers_per_estab = workers_per_estab, state_abbr = "IN")
        ),
        adjusted_weekly_wage = indiana_wage + .resid
      )

    ggplot(trend_data, aes(workers_per_estab, adjusted_weekly_wage)) +
      geom_point(aes(color = state_abbr), size = 2.1, alpha = 0.72) +
      geom_smooth(
        method = "lm", formula = y ~ x, se = FALSE,
        color = "#18334a", linewidth = 0.9
      ) +
      scale_color_manual(values = state_colors, labels = state_names) +
      scale_x_continuous(
        transform = "log2", breaks = breaks_log(n = 5, base = 2),
        labels = label_number()
      ) +
      scale_y_continuous(labels = label_dollar()) +
      labs(
        title = "Workplace size and adjusted wages",
        subtitle = "County wages adjusted to the Indiana baseline.",
        x = "Workers per location (log base 2 scale)",
        y = "State-adjusted weekly wage (USD)", color = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls(11)
  }, res = 96)

  output$lm_resid_plot <- renderPlot({
    ggplot(model_diagnostics, aes(.fitted, .resid)) +
      geom_hline(yintercept = 0, color = "#64748b", linetype = "dashed") +
      geom_point(aes(color = state_abbr), size = 2.1, alpha = 0.72) +
      geom_smooth(
        method = "loess", formula = y ~ x, se = FALSE,
        method.args = list(family = "symmetric"),
        color = "#703568", linewidth = 0.9
      ) +
      scale_color_manual(values = state_colors, labels = state_names) +
      scale_x_continuous(labels = label_dollar(), breaks = breaks_pretty(n = 4)) +
      scale_y_continuous(labels = label_dollar()) +
      labs(
        title = "Residuals versus fitted wages",
        subtitle = "The dashed line marks zero prediction error.",
        x = "Fitted weekly wage (USD)", y = "Observed minus fitted (USD)",
        color = NULL, caption = "Source: U.S. Bureau of Labor Statistics (QCEW, 2024)"
      ) +
      theme_bls(11)
  }, res = 96)

  output$lm_trend_note <- renderText({
    sprintf(
      paste(
        "Within a state, doubling workplace size is associated with an estimated change of %s in weekly pay.",
        "The model explains %s of the variation in county wages."
      ),
      dollar(coef(wage_model)[["log2(workers_per_estab)"]], accuracy = 1),
      percent(model_fit$r.squared, accuracy = 0.1)
    )
  })

  output$lm_resid_note <- renderText({
    sprintf(
      paste(
        "The residual smoother bends slightly around zero, suggesting mild curvature remains in the wage relationship.",
        "Residuals are more spread out around fitted wages of $1,300 to $1,400.",
        "One county was %s above its fitted wage.",
        "Local differences, such as industry mix and access to metro labor markets, may explain some of the remaining variation."
      ),
      dollar(max(model_diagnostics$.resid), accuracy = 1)
    )
  })
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
