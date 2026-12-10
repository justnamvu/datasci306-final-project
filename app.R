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
library(maps)       # county polygons for Chart 2 (pure R, no system libraries needed)

MIN_MSA_EMP <- 500
MODEL_OCC <- "15-1252"  # Software Developers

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

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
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

MIN_MSA_EMP <- 500
MODEL_OCC   <- "15-1252"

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
# qcew_raw <- read_csv(
#   "data/bls_qcew_county.csv",
#   col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# oews_msa <- read_csv(
#   "data/bls_oews_msa.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )

# --- STEP 1 (OEWS part - Nam) ------------------------------------------------
# 1a. Load OEWS metro + national files
oews_msa_raw <- read_csv(
  "data/bls_oews_msa.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)
oews_nat_raw <- read_csv(
  "data/bls_oews_national.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

# 1b. National benchmark: detailed occupations only (avoids SOC double-counting)
oews_nat_clean <- oews_nat_raw |>
  filter(o_group == "detailed") |>
  select(occ_code, occ_title, tot_emp, a_median, a_pct10, a_pct90)

# 1c. Metro table: clean step by step, recording row counts for the audit table
msa_step1 <- oews_msa_raw |> filter(o_group == "detailed")
msa_step2 <- msa_step1 |> filter(prim_state != "PR")
msa_step3 <- msa_step2 |> filter(!is.na(tot_emp), !is.na(loc_quotient)) 
msa_step4 <- msa_step3 |> filter(!is.na(a_median), a_median > 0)
msa_step5 <- msa_step4 |> filter(tot_emp >= MIN_MSA_EMP)

msa_clean <- msa_step5 |>
  mutate(
    # "Allentown-Bethlehem-Easton, PA-NJ" -> "Allentown, PA" (keep Winston-Salem intact)
    city = str_extract(area_title, "^[^,]+"),
    city = if_else(str_starts(city, "Winston-Salem"), "Winston-Salem", str_remove(city, "-.*$")),
    metro_short = paste0(city, ", ", str_extract(area_title, "(?<=, )[A-Z]{2}"))
  ) |>
  left_join(select(oews_nat_clean, occ_code, a_median_nat = a_median), by = "occ_code") |>
  mutate(premium_pct = 100 * (a_median - a_median_nat) / a_median_nat) |>
  select(area, area_title, metro_short, prim_state, occ_code, occ_title,
         tot_emp, jobs_1000, loc_quotient, a_median, a_pct10, a_pct90,
         a_median_nat, premium_pct)

msa_audit <- tibble(
  Step = c(
    "OEWS MSA raw rows",
    "Keep o_group == \"detailed\"",
    "Drop Puerto Rico metros",
    "Drop missing tot_emp / loc_quotient",
    "Drop missing or top-coded a_median",
    paste0("Keep tot_emp >= ", MIN_MSA_EMP, " (msa_clean)")
  ),
  Rows = c(nrow(oews_msa_raw), nrow(msa_step1), nrow(msa_step2),
           nrow(msa_step3), nrow(msa_step4), nrow(msa_step5))
)

# Dropdown choices for Tab 2
occ_choices <- msa_clean |>
  count(occ_code, occ_title) |>
  filter(n >= 30) |>
  arrange(occ_title) |>
  (\(d) setNames(d$occ_code, d$occ_title))()

rm(msa_step1, msa_step2, msa_step3, msa_step4, msa_step5)
# --- END STEP 1 (OEWS part) ---------------------------------------------------

# --- STEP 1 (QCEW part - Carter) ---------------------------------------------
# 1a. Load county file; area_fips MUST be character so "01001" keeps its leading zero
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

# Readable labels for the 3 private sectors we compare
qcew_sectors <- c(
  Retail_Trade                 = "Retail Trade",
  Information_Tech_Media       = "Information (Tech & Media)",
  Healthcare_Social_Assistance = "Healthcare & Social Assistance"
)

# 1b. Clean step by step, keeping each step so the audit table can report row counts
qcew_step1 <- qcew_raw |> filter(!str_detect(area_fips, "(000|999)$"))      # drop statewide / unknown-county rows
qcew_step2 <- qcew_step1 |> filter(str_sub(area_fips, 1, 2) <= "56")        # 50 states + DC (drop PR "72", VI "78")
qcew_step3 <- qcew_step2 |> filter(industry_label != "Total_All_Industries")  # avoid double-counting the sectors
qcew_step4 <- qcew_step3 |>                                                 # guard ratios and log scales
  filter(annual_avg_estabs > 0, annual_avg_emplvl > 0, annual_avg_wkly_wage > 0)

qcew_clean <- qcew_step4 |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  left_join(state_lookup, by = "state_fips") |>
  mutate(
    industry_clean    = factor(unname(qcew_sectors[industry_label]), levels = unname(qcew_sectors)),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  group_by(industry_clean) |>
  mutate(high_wage = factor(
    if_else(annual_avg_wkly_wage > median(annual_avg_wkly_wage), "Above", "At or below"),
    levels = c("Above", "At or below")
  )) |>
  ungroup() |>
  select(area_fips, state_fips, state_abbr, region, industry_clean,
         annual_avg_estabs, annual_avg_emplvl, total_annual_wages, annual_avg_wkly_wage,
         workers_per_estab, high_wage)

qcew_audit <- tibble(
  Step = c(
    "QCEW county raw rows",
    "Drop statewide/unknown codes ending 000/999",
    "Keep 50 states + DC (state FIPS <= 56)",
    "Drop Total_All_Industries",
    "Keep positive estabs, employment and wages (qcew_clean)"
  ),
  Rows = c(nrow(qcew_raw), nrow(qcew_step1), nrow(qcew_step2), nrow(qcew_step3), nrow(qcew_step4))
)
rm(qcew_step1, qcew_step2, qcew_step3, qcew_step4)

# 1c. Task 3: "typical county" (unweighted median) vs. "typical worker" (employment-weighted)
#     weighted_avg = total payroll / (52 weeks x total employment)
task3_summary <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(
    n_counties        = n(),
    unweighted_median = median(annual_avg_wkly_wage),
    weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
    .groups = "drop"
  ) |>
  mutate(gap_pct = 100 * (weighted_avg / unweighted_median - 1))

# 1d. County polygons for the Chart 2 map (maps package; lower 48 + DC only).
#     county.fips names multi-part counties "state,county:part", so strip the ":part" suffix.
county_polys <- map_data("county") |>
  mutate(polyname = paste(region, subregion, sep = ",")) |>
  left_join(
    maps::county.fips |>
      mutate(polyname = str_remove(polyname, ":.*$"),
             area_fips = str_pad(as.character(fips), 5, pad = "0")) |>
      distinct(polyname, .keep_all = TRUE) |>
      select(polyname, area_fips),
    by = "polyname"
  )
state_polys <- map_data("state")

# One shared color scale for all 3 industries on the Chart 2 map, so Retail, Tech and
# Healthcare are directly comparable (2nd-98th percentile of every county-industry wage)
map_wage_limits <- quantile(qcew_clean$annual_avg_wkly_wage, c(0.02, 0.98))

# County centers for the weighted (bubble) view of Chart 2: middle of each county's outline
county_centroids <- county_polys |>
  filter(!is.na(area_fips)) |>
  group_by(area_fips) |>
  summarise(long = mean(range(long)), lat = mean(range(lat)), .groups = "drop")

# Weighted quantile: smallest wage where the cumulative weight reaches p
# (with all weights = 1 this is an ordinary unweighted quantile)
wtd_quantile <- function(x, w, p) {
  o  <- order(x)
  cw <- cumsum(w[o]) / sum(w)
  sapply(p, \(pp) x[o][which(cw >= pp)[1]])
}
# --- END STEP 1 (QCEW part) --------------------------------------------------

# --- END STEP 1b -------------------------------------------------------------

# Industry dropdown choices for Charts 1-3
filter_choices <- levels(qcew_clean$industry_clean)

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


# Provisional inputs until Carter and Nam merge their Step 1 objects.
if (!exists("qcew_clean")) {
  county_raw <- read_csv("data/bls_qcew_county.csv", col_types = cols(area_fips = col_character()),
                         show_col_types = FALSE)
  county_geo <- county_raw |>
    filter(!str_detect(area_fips, "(000|999)$")) |>
    mutate(state_fips = str_sub(area_fips, 1, 2)) |>
    inner_join(state_lookup, by = "state_fips")
  sectors <- c(Retail_Trade = "Retail Trade", Information_Tech_Media = "Information (Tech & Media)",
               Healthcare_Social_Assistance = "Healthcare & Social Assistance")
  county_sectors <- filter(county_geo, industry_label %in% names(sectors))
  qcew_clean <- county_sectors |>
    filter(annual_avg_estabs > 0, annual_avg_emplvl > 0, annual_avg_wkly_wage > 0) |>
    mutate(industry_clean = factor(unname(sectors[industry_label])),
           workers_per_estab = annual_avg_emplvl / annual_avg_estabs) |>
    group_by(industry_clean) |>
    mutate(high_wage = factor(if_else(annual_avg_wkly_wage > median(annual_avg_wkly_wage),
                                      "Above", "At or below"))) |>
    ungroup()
  qcew_audit <- tibble(Step = c("Raw rows", "Counties in 50 states and DC", "Selected private industries",
                                "Positive jobs, establishments and wages"),
                       Rows = c(nrow(county_raw), nrow(county_geo), nrow(county_sectors), nrow(qcew_clean)))
}
if (!exists("msa_clean")) {
  metro_raw <- read_csv("data/bls_oews_msa.csv", col_types = cols(area = col_character()),
                        show_col_types = FALSE)
  metro_detail <- filter(metro_raw, o_group == "detailed")
  metro_floor <- filter(metro_detail, tot_emp >= MIN_MSA_EMP)
  oews_nat_clean <- read_csv("data/bls_oews_national.csv", show_col_types = FALSE) |>
    filter(o_group == "detailed") |>
    select(occ_code, occ_title, tot_emp, a_median, a_pct10, a_pct90)
  msa_clean <- metro_floor |>
    drop_na(loc_quotient, a_median) |>
    left_join(select(oews_nat_clean, occ_code, a_median_nat = a_median), by = "occ_code",
              relationship = "many-to-one") |>
    mutate(
      metro_short = if_else(str_detect(area_title, ","),
                            str_c(str_extract(area_title, "^[^,-]+"), ", ", prim_state),
                            area_title),
      premium_pct = 100 * (a_median - a_median_nat) / a_median_nat
    )
  msa_audit <- tibble(Step = c("Raw metro rows", "Detailed occupations", "Employment floor",
                               "Reported location quotient and median pay"),
                      Rows = c(nrow(metro_raw), nrow(metro_detail), nrow(metro_floor), nrow(msa_clean)))
}
region_counts <- table(qcew_clean$region, qcew_clean$high_wage)
region_test <- chisq.test(region_counts)
region_test_tidy <- broom::tidy(region_test)
msa_model_data <- filter(msa_clean, occ_code == MODEL_OCC)
national_benchmark <- filter(oews_nat_clean, occ_code == MODEL_OCC)$a_median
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
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50),
        radioButtons(
          "pay_view", "Pay view (Charts 1-2)",
          choices = c("Unweighted: typical county" = "unweighted",
                      "Weighted: typical worker"   = "weighted")
        )
      )
    ),

    # --- Metro filters for Charts 4-6 (Nam) ---
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("city"), " Metro Filters (Charts 4-6)"),
        selectInput(
          "selected_occ", "Occupation",
          choices  = occ_choices,
          selected = MODEL_OCC
        ),
        p("Metros with at least 500 workers in the selected occupation.",
          style = "font-size: 11.5px; color: #64748b; margin-top: -6px;")
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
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
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Work Pays | The Geographic Divide", style = "margin-top: 0; font-weight: 600;"),
            p("We compare pay across U.S. counties and metro areas using 2024 QCEW county wages and May 2024 OEWS metro and national occupational estimates.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("How do weekly wages in retail, information, and healthcare vary by Census region, and how does employment weighting change the picture?"),
              tags$li("Do software developers earn more in metros where the occupation is more concentrated?"),
              tags$li("Which metros pay the largest premium over the national median for the same occupation?")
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
            p("QCEW covers counties in the 50 states and DC. OEWS uses detailed occupations and requires reported employment, concentration and median pay. Missing and top-coded wage percentiles remain missing."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("Measures used to compare workplaces, county wages, and metro pay."),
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
            title = "Chart 1: County Wages by Industry (Violin + Boxplot)",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            uiOutput("chart_1_insight")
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
            title = "Chart 2: Where Is Pay High? (County Choropleth Map)",
            status = "primary", solidHeader = TRUE, width = 6,
            radioButtons(
              "map_industry", NULL, inline = TRUE,
              choices = c("Retail" = "Retail Trade",
                          "Tech" = "Information (Tech & Media)",
                          "Healthcare" = "Healthcare & Social Assistance")
            ),
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "),
              "All three maps share one color scale, so colors compare directly across industries. Retail is purple almost",
              "everywhere: most counties pay $550-$750 a week, and only expensive metros such as San Francisco and Manhattan",
              "turn orange. Tech and Healthcare light up in orange and yellow pockets. Tech's brightest spots are hubs such as",
              "San Mateo and Santa Clara, CA (over $9,000 a week), while much of the rural interior is gray because BLS suppresses",
              "counties with too few tech employers to protect confidentiality. Healthcare is reported in fewer counties than",
              "Retail (about 1,850 vs. 3,060), but it pays more than Retail in 96% of the counties that report both. In all three industries the Northeast",
              "and West have higher county medians than the Midwest and South. Switch to the weighted view (bubble size =",
              "workers) and Tech's workforce collapses into a few large, bright-yellow bubbles (Los Angeles, the Bay Area,",
              "Seattle, New York), which is why the typical tech worker earns far more than the typical tech county.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: TODO (e.g., Calendar Heatmap or Faceted Small Multiples)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 3.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Does Concentration Pay? (Bubble Chart)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 400),
            p(tags$b("Insight: "),
              "For Software Developers (default view), metros that specialize in the job pay more: location quotient and median pay are moderately positively correlated (r = 0.60, 169 metros). Metros with an above-average concentration (LQ > 1) have a typical median of $129,600, versus $117,550 where the job is under-represented. San Jose is the outlier on both axes, with 7.4 times the national concentration and a $208K median. Concentration alone does not set pay, though: New York sits near LQ 1.2 but pays $162K, which points to cost of living and industry mix as other drivers. Select other occupations to compare; for Registered Nurses the pattern is much weaker.",
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: Metro Pay Premium (Diverging Bar Chart)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 400),
            p(tags$b("Insight: "),
              "The same job pays very differently by location. Software Developers in San Jose earn 56% above the U.S. median ($133,080), while those in Sioux Falls earn 34% below it, a 90-point swing for identical work. Every top-paying metro is a coastal or tech hub (San Jose, San Francisco, Seattle, New York, Boulder). Notably, only 13% of the 169 metros pay above the national median: the national figure is pulled up by a few large, high-wage hubs, so the 'typical metro' pays less than the 'typical developer' earns. This is the same weighted-vs-unweighted effect explored in Task 3.",
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Entry-Level vs. Senior Pay by Metro (Dumbbell Plot)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 420),
            p(tags$b("Insight: "),
              "Among the 12 largest Software Developer markets, the top tier (New York, Los Angeles, Boston, Washington DC, Denver) raises pay at every career stage: entry-level (10th percentile) pay of about $94K-$100K, versus about $78K-$82K elsewhere, and senior (90th percentile) pay above $208K. Within each metro, senior developers earn roughly 2.1-2.5 times what entry-level developers earn; Austin has the widest ratio (2.46x), with a South-level starting salary ($81K) but a near-coastal senior ceiling ($199K). Six metros are excluded because BLS top-codes their 90th percentile, so the true senior pay in those markets is even higher.",
              style = "margin-top: 8px; color: #4a5568;")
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
            title = "Task 5A: Above-median county wages by region",
            status = "warning", solidHeader = TRUE, width = 12,
            p("H0: The share of county-industry records above their industry's median wage is the same across Census regions."),
            p("H1: The share differs in at least one region."),
            p("A county can contribute records for multiple industries. Dependence between those records makes the pooled test exploratory."),
            textOutput("region_conclusion"),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("The model estimates software developers' metro median annual pay in dollars. It uses concentration and log employment so equal proportional changes in employment have equal modeled dollar effects."),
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
            numericInput("pred_lq", "Location quotient", median(msa_model_data$loc_quotient),
                         min = min(msa_model_data$loc_quotient), max = max(msa_model_data$loc_quotient), step = 0.01),
            numericInput("pred_emp", "Software developer employment", round(median(msa_model_data$tot_emp)),
                         min = min(msa_model_data$tot_emp), max = max(msa_model_data$tot_emp), step = 1),
            p("The interval estimates the mean metro median pay for these inputs.")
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
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            textOutput("lm_trend_insight")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            textOutput("lm_resid_insight"),
            p("Local living costs and employer mix are outside the model. The fitted relationships are descriptive.")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(n_distinct(qcew_clean$area_fips)), "Counties represented", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(n_distinct(msa_clean$area)), "Metros represented", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(comma(nrow(msa_model_data)), "Software developer metros in model", color = "purple", width = NULL)
  })
  output$audit_table <- renderTable({
    bind_rows(QCEW = qcew_audit, OEWS = msa_audit, .id = "Dataset")
  }, striped = TRUE, width = "100%", digits = 0)
  output$features_table <- renderTable({
    tribble(~Feature, ~Calculation,
            "Workers per establishment", "County-industry employment divided by establishments.",
            "Above-median wage", "Weekly wage above the median across counties in the same industry.",
            "Metro pay premium", "100 × (metro median / national median − 1) for the same occupation.",
            "Log employment", "Natural log of metro employment for the occupation.")
  }, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # --- County data for Charts 1-3 (Carter) ---
  # All 3 industries, counties at or above the employment floor (Chart 1 compares industries)
  county_emp_filtered <- reactive({
    req(input$min_emp)
    qcew_clean |> filter(annual_avg_emplvl >= input$min_emp)
  })
  # Selected industry only (Charts 2-3)
  county_filtered <- reactive({
    req(input$selected_industry)
    county_emp_filtered() |> filter(industry_clean == input$selected_industry)
  })

  # --- Metro data for Charts 4-6 (Nam) ---
  msa_filtered <- reactive({
    req(input$selected_occ)
    msa_clean |> filter(occ_code == input$selected_occ)
  })

  # Selected occupation's title, for chart titles and insights
  selected_occ_title <- reactive({
    names(occ_choices)[occ_choices == input$selected_occ]
  })

  output$kpi_total_emp <- renderValueBox({
    # TODO: Compute a dynamic summary KPI from your reactive filtered dataset
    valueBox("TODO", "Active Selection KPI 1", color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    # TODO (Task 3): Compute your weighted average here (e.g., employment-weighted wage or workplace size)
    valueBox("TODO", "Weighted Average (Task 3)", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    # TODO (Task 3): Compute your unweighted geographic median here
    valueBox("TODO", "Unweighted Median (Task 3)", color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    # TODO (Task 3): Group by industry/category and compute unweighted median, weighted average, and % gap
    tibble(
      Group = "TODO: Group by industry or category",
      `Unweighted Median` = "TODO",
      `Weighted Average`  = "TODO",
      `Gap (%)`           = "TODO"
    )
  }, striped = TRUE, width = "100%")

  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  # --- CHART 1 (Carter): Violin + boxplot ------------------------------------
  output$chart_1 <- renderPlot({
    d <- county_emp_filtered()
    validate(need(nrow(d) > 0, "No counties meet this employment floor - lower the slider."))

    weighted <- input$pay_view == "weighted"

    # Axis labels: count counties (unweighted) or workers (weighted), matching what each view counts
    marks <- d |>
      group_by(industry_clean) |>
      summarise(n = n(), workers = sum(annual_avg_emplvl), .groups = "drop") |>
      mutate(axis_lab = paste0(
        str_wrap(as.character(industry_clean), 16), "\n(",
        if (weighted) paste0(label_number(accuracy = 0.1, scale_cut = cut_short_scale())(workers), " workers")
        else paste0(comma(n), " counties"),
        ")"
      ))
    d <- d |> left_join(select(marks, industry_clean, axis_lab), by = "industry_clean")
    lab_levels <- marks$axis_lab[order(marks$industry_clean)]
    d$axis_lab     <- factor(d$axis_lab, levels = rev(lab_levels))
    d$selected     <- d$industry_clean == input$selected_industry

    # Unweighted: every county counts once. Weighted: every county counts once per worker.
    d$w <- if (weighted) d$annual_avg_emplvl else 1

    # Box stats from (weighted) quantiles: whiskers p10-p90, box p25-p75, line = median
    box <- d |>
      group_by(axis_lab) |>
      summarise(q = list(wtd_quantile(annual_avg_wkly_wage, w, c(0.10, 0.25, 0.50, 0.75, 0.90))),
                .groups = "drop") |>
      mutate(p10 = map_dbl(q, 1), p25 = map_dbl(q, 2), p50 = map_dbl(q, 3),
             p75 = map_dbl(q, 4), p90 = map_dbl(q, 5))

    ggplot(d, aes(x = annual_avg_wkly_wage, y = axis_lab)) +
      geom_violin(aes(fill = selected, weight = w), color = NA, alpha = 0.55, scale = "width", width = 0.85,
                  adjust = if (weighted) 1.5 else 1, quantiles = NULL) +
      geom_boxplot(
        data = box, stat = "identity", orientation = "y", width = 0.12,
        aes(y = axis_lab, xmin = p10, xlower = p25, xmiddle = p50, xupper = p75, xmax = p90),
        inherit.aes = FALSE, fill = "white", color = "#334155", linewidth = 0.4
      ) +
      scale_fill_manual(values = c(`TRUE` = "#2563eb", `FALSE` = "#cbd5e1"), guide = "none") +
      # Same x-axis in both views so the shift is easy to see; extra room on the right for Tech's long tail
      scale_x_log10(labels = label_dollar(accuracy = 1), breaks = c(250, 500, 1000, 2000, 4000, 8000),
                    expand = expansion(mult = c(0.02, 0.06))) +
      labs(
        title    = if (weighted) "Weekly wages by industry, 2024: typical worker"
                   else "Weekly wages by industry, 2024: typical county",
        subtitle = paste0(if (weighted) "Box line = typical worker (employment-weighted median).\n"
                          else "Box line = typical county (median wage).\n",
                          "Counties with ", comma(input$min_emp), "+ workers in the industry."),
        x = if (weighted) "Weekly wage, weighted by workers (USD, log scale)"
            else "Average weekly wage per county (USD, log scale)",
        y = NULL,
        caption = "Box = 25th-75th percentile; whiskers = 10th-90th.\nSource: U.S. Bureau of Labor Statistics, QCEW 2024 (private)."
      ) +
      theme_bls(11)
  }, res = 96)

  # Chart 1 insight: numbers recomputed from the same filtered counties as the chart
  output$chart_1_insight <- renderUI({
    m <- county_emp_filtered() |>
      group_by(industry_clean) |>
      summarise(med = median(annual_avg_wkly_wage),
                wavg = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), .groups = "drop") |>
      mutate(gap = 100 * (wavg / med - 1)) |>
      arrange(desc(gap))
    top <- m[1, ]; low <- m[nrow(m), ]
    p(tags$b("Insight: "),
      sprintf("%s has the biggest gap between the typical county (%s/week) and the typical worker (%s/week): %+.0f%%.",
              top$industry_clean, dollar(round(top$med)), dollar(round(top$wavg)), top$gap),
      "The typical worker's pay sits far out in the violin's right tail, meaning most tech workers are clustered in a",
      "handful of large, high-paying counties (Silicon Valley, Seattle, New York) rather than spread across the country.",
      sprintf("%s is the most evenly spread (gap %+.0f%%): where most counties pay is close to what most workers earn.",
              low$industry_clean, low$gap),
      if (input$pay_view == "weighted")
        "In this weighted view each county counts once per worker, so big, high-paying counties dominate and the Tech violin shifts sharply right."
      else
        "In this unweighted view each county counts once, no matter how many people work there. Switch to the weighted view to see the typical worker.",
      "Wages are on a log scale because a few counties pay over 10x the median.",
      style = "margin-top: 8px; color: #4a5568;")
  })

  # --- CHART 2 (Carter): County choropleth of weekly wages ------------------
  output$chart_2 <- renderPlot({
    req(input$map_industry)
    d <- county_emp_filtered() |> filter(industry_clean == input$map_industry)
    validate(need(nrow(d) > 0, "No counties meet this employment floor - lower the slider."))

    weighted <- input$pay_view == "weighted"

    # What's on the map (lower 48 + DC): counties for the unweighted view, workers for the weighted view
    shown     <- semi_join(d, county_centroids, by = "area_fips")
    n_cty_lab <- comma(nrow(shown))
    n_wk_lab  <- label_number(accuracy = 0.1, scale_cut = cut_short_scale())(sum(shown$annual_avg_emplvl))

    # Same color limits for every industry and both views (map_wage_limits, set in STEP 1);
    # values beyond the limits are drawn at the end colors so a few extreme counties don't wash out the map
    wage_scale_args <- list(
      option = "plasma", trans = "log10",
      limits = map_wage_limits, oob = squish,
      breaks = if (weighted) c(500, 1000, 2000) else c(500, 750, 1000, 1500, 2000),
      labels = label_dollar(accuracy = 1),
      na.value = "#e5e7eb",
      name = if (weighted) "County avg weekly wage (USD, log)" else "Avg weekly wage (USD, log scale)",
      guide = guide_colorbar(title.position = "top", title.hjust = 0.5, order = 1,
                             theme = theme(legend.key.width = unit(if (weighted) 4.5 else 8, "cm")))  # full bar length
    )

    if (weighted) {
      # Weighted: one bubble per county, area = number of workers, color = wage.
      # Biggest bubbles drawn first so small counties stay visible on top.
      pts <- d |>
        inner_join(county_centroids, by = "area_fips") |>
        arrange(desc(annual_avg_emplvl))
      p <- ggplot() +
        geom_polygon(data = state_polys, aes(long, lat, group = group),
                     fill = "#f1f5f9", color = "#94a3b8", linewidth = 0.25) +
        geom_point(data = pts, aes(long, lat, size = annual_avg_emplvl, color = annual_avg_wkly_wage),
                   alpha = 0.85, stroke = 0) +
        do.call(scale_color_viridis_c, wage_scale_args) +
        scale_size_area(max_size = 11, name = "Workers in county",
                        breaks = c(10000, 50000, 150000),
                        labels = label_number(scale_cut = cut_short_scale()),
                        guide = guide_legend(title.position = "top", title.hjust = 0.5, order = 2))
    } else {
      # Unweighted: every county filled in, each one counts the same visually
      map_df <- county_polys |>
        left_join(select(d, area_fips, annual_avg_wkly_wage), by = "area_fips")
      p <- ggplot(map_df, aes(long, lat, group = group)) +
        geom_polygon(aes(fill = annual_avg_wkly_wage), color = NA) +
        geom_polygon(data = state_polys, fill = NA, color = "white", linewidth = 0.3) +
        do.call(scale_fill_viridis_c, wage_scale_args)
    }

    p +
      coord_quickmap() +
      labs(
        title    = paste0("County weekly wages, 2024: ",
                          c("Retail Trade" = "Retail", "Information (Tech & Media)" = "Tech & Media",
                            "Healthcare & Social Assistance" = "Healthcare")[[input$map_industry]]),
        subtitle = if (weighted)
                     paste0("Bubble size = workers; color = wage (same scale for all 3 industries).\n",
                            n_wk_lab, " workers in ", n_cty_lab, " counties with ", comma(input$min_emp),
                            "+ workers. Lower 48 + DC.")
                   else
                     paste0("Same color scale for all 3 industries. Gray = suppressed by BLS or\n",
                            "under ", comma(input$min_emp), " workers. ", n_cty_lab, " counties shown. Lower 48 + DC."),
        caption  = "Source: U.S. Bureau of Labor Statistics, QCEW 2024 (private)."
      ) +
      theme_void(base_size = 11) +
      theme(
        plot.title      = element_text(face = "bold", size = 12.5, margin = margin(b = 4)),
        plot.subtitle   = element_text(color = "#4a5568", size = 9.5, margin = margin(b = 6)),
        plot.caption    = element_text(color = "#718096", size = 8.5, hjust = 0),
        legend.position = "bottom",
        legend.box      = "horizontal",
        legend.spacing.x = unit(14, "pt"),
        legend.title    = element_text(size = 9),
        legend.key.height = unit(0.3, "cm"),
        plot.margin     = margin(8, 8, 8, 8)
      )
  }, res = 96)
  output$chart_3 <- renderPlot({ placeholder_plot("TODO: Add Chart 3 (e.g., Calendar Heatmap or Faceted Small Multiples)") }, res = 96)

  # --- CHART 4 (Nam): Bubble - location quotient vs. median pay ----------------
  output$chart_4 <- renderPlot({
    d <- msa_filtered() |>
      left_join(select(state_lookup, state_abbr, region), by = c("prim_state" = "state_abbr"))
    validate(need(nrow(d) >= 5, "Too few metros (fewer than 5) for this occupation - pick another."))

    nat_med <- d$a_median_nat[1]
    
    # Label up to 4 top-paying metros, skipping any that sit too close to one already labeled (prevent overlapping text at any plot size)
    x_rng <- diff(range(log10(d$loc_quotient)))
    y_rng <- diff(range(d$a_median))
    cand <- d |> slice_max(a_median, n = 10) |>
      mutate(nx = log10(loc_quotient) / x_rng, ny = a_median / y_rng)
    keep  <- logical(nrow(cand))
    for (i in seq_len(nrow(cand))) {
      prev <- cand[keep, ]
      keep[i] <- sum(keep) < 4 &&
        !any(abs(prev$nx - cand$nx[i]) < 0.30 & abs(prev$ny - cand$ny[i]) < 0.10)
    }
    lab_d <- cand[keep, ]

    ggplot(d, aes(x = loc_quotient, y = a_median)) +
      { if (!is.na(nat_med)) geom_hline(yintercept = nat_med, linetype = "dashed", color = "#4a5568") } +
      geom_point(aes(size = tot_emp, fill = region), shape = 21, color = "white", alpha = 0.8, stroke = 0.4) +
      geom_text(data = lab_d, aes(label = metro_short), size = 3.1, vjust = -1.1, color = "#1f2328") +
      scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4, 8), labels = label_number(accuracy = 0.01, drop0trailing = TRUE),
                    expand = expansion(mult = c(0.05, 0.12))) +
      scale_y_continuous(labels = label_dollar(scale = 1e-3, suffix = "K"),
                         expand = expansion(mult = c(0.05, 0.15))) +
      scale_size_area(max_size = 11, guide = "none") +
      scale_fill_manual(values = c(Northeast = "#0072B2", Midwest = "#009E73",
                                   South = "#E69F00", West = "#CC79A7"), name = "Region") +
      guides(fill = guide_legend(override.aes = list(size = 4))) +
      labs(
        title = paste0(selected_occ_title(), ": Concentration vs. Pay"),
        subtitle = paste0(nrow(d), " metros; bubble size = workers; dashed line = U.S. median"),
        x = "Location quotient (log scale; 1 = U.S. average concentration)",
        y = "Annual median wage (USD)",
        caption = "Source: U.S. Bureau of Labor Statistics, OEWS May 2024."
      ) +
      theme_bls() +
      theme(legend.margin = margin(0, 0, 0, 0))
  }, res = 96)

  # --- CHART 5 (Nam): Diverging bar - Metro Pay Premium ------------------------
  output$chart_5 <- renderPlot({
    d <- msa_filtered() |> filter(!is.na(premium_pct))
    validate(need(nrow(d) >= 5,
                  "No national median for this occupation (top-coded by BLS), so the premium cannot be computed."))

    n_side <- min(6, floor(nrow(d) / 2))
    top_bottom <- bind_rows(
      slice_max(d, premium_pct, n = n_side, with_ties = FALSE),
      slice_min(d, premium_pct, n = n_side, with_ties = FALSE)
    ) |>
      distinct(area, .keep_all = TRUE) |>
      mutate(direction = if_else(premium_pct >= 0, "Pays above U.S. median", "Pays below U.S. median"),
             metro_short = fct_reorder(metro_short, premium_pct))

    ggplot(top_bottom, aes(x = premium_pct, y = metro_short, fill = direction)) +
      geom_col(width = 0.7) +
      geom_vline(xintercept = 0, color = "#1f2328") +
      geom_text(aes(label = sprintf("%+.0f%%", premium_pct),
                    hjust = if_else(premium_pct >= 0, -0.15, 1.15)), size = 3.1) +
      scale_x_continuous(labels = function(x) paste0(x, "%"),
                         expand = expansion(mult = 0.18)) +
      scale_fill_manual(values = c("Pays above U.S. median" = "#0072B2",
                                   "Pays below U.S. median" = "#E69F00"), name = NULL) +
      labs(
        title = paste0(selected_occ_title(), ": Metro Pay Premium"),
        subtitle = paste0("Top & bottom ", n_side, " of ", nrow(d), " metros; U.S. median = ",
                          dollar(d$a_median_nat[1])),
        x = "Premium vs. U.S. median (%)",
        y = NULL,
        caption = "Premium = 100 x (metro median - U.S. median) / U.S. median.\nSource: U.S. Bureau of Labor Statistics, OEWS May 2024."
      ) +
      theme_bls()
  }, res = 96)

  # --- CHART 6 (Nam): Dumbbell - entry (p10) to senior (p90) pay -----------------
  output$chart_6 <- renderPlot({
    all_d <- msa_filtered()
    d <- all_d |>
      filter(!is.na(a_pct10), !is.na(a_pct90)) |>
      slice_max(tot_emp, n = 12, with_ties = FALSE) |>
      mutate(metro_short = fct_reorder(metro_short, a_median))
    validate(need(nrow(d) >= 3, "Too few metros with published 10th and 90th percentile pay for this occupation."))
    n_topcoded <- sum(is.na(all_d$a_pct90))

    long <- d |>
      select(metro_short, `10th percentile` = a_pct10, Median = a_median, `90th percentile` = a_pct90) |>
      pivot_longer(-metro_short, names_to = "Pay level", values_to = "wage") |>
      mutate(`Pay level` = factor(`Pay level`, levels = c("10th percentile", "Median", "90th percentile")))

    ggplot(d, aes(y = metro_short)) +
      geom_segment(aes(x = a_pct10, xend = a_pct90, yend = metro_short),
                   linewidth = 2.2, color = "#cbd5e1", lineend = "round") +
      geom_point(data = long, aes(x = wage, color = `Pay level`), size = 3.2) +
      scale_color_manual(values = c("10th percentile" = "#E69F00", "Median" = "#4a5568",
                                    "90th percentile" = "#0072B2"), name = NULL) +
      scale_x_continuous(labels = label_dollar(scale = 1e-3, suffix = "K")) +
      labs(
        title = paste0(selected_occ_title(), ": Entry-Level to Senior Pay"),
        subtitle = "12 largest metros for this occupation, sorted by median wage",
        x = "Annual wage (USD)",
        y = NULL,
        caption  = paste0(
          if (n_topcoded > 0) paste0(n_topcoded, " of ", nrow(all_d), " metros excluded: 90th percentile top-coded by BLS.\n") else "",
          "Source: U.S. Bureau of Labor Statistics, OEWS May 2024."
        )
      ) +
      theme_bls()
  }, res = 96)

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    tibble(Test = region_test_tidy$method, Records = comma(sum(region_counts)),
           "Chi-squared" = round(region_test_tidy$statistic, 2), df = region_test_tidy$parameter,
           "p-value" = format.pval(region_test_tidy$p.value, eps = 0.001),
           "Decision at 0.05" = if_else(region_test_tidy$p.value < 0.05, "Reject H0", "Fail to reject H0"))
  }, striped = TRUE, width = "100%")

  output$region_conclusion <- renderText({
    shares <- prop.table(region_counts, margin = 1)[, "Above"]
    sprintf("%s The above-median share ranges from %s in the %s to %s in the %s.",
            if (region_test_tidy$p.value < 0.05) "The pooled results suggest above-median pay varies by region."
            else "The pooled results provide insufficient evidence of a regional difference.",
            percent(min(shares), accuracy = 0.1), names(which.min(shares)),
            percent(max(shares), accuracy = 0.1), names(which.max(shares)))
  })

  # STEP 7: Fit once per session. Inputs update only the prediction.
  msa_lm <- lm(a_median ~ loc_quotient + log(tot_emp), data = msa_model_data)
  msa_lm_glance <- broom::glance(msa_lm)
  msa_lm_tidy <- broom::tidy(msa_lm)
  msa_lm_aug <- broom::augment(msa_lm, data = msa_model_data)
  model_caption <- "Source: U.S. Bureau of Labor Statistics, May 2024 OEWS"

  output$lm_equation <- renderText({
    sprintf("Fitted annual pay ($) = %.2f %+.2f × location quotient %+.2f × log(employment).",
            msa_lm_tidy$estimate[1], msa_lm_tidy$estimate[2], msa_lm_tidy$estimate[3])
  })
  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f / %.3f", msa_lm_glance$r.squared, msa_lm_glance$adj.r.squared),
             "R² / adjusted R²", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(msa_lm_glance$nobs), "Metro areas in model", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(number(msa_lm_glance$statistic, accuracy = 0.1),
             paste("F statistic, p", format.pval(msa_lm_glance$p.value, eps = 0.001)),
             color = "green", width = NULL)
  })
  output$lm_coef_table <- renderTable({
    transmute(msa_lm_tidy,
      Term = c("Intercept", "Location quotient", "Log employment"),
      Estimate = number(estimate, accuracy = 0.01),
      "Std. error" = number(std.error, accuracy = 0.01),
      "t statistic" = number(statistic, accuracy = 0.01),
      "p-value" = format.pval(p.value, eps = 0.001),
      Interpretation = c(
        "Baseline at zero concentration and one job, outside the sample.",
        sprintf("One more point of concentration changes fitted pay by %s at the same employment.",
                dollar(estimate[2], accuracy = 1)),
        sprintf("Doubling employment changes fitted pay by %s at the same concentration.",
                dollar(estimate[3] * log(2), accuracy = 1))
      ))
  }, striped = TRUE, width = "100%")

  pred_ci <- reactive({
    req(is.finite(input$pred_lq), is.finite(input$pred_emp))
    validate(need(
      between(input$pred_lq, min(msa_model_data$loc_quotient), max(msa_model_data$loc_quotient)) &&
        between(input$pred_emp, min(msa_model_data$tot_emp), max(msa_model_data$tot_emp)),
      "Enter concentration and employment within the observed ranges."
    ))
    predict(msa_lm, tibble(loc_quotient = input$pred_lq, tot_emp = input$pred_emp),
            interval = "confidence", level = 0.95)
  })
  output$pred_table <- renderTable({
    estimate <- pred_ci()
    tibble(Metric = c("Fitted metro median", "95% confidence interval", "National median", "Difference"),
           Value = c(dollar(estimate[1, "fit"], accuracy = 1),
                     paste(dollar(estimate[1, c("lwr", "upr")], accuracy = 1), collapse = " to "),
                     dollar(national_benchmark, accuracy = 1),
                     dollar(estimate[1, "fit"] - national_benchmark, accuracy = 1)))
  }, striped = TRUE, width = "100%")
  output$pred_plot <- renderPlot({
    estimate <- pred_ci()
    comparison <- tibble(
      benchmark = c("Model estimate", "National median"),
      wage = c(estimate[1, "fit"], national_benchmark),
      lower = c(estimate[1, "lwr"], national_benchmark),
      upper = c(estimate[1, "upr"], national_benchmark)
    )
    ggplot(comparison, aes(wage, benchmark)) +
      geom_segment(aes(x = lower, xend = upper, yend = benchmark), linewidth = 1) +
      geom_point(size = 3, color = "#2563eb") +
      scale_x_continuous(labels = label_dollar()) +
      labs(title = "Software developer pay benchmark", x = "Annual pay (USD)", y = NULL,
           caption = model_caption) + theme_bls()
  }, res = 96)
  output$lm_trend_plot <- renderPlot({
    ggplot(msa_model_data, aes(loc_quotient, a_median)) +
      geom_point(alpha = 0.55) +
      geom_smooth(method = "lm", formula = y ~ x) +
      scale_y_continuous(labels = label_dollar()) +
      labs(title = "Pay and occupation concentration", x = "Location quotient",
           y = "Metro median annual pay (USD)", caption = model_caption) + theme_bls()
  }, res = 96)
  output$lm_trend_insight <- renderText({
    sprintf("The raw association is positive (Pearson r = %.2f). The coefficient table shows the relationship after accounting for employment.",
            cor(msa_model_data$loc_quotient, msa_model_data$a_median))
  })
  output$lm_resid_plot <- renderPlot({
    ggplot(msa_lm_aug, aes(.fitted, .resid)) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_point(alpha = 0.55) +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#2563eb") +
      scale_x_continuous(labels = label_dollar()) +
      scale_y_continuous(labels = label_dollar()) +
      labs(title = "Residuals vs. fitted pay", x = "Fitted annual pay (USD)",
           y = "Observed minus fitted pay (USD)", caption = model_caption) + theme_bls()
  }, res = 96)
  output$lm_resid_insight <- renderText({
    largest <- which.max(abs(msa_lm_aug$.resid))
    sprintf("Residuals range from %s to %s. The largest absolute error is in %s. The smoothed line helps check curvature and the vertical spread helps check error variance.",
            dollar(min(msa_lm_aug$.resid), accuracy = 1), dollar(max(msa_lm_aug$.resid), accuracy = 1),
            msa_lm_aug$area_title[largest])
  })
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
