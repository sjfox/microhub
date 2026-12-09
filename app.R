# Force bslib to recompile Sass on every start (prevents stale color cache)
options(sass.cache = FALSE)

# Attach libraries ==========================d===================================

# Data wrangling and manipulation
library(dplyr)
library(readr)
library(lubridate)
library(tidyr)
library(purrr)
library(forcats)
library(tibble)

# Plotting
library(ggplot2)
library(cowplot)
library(gridExtra)  # tableGrob for the PDF report
library(ggtext)     # geom_textbox (wrapped, bold) for the PDF report
library(scales)     # axis/label formatting for the PDF report

# Forecasting
library(epiprocess)
library(simplets)
library(mgcv)
library(gam)
library(splines)
library(INLA)
library(MMWRweek)
library(lightgbm)
library(slider)

# Shiny
library(shiny)
library(shinyjs)
library(bslib)
library(DT)

# Source R scripts =============================================================

source("R/version.R")
source("R/baseline-regular.R")
source("R/baseline-seasonal.R")
source("R/STArima.R")
source("R/inla.R")
source("R/CalCopycat.R")
source("R/newGBQR_main_fxns.R")
source("R/newGBQR_helper_fxns.R")
source("R/parGBQR.R")
source("R/plot.R")
source("R/report.R")
source("R/utils.R")
source("R/data_utils.R")
source("R/validate_outside_model.R")
source("R/validate_neighbor_graph.R")
source("R/validate_season_groups.R")
source("R/modal_registry.R")
source("R/ui_helpers.R")
source("R/workflow_state.R")
source("R/FourCAT.R")
source("R/ensemble.R")
source("R/forecast_checks.R")
source("R/retrospective.R")
source("R/model_configs.R")
source("R/comparison_archive.R")

# Load epizone lookup data =====================================================

epizone_data <- read.csv(
  "data/epizone_assignment_Oct2026.csv",
  stringsAsFactors = FALSE
) |>
  dplyr::filter(!is.na(epi_zone) & epi_zone != "NA") |>
  dplyr::arrange(COUNTRY)

epizone_choices <- setNames(epizone_data$COUNTRY, epizone_data$COUNTRY)

# Set global options ===========================================================

options(shiny.timeout = 3600, shiny.maxRequestSize = 100 * 1024^2)

# Define UI ====================================================================

ui <- page_navbar(
  fillable = FALSE,
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css"),
    tags$script(src = "model-configs.js"),
    tags$script(src = "comparison-folder.js"),
    useShinyjs(),
  ),
  title = "MicroHub",
  theme = bs_theme(
    version    = 5,
    bootswatch = "yeti",
    primary    = "#002454",
    secondary  = "#C3B8B2",
    "link-color"       = "#002454",
    "link-hover-color" = "#001538",
    header_font = font_link(
      "Oswald",
      href = "https://fonts.googleapis.com/css2?family=Oswald&display=swap"
    ),
    base_font   = font_link(
      "Merriweather Sans",
      href = "https://fonts.googleapis.com/css2?family=Merriweather+Sans:wght@400;700&display=swap"
    )
  ),
  navbar_options = navbar_options(bg = "#002454", theme = "dark"),

  id = "main_nav",
  nav_panel("Real-time forecast", value = "forecast",
    tags$p(class = "workflow-intro", "Forecast the coming weeks from your latest data. Set up the data and models and generate the forecast, then review the results and export them."),
    uiOutput("forecast_freshness_ui"),
    navset_card_underline(id = "forecast_nav",
      source("ui/tab_data.R", local = TRUE)$value,
      source("ui/tab_ensemble.R", local = TRUE)$value,
      source("ui/tab_download.R", local = TRUE)$value,
      nav_panel("4. Explore models", value = "explore",
        tags$p(class = "workflow-intro", "Try one variant of a model at a time on your real-time data: set its settings on the left, select Run, and see its forecast on the right. Each variant you run is added to your model list (unticked unless you ask) and its forecast to Results and Export; the combined forecast is unchanged."),
        navset_card_underline(id = "explore_nav",
          source("ui/tab_inlaenza.R", local = TRUE)$value,
          source("ui/tab_calcopycat.R", local = TRUE)$value,
          source("ui/tab_newgbqr.R", local = TRUE)$value,
          source("ui/tab_starima.R", local = TRUE)$value,
          source("ui/tab_baseline.R", local = TRUE)$value,
          source("ui/tab_development.R", local = TRUE)$value
        )
      )
    )
  ),
  source("ui/tab_retrospective.R", local = TRUE)$value,
  source("ui/tab_home.R", local = TRUE)$value,
  nav_spacer(),
  nav_item(tags$span(class = "app-version", title = "MicroHub version", paste0("v", MICROHUB_VERSION)))
)

# Define server ================================================================

server <- function(input, output, session) {
  source("server/init.R",        local = TRUE)
  source("server/modals.R",      local = TRUE)
  source("server/data_setup.R", local = TRUE)
  source("server/data_upload.R", local = TRUE)
  source("server/model_runs.R",  local = TRUE)
  source("server/model_configs.R", local = TRUE)
  source("server/explore_models.R", local = TRUE)  # 4. Explore models
  source("server/download.R",    local = TRUE)
  source("server/ensemble.R",    local = TRUE)
  source("server/retrospective.R", local = TRUE)
  source("server/comparison_ensemble.R", local = TRUE)
  source("server/comparison_results.R", local = TRUE)
  source("server/workflow.R", local = TRUE)
  source("server/comparison_jobs.R", local = TRUE)
  source("server/comparison_data.R", local = TRUE)
  source("server/inla_files.R", local = TRUE)
}

shinyApp(ui, server)
