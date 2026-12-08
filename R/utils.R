

# Function for modal popups

show_modal <- function(title, id, md) {
  showModal(
    modalDialog(
      title = title,
      tags$div(
        id = id,
        withMathJax(includeMarkdown(
          normalizePath(paste0("www/content/", md, ".md"))
        )),
      ),
      easyClose = TRUE,
      size = "l"
    )
  )
}

# Function to get the closest Wednesday to a given date

closest_wednesday <- function(date) {
  weekday_num <- as.integer(format(date, "%u")) # 1 = Monday, ..., 7 = Sunday
  offset <- 3 - weekday_num
  if (abs(offset) > 3) {
    offset <- ifelse(offset > 0, offset - 7, offset + 7)
  }
  return(date + offset)
}

# Models offered by the Data tab's "Run Models" panel. Mirrors
# retrospective_model_choices (R/retrospective.R) so the two panels present the
# same menu, with the Ensemble appended: it is a step of this suite rather than
# a model the user configures, and it must run last since it combines whatever
# the other steps produced.
# Standard models first (the Ensemble among them -- it is a standard feature,
# and it executes last regardless, since model_steps in server/model_runs.R
# declares it last), then the development ones. The picker renders this as a
# plain ordered list, so this order is what the user sees.
run_all_model_choices <- c(
  "Regular Baseline" = "baseline_regular",
  "Seasonal Baseline" = "baseline_seasonal",
  "Optimal Baseline" = "baseline_opt",
  "INFLAenza" = "inla",
  "Copycat" = "calcopycat",
  "flexGBQR" = "newgbqr",
  "STArima" = "starima",
  "Ensemble" = "ensemble",
  "FourCAT" = "fourcat"
)

# Ticked by default: exactly the set "Run All Models" ran before it became
# selectable, so an untouched panel reproduces the previous behaviour. The
# others are available but off, matching how the retrospective tab offers a
# wider menu than it preselects.
run_all_default_model_choices <- c(
  "baseline_regular", "baseline_seasonal", "baseline_opt",
  "inla", "calcopycat", "newgbqr", "starima", "ensemble"
)

# Where the app may write persistent files (saved comparisons). The app folder
# itself is not safe on desktop builds: on macOS it lives inside the signed
# MicroHub.app bundle, which may be read-only (App Translocation) and whose
# signature breaks if modified. MICROHUB_DATA_DIR overrides the choice.
microhub_data_dir <- function(...) {
  base <- Sys.getenv("MICROHUB_DATA_DIR", "")
  if (!nzchar(base)) {
    wd <- normalizePath(getwd(), mustWork = FALSE)
    in_app_bundle <- grepl("\\.app/Contents/", wd)
    writable <- isTRUE(file.access(wd, 2) == 0)
    base <- if (in_app_bundle || !writable) tools::R_user_dir("MicroHub", "data") else wd
  }
  path <- file.path(base, ...)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  path
}

# Weeks ahead must be a whole number from 1 to 6 (numericInput's min/max are
# only hints; typed values like 0, 2.5 or 52 still arrive).
is_valid_weeks_ahead <- function(x, max_weeks = 6L) {
  x <- suppressWarnings(as.numeric(x))
  length(x) == 1 && is.finite(x) && x == round(x) && x >= 1 && x <= max_weeks
}
weeks_ahead_message <- "Weeks ahead must be a whole number from 1 to 6."

# Plain-language description of each epidemiological zone, shown under the
# country selector instead of a bare "Zone E" (same wording as the
# Seasonality help, www/content/modal-seasonality.md).
zone_season_description <- function(zone) {
  descriptions <- c(
    A = "Northern winter season, usually October\u2013April",
    B = "Northern season, usually September\u2013May",
    C = "Tropical, with activity year-round",
    D = "Southern or tropical summer season",
    E = "Southern winter season, usually May\u2013November"
  )
  zone <- toupper(as.character(zone))
  if (length(zone) != 1 || !zone %in% names(descriptions)) return(NULL)
  unname(descriptions[[zone]])
}

zone_badge <- function(zone) {
  colors <- c(A = "#0d6efd", B = "#6f42c1", C = "#198754", D = "#fd7e14", E = "#dc3545")
  description <- zone_season_description(zone)
  if (is.null(description)) return(NULL)
  shiny::tags$div(
    class = "zone-badge",
    style = "margin-bottom: 6px; display: flex; flex-wrap: wrap; align-items: center; gap: 6px;",
    shiny::tags$span(
      style = paste0(
        "display:inline-block; background:", colors[[zone]],
        "; color:white; font-weight:600; padding:3px 12px;",
        " border-radius:12px; font-size:.85em;"
      ),
      paste0("Zone ", zone)
    ),
    shiny::tags$span(style = "font-size:.9em;", description)
  )
}

# Example data (Forecast > Try example data) -----------------------------------
# Exercise 1 of the MicroHub workshop
# (https://sjfox.github.io/microhub-workshop/articles/exercises.html): weekly
# influenza hospital admissions, with state populations, for Delaware,
# Florida, Georgia, Maryland and North Carolina. The exercise file starts in
# February 2022; the example keeps September 2023 onwards (123 weeks: more
# than the 105 STArima needs for its seasonal model, and two past seasons for
# Copycat) to the week ending 3 January 2026. The forecast date is set to
# 7 January 2026, as in the exercise, so week 0 ends 10 January 2026.
EXAMPLE_DATA_FILE <- "microhub-example.csv"
EXAMPLE_DATA_NAME <- "Exercise 1 - influenza hospitalizations, 5 US states.csv"
EXAMPLE_COUNTRY <- "United States of America"
is_example_upload <- function(name) identical(name, EXAMPLE_DATA_NAME)

# Example data for Test model performance: the same five states from the
# workshop's revised (finalized) admissions file, February 2022 to the week
# ending 4 July 2026, so a whole season can be scored. The forecast weeks are
# set to the 2025-26 season from November to the end of March (22 weeks).
COMPARISON_EXAMPLE_FILE <- "microhub-example-comparison.csv"
COMPARISON_EXAMPLE_NAME <- "Example - influenza hospitalizations, 5 US states, 2022-2026.csv"
COMPARISON_EXAMPLE_WEEKS <- c("2025-11-01", "2026-03-28")

# The ensemble is stored and exported as "Ensemble" (hub files, saved
# comparisons), but the app calls it the combined forecast. Selectors and
# tables show both so the two names are clearly the same thing.
ENSEMBLE_DISPLAY_NAME <- "Combined forecast (Ensemble)"
display_model_name <- function(x) {
  x <- as.character(x)
  ifelse(x == "Ensemble", ENSEMBLE_DISPLAY_NAME, x)
}
# Named choices for a model selector: values stay the stored names.
model_display_choices <- function(models) {
  models <- as.character(models)
  stats::setNames(models, display_model_name(models))
}
