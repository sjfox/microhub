# Data upload and settings ====================================================

# The shared pieces are in server/data_setup.R; Test model performance uses
# the same ones.
link_country_to_zone("country_select", "seasonality", "zone_badge_ui")
# A file of several datasets: a country and data type per dataset.
forecast_datasets <- dataset_settings("", rv)

# Download template
output$download_template <- downloadHandler(
  filename = function() {
    selected <- input$template_choice
    base <- tools::file_path_sans_ext(selected)
    paste0(base, "_", Sys.Date(), ".csv")
  },
  content = function(file) {
    file.copy(file.path("data", input$template_choice), file)
  }
)

# One dataset at a time when the file has several (server/data_setup.R).
forecast_data_shown <- data_panel_selection("", rv, forecast_datasets, zone = reactive(input$seasonality),
                                            data_type = data_type)
selected_data_target_group <- data_group_picker("data_target_group_select", forecast_data_shown$groups)

# Neighbor graph template =====================================================
# (The upload itself: server/inla_files.R.)

output$neighbor_graph_template_ui <- renderUI({
  # Deliberately NOT gated on rv$raw_data: with no data loaded the handler
  # serves the static data/microhub-template-neighbor-graph.csv, which pairs
  # with data/microhub-template.csv, so someone exploring the bundled templates
  # can pick up both before uploading anything.
  downloadButton(
    "download_neighbor_graph_template",
    label = "Download Neighbor Template (.csv)",
    class = "btn-sm",
    style = "margin-bottom:8px;"
  )
})

# Built from the groups actually uploaded, so the names are guaranteed to match.
#
# Two shapes, because the useful template differs with the number of groups.
# Listing every possible pair turns the user's job into DELETION, and the number
# of pairs grows quadratically while real adjacency grows roughly linearly: with
# 5 age groups that is 10 rows to prune, but with the 255 countries in
# data/epizone_assignment_Oct2026.csv it is 32,385 rows of which a real
# neighbor list keeps only a few hundred. Nobody prunes that by hand. So above a
# threshold the template becomes a header plus a couple of example rows -- the
# user's job is then ADDITION, which is the shape the real answer has.
NEIGHBOR_TEMPLATE_MAX_PAIRS <- 200L

output$download_neighbor_graph_template <- downloadHandler(
  filename = function() paste0("microhub-template-neighbor-graph_", Sys.Date(), ".csv"),
  content = function(file) {
    static_template <- file.path("data", "microhub-template-neighbor-graph.csv")
    if (is.null(rv$raw_data)) {
      file.copy(static_template, file, overwrite = TRUE)
      return(invisible(NULL))
    }

    groups <- as.character(setdiff(target_groups(), "Overall"))
    n <- length(groups)

    template <- if (n < 2) {
      data.frame(
        target_group = character(0),
        neighbor = character(0),
        stringsAsFactors = FALSE
      )
    } else if (choose(n, 2) <= NEIGHBOR_TEMPLATE_MAX_PAIRS) {
      # Small panel: every pair, so the user deletes the ones that aren't
      # neighbors. Convenient at this size and impossible to mistype.
      pairs <- utils::combn(groups, 2)
      data.frame(
        target_group = pairs[1, ],
        neighbor = pairs[2, ],
        stringsAsFactors = FALSE
      )
    } else {
      # Large panel: a worked example using this dataset's own group names,
      # for the user to extend or replace.
      data.frame(
        target_group = groups[c(1, 2)],
        neighbor = groups[c(2, 3)],
        stringsAsFactors = FALSE
      )
    }

    utils::write.csv(template, file, row.names = FALSE)
  }
)

# Loading a neighbor graph or seasonal groups file offers to switch the
# INFLAenza configurations to use it (server/model_configs.R).

# Seasonal groups upload ======================================================
# Deliberately a separate declaration from the neighbor graph: spatial adjacency
# and seasonal regime are different things that merely correlate. Alaska is
# spatially isolated but temperate; south Florida borders Georgia but is
# subtropical. Deriving one from the other would make it impossible to say
# "Hawaii and Puerto Rico share a tropical curve".

output$season_groups_template_ui <- renderUI({
  downloadButton(
    "download_season_groups_template",
    label = "Download Seasonal Group Template (.csv)",
    class = "btn-sm",
    style = "margin-bottom:8px;"
  )
})

output$download_season_groups_template <- downloadHandler(
  filename = function() paste0("microhub-template-season-groups_", Sys.Date(), ".csv"),
  content = function(file) {
    if (is.null(rv$raw_data)) {
      file.copy(file.path("data", "microhub-template-season-groups.csv"), file, overwrite = TRUE)
      return(invisible(NULL))
    }

    groups <- as.character(setdiff(target_groups(), "Overall"))

    # Every group listed in one shared season group: a starting point the user
    # edits by changing the labels of the few groups that differ. Unlike the
    # neighbor template this stays linear in group count, so there is no need
    # for a separate large-panel shape.
    template <- data.frame(
      target_group = groups,
      season_group = rep("Group 1", length(groups)),
      stringsAsFactors = FALSE
    )

    utils::write.csv(template, file, row.names = FALSE)
  }
)

# The neighbor graph and seasonal groups uploads themselves: server/inla_files.R.

# `replacing`: the user confirmed "Replace current data?", so the forecasts
# are cleared, but only once the new file has passed its checks (a file that
# fails leaves the data and forecasts as they were).
process_uploaded_data <- function(file_info, replacing = FALSE) {
  check <- check_weekly_upload(file_info$datapath, fallback_type = isolate(data_type()))
  if (!isTRUE(check$ok)) return(invisible(adopt_weekly_upload(rv, check, file_info)))
  if (isTRUE(replacing)) reset_forecast_state(rv, session)
  rv$run_all_results <- NULL
  if (!adopt_weekly_upload(rv, check, file_info)) return(invisible(NULL))
  clear_inla_files(rv)
  example <- is_example_upload(file_info$name)
  if (check$has_groups) {
    # Each dataset's type, put into its control when the controls appear; a
    # file of several datasets chooses a country per dataset instead.
    rv$pending_dataset_types <- check$group_data_type
  } else {
    if (!identical(check$data_type, isolate(data_type()))) updateRadioButtons(session, "data_type", selected = check$data_type)
    set_upload_country("country_select", file_info$name, known = if (example) EXAMPLE_COUNTRY)
  }
  updateDateInput(session, "forecast_date", value = if (example) max(rv$raw_data$date) + 4L else Sys.Date())
  # The example's data are final, so no recent weeks need excluding.
  if (example) updateSelectInput(session, "data_to_drop", selected = "0 weeks")
}

recheck_data_type(rv, page_data_types(forecast_datasets, data_type), group_col = forecast_datasets$col)

# Uploading over forecasts asks first (ask_before_replacing()).
replace_forecasts_text <- "This clears the forecasts shown. Download them first under 3. Export if you need to keep them."
observeEvent(input$dataframe, {
  req(input$dataframe)
  upload <- list(name = input$dataframe$name, datapath = input$dataframe$datapath)
  if (!ask_before_replacing(rv, upload, !is.null(rv$raw_data) && has_forecasts_in_memory(rv),
                            "confirm_replace_data", replace_forecasts_text)) {
    process_uploaded_data(upload)
  }
})

observeEvent(input$confirm_replace_data, {
  req(rv$pending_upload)
  removeModal()
  upload <- rv$pending_upload
  rv$pending_upload <- NULL
  process_uploaded_data(upload, replacing = TRUE)
})

render_data_plots(
  ids = list(time_series = "uploaded_time_series_plot", season = "uploaded_resp_season_plot", preview = "data_preview"),
  data = forecast_data_shown$data, forecast_date = reactive(input$forecast_date),
  seasonality = forecast_data_shown$zone, data_to_drop = reactive(input$data_to_drop),
  group = selected_data_target_group)

output$active_dataset_ui <- renderUI(data_upload_status_ui(rv, EXAMPLE_DATA_NAME, div(
  class = "alert alert-secondary",
  style = "padding:8px 12px; margin-bottom:8px;",
  tags$strong("Example data (workshop Exercise 1): "),
  "weekly influenza hospital admissions for Delaware, Florida, Georgia, Maryland and North Carolina, ",
  "September 2023 to the week ending 3 Jan 2026, with state populations. ",
  "The forecast date is set to 7 Jan 2026, so the forecast starts with the week ending 10 Jan 2026. ",
  "The US influenza season usually runs September\u2013May (Zone B), so the country below is set to the United States. ",
  "With your own data, choose your own country.")))

# Each model's Run button, and Generate forecast, need valid data.
observe({
  ready <- !is.null(rv$raw_data) && isTRUE(rv$valid_data)
  for (id in c(paste0("run_", names(model_catalog())), "run_all_default_models")) toggleState(id, condition = ready)
})
