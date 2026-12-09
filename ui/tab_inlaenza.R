nav_panel(
  title = "INFLAenza",
  explore_model_page("inla", "INFLAenza", "inlaenza", "modal_inla_methodology", extra =
      tags$details(class = "mt-3", tags$summary("Spatial and seasonal data files"),
      strong("Neighbor Graph (optional)"),
      helpText(
        HTML(
          "A two-column CSV naming which target groups border each other. ",
          "Upload one to make the spatial structure available to INFLAenza."
        )
      ),
      uiOutput("neighbor_graph_template_ui"),
      fileInput(
        "neighbor_graph_file",
        label = NULL,
        buttonLabel = "Browse...",
        placeholder = "Upload neighbor graph (.csv)",
        accept = ".csv",
        width = "100%"
      ),
      uiOutput("neighbor_graph_status_ui"),
      uiOutput("inla_graph_action_ui"),
      tags$hr(),
      strong("Seasonal Groups (optional)"),
      helpText(
        HTML(
          "A two-column CSV assigning target groups to seasonal groups, for ",
          "regions whose seasonality differs from the majority. List only the ",
          "exceptions; everything else shares one curve."
        )
      ),
      uiOutput("season_groups_template_ui"),
      fileInput(
        "season_groups_file",
        label = NULL,
        buttonLabel = "Browse...",
        placeholder = "Upload seasonal groups (.csv)",
        accept = ".csv",
        width = "100%"
      ),
      uiOutput("season_groups_status_ui"),
      uiOutput("inla_season_action_ui")
      )
  )
) # end nav_panel INFLAenza
