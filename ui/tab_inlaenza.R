nav_panel(
  title = "INFLAenza",
  explore_model_page("inla", "INFLAenza", "inlaenza", "modal_inla_methodology", extra =
      tagList(
      tags$div(class = "fw-bold mt-2", "Neighbor graph (optional)"),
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
      tags$div(class = "fw-bold", "Seasonal groups (optional)"),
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
