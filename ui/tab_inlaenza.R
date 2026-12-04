nav_panel(
  title = "INFLAenza",
  model_tab_shell(
    summary_text = ui_summary("inlaenza"),
    methodology_link_id = "modal_inla_methodology",
    controls = tagList(
      control_section(
        "Run Model",
        actionButton(
          "run_inla",
          "Run INFLAenza"
        )
      ),
      control_section("Model Settings", uiOutput("research_config_ui_inla")),
      tags$details(tags$summary("Spatial and seasonal data"),
      tags$hr(),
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
    ),
    plot_output = plotOutput("inla_plots", height = "600px"),
    download_button = downloadButton(
      "inla_plot_download",
      "Download INFLAenza Plot (.png)"
    )
  )
) # end nav_panel INFLAenza
