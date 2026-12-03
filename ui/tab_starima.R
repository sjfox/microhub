nav_panel(
  title = "STArima",
  model_tab_shell(
    summary_text = ui_summary("starima"),
    methodology_link_id = "modal_starima_methodology",
    controls = tagList(
      control_section(
        "Run Model",
        actionButton(
          "run_starima",
          "Run STArima"
        )
      ),
      control_section(
        "Model Settings",
        selectInput(
          "starima_fourier_k",
          label = "Seasonal shape: Fourier terms (K)",
          choices = c(
            "1 (one smooth wave a year)" = "1",
            "2" = "2",
            "3 (recommended)" = "3",
            "4" = "4",
            "5" = "5",
            "6 (sharpest, most flexible)" = "6",
            "Choose for each group (slower)" = "auto"
          ),
          selected = "3"
        ),
        helpText("How detailed the yearly pattern can be. Higher values allow sharper or lopsided seasons but can overfit when there are few seasons of data. Choose for each group picks the value that best fits each group's history, and takes about 4 times as long. Series with under two years of data use no seasonal pattern.")
      )
    ),
    plot_output = plotOutput("starima_plots", height = "600px"),
    download_button = downloadButton(
      "starima_plot_download",
      "Download STArima Plot (.png)"
    )
  )
)
