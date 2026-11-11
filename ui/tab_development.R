nav_panel(
  title = "Development",
  navset_card_underline(
    source("ui/tab_copycat.R", local = TRUE)$value,
    nav_panel(
      title = "FourCAT",
      includeMarkdown("www/content/fourcat.md"),
      layout_column_wrap(
        heights_equal = "row",
        style = css(grid_template_columns = "1fr 2fr"),
        card(
          actionButton(
            "run_fourcat",
            "Run FourCAT"
          )
        ),
        card(
          plotOutput("fourcat_plots"),
          downloadButton(
            "fourcat_plot_download",
            "Download FourCAT Plot (.png)"
          )
        )
      )
    )
  )
)
