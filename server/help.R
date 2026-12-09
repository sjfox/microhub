# Help tab (ui/tab_help.R): buttons that jump into the app, the template
# download, and the "How this works" links on each workflow page.

go_to_workflow <- function(main, sub) {
  nav_select("main_nav", main, session = session)
  nav_select(if (identical(main, "forecast")) "forecast_nav" else "compare_nav", sub, session = session)
}
lapply(paste0("help_go_compare", c("", "2", "3")), function(id) observeEvent(input[[id]], go_to_workflow("compare", "setup")))
lapply(paste0("help_go_forecast", c("", "2", "3")), function(id) observeEvent(input[[id]], go_to_workflow("forecast", "setup")))

go_to_help <- function(page) {
  nav_select("main_nav", "help", session = session)
  nav_select("help_nav", page, session = session)
}
observeEvent(input$help_how_forecast, go_to_help("forecast"))
observeEvent(input$help_how_compare, go_to_help("compare"))

output$help_download_template <- downloadHandler(
  filename = function() paste0("microhub-template_", Sys.Date(), ".csv"),
  content = function(file) file.copy(file.path("data", "microhub-template.csv"), file)
)
