# Research tab "Run" buttons ===================================================
# Each runs the configuration picked on that model's tab (server/model_configs.R).

observeEvent(input$run_baseline_regular, run_research_model("baseline_regular"))
observeEvent(input$run_baseline_seasonal, run_research_model("baseline_seasonal"))
observeEvent(input$run_baseline_opt, run_research_model("baseline_opt"))
observeEvent(input$run_inla, run_research_model("inla"))
observeEvent(input$run_calcopycat, run_research_model("calcopycat"))
observeEvent(input$run_newgbqr, run_research_model("newgbqr"))
observeEvent(input$run_starima, run_research_model("starima"))
observeEvent(input$run_fourcat, run_research_model("fourcat"))
