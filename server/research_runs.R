# Research tab "Run" buttons ===================================================
# Each runs the configuration picked on that model's tab (server/model_configs.R).

# One per model in the catalog (R/model_configs.R).
lapply(names(model_catalog()), function(model_id) {
  observeEvent(input[[paste0("run_", model_id)]], run_research_model(model_id))
})
