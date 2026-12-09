# Help: how to use MicroHub, one page per topic (left-hand menu). Buttons
# that jump into the app are handled in server/help.R. Colours are set
# inline or in the scoped <style> below (see the note on bslib and
# styles.css in the project memory: Bootstrap's compiled CSS wins there).

local({
  NAVY <- "#002454"
  GOLD <- "#FAC01A"

  help_css <- tags$style(HTML("
    .help-page { max-width: 1050px; padding: .25rem .25rem 2rem; }
    .help-hero { padding: .25rem 0 1rem 1rem; border-left: 3px solid #002454; margin-bottom: 1.5rem; }
    .help-hero h2 { color: #002454; margin: 0 0 .35rem; font-size: 1.55rem; }
    .help-hero p { color: #42556e; margin: 0; max-width: 72ch; }
    .help-kicker { text-transform: uppercase; letter-spacing: .08em; font-size: .75rem; color: #6b7a8c; margin-bottom: .25rem; }
    .help-flow { display: grid; grid-template-columns: 1fr auto 1fr auto 1fr; gap: .75rem; align-items: stretch; margin: 1rem 0 1.25rem; }
    .help-flow-arrow { display: flex; align-items: center; color: #9aa8b8; font-size: 1.2rem; }
    .help-step-card { background: #fff; border: 1px solid #e3e7ec; border-radius: 8px; padding: 1rem 1.1rem .9rem; position: relative; }
    .help-step-num { width: 30px; height: 30px; border-radius: 50%; display: inline-flex; align-items: center; justify-content: center;
      font-weight: 600; font-size: .9rem; margin-bottom: .5rem; border: 1.5px solid #002454; }
    .help-step-card h4 { margin: .1rem 0 .4rem; font-size: 1.05rem; }
    .help-where { display: inline-block; font-size: .8rem; color: #42556e; margin: .35rem 0 .4rem; }
    .help-out { font-size: .88rem; color: #42556e; border-top: 1px solid #edf0f3; padding-top: .5rem; margin-top: .5rem; }
    .help-loop { background: #f6f7f9; border-left: 3px solid #9aa8b8; padding: .65rem 1rem; }
    .help-figure { border: 1px solid #e3e7ec; border-radius: 8px; padding: 1rem; margin: 1.25rem 0; }
    .help-figure figcaption { font-size: .85rem; color: #5b6b80; margin-top: .4rem; }
    .help-grid-3 { display: grid; grid-template-columns: repeat(3, 1fr); gap: 1rem; }
    .help-grid-2 { display: grid; grid-template-columns: repeat(2, 1fr); gap: 1rem; }
    .help-mini { background: #fff; border: 1px solid #e3e7ec; border-radius: 8px; padding: .9rem 1rem; }
    .help-mini h5 { font-size: .98rem; margin: 0 0 .3rem; }
    .help-mini p { font-size: .92rem; margin: 0; color: #33445a; }
    .help-choice { border-radius: 8px; padding: 1.25rem; border: 1px solid #e3e7ec; background: #fff; display: flex; flex-direction: column; gap: .5rem; }
    .help-choice h4 { margin: 0; }
    .help-chip { display: inline-block; font-family: SFMono-Regular, Menlo, monospace; font-size: .85rem; border-radius: 6px; padding: .15rem .5rem; margin-right: .35rem; }
    .help-table { border-collapse: collapse; font-size: .88rem; width: 100%; background: #fff; }
    .help-table th { background: #f1f3f6; color: #23364d; padding: .4rem .6rem; text-align: left; font-family: SFMono-Regular, Menlo, monospace; font-weight: 500; }
    .help-table td { padding: .35rem .6rem; border-bottom: 1px solid #e8edf3; font-family: SFMono-Regular, Menlo, monospace; }
    .help-check li, .help-cross li { list-style: none; margin: .35rem 0; padding-left: 1.6rem; position: relative; font-size: .93rem; }
    .help-check li::before { content: '\\2713'; position: absolute; left: 0; color: #4f7d64; font-weight: 700; }
    .help-cross li::before { content: '\\2717'; position: absolute; left: 0; color: #9a5a50; font-weight: 700; }
    .help-check, .help-cross { padding-left: 0; margin: 0; }
    .help-stepper { position: relative; margin: 1rem 0 1.5rem; padding-left: 0; }
    .help-stepper > .help-vstep { position: relative; padding: 0 0 1.4rem 64px; }
    .help-stepper > .help-vstep::before { content: ''; position: absolute; left: 21px; top: 44px; bottom: 0; width: 2px; background: #dfe6ef; }
    .help-stepper > .help-vstep:last-child::before { display: none; }
    .help-vstep .help-step-num { position: absolute; left: 0; top: 0; }
    .help-vstep h4 { font-size: 1.1rem; margin: .55rem 0 .35rem; }
    .help-vstep p { margin: 0 0 .4rem; color: #33445a; }
    .help-tag { display: inline-block; font-size: .8rem; border: 1px solid #c9d6e6; color: #23415f; border-radius: 6px; padding: .1rem .45rem; margin: .15rem .25rem .15rem 0; background: #fff; }
    .help-routine { display: flex; flex-wrap: wrap; gap: .5rem; align-items: center; padding: .25rem 0; }
    .help-routine .help-tag { font-size: .88rem; padding: .3rem .6rem; }
    .help-scale { height: 10px; border-radius: 5px; background: linear-gradient(90deg, #6f9c84 0%, #c9dccf 40%, #eceff2 50%, #e5c4bd 60%, #b07a70 100%); position: relative; margin: 2.2rem 0 1.6rem; }
    .help-scale-mark { position: absolute; top: -26px; transform: translateX(-50%); font-size: .8rem; white-space: nowrap; color: #33445a; }
    .help-scale-mark::after { content: ''; position: absolute; left: 50%; top: 20px; width: 2px; height: 26px; background: #33445a; }
    .help-model-card { background: #fff; border: 1px solid #e3e7ec; border-radius: 8px; padding: 1rem 1.1rem; display: flex; flex-direction: column; gap: .4rem; }
    .help-model-card h5 { margin: 0; font-size: 1.05rem; }
    .help-model-card p { font-size: .9rem; color: #33445a; margin: 0; flex-grow: 1; }
    .help-badge { display: inline-block; font-size: .72rem; text-transform: uppercase; letter-spacing: .06em; color: #6b7a8c; }
    .help-callout { border-left: 3px solid #9aa8b8; background: #f6f7f9; padding: .75rem 1rem; border-radius: 0 8px 8px 0; margin: 1rem 0; }
    .help-page h3.help-h { font-size: 1.15rem; margin: 1.5rem 0 .6rem; }
    @media (max-width: 900px) {
      .help-flow { grid-template-columns: 1fr; } .help-flow-arrow { justify-content: center; transform: rotate(90deg); }
      .help-grid-3, .help-grid-2 { grid-template-columns: 1fr; }
    }
  "))

  step_num <- function(n, ...) {
    tags$div(class = "help-step-num", style = paste0("color:", NAVY, "; background:#fff;"), n)
  }
  hero <- function(kicker, title, text) {
    tags$div(class = "help-hero", tags$div(class = "help-kicker", kicker), tags$h2(title), tags$p(text))
  }
  jump <- function(id, label, primary = TRUE) {
    actionButton(id, label, class = if (primary) "btn-primary" else "btn-outline-primary")
  }
  tag_list <- function(...) lapply(c(...), function(x) tags$span(class = "help-tag", x))
  vstep <- function(n, title, text, checks = NULL, bg = NAVY) {
    tags$div(class = "help-vstep", step_num(n, bg), tags$h4(title), tags$p(text),
             if (length(checks) > 0) tags$div(tags$small(style = "color:#5b6b80; margin-right:.3rem;", "Check:"), tag_list(checks)))
  }
  mini <- function(ic, title, text, colour = NAVY) {
    tags$div(class = "help-mini", tags$h5(title), tags$p(text))
  }

  # The approach, as a picture: a weekly series; small scored forecasts in
  # the past (step 2) and one forecast fan from today (step 3).
  approach_svg <- HTML('
<svg viewBox="0 0 900 260" width="100%" role="img" aria-label="Past forecasts are scored against what happened; then the best models forecast ahead">
  <defs>
    <linearGradient id="hfan" x1="0" x2="1"><stop offset="0" stop-color="#1c5aa6" stop-opacity=".45"/><stop offset="1" stop-color="#1c5aa6" stop-opacity=".12"/></linearGradient>
  </defs>
  <rect x="0" y="0" width="620" height="230" fill="#f6f7f9" rx="6"/>
  <rect x="620" y="0" width="280" height="230" fill="#eef1f5" rx="6"/>
  <text x="18" y="26" font-size="15" font-weight="700" fill="#002454">Step 2: Test on past seasons</text>
  <text x="18" y="46" font-size="12.5" fill="#42556e">Each past forecast uses only the weeks before it, then is scored against what really happened.</text>
  <text x="638" y="26" font-size="15" font-weight="700" fill="#002454">Step 3: Forecast ahead</text>
  <text x="638" y="46" font-size="12.5" fill="#42556e">The best models, as tuned in step 2.</text>
  <polyline fill="none" stroke="#002454" stroke-width="2.5" points="20,200 60,196 100,188 140,170 180,130 210,95 240,80 270,92 300,125 340,165 380,188 420,195 460,190 500,176 540,150 580,118 620,96"/>
  <g fill="#002454">
    <circle cx="20" cy="200" r="3"/><circle cx="60" cy="196" r="3"/><circle cx="100" cy="188" r="3"/><circle cx="140" cy="170" r="3"/><circle cx="180" cy="130" r="3"/>
    <circle cx="210" cy="95" r="3"/><circle cx="240" cy="80" r="3"/><circle cx="270" cy="92" r="3"/><circle cx="300" cy="125" r="3"/><circle cx="340" cy="165" r="3"/>
    <circle cx="380" cy="188" r="3"/><circle cx="420" cy="195" r="3"/><circle cx="460" cy="190" r="3"/><circle cx="500" cy="176" r="3"/><circle cx="540" cy="150" r="3"/><circle cx="580" cy="118" r="3"/><circle cx="620" cy="96" r="4"/>
  </g>
  <g opacity=".9">
    <polygon points="140,170 180,150 210,128 210,175 180,180" fill="#d8c79a" opacity=".6"/><polyline points="140,170 180,165 210,152" stroke="#9a8550" stroke-width="2" fill="none"/>
    <polygon points="300,125 340,135 380,140 380,190 340,170" fill="#d8c79a" opacity=".6"/><polyline points="300,125 340,152 380,165" stroke="#9a8550" stroke-width="2" fill="none"/>
    <polygon points="460,190 500,170 540,150 540,200 500,196" fill="#d8c79a" opacity=".6"/><polyline points="460,190 500,184 540,176" stroke="#9a8550" stroke-width="2" fill="none"/>
  </g>
  <line x1="620" y1="60" x2="620" y2="225" stroke="#002454" stroke-dasharray="5 4" stroke-width="1.5"/>
  <text x="626" y="222" font-size="12" fill="#002454">Today</text>
  <polygon points="620,96 680,60 740,40 800,30 860,25 860,190 800,170 740,150 680,125" fill="url(#hfan)"/>
  <polygon points="620,96 680,78 740,66 800,60 860,58 860,140 800,128 740,118 680,108" fill="#1c5aa6" opacity=".35"/>
  <polyline points="620,96 680,92 740,90 800,92 860,98" stroke="#1c5aa6" stroke-width="3" fill="none"/>
  <g font-size="12" fill="#42556e">
    <rect x="18" y="238" width="14" height="10" fill="#d8c79a" opacity=".8"/><text x="38" y="247">Past forecast, scored</text>
    <circle cx="200" cy="243" r="4" fill="#002454"/><text x="210" y="247">Reported data</text>
    <rect x="330" y="238" width="14" height="10" fill="#1c5aa6" opacity=".5"/><text x="350" y="247">Real-time forecast (50% and 95% ranges)</text>
  </g>
</svg>')

  # The models page: one card per model, from the same summaries as Explore models.
  read_summary <- function(name) paste(readLines(file.path("www/content/summaries", paste0(name, ".txt")), warn = FALSE), collapse = " ")
  model_card <- function(name, kind, colour, summary, modal) {
    tags$div(class = "help-model-card",
      tags$div(tags$span(class = "help-badge", kind)),
      tags$h5(name), tags$p(summary),
      modal_info_link(modal, label = "More details", style = paste0("color:", NAVY, "; font-size:.9rem;"), prefix = "help_"))
  }

  # A small two-column table of label / text rows.
  facts_table <- function(rows) {
    tags$table(class = "help-table",
      tags$tbody(lapply(rows, function(r) tags$tr(
        tags$td(style = "font-family:inherit; font-weight:600; width:38%; vertical-align:top;", r[[1]]),
        tags$td(style = "font-family:inherit;", r[[2]])))))
  }

  pages <- list(
    nav_panel("The MicroHub approach", value = "approach",
      tags$div(class = "help-page",
        hero("How to use MicroHub", "Choose your data, test the models, then forecast",
             "Good forecasts come from models tested on your own data. MicroHub is built around three steps. The first time, do steps 1, 2 and 3 in order. After that, each week you only do step 3."),
        tags$div(class = "help-flow",
          tags$div(class = "help-step-card", step_num("1"),
            tags$h4("Choose your surveillance data"),
            tags$p("Decide what you want to forecast: a weekly indicator such as influenza hospital admissions, severe acute respiratory infection (SARI) cases or test positivity, by age group or region, with several past seasons of history."),
            tags$span(class = "help-where", "Where: a weekly CSV file"),
            tags$div(class = "help-out", tags$strong("You come away with: "), "a clean file in MicroHub's format.")),
          tags$div(class = "help-flow-arrow", "\u2192"),
          tags$div(class = "help-step-card", step_num("2"),
            tags$h4("Test and tune on past seasons"),
            tags$p("Make forecasts for past weeks as if each week were the present, and score each model against what really happened. Try different settings and keep the versions that are clearly better."),
            tags$span(class = "help-where", "Where: Test model performance"),
            tags$div(class = "help-out", tags$strong("You come away with: "), "the models to use, sent to Real-time forecast with one button, and an idea of how accurate they are.")),
          tags$div(class = "help-flow-arrow", "\u2192"),
          tags$div(class = "help-step-card", step_num("3"),
            tags$h4("Forecast every week"),
            tags$p("Each week, load your saved settings, upload the latest data and generate the forecast. MicroHub also combines the models into one forecast."),
            tags$span(class = "help-where", "Where: Real-time forecast"),
            tags$div(class = "help-out", tags$strong("You come away with: "), "this week's forecast, plots and files to share."))
        ),
        tags$div(class = "help-loop", tags$strong("When to repeat step 2: "),
          "at the start of each season, and when your data change (a new region, a new case definition, a change in testing). Don't change your models in the middle of a season because of a few bad weeks: note the problem and review it at the end of the season."),
        tags$figure(class = "help-figure", approach_svg,
          tags$figcaption("Each past forecast uses only the weeks before it. But it uses today's corrected numbers, not the incomplete numbers you had at the time, so real-time forecasts are usually somewhat less accurate than the test shows, especially for the most recent weeks and near the peak.")),
        tags$h3(class = "help-h", "Why test before you forecast?"),
        tags$div(class = "help-grid-3",
          mini("", "No model is best everywhere", "A model that does well on one country's influenza season can do badly on another's. Testing shows which models work for your data."),
          mini("", "Settings matter", "Each model has settings, such as how fast trends can change. Testing lets you choose them from evidence instead of guessing."),
          mini("", "Know how far to trust it", "The scores show how close the forecasts were in the test seasons and how often the real value fell inside their ranges. That tells you, and your audience, how much to rely on them.")),
        tags$div(style = "margin-top:1.5rem; display:flex; gap:.75rem; flex-wrap:wrap;",
          jump("help_go_compare", "Start step 2: Test model performance"),
          jump("help_go_forecast", "Go to Real-time forecast", primary = FALSE))
      )),

    nav_panel("Getting started", value = "start",
      tags$div(class = "help-page",
        hero("Getting started", "Which step are you on?",
             "Both pages work the same way: set up and run, look at the results, then export. Prepare your file first (see Preparing your data)."),
        tags$div(class = "help-grid-2",
          tags$div(class = "help-choice",
            tags$span(class = "help-badge", "Step 2"),
            tags$h4("Find which models work on my data"),
            tags$p("Make forecasts for past weeks of your data and compare how accurate each model was. Start here if you are new to MicroHub, or to a dataset."),
            tags$div(tag_list("A few minutes to an hour, depending on weeks and models", "Ideally 3 or more seasons of data")),
            jump("help_go_compare2", "Test model performance")),
          tags$div(class = "help-choice",
            tags$span(class = "help-badge", "Step 3"),
            tags$h4("Make this week's forecast"),
            tags$p("Upload your latest data and forecast the coming weeks with the models you chose, then download the forecast and plots."),
            tags$div(tag_list("About a minute", "At least 52 weeks of data")),
            jump("help_go_forecast2", "Real-time forecast"))
        ),
        tags$div(class = "help-callout", tags$strong("Just looking around? "), "Both pages have a ", tags$strong("Try example data"),
          " button that loads influenza hospital admissions for five US states, so you can try every step without your own file."),
        tags$div(class = "help-callout", tags$strong("Where does my data go? "),
          "MicroHub runs on your own computer (the desktop app, Docker or R). Your files are not sent anywhere else."),
        tags$h3(class = "help-h", "About MicroHub"),
        tags$p("MicroHub makes weekly forecasts of seasonal respiratory diseases for public health programs. Each forecast gives a likely range, not just one number. It runs several kinds of models, from simple benchmarks to machine learning, with no code to write. ",
               tags$span(style = "color:#5b6b80;", paste0("Version ", MICROHUB_VERSION, ".")))
      )),

    nav_panel("Preparing your data", value = "data",
      tags$div(class = "help-page",
        hero("Step 1", "Preparing your data",
             "MicroHub reads one CSV file with a row for every week and target group. The same file works on both pages. Any weekly indicator works: hospital admissions, SARI or influenza-like illness cases, test positivity, for influenza, RSV or COVID-19."),
        tags$div(class = "help-grid-2",
          tags$div(
            tags$h3(class = "help-h", style = "margin-top:0;", "Columns"),
            tags$p(tags$span(class = "help-chip", style = "background:#f1f3f6; color:#002454;", "date"), "The last day (Saturday) of each epidemiological week. Write it as YYYY-MM-DD (2025-10-04) to be safe. If you write DD/MM/YYYY, MicroHub reads it day-first only when some first number is above 12; after upload it says how it read the dates, with an example."),
            tags$p(tags$span(class = "help-chip", style = "background:#f1f3f6; color:#002454;", "target_group"), "What each series is: an age group, a region, or \"Overall\" for the total."),
            tags$p(tags$span(class = "help-chip", style = "background:#f1f3f6; color:#002454;", "value"), "The number for that week. For a percentage, write it as a proportion from 0 to 1: 12.5% positivity is 0.125."),
            tags$p(tags$span(class = "help-chip", style = "color:#42556e; border:1px dashed #b8c2ce;", "population"), tags$em("Optional. "), "The population of each group. Include it if you have it; INFLAenza uses it."),
            tags$p(tags$span(class = "help-chip", style = "color:#42556e; border:1px dashed #b8c2ce;", "dataset"), tags$em("Optional. "), "To put several datasets in one file, such as one per country. Each is forecast on its own.")),
          tags$div(
            tags$h3(class = "help-h", style = "margin-top:0;", "What it looks like"),
            tags$table(class = "help-table",
              tags$thead(tags$tr(tags$th("date"), tags$th("target_group"), tags$th("value"))),
              tags$tbody(
                tags$tr(tags$td("2025-10-04"), tags$td("Pediatric"), tags$td("87")),
                tags$tr(tags$td("2025-10-04"), tags$td("Adult"), tags$td("308")),
                tags$tr(tags$td("2025-10-04"), tags$td("Overall"), tags$td("395")),
                tags$tr(tags$td("2025-10-11"), tags$td("Pediatric"), tags$td("122")),
                tags$tr(tags$td(style = "color:#8a9bb0;", "\u2026"), tags$td(style = "color:#8a9bb0;", "\u2026"), tags$td(style = "color:#8a9bb0;", "\u2026")))),
            tags$div(style = "margin-top:.75rem;", downloadButton("help_download_template", "Download the data template", class = "btn-outline-primary btn-sm", icon = NULL)))
        ),
        tags$h3(class = "help-h", "How much data you need"),
        facts_table(list(
          list("To forecast (step 3)", "At least 52 weeks before the forecast date."),
          list("To test models (step 2)", "Ideally 3 or more seasons: at least two for the models to learn from, and one or more to test on."),
          list("If you leave seasons out", "At least two seasons and 52 weeks must remain. Leave out the COVID-19 pandemic seasons if your data were unusual then."),
          list("What is a season?", "A 12-month period starting when your country's respiratory season usually starts, set by the country you choose. Where there are two peaks a year, or none, it is simply a year of data."))),
        tags$h3(class = "help-h", "Before you upload"),
        tags$div(class = "help-grid-2",
          tags$div(class = "help-mini", tags$h5("Do"),
            tags$ul(class = "help-check",
              tags$li("One row per week for every target group"),
              tags$li("Plain numbers with a point for decimals: 1234 or 12.5"),
              tags$li("Save as CSV, choosing \"CSV UTF-8\" if your spreadsheet offers it"),
              tags$li("Keep the same case definition and group names over time"))),
          tags$div(class = "help-mini", tags$h5("Avoid"),
            tags$ul(class = "help-cross",
              tags$li("Thousands separators or decimal commas: 1,234 or 12,5"),
              tags$li("Missing weeks, blank values, text such as \"n/a\", or the same week twice for a group"),
              tags$li("Mixing counts and proportions in one dataset"),
              tags$li("Datasets in one file that cover different weeks")))),
        tags$h3(class = "help-h", "Common questions about the file"),
        accordion(id = "help_data_faq", open = FALSE,
          accordion_panel("My Excel uses commas for decimals",
            "With Spanish or Portuguese settings, Excel writes 12,5 and may separate columns with semicolons. Before saving, change File \u203a Options \u203a Advanced \u203a Decimal separator to a point, then save as CSV UTF-8. Open the file in Notepad to check that the columns are separated by commas."),
          accordion_panel("Some weeks are missing in my data",
            "MicroHub needs every week. Fill a missing week with the value reported later if you have it, or your best estimate (for example, the average of the weeks before and after), and keep a note of what you filled. Write 0 only if there were really no cases."),
          accordion_panel("I have epidemiological week numbers, not dates",
            "Use the date of the last day (Saturday) of each epidemiological week. Week 53, when it exists, is simply one more week."),
          accordion_panel("My data changed during the period",
            "Changes in testing, case definitions or the number of reporting sites change what the numbers mean, and the models cannot tell. Start the data after the change if you can, or note it when you read the results.")),
        tags$div(class = "help-callout", "If a file has problems, MicroHub lists them all and keeps the data you had. Fix them and upload again.")
      )),

    nav_panel("Testing models on past data", value = "compare",
      tags$div(class = "help-page",
        hero("Step 2: Test model performance", "Find the best models for your data",
             "MicroHub makes a forecast for each past week using only the weeks before it, then scores it against what happened. Here is what to do on each part of the page."),
        tags$div(class = "help-stepper",
          vstep("1", "On the Data & setup tab: describe the test",
                "Upload your file, or copy Real-time forecast's data and settings. Choose the first and last forecast week: one or two whole seasons are ideal. Set weeks ahead, and exclude as many recent incomplete weeks as you do each week, so the test has the same reporting delay as your weekly forecasts.",
                c("Country (sets the season's timing)", "Forecast weeks shaded on the plot", "Seasons to leave out, under Advanced settings")),
          vstep("2", "In its Models section: choose what to compare",
                "Tick the models to compare. To test a setting, copy a model and change the setting (for example, STArima with a different seasonal shape), and tick both. Regular Baseline, the simple forecast every model should beat, is always included. The box under the list says how many model runs the test needs.",
                c("Variants of one model", "Number of model runs")),
          vstep("3", "Select Compare models, then read the Results tab",
                "The page moves to Results and shows progress; you can stop after the current model run. Start with the \"In short\" summary, then the score table and plots. The summary says plainly when no model beat the baseline or when the scores come from only about one season. Under the score table, Use these versions in Real-time forecast sends the best version of each model to your weekly forecast.",
                c("Relative WIS below 1", "50% and 95% coverage", "Results by target group and week", "Use these versions in Real-time forecast")),
          vstep("4", "On the Export tab: keep the evidence",
                "Download the plots as a PDF and save the whole comparison as a .zip, which you can open again later on the Data & setup tab.",
                c("Download plots (.pdf)", "Save comparison (.zip)"))),
        tags$div(class = "help-callout", tags$strong("These scores are a best case. "),
          "The test uses today's corrected numbers for past weeks, so it cannot reproduce how low the most recent weeks looked at the time. Expect real-time forecasts to be somewhat less accurate."),
        tags$h3(class = "help-h", "Reading the scores"),
        tags$p("Relative WIS compares a model's error with Regular Baseline's error on the same forecasts. Below 1 means smaller errors than the baseline; lower is better."),
        tags$div(class = "help-scale",
          tags$span(class = "help-scale-mark", style = "left:15%;", "0.7: 30% smaller error"),
          tags$span(class = "help-scale-mark", style = "left:50%;", "1.0: same as the baseline"),
          tags$span(class = "help-scale-mark", style = "left:85%;", "1.3: 30% larger error")),
        tags$div(class = "help-grid-3",
          mini("", "Coverage", "How often the real value fell inside a range: about half the time for the 50% range and 95 times in 100 for the 95% range. Much lower means the ranges are too narrow; much higher, too wide. The score table shows both."),
          mini("", "One season is not much", "Forecasts for nearby weeks make similar mistakes, so 20 weeks are not 20 separate tests, and one unusual peak can decide the ranking. Look at the results by target group and by week, not only the overall number."),
          mini("", "The combined forecast", "In forecast networks, the combined forecast is usually among the most accurate and rarely the worst. Check that it also does well in your test.")),
        tags$h3(class = "help-h", "Choosing the models to use"),
        tags$div(class = "help-mini",
          tags$ul(class = "help-check",
            tags$li("Beating Regular Baseline is the minimum. Good models are often 20\u201340% better (relative WIS 0.6\u20130.8) and also beat Seasonal Baseline."),
            tags$li("Small differences, such as 0.82 against 0.85, are often chance. Keep the recommended settings unless a variant is better in most target groups and, if you can test it, in more than one season."),
            tags$li("To use your best versions every week, select Use these versions in Real-time forecast under the score table. Each is ticked and put first among its model's versions, so the combined forecast uses it; other versions stay in the list, unticked. Download them as a settings file too, to load them in later sessions."),
            tags$li("If no model beats the baselines, don't share forecasts yet: report the recent trend and test again when you have more data."))),
        tags$div(style = "margin-top:1.5rem;", jump("help_go_compare3", "Open Test model performance"))
      )),

    nav_panel("Weekly forecasting", value = "forecast",
      tags$div(class = "help-page",
        hero("Step 3: Real-time forecast", "Make this week's forecast",
             "The Real-time forecast page has four tabs. Once your settings are saved, a weekly forecast takes about a minute."),
        tags$div(class = "help-stepper",
          vstep("1", "On the Data & run tab: set up and generate",
                "Upload this week's file. Check the country (it sets the season's timing), the forecast date and weeks ahead (1 to 4 weeks are the most useful; accuracy falls with each week further ahead). Exclude recent weeks that are still being reported. In the Models section, load your saved settings or tick the models to use. Then select Generate forecast.",
                c("Country", "Forecast date", "Recent incomplete weeks", "Ticked models")),
          vstep("2", "On the Results tab: look before you share",
                "Look at each model's forecast and the combined forecast, by target group. Check the run summary for any model that failed. Under Customize combined forecast you can change which models are combined.",
                c("Does the forecast start from the latest data?", "Are the ranges sensible?")),
          vstep("3", "On the Export tab: share the forecast",
                "Download the forecast data (as one file, a file per model, or files for a forecast network such as a forecast hub; skip those if you don't submit to one), every plot in one PDF, and the model settings used. Then select Save this week's forecast (.zip) to keep the data file, every forecast and the settings together.",
                c("Forecast data", "Download plots (.pdf)", "Save this week's forecast (.zip)")),
          vstep("4", "Explore models tab: optional", "Try a different version of a model on this week's data without changing your main list. See Trying model variants.")),
        tags$h3(class = "help-h", "A weekly routine"),
        tags$div(class = "help-routine",
          tags$span(class = "help-tag", "Load settings"), tags$span(style = "color:#8aa0bb;", "\u2192"),
          tags$span(class = "help-tag", "Upload new data"), tags$span(style = "color:#8aa0bb;", "\u2192"),
          tags$span(class = "help-tag", "Check forecast date"), tags$span(style = "color:#8aa0bb;", "\u2192"),
          tags$span(class = "help-tag", "Generate forecast"), tags$span(style = "color:#8aa0bb;", "\u2192"),
          tags$span(class = "help-tag", "Review"), tags$span(style = "color:#8aa0bb;", "\u2192"),
          tags$span(class = "help-tag", "Export"), tags$span(style = "color:#8aa0bb;", "\u2192"),
          tags$span(class = "help-tag", "Save this week's forecast (.zip)")),
        tags$p(style = "margin-top:.6rem; color:#42556e;",
          "Save this week's forecast (.zip) keeps the data file you used, every forecast and the settings in one file. Keep one each week: at the end of the season you can score your real forecasts against the final data, the only true test of how they did in real time."),
        tags$h3(class = "help-h", "Talking about the forecast"),
        tags$div(class = "help-grid-2",
          tags$div(class = "help-mini", tags$h5("Say"),
            tags$ul(class = "help-check",
              tags$li("The range, not only the line: \"Next week we expect about 400 admissions, probably between 320 and 500.\""),
              tags$li("How accurate it has been: \"In the last two seasons, the real value was inside our 95% range 9 times in 10.\""),
              tags$li("What it assumes: no change in testing, reporting or case definitions."))),
          tags$div(class = "help-mini", tags$h5("Remember"),
            tags$ul(class = "help-cross",
              tags$li("Forecasts further ahead are less accurate."),
              tags$li("Models often miss the timing of peaks and turning points."),
              tags$li("A forecast is not a target or a promise; it is the likely range if things continue as before.")))),
        tags$div(class = "help-callout", "A yellow banner means a setting changed after the forecast was made. Generate again before you download."),
        tags$div(style = "margin-top:1.25rem;", jump("help_go_forecast3", "Open Real-time forecast"))
      )),

    nav_panel("Trying model variants", value = "explore",
      tags$div(class = "help-page",
        hero("Explore models", "Try one version of a model at a time",
             "A variant is a version of a model with its own settings. Real-time forecast \u203a Explore models has a page per model: change its settings, run it on your current data, and see the forecast straight away."),
        tags$div(class = "help-flow",
          tags$div(class = "help-step-card", step_num("1"), tags$h4("Change the settings"),
            tags$p("Every setting is shown, with an explanation beside it. Give the variant a name if you like.")),
          tags$div(class = "help-flow-arrow", "\u2192"),
          tags$div(class = "help-step-card", step_num("2"), tags$h4("Run it"),
            tags$p("The forecast appears on the right. Choose earlier variants under Forecast shown to compare them by eye.")),
          tags$div(class = "help-flow-arrow", "\u2192"),
          tags$div(class = "help-step-card", step_num("3"), tags$h4("Keep what works"),
            tags$p("Each variant is added to the Models list, unticked. Tick it there to use it in Generate forecast or in a test."))),
        tags$div(class = "help-callout", "Looking at one forecast cannot tell you whether a variant is more accurate. To decide, compare the variants on past data (step 2)."),
        tags$p("INFLAenza's optional files, which describe which regions border each other and which share a seasonal pattern, are uploaded under its page's Advanced settings.")
      )),

    nav_panel("Reading forecasts", value = "terms",
      tags$div(class = "help-page",
        hero("Reading your results", "What the plots and scores mean", "The forecast plots and scores use a few terms throughout the app."),
        tags$div(class = "help-grid-2", style = "align-items:center;",
          tags$img(src = "images/plot-inla.png", style = "width:100%; border-radius:8px; border:1px solid #e3e7ec;"),
          tags$div(includeMarkdown("www/content/visualization.md"))),
        tags$h3(class = "help-h", "Key terms"),
        tags$div(class = "help-mini", includeMarkdown("www/content/glossary.md"))
      )),

    nav_panel("The models", value = "models",
      tags$div(class = "help-page",
        hero("The models", "Several kinds of models",
             "MicroHub runs models that work in different ways, then combines them. Each has a page under Explore models, and More details describes how it works."),
        tags$div(class = "help-grid-3",
          model_card("Combined forecast", "Combination", "",
                     "The middle value of the models' forecasts: one version of each model (the first in your list), built when at least two succeed. With only two models it is their average. Use these versions in Real-time forecast puts your tuned versions first, so they are the ones combined.", "modal_ensemble_methodology"),
          model_card("INFLAenza", "Statistical model", "", read_summary("inlaenza"), "modal_inla_methodology"),
          model_card("Copycat", "Pattern matching", "", read_summary("calcopycat"), "modal_calcopycat_methodology"),
          model_card("flexGBQR", "Machine learning", "", read_summary("newgbqr"), "modal_newgbqr_methodology"),
          model_card("STArima", "Statistical model", "", read_summary("starima"), "modal_starima_methodology"),
          model_card("Baselines", "Simple benchmarks", "", read_summary("baseline-regular"), "modal_baseline_regular_methodology"),
          model_card("FourCAT", "Experimental", "", paste(read_summary("fourcat"), "It is never part of the combined forecast."), "modal_fourcat_methodology"))
      )),

    nav_panel("Troubleshooting", value = "faq",
      tags$div(class = "help-page",
        hero("Troubleshooting", "Common questions", "If something looks wrong, the answer is often here."),
        accordion(id = "help_faq", open = FALSE,
          accordion_panel("My file was not loaded",
            "MicroHub lists every problem it found and keeps the data you had. The usual causes are missing weeks, the same week twice for a group, blank or text values, and numbers written with thousands separators or decimal commas. See Preparing your data."),
          accordion_panel("A yellow \"out of date\" banner appeared",
            "A setting that changes the forecast (the data, forecast date, weeks ahead, country, seasons left out) changed after the forecast was made. Generate the forecast, or compare the models, again before downloading. Removing, renaming or editing one model only affects that model's forecast."),
          accordion_panel("A model failed",
            "The run summary on the Results tab gives the reason. Models need at least 52 weeks of data before the forecast date, and at least two seasons and 52 weeks after leaving seasons out. INFLAenza sometimes cannot finish on unusual data; the other models still run."),
          accordion_panel("There is no combined forecast",
            "It needs at least two models besides the baselines to succeed. Check the run summary, or choose the models yourself under Customize combined forecast."),
          accordion_panel("Which models should I use?",
            "Start with the recommended models, which are ticked when you first open MicroHub, and test them on your data (step 2). See Choosing the models to use on the Testing models page."),
          accordion_panel("How many weeks ahead should I forecast?",
            "MicroHub allows 1 to 6. Forecasts 1 to 4 weeks ahead are the most useful; accuracy falls with each week further ahead, so check the scores by week in your test."),
          accordion_panel("The forecast looks wrong, but the test scores were good",
            "Check the data first: is the last week still incomplete (much lower than the weeks before)? If so, exclude it and generate again. Did testing or reporting change? Note it, share the forecast with a warning or not at all, and review the models at the end of the season."),
          accordion_panel("How long does a test take?",
            "It grows with the number of forecast weeks, models and datasets: the box under the Models list gives the number of model runs. A season of weekly forecasts with the recommended models takes several minutes. You can stop after the current model run and keep what finished."),
          accordion_panel("What are INFLAenza's extra files?",
            "Optional files that tell INFLAenza which regions border each other, or which regions share a seasonal pattern, so it can share information between them. Upload them under Explore models \u203a INFLAenza \u203a Advanced settings; templates are there too."),
          accordion_panel("Where do downloaded files go?",
            "To your browser's downloads folder, like any download. A saved comparison is a single .zip that you can open again under Test model performance \u203a Data & setup."))
      ))
  )

  nav_panel(
    title = "Help", value = "help",
    help_css,
    do.call(navset_pill_list, c(list(id = "help_nav", widths = c(3, 9), well = FALSE), pages))
  )
})
