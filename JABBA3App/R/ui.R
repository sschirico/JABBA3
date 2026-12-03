# The layout: left panel (steps + Run block) and the page for each step.

app_sidebar <- function() {
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "step",
      menuItem("1  Setup *", tabName = "setup", selected = TRUE),
      menuItem("2  Explore data", tabName = "explore"),
      menuItem("3  Priors *", tabName = "priors"),
      menuItem("4  Model settings *", tabName = "model"),
      menuItem("5  Model results *", tabName = "results"),
      menuItem("6  Check the fit", tabName = "checks"),
      menuItem("7  Compare runs", tabName = "compare"),
      menuItem("8  Forecast", tabName = "forecast")
    ),
    div(style = "padding: 4px 16px;",
      tags$p(style = "font-size:12px; color:#8aa4af;",
             "* required. Steps 5 to 8 show results once the model has run."),
      tags$hr(style = "border-color:#4b646f; margin: 8px 0;"),
      textInput("run_name", "Name this run", placeholder = "Run 1 (e.g. Fox, lag + AR(1))"),
      uiOutput("save_mode_ui"),
      tags$div(style = "font-size:12px; font-weight:600; color:#8aa4af; text-transform:uppercase;", "Before you run"),
      uiOutput("checklist"),
      actionButton("run", "Run model", class = "btn-primary", width = "100%",
                   style = "margin-top:10px; height:44px; font-weight:600;"),
      tags$p(style = "margin-top:8px; font-size:13px;", textOutput("run_help", inline = TRUE)),
      tags$p(style = "font-size:12px; color:#8aa4af;", textOutput("saved_line", inline = TRUE)),
      actionButton("start_over", "Start over", width = "100%",
                   style = "margin-top:10px; height:40px; background:transparent; color:#7fc0e8; border:1px solid #5d7480;")
    )
  )
}

app_body <- function() {
  dashboardBody(
    tags$head(tags$style(HTML("
      .box { border-top-color: #3c8dbc; }
      .content-wrapper { background: #ecf0f5; }
      .skin-blue .main-header .logo { font-weight: 700; }
      .note { font-size: 13px; color: #555; margin-top: 6px; }
      .warnbox { border: 1px solid #f5a623; background: #fff4e0; color: #5c3b00; padding: 10px 12px; border-radius: 3px; margin: 8px 0; font-size: 14px; }
      .infobox { border: 1px solid #9cc3dc; background: #eef6fb; color: #22404f; padding: 10px 12px; border-radius: 3px; margin: 8px 0; font-size: 14px; }
      .formatbox { border: 1px dashed #b9c3c9; background: #fafbfc; padding: 10px 12px; font-size: 13px; margin-top: 10px; }
      .minibox { display:inline-block; vertical-align:top; background:#f7f9fa; border:1px solid #e3e7ea; border-radius:3px;
                 padding:4px 8px; margin:0 6px 6px 0; min-width:120px; }
      .minibox .lab { font-size:11.5px; color:#4a575c; }
      .minibox .val { font-size:15px; font-weight:700; color:#26343a; }
      .minibox .sub { font-size:11px; color:#5f6b70; }
      .settab { width:100%; border-collapse:collapse; }
      .settab th { text-align:left; padding:6px 8px; border-bottom:2px solid #d2d6de; font-size:13px; }
      .settab td { padding:4px 8px; border-bottom:1px solid #eceff1; font-size:13px; vertical-align:middle; }
      .settab td .form-group { margin-bottom:0; }
      .settab .src { color:#5f6b70; font-size:12px; }
      .fixedval { font-weight:600; padding:6px 0; display:inline-block; }
      details.tip { display:inline-block; vertical-align:middle; }
      details.tip > summary { list-style:none; cursor:pointer; width:20px; height:20px; border-radius:50%;
                 border:1px solid #3c8dbc; color:#2a6f99; font-size:12px; font-weight:700; text-align:center; line-height:18px; }
      details.tip > summary::-webkit-details-marker { display:none; }
      details.tip > div { margin-top:6px; max-width:520px; font-size:13px; font-weight:400; color:#22404f;
                 background:#eef6fb; border:1px solid #9cc3dc; border-radius:3px; padding:8px 10px; }
      details.adv > summary { font-size:17px; font-weight:600; cursor:pointer; }
    "))),
    div(style = "display:flex; flex-wrap:wrap; align-items:center; justify-content:flex-end; gap:14px; margin-bottom:6px;",
        uiOutput("run_selector"), uiOutput("status_pill")),
    tabItems(
      tabItem("setup", setup_ui()),
      tabItem("explore", explore_ui()),
      tabItem("priors", priors_ui()),
      tabItem("model", model_ui()),
      tabItem("results", results_ui()),
      tabItem("checks", checks_ui()),
      tabItem("compare", compare_ui()),
      tabItem("forecast", forecast_ui())
    )
  )
}

# "About this section" box at the top of each step
about_box <- function(...) {
  fluidRow(column(12, tags$details(class = "infobox", open = NA,
    tags$summary(style = "font-weight:600; cursor:pointer;", "About this section"),
    div(style = "margin-top:6px;", ...))))
}
