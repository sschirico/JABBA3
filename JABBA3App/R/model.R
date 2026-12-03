# Step 4: Model settings

model_ui <- function() {
  row <- function(name, tipx, ctrl, src) tags$tr(tags$td(tags$strong(name), " ", if (!is.null(tipx)) tip(tipx)), tags$td(ctrl), tags$td(class = "src", src))
  tagList(
    about_box(
      p("Model settings fix the structure of the surplus production model: the shape of the production curve, how process error behaves, and how much error is allowed in catch and indices.
        Most values are pre-filled from life history or the JABBA3 defaults; values from life history can only be changed by switching their source to Enter manually.
        The (i) buttons explain each setting.")),
    fluidRow(box(width = 12, title = "Model settings",
      tags$table(class = "settab",
        tags$thead(tags$tr(tags$th("Setting"), tags$th("Value"), tags$th("Source"))),
        tags$tbody(
          row("Starting point",
              tagList(tags$strong("Recommended"), ": the default for new assessments; a production lag at the age at maturity with persistent process error, which the JABBA3 guide found removed optimistic bias in simulations. ",
                      tags$strong("Standard JABBA"), ": no lag and independent process error; use to compare with an earlier JABBA assessment, or as a sensitivity run. Tier 1 and Tier 2 workflows are under Advanced options."),
              selectInput("mo_start", NULL, c("Recommended (lag + persistent process error)" = "rec", "Standard JABBA" = "std"), width = "320px"),
              "Fills in the lag and persistence"),
          row("Production curve shape",
              "Where production peaks: Pella-Tomlinson (default) at the Bmsy/K below; Schaefer at 0.5 of K; Fox at about 0.37 of K.",
              selectInput("mo_shape", NULL, c("Pella-Tomlinson" = "pella", "Schaefer" = "schaefer", "Fox" = "fox"), width = "220px"),
              "JABBA3 default"),
          row("Bmsy/K",
              "Fixed by the shape for Schaefer (0.5) and Fox (0.37). For Pella-Tomlinson, from the age-structured calculation when fishery selectivity is entered in Setup, otherwise 0.4. A manual value is justified mainly when an external estimate exists, for example from an age-structured assessment of the same or a similar stock.",
              uiOutput("mo_bk_ui"), textOutput("mo_bk_src_txt")),
          row("Production lag (years)",
              "Years between birth and contributing to production; production in a year depends on biomass this many years earlier. From life history: the age at 50% maturity, rounded.",
              uiOutput("mo_lag_ui"), textOutput("mo_lag_src_txt")),
          row("Persistence, ρ",
              tagList("How strongly good or bad years carry over into the next (0 = independent, near 1 = strongly persistent). From life history: from generation time (jb3_rho_gt).",
                      " Guidance by generation time: up to 3 years, 0.3 to 0.4; 3 to 6 years, 0.6; 6 to 10 years, 0.75 (default); over 10 years, 0.8 (jb3_rho_table)."),
              uiOutput("mo_rho_ui"), textOutput("mo_rho_src_txt")),
          row("Catch error",
              "On by default (SD 0.1, about 10%): use when reported catch is uncertain, for example unreported, misreported, or reconstructed early catch. Switch off only when catch is known exactly, as in simulation testing.",
              div(style = "display:flex; gap:8px;",
                  selectInput("mo_cerr", NULL, c("On" = "on", "Off" = "off"), width = "90px"),
                  conditionalPanel("input.mo_cerr == 'on'", numericInput("mo_sdc", NULL, 0.1, min = 0.01, step = 0.05, width = "100px"))),
              "JABBA default"),
          row("Index error form",
              tagList(tags$strong("Additive"), " (default, as JABBA): standard errors in the data are used, and the model estimates any extra variance on top. ",
                      tags$strong("SPiCT form"), ": standard errors only weight years against one another, and the model estimates the overall level; use when supplied standard errors are unreliable, or to compare with a SPiCT assessment."),
              selectInput("mo_obs", NULL, c("Additive (default)" = "additive", "SPiCT form" = "spict"), width = "220px"),
              "JABBA default"),
          row("Draws for intervals",
              "Number of random draws used for intervals, the Kobe plot, and projections.",
              numericInput("mo_ndraws", NULL, 1000, min = 200, max = 5000, step = 100, width = "120px"),
              "Default")
        )))),
    fluidRow(column(12, tags$details(class = "box adv", style = "border-top-color:#f39c12; padding:10px 16px;",
      tags$summary("Advanced options"),
      div(style = "margin-top:10px;",
        div(class = "warnbox", tags$strong("For experienced users only. "),
            "Change an advanced option only with a specific reason, one at a time, as a new run, and compare it with the previous run in Compare runs."),
        fluidRow(
          column(4, selectInput("mo_wf", "Workflow", c("None" = "none", "Tier 1 (adds the lag in a second step)" = "tier1",
                                                       "Tier 2 (adds depletion-dependent process error and the lag)" = "tier2")),
                 p(class = "note", "BioProcDyn protocol steps, kept for comparison and sensitivity runs. They use the age at maturity from Setup.")),
          column(4, checkboxInput("mo_estm", "Estimate the shape (m) rather than fix it", FALSE),
                    checkboxInput("mo_rw", "Random-walk process error", FALSE),
                    checkboxInput("mo_dyn", "Depletion-dependent process error", FALSE)),
          column(4, textInput("mo_setsq", "Catchability groups (one number per index, e.g. 1, 1, 2)", ""),
                    textInput("mo_setsvar", "Variance groups (one number per index)", ""),
                    p(class = "note", "Blank: one group per index."))))))),
    fluidRow(box(width = 12, title = "Settings used in the next run", tableOutput("mo_summary")))
  )
}

model_server <- function(input, output, session, rv, r) {

  ro <- function(txt) span(class = "fixedval", txt)

  output$mo_bk_ui <- renderUI({
    s <- r$shape()
    if (s != "pella") return(ro(if (s == "schaefer") "0.5 (fixed by shape)" else "0.37 (fixed by shape)"))
    has_asem <- r$lhd_ok() && !is.null(rv$lhd$asem)
    ch <- c("Default (0.4)" = "default", "Enter manually" = "manual")
    if (has_asem) ch <- c("From life history" = "lh", ch)
    sel <- isolate(input$mo_bk_src); if (is.null(sel) || !(sel %in% ch)) sel <- ch[1]
    div(style = "display:flex; gap:8px; align-items:center;",
        selectInput("mo_bk_src", NULL, ch, selected = sel, width = "180px"),
        uiOutput("mo_bk_val"))
  })
  output$mo_bk_val <- renderUI({
    if (identical(input$mo_bk_src, "manual")) return(numericInput("mo_bk", NULL, isolate(signif(r$BmsyK(), 3)), min = 0.05, max = 0.95, step = 0.01, width = "100px"))
    ro(fmt(r$BmsyK()))
  })
  output$mo_bk_src_txt <- renderText({
    s <- r$shape()
    if (s != "pella") return("Shape")
    switch(input$mo_bk_src %||% "default", lh = "Life history (age-structured)", manual = "Entered manually", "JABBA3 default")
  })

  src_select <- function(id) selectInput(id, NULL, c("From life history" = "lh", "Enter manually" = "manual"),
                                         selected = isolate(input[[id]]) %||% "lh", width = "170px")

  output$mo_lag_ui <- renderUI({
    if (identical(input$mo_start, "std")) return(ro("0 (no lag)"))
    div(style = "display:flex; gap:8px; align-items:center;", src_select("mo_lag_src"), uiOutput("mo_lag_val"))
  })
  output$mo_lag_val <- renderUI({
    if (identical(input$mo_lag_src, "manual"))
      return(numericInput("mo_lag", NULL, isolate(if (r$lhd_ok()) rv$lhd$lag else 1), min = 0, max = 15, step = 1, width = "90px"))
    if (!r$lhd_ok()) return(span(class = "src", "Calculate life history in Setup first."))
    ro(rv$lhd$lag)
  })
  output$mo_lag_src_txt <- renderText(if (identical(input$mo_start, "std")) "Standard JABBA" else
    if (identical(input$mo_lag_src, "manual")) "Entered manually" else "Life history (age at maturity)")

  output$mo_rho_ui <- renderUI({
    if (identical(input$mo_start, "std")) return(ro("0 (independent)"))
    div(style = "display:flex; gap:8px; align-items:center;", src_select("mo_rho_src"), uiOutput("mo_rho_val"))
  })
  output$mo_rho_val <- renderUI({
    if (identical(input$mo_rho_src, "manual"))
      return(numericInput("mo_rho", NULL, isolate(if (r$lhd_ok()) rv$lhd$rho else 0.75), min = 0, max = 0.99, step = 0.05, width = "90px"))
    if (!r$lhd_ok()) return(span(class = "src", "Calculate life history in Setup first."))
    ro(fmt(rv$lhd$rho, 2))
  })
  output$mo_rho_src_txt <- renderText(if (identical(input$mo_start, "std")) "Standard JABBA" else
    if (identical(input$mo_rho_src, "manual")) "Entered manually" else "Life history (generation time)")

  output$mo_summary <- renderTable({
    a <- r$model_args()
    data.frame(
      Setting = c("Shape", "Bmsy/K", "Lag (years)", "Persistence", "Catch error SD", "Index error", "Workflow", "Draws"),
      Value = c(a$shape, fmt(a$BmsyK), fmt(a$lag), fmt(a$rho, 2), if (a$catch.error) fmt(a$sdc) else "off",
                a$obs.error, input$mo_wf %||% "none", fmt(num_or_na(input$mo_ndraws), 4)),
      stringsAsFactors = FALSE)
  })
}
