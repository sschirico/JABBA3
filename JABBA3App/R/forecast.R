# Step 8: Forecast (projections, Kobe II matrix, harvest control rule)

forecast_ui <- function() {
  tagList(
    about_box(
      p("Forecast projects the stock forward under different fishing levels or catch limits, and turns the results into the tables and catch advice used by management bodies.
        Projections carry the model uncertainty forward, so results are probabilities, not single numbers.
        As with any data-limited assessment, these outputs should support management decisions, not be their only basis.")),
    uiOutput("fc_empty"),
    fluidRow(box(width = 12, title = "Base the forecast on", uiOutput("fc_base_ui"))),
    tabsetPanel(id = "forecast_tabs",
      tabPanel("Projections",
        fluidRow(box(width = 12, title = "Projection scenarios",
          fluidRow(
            column(4, selectInput("pj_type", "Scenario type", c("Fishing mortality relative to Fmsy" = "fmsy", "Constant catch (TAC)" = "catch"))),
            column(4, textInput("pj_levels", "Levels to test (comma-separated)", "0, 0.5, 0.75, 1, 1.25")),
            column(4, numericInput("pj_years", "Years to project", 10, min = 3, max = 30))),
          uiOutput("pj_catch_note"),
          fluidRow(
            column(3, numericInput("pj_imp", "Years between data and the first scenario year", 0, min = 0, max = 3)),
            column(3, numericInput("pj_bthr", "Threshold, Bthr (× Bmsy)", 0.5, min = 0, step = 0.05)),
            column(3, numericInput("pj_blim", "Limit, Blim (× Bmsy)", 0.3, min = 0, step = 0.05))),
          actionButton("pj_run", "Run projections", class = "btn-primary"))),
        uiOutput("pj_out")),
      tabPanel("Kobe II matrix",
        fluidRow(box(width = 12, title = "Kobe II strategy matrix",
          p("Probability of meeting management objectives for each scenario and year, in the formats used in tuna RFMO, GFCM, and ICES advice."),
          selectInput("km_format", "Format", c("ICCAT style: B > Bmsy and F < Fmsy" = "iccat", "IOTC style (constant catch scenarios)" = "iotc",
                                               "GFCM style" = "gfcm", "ICES style" = "ices"), width = "360px"),
          uiOutput("km_out")))),
      tabPanel("Harvest control rule",
        fluidRow(box(width = 12, title = "Harvest control rule and catch advice",
          p("A harvest control rule sets fishing mortality from stock status: fish at the target while biomass is above the trigger, reduce fishing in a straight line below it.
            The advised catch is a lower percentile of the catch the rule gives (the ICES rule uses the 35th percentile)."),
          fluidRow(
            column(2, numericInput("hcr_ftgt", "Target F (× Fmsy)", 1, min = 0.1, step = 0.05)),
            column(2, numericInput("hcr_btrig", "Trigger, Btrigger (× Bmsy)", 0.5, min = 0.05, step = 0.05)),
            column(2, numericInput("hcr_blim", "Limit, Blim (× Bmsy)", 0.3, min = 0.01, step = 0.05)),
            column(3, numericInput("hcr_imp", "Years between data and advice year", 1, min = 0, max = 3)),
            column(3, selectInput("hcr_impb", "In those years", c("Same fishing mortality as recent years" = "Fsq", "Same catch as recent years" = "Csq")))),
          actionButton("hcr_run", "Calculate catch advice", class = "btn-primary"),
          fluidRow(
            column(6, plot_dl("hcr_rule", 340)),
            column(6, uiOutput("hcr_catch_ui"))),
          uiOutput("hcr_out"))))
    )
  )
}

forecast_server <- function(input, output, session, rv, r) {

  output$fc_empty <- renderUI(step_empty(rv))

  output$fc_base_ui <- renderUI({
    req(length(rv$runs) > 0)
    ch <- c("Run shown (top of the page)" = "run")
    if (!is.null(rv$ens)) ch <- c(ch, "Ensemble of selected runs" = "ens")
    tagList(radioButtons("fc_base", NULL, ch, inline = TRUE),
            p(class = "note", textOutput("fc_base_txt", inline = TRUE)))
  })

  base_obj <- reactive({
    req(length(rv$runs) > 0)
    if (identical(input$fc_base, "ens") && !is.null(rv$ens)) rv$ens$ens else r$fit()
  })
  base_name <- reactive(if (identical(input$fc_base, "ens") && !is.null(rv$ens)) paste("Ensemble of", paste(rv$ens$runs, collapse = ", ")) else rv$runs[[rv$cur]]$name)
  output$fc_base_txt <- renderText(paste("Using:", base_name()))

  # results are cleared when the base changes
  fc <- reactiveValues(pj = NULL, pj_base = NULL, adv = NULL, adv_base = NULL)

  observeEvent(list(input$fc_base, rv$cur, rv$ens), {
    fc$pj <- NULL; fc$adv <- NULL
  }, ignoreInit = TRUE)

  last_catch <- reactive({ f <- r$fit(); utils::tail(f$data$catch, 1) })

  output$pj_catch_note <- renderUI({
    req(length(rv$runs) > 0, identical(input$pj_type, "catch"))
    p(class = "note", paste0("For constant catch, enter catches in ", input$catch_units %||% "catch units", ". The last catch in the data is ", fmt(last_catch()), "."))
  })

  observeEvent(input$pj_type, {
    if (identical(input$pj_type, "catch") && length(rv$runs)) {
      c0 <- last_catch()
      updateTextInput(session, "pj_levels", value = paste(signif(c0 * c(0.6, 0.8, 1, 1.2), 3), collapse = ", "))
    } else updateTextInput(session, "pj_levels", value = "0, 0.5, 0.75, 1, 1.25")
  }, ignoreInit = TRUE)

  observeEvent(input$pj_run, {
    lev <- suppressWarnings(as.numeric(strsplit(input$pj_levels %||% "", "[,; ]+")[[1]]))
    lev <- lev[is.finite(lev) & lev >= 0]
    if (!length(lev)) { showNotification("Enter at least one level.", type = "warning"); return() }
    obj <- base_obj()
    withProgress(message = "Running projections.", value = 0.5, {
      pj <- tryCatch(
        if (input$pj_type == "fmsy") jb3_project(obj, fmsy = lev, nyears = input$pj_years, imp.years = input$pj_imp)
        else jb3_project(obj, catch = lev, nyears = input$pj_years, imp.years = input$pj_imp),
        error = function(e) e)
    })
    if (inherits(pj, "error")) { showNotification(paste("Projections failed:", conditionMessage(pj)), type = "error", duration = 12); return() }
    fc$pj <- pj; fc$pj_base <- base_name(); fc$pj_type <- input$pj_type
  })

  output$pj_out <- renderUI({
    req(fc$pj)
    tagList(
      fluidRow(box(width = 12, title = paste("Projected stock:", fc$pj_base), plot_dl("pj_plot", 480))),
      fluidRow(box(width = 12, title = "Projection table", tableOutput("pj_table"), dl_btn("dl_pj"))))
  })
  rplot("pj_plot", { req(fc$pj); jbplot_projection(fc$pj, bthr = input$pj_bthr, blim = input$pj_blim) })
  pj_tab <- reactive({ req(fc$pj); jb3_projtable(fc$pj, blim = input$pj_blim) })
  output$pj_table <- renderTable(pj_tab(), digits = 3)
  csv_dl(output, "dl_pj", pj_tab, "projections")

  # ---- Kobe II matrix ----
  km <- reactive({
    req(fc$pj)
    switch(input$km_format,
      iccat = jb3_kobematrix(fc$pj, what = "all", percent = TRUE),
      iotc = { validate(need(identical(fc$pj_type, "catch"), "The IOTC format needs constant catch scenarios: choose Constant catch in Projections."))
               jb3_kobematrix_iotc(fc$pj, ref.catch = last_catch()) },
      gfcm = jb3_kobematrix_gfcm(fc$pj, bthr = input$pj_bthr, blim = input$pj_blim),
      ices = jb3_kobematrix_ices(fc$pj, bpa = input$pj_bthr, blim = input$pj_blim))
  })
  output$km_out <- renderUI({
    if (is.null(fc$pj)) return(div(class = "infobox", "Run projections in the Projections tab first."))
    tagList(plot_dl("km_plot", 420), uiOutput("km_tab"), dl_btn("dl_km"))
  })
  rplot("km_plot", {
    k <- km()
    if (identical(input$km_format, "iccat")) jbplot_kobematrix(fc$pj) else jbplot_kobematrix(k, colours = "kobe")
  })
  output$km_tab <- renderUI(show_tables(km()))
  csv_dl(output, "dl_km", function() { k <- km(); if (is.data.frame(k)) k else do.call(rbind, lapply(names(Filter(is.data.frame, k)),
    function(nm) cbind(table = nm, as.data.frame(k[[nm]])))) }, function() paste0("kobe_matrix_", input$km_format))

  # ---- harvest control rule ----
  rplot("hcr_rule", jbplot_hcr(NULL, ftgt = input$hcr_ftgt, btrigger = input$hcr_btrig, blim = input$hcr_blim))

  observeEvent(input$hcr_run, {
    obj <- base_obj()
    withProgress(message = "Calculating catch advice.", value = 0.5, {
      adv <- tryCatch(jb3_advice(obj, imp.years = input$hcr_imp, imp = input$hcr_impb, ftgt = input$hcr_ftgt,
                                 btrigger = input$hcr_btrig, blim = input$hcr_blim),
                      error = function(e) e)
    })
    if (inherits(adv, "error")) { showNotification(paste("Catch advice failed:", conditionMessage(adv)), type = "error", duration = 12); return() }
    fc$adv <- adv; fc$adv_base <- base_name()
  })

  output$hcr_catch_ui <- renderUI({
    if (is.null(fc$adv)) return(div(class = "infobox", "Press Calculate catch advice to see the advised catch."))
    plot_dl("hcr_catch", 340)
  })
  rplot("hcr_catch", { req(fc$adv); jbplot_advicecatch(fc$adv) })

  output$hcr_out <- renderUI({
    req(fc$adv)
    a <- fc$adv
    tagList(
      tags$h4(paste0("Catch advice for ", a$year, " (", fc$adv_base, ")")),
      div(lapply(names(a$advice), function(nm) mini_box(nm, fmt(a$advice[[nm]]), input$catch_units %||% NULL)),
          mini_box("HCR, median", fmt(stats::median(a$catch)))),
      tableOutput("hcr_table"), dl_btn("dl_hcr"),
      p(class = "note", "P(B<Blim): probability of falling below the limit in the year after the advice year. The precautionary check (PA) passes when this is at most 5%."))
  })
  hcr_tab <- reactive({ req(fc$adv); fc$adv$table })
  output$hcr_table <- renderTable(hcr_tab(), digits = 3)
  csv_dl(output, "dl_hcr", hcr_tab, "catch_advice")
}
