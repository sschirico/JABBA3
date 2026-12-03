# Step 5: Model results

results_ui <- function() {
  tagList(
    about_box(
      p("Model results show what the fitted model says about the stock: biomass and fishing pressure relative to the levels that give maximum sustainable yield (MSY),
        and how well the model fits each index. Check the fit (step 6) before relying on these results.
        Estimates are the most likely values (posterior mode) with 95% intervals.")),
    uiOutput("res_empty"),
    tabsetPanel(id = "results_tabs",
      tabPanel("Stock status",
        fluidRow(box(width = 12, title = "Stock status in the final year", uiOutput("res_status"))),
        fluidRow(
          box(width = 6, title = "B/Bmsy and F/Fmsy over time", plot_dl("res_trj", 420)),
          box(width = 6, title = "Kobe plot", plot_dl("res_kobe", 420),
              p(class = "note", "Green: not overfished and no overfishing. Red: overfished and overfishing."))),
        fluidRow(box(width = 12, title = "One-page summary",
          p("Catch, biomass, fishing mortality, fits, and the Kobe plot on one page, for reports."),
          downloadButton("dl_summary", "Download one-page summary (PNG)", class = "btn-sm")))),
      tabPanel("Fit and production",
        fluidRow(box(width = 12, title = "Model fit to each index", plot_dl("res_fits", 420),
          p(class = "note", "Points: data. Line and band: model prediction. Residual tests are in Check the fit."))),
        fluidRow(
          box(width = 6, title = "Surplus production curve with the stock path", plot_dl("res_spphase", 360)),
          box(width = 6, title = "Process deviations over time", plot_dl("res_procdev", 360)))),
      tabPanel("Tables",
        fluidRow(box(width = 12, title = "Parameters and reference points", tableOutput("res_partable"), dl_btn("dl_partable"))),
        fluidRow(box(width = 12, title = "Time series", tableOutput("res_tstable"), dl_btn("dl_tstable"))))
    )
  )
}

results_server <- function(input, output, session, rv, r) {

  output$res_empty <- renderUI(step_empty(rv))

  output$res_status <- renderUI({
    fit <- r$fit()
    b <- last_val(fit, "B/Bmsy"); f <- last_val(fit, "F/Fmsy")
    ci <- function(d) if (nrow(d) && is.finite(d$lci)) paste0("95% interval ", fmt(d$lci, 2), " to ", fmt(d$uci, 2)) else NULL
    msy <- fit$refpts["MSY", ]
    quad <- if (!nrow(b) || !nrow(f)) "-" else if (b$est < 1 && f$est > 1) "Overfished, overfishing" else
      if (b$est < 1) "Overfished" else if (f$est > 1) "Overfishing" else "Not overfished, no overfishing"
    tagList(
      mini_box("B/Bmsy", fmt(b$est, 2), ci(b)),
      mini_box("F/Fmsy", fmt(f$est, 2), ci(f)),
      mini_box(paste0("MSY (", input$catch_units %||% "catch units", ")"), fmt(msy$est), if (is.finite(msy$lci)) paste0("95% interval ", fmt(msy$lci), " to ", fmt(msy$uci))),
      mini_box("Kobe quadrant", quad, paste("Year", max(fit$years))))
  })

  rplot("res_trj", jbplot_trj(r$fit(), type = c("B/Bmsy", "F/Fmsy")))
  rplot("res_kobe", jbplot_kobe(r$fit()))
  rplot("res_fits", jbplot_fits(r$fit()))
  rplot("res_spphase", jbplot_spphase(r$fit()))
  rplot("res_procdev", jbplot_procdev(r$fit()))

  output$dl_summary <- downloadHandler(
    filename = function() paste0("JABBA3_summary_", run_tag(rv), "_", format(Sys.Date(), "%Y%m%d"), ".png"),
    content = function(file) {
      grDevices::png(file, width = 11, height = 8.5, units = "in", res = 300)
      on.exit(grDevices::dev.off(), add = TRUE)
      ok <- tryCatch({ print(jabbaplot3(r$fit())); TRUE }, error = function(e) FALSE)
      if (!ok) { graphics::plot.new(); graphics::text(0.5, 0.5, "No summary available. Run the model first.") }
    })

  partable <- reactive(jb3_partable(r$fit()))
  tstable <- reactive(jb3_tstable(r$fit()))
  output$res_partable <- renderTable(partable(), digits = 4)
  output$res_tstable <- renderTable(tstable(), digits = 3)
  csv_dl(output, "dl_partable", partable, function() paste0("parameters_", run_tag(rv)))
  csv_dl(output, "dl_tstable", tstable, function() paste0("timeseries_", run_tag(rv)))
}
