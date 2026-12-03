# Step 7: Compare runs

compare_ui <- function() {
  tagList(
    about_box(
      p("Compare runs keeps each model run so results can be set side by side. Sensitivity runs, for example a different production shape or prior,
        show how much the conclusions depend on each choice. Runs can also be combined into an ensemble for use in Forecast.")),
    uiOutput("cmp_empty"),
    tabsetPanel(id = "compare_tabs",
      tabPanel("Saved runs",
        fluidRow(box(width = 12, title = "Saved runs",
          tableOutput("cmp_table"), dl_btn("dl_cmp"),
          p(class = "note", "Up to 6 runs are kept. Settings carry over between runs, so only the changed setting needs entering. The run currently shown cannot be removed."),
          fluidRow(column(4, uiOutput("cmp_remove_ui")), column(2, br(), actionButton("cmp_remove", "Remove run"))))),
        fluidRow(box(width = 12, title = "Compare selected runs",
          uiOutput("cmp_pick_ui"),
          plot_dl("cmp_trj", 420)))),
      tabPanel("Ensemble",
        fluidRow(box(width = 12, title = "Combine runs (ensemble)",
          p("An ensemble combines several runs into one result, so advice reflects uncertainty about model choices as well as about the data. Only converged runs are offered."),
          uiOutput("ens_pick_ui"),
          radioButtons("ens_w", "Weights", inline = TRUE,
            choices = c("Equal weights (default)" = "equal", "Score-based weights" = "score")),
          p(class = "note", "Score-based weights favour runs that pass the runs tests and residual checks, and, where they have been run for every selected run, the retrospective and hindcast checks."),
          actionButton("ens_run", "Combine selected runs", class = "btn-primary"),
          uiOutput("ens_out"))))
    )
  )
}

compare_server <- function(input, output, session, rv, r) {

  run_names <- reactive(vapply(rv$runs, function(x) x$name, character(1)))
  fits_list <- function(keep = NULL) {
    fl <- lapply(rv$runs, function(x) x$fit); names(fl) <- run_names()
    if (!is.null(keep)) fl <- fl[names(fl) %in% keep]
    fl
  }

  output$cmp_empty <- renderUI(step_empty(rv, "Run the model first. Each run is saved here."))

  cmp_df <- reactive({
    req(length(rv$runs) > 0)
    do.call(rbind, lapply(seq_along(rv$runs), function(i) {
      x <- rv$runs[[i]]; f <- x$fit
      b <- last_val(f, "B/Bmsy"); fm <- last_val(f, "F/Fmsy")
      data.frame(Run = paste0(x$name, if (i == rv$cur) " (shown)" else ""), `What changed` = x$changed,
                 Convergence = f$convergence$tier,
                 `Final-year B/Bmsy` = sprintf("%.2f (%.2f to %.2f)", b$est, b$lci, b$uci),
                 `Final-year F/Fmsy` = sprintf("%.2f (%.2f to %.2f)", fm$est, fm$lci, fm$uci),
                 MSY = fmt(f$refpts["MSY", "est"]), check.names = FALSE, stringsAsFactors = FALSE)
    }))
  })
  output$cmp_table <- renderTable(cmp_df())
  csv_dl(output, "dl_cmp", cmp_df, "saved_runs")

  output$cmp_remove_ui <- renderUI({
    nm <- run_names(); req(length(nm) > 1)
    selectInput("cmp_rm", "Remove a run", nm[-rv$cur])
  })
  observeEvent(input$cmp_remove, {
    k <- match(input$cmp_rm, run_names())
    if (is.na(k) || k == rv$cur) return()
    cur_name <- run_names()[rv$cur]
    runs <- rv$runs[-k]
    rv$runs <- runs
    rv$cur <- match(cur_name, vapply(runs, function(x) x$name, ""))
    rv$ens <- NULL
  })

  output$cmp_pick_ui <- renderUI({
    nm <- run_names(); req(length(nm) > 0)
    checkboxGroupInput("cmp_pick", "Runs to show", nm, selected = nm, inline = TRUE)
  })
  rplot("cmp_trj", {
    keep <- input$cmp_pick; validate(need(length(keep) > 0, "Choose at least one run."))
    jbplot_trj(fits_list(keep), type = c("B/Bmsy", "F/Fmsy"))
  })

  # ---- ensemble ----
  conv_names <- reactive(run_names()[vapply(rv$runs, function(x) x$fit$convergence$tier %in% c("ok", "warning"), logical(1))])

  output$ens_pick_ui <- renderUI({
    nm <- conv_names()
    if (length(nm) < 2) return(div(class = "infobox", "At least two converged runs are needed."))
    checkboxGroupInput("ens_pick", "Runs to combine", nm, selected = nm, inline = TRUE)
  })

  observeEvent(input$ens_run, {
    keep <- input$ens_pick
    if (length(keep) < 2) { showNotification("Choose at least two runs.", type = "warning"); return() }
    idx <- match(keep, run_names())
    fits <- fits_list(keep)
    rts <- lapply(rv$runs[idx], function(x) x$retro)
    hcs <- lapply(rv$runs[idx], function(x) x$hindcast)
    withProgress(message = "Combining runs.", value = 0.5, {
      res <- tryCatch({
        w <- jb3_weights(fits, hindcast = if (all(!vapply(hcs, is.null, TRUE))) hcs else NULL,
                         retro = if (all(!vapply(rts, is.null, TRUE))) rts else NULL, weight = input$ens_w)
        list(w = w, ens = jb3_ensemble(fits, weights = w$weight))
      }, error = function(e) e)
    })
    if (inherits(res, "error")) { showNotification(paste("The runs could not be combined:", conditionMessage(res)), type = "error", duration = 12); return() }
    rv$ens <- list(ens = res$ens, weights = res$w, runs = keep, type = input$ens_w)
  })

  output$ens_out <- renderUI({
    req(rv$ens)
    tagList(tags$h4("Weights"), tableOutput("ens_wtab"), plot_dl("ens_plot", 440),
            p(class = "note", "The ensemble is now offered as a base in Forecast."))
  })
  output$ens_wtab <- renderTable({ req(rv$ens); w <- rv$ens$weights
    data.frame(Run = w$run, Converged = w$converged, `Runs tests` = w$runs, RMSE = w$rmse, MASE = w$mase,
               `Mohn's rho` = w$mohn, Weight = round(w$weight, 3), check.names = FALSE) })
  rplot("ens_plot", { req(rv$ens); jbplot_ensemble(rv$ens$ens) })
}
