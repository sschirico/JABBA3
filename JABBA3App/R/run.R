# Run model, saved runs, run selector, status, checklist, start over.

run_server <- function(input, output, session, rv, r) {

  run_names <- reactive(vapply(rv$runs, function(x) x$name, character(1)))

  # ---- left panel ----
  output$save_mode_ui <- renderUI({
    req(length(rv$runs) > 0)
    radioButtons("save_mode", NULL, choices = c("Save as new run" = "new", "Replace last run" = "replace"))
  })

  output$checklist <- renderUI({
    item <- function(state, text) {
      mark <- switch(state, ok = "✓", todo = "✗", "○")
      col <- switch(state, ok = "#6fdca8", todo = "#f5a623", "#8aa4af")
      tags$div(style = "font-size:13px; margin:3px 0;",
               tags$span(style = paste0("color:", col, "; font-weight:700; margin-right:8px;"), mark), text)
    }
    rp <- r$r_prior()
    tagList(
      item(if (!is.null(rv$long)) "ok" else "todo", "Data loaded *"),
      item(if (r$lhd_ok()) "ok" else "todo", "Life history calculated *"),
      item(if (isTRUE(rv$explored)) "ok" else "opt", "Explore your data (optional)"),
      item(if (!anyNA(rp) && all(rp > 0)) "ok" else "todo", "Priors set *"),
      item(if (!anyNA(c(r$lag(), r$rho()))) "ok" else "todo", "Model settings chosen *"))
  })

  output$run_help <- renderText({
    rd <- r$ready()
    if (!rd$ok) return(paste0("To run: ", paste(rd$missing, collapse = "; "), "."))
    if (!length(rv$runs)) return("Model not run yet. A run takes a few seconds.")
    if (!identical(r$snap(), rv$runs[[length(rv$runs)]]$snap)) return("Out of date: settings changed since the last run.")
    "Model up to date."
  })

  output$saved_line <- renderText(paste0("Saved runs: ", length(rv$runs), " of 6."))

  # ---- top of the page ----
  output$run_selector <- renderUI({
    nm <- run_names()
    req(length(nm) > 0)
    div(style = "display:flex; align-items:center; gap:8px;",
        tags$strong("Showing:"),
        div(style = "width:220px; margin-bottom:-15px;",
            selectInput("cur_run", NULL, choices = nm, selected = nm[isolate(rv$cur)])))
  })

  observeEvent(input$cur_run, {
    k <- match(input$cur_run, run_names())
    if (!is.na(k)) rv$cur <- k
  })

  output$status_pill <- renderUI({
    conv <- if (length(rv$runs) && rv$cur > 0) rv$runs[[rv$cur]]$fit$convergence$tier else NULL
    txt <- if (is.null(rv$long)) "No data loaded"
      else if (!length(rv$runs)) "Model not run yet"
      else if (!identical(r$snap(), rv$runs[[length(rv$runs)]]$snap)) "Model out of date"
      else if (rv$cur < length(rv$runs)) "Viewing an earlier run"
      else "Model up to date"
    warn <- identical(txt, "Model out of date") || (!is.null(conv) && conv != "ok")
    tagList(
      if (!is.null(conv)) tags$span(style = paste0("padding:4px 12px; border-radius:12px; font-size:13px; font-weight:600; ",
        if (conv == "ok") "background:#dff0e5; color:#1c5a33;" else "background:#fff4e0; color:#7a4b00; border:1px solid #f5a623;"),
        paste("Convergence:", conv)),
      tags$span(style = paste0("padding:4px 12px; border-radius:12px; font-size:13px; font-weight:600; border:1px solid ",
        if (warn) "#f5a623; background:#fff4e0; color:#7a4b00;" else "#9cc3dc; background:#eef6fb; color:#1f5f87;"), txt))
  })

  # ---- Run model ----
  observeEvent(input$run, {
    rd <- r$ready()
    if (!rd$ok) { showNotification(paste0("To run: ", paste(rd$missing, collapse = "; "), "."), type = "warning"); return() }
    replace <- identical(input$save_mode, "replace") && length(rv$runs) > 0
    if (!replace && length(rv$runs) >= 6) {
      showNotification("Six runs are saved. Remove a run in Compare runs, or choose Replace last run.", type = "warning"); return()
    }
    runs <- rv$runs
    typed <- trimws(input$run_name %||% "")
    if (replace) {
      idx <- length(runs)
      name <- if (nzchar(typed)) unique_name(typed, vapply(runs[-idx], function(x) x$name, "")) else runs[[idx]]$name
      prev <- if (idx > 1) runs[[idx - 1]]$snap else NULL
    } else {
      idx <- length(runs) + 1
      name <- unique_name(if (nzchar(typed)) typed else paste("Run", idx), vapply(runs, function(x) x$name, ""))
      prev <- if (length(runs)) runs[[length(runs)]]$snap else NULL
    }

    wf <- input$mo_wf %||% "none"
    amat <- if (r$lhd_ok()) rv$lhd$amat else NULL
    if (wf != "none" && is.null(amat)) {
      showNotification("The Tier 1 and Tier 2 workflows need the age at maturity: calculate the life-history values in Setup.", type = "warning"); return()
    }
    nd <- num_or_na(input$mo_ndraws %||% 1000); if (!is.finite(nd)) nd <- 1000

    fit <- NULL
    withProgress(message = "Fitting the model.", value = 0.5, {
      fit <- tryCatch({
        d <- r$jbdata(); pr <- r$priors(); mo <- r$model()
        if (wf == "none") jabba3(d, pr, mo, ndraws = nd, run = name)
        else jabba3(d, pr, mo, ndraws = nd, run = name, workflow = wf, amat = amat)
      }, error = function(e) e)
    })
    if (inherits(fit, "error")) {
      showNotification(paste("The model could not be fitted:", conditionMessage(fit)), type = "error", duration = 15)
      return()
    }
    snap <- r$snap()
    runs[[idx]] <- list(name = name, fit = fit, snap = snap, changed = diff_text(prev, snap), retro = NULL, hindcast = NULL)
    rv$runs <- runs
    rv$cur <- idx
    rv$ens <- NULL
    updateTextInput(session, "run_name", value = "")
    updateRadioButtons(session, "save_mode", selected = "new")
    if (fit$convergence$tier != "ok")
      showNotification(paste0("The run finished, but convergence is '", fit$convergence$tier, "'. See Check the fit › Convergence."), type = "warning", duration = 12)
    updateTabItems(session, "step", "results")
  })

  # ---- Start over ----
  observeEvent(input$start_over, {
    showModal(modalDialog(title = "Start over?",
      "This removes the data, life history, saved runs, and all results.",
      footer = tagList(modalButton("Cancel"), actionButton("start_over_ok", "Start over", class = "btn-danger"))))
  })
  observeEvent(input$start_over_ok, {
    removeModal()
    session$reload()
  })
}
