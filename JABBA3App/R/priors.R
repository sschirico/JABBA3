# Step 3: Priors

priors_ui <- function() {
  row <- function(name, tipx, src, val) tags$tr(tags$td(tags$strong(name), " ", tip(tipx)), tags$td(src), tags$td(val))
  tagList(
    about_box(
      p("Priors state what is believed about each parameter before the model sees the data. JABBA3 is Bayesian, so every estimate combines the data with these priors."),
      p("Where life history is available, the growth-rate, carrying-capacity, and process-error priors come from it, and cannot be edited unless the source is switched to Enter manually.
         Defaults are starting points, not recommendations: each value should be checked against what is known about the stock, ideally prepared in advance on the priors data sheet.
         After the run, Check the fit › Prior vs posterior shows how much the data changed each prior.")),
    fluidRow(box(width = 12, title = "Set the priors",
      tags$table(class = "settab",
        tags$thead(tags$tr(tags$th("Prior"), tags$th("Source"), tags$th("Median and uncertainty (log-scale SD)"))),
        tags$tbody(
          row("Growth rate, r",
              "Sets how fast the stock can grow when biomass is low. From life history: the age-structured calculation when fishery selectivity is entered in Setup; otherwise Leslie r / 2, which the JABBA3 guide calls a crude fallback that can be wrong by a factor of two.",
              selectInput("pr_r_src", NULL, c("From life history" = "lh", "Enter manually" = "manual"), width = "220px"),
              uiOutput("pr_r_val")),
          row("Carrying capacity, K",
              "Unfished biomass. K cannot be measured from biology alone, so JABBA3 scales it by the largest catch. From life history: the median comes from r, using a relationship fitted across 73 ICES stocks (jb3_kr). Default: 8 × maximum catch, one-sided (no penalty below about 5.7 × maximum catch).",
              selectInput("pr_K_src", NULL, c("From life history (via r)" = "lh", "Default: 8 × max catch" = "half8",
                                               "Two-sided, as in JABBA" = "jabba", "Enter manually" = "manual"), width = "220px"),
              uiOutput("pr_K_val")),
          row("Biomass at start, B1/K",
              "How depleted the stock was in the first year of catch data. The default of 0.9 assumes the series starts near the beginning of the fishery; if fishing was already heavy before the first year, a lower value is needed.",
              selectInput("pr_b_src", NULL, c("Default (near unfished)" = "default", "Enter as B/K" = "bk", "Enter as B/Bmsy" = "bbmsy"), width = "220px"),
              uiOutput("pr_b_val")),
          row("Process error",
              "Allowed year-to-year variation in biomass beyond catch and production. Not a life-history parameter: JABBA3 derives it from the harvest rate at MSY implied by the r prior and from recruitment variability (σR).",
              selectInput("pr_sdb_src", NULL, c("From life history (via r)" = "lh", "Enter manually" = "manual"), width = "220px"),
              uiOutput("pr_sdb_val"))
        ))
    )),
    fluidRow(box(width = 12, title = "Priors used in this run",
      uiOutput("pr_msg"),
      tableOutput("pr_table"),
      tags$h4("Status priors (optional)"),
      p(class = "note", "For independent information on status in a given year, such as a survey or expert judgement."),
      fluidRow(
        column(2, numericInput("st_year", "Year", NA)),
        column(3, selectInput("st_type", "Type", c("B/Bmsy" = "bbmsy", "B/K" = "bk", "F/Fmsy" = "ffmsy"))),
        column(2, numericInput("st_med", "Median", NA, min = 0)),
        column(2, numericInput("st_cv", "CV", 0.2, min = 0.01)),
        column(2, br(), actionButton("st_add", "Add prior"))),
      uiOutput("st_rm_ui")))
  )
}

priors_server <- function(input, output, session, rv, r) {

  ro <- function(txt) span(class = "fixedval", txt)
  two <- function(id1, v1, id2, v2) div(style = "display:flex; gap:8px;",
    div(style = "width:130px;", numericInput(id1, "Median", v1)), div(style = "width:130px;", numericInput(id2, "Log-scale SD", v2)))

  output$pr_r_val <- renderUI({
    if (identical(input$pr_r_src, "manual")) {
      lhv <- isolate(if (r$lhd_ok()) r_prior_lh(rv$lhd, r$shape(), r$BmsyK()) else c(NA, 0.5))
      return(two("pr_r_med", signif(lhv[1], 3), "pr_r_sd", signif(lhv[2], 3)))
    }
    if (!r$lhd_ok()) return(span(class = "src", "Calculate the life-history values in Setup first."))
    v <- r$r_prior()
    ro(sprintf("%s (log-scale SD %s)", fmt(v[1]), fmt(v[2], 2)))
  })

  output$pr_K_val <- renderUI({
    src <- input$pr_K_src %||% "lh"
    maxc <- tryCatch(max(r$jbdata()$catch, na.rm = TRUE), error = function(e) NA)
    if (src == "manual") return(tagList(two("pr_K_med", if (is.finite(maxc)) signif(8 * maxc, 3) else NA, "pr_K_sd", 1),
                                        span(class = "src", "Median in catch units.")))
    if (src == "half8") return(ro(if (is.finite(maxc)) paste0("8 × max catch = ", fmt(8 * maxc), " (CV 1)") else "8 × max catch (CV 1)"))
    if (src == "jabba") return(ro("Median 8 × max catch (CV 1)"))
    rp <- r$r_prior()
    if (anyNA(rp)) return(span(class = "src", "Needs the r prior."))
    k <- jb3_kr(r = rp[1])
    ro(sprintf("%s × max catch%s (log-scale SD %s)", fmt(k[["median"]]),
               if (is.finite(maxc)) paste0(" = ", fmt(k[["median"]] * maxc)) else "", fmt(k[["log.sd"]], 2)))
  })

  output$pr_b_val <- renderUI({
    src <- input$pr_b_src %||% "default"
    if (src == "default") return(ro("B1/K = 0.9 (log-scale SD 0.246)"))
    if (src == "bk") return(two("pr_b_med", 0.9, "pr_b_sd", 0.246))
    two("pr_b_med", 2, "pr_b_sd", 0.25)
  })

  output$pr_sdb_val <- renderUI({
    if (identical(input$pr_sdb_src, "manual")) return(two("pr_sdb_med", 0.1, "pr_sdb_sd", 0.3))
    tagList(ro("Calculated by JABBA3 from the r prior"),
            div(style = "width:200px;", numericInput("pr_sigR", "Recruitment variability, σR", 0.5, min = 0.05, step = 0.05)))
  })

  output$pr_msg <- renderUI({
    if (is.null(rv$long)) return(div(class = "infobox", "Load data in Setup first."))
    p <- tryCatch(r$priors(), error = function(e) e)
    if (inherits(p, "error")) div(class = "warnbox", paste("Priors not ready:", conditionMessage(p)))
  })

  output$pr_table <- renderTable({
    req(rv$long)
    pa <- r$prior_args()
    pr <- tryCatch(r$priors(), error = function(e) NULL)
    kv <- if (!is.null(pr$K)) paste(signif(unlist(pr$K)[1:2], 3), collapse = ", ") else "-"
    sd_txt <- if (!is.null(pr$sdb)) paste(signif(unlist(pr$sdb)[1:2], 3), collapse = ", ") else "-"
    src <- function(id, lab) lab[[input[[id]] %||% names(lab)[1]]]
    out <- data.frame(
      Parameter = c("r", "K", if (identical(input$pr_b_src, "bbmsy")) "B1/Bmsy" else "B1/K", "Process error"),
      `Median, log-scale SD` = c(paste(signif(pa$r, 3), collapse = ", "), kv,
                                 paste(signif(pa$bkinit %||% pa$bbmsyinit %||% c(0.9, 0.246), 3)[1:2], collapse = ", "), sd_txt),
      Source = c(src("pr_r_src", c(lh = "Life history", manual = "Entered manually")),
                 src("pr_K_src", c(lh = "Life history (via r)", half8 = "Default", jabba = "JABBA", manual = "Entered manually")),
                 src("pr_b_src", c(default = "Default", bk = "Entered manually", bbmsy = "Entered manually")),
                 src("pr_sdb_src", c(lh = "Life history (via r)", manual = "Entered manually"))),
      check.names = FALSE, stringsAsFactors = FALSE)
    if (!is.null(rv$status) && nrow(rv$status)) {
      lab <- c(bbmsy = "B/Bmsy", bk = "B/K", ffmsy = "F/Fmsy")
      out <- rbind(out, data.frame(Parameter = paste(lab[rv$status$type], "in", rv$status$year),
        `Median, log-scale SD` = paste0(rv$status$median, ", CV ", rv$status$cv),
        Source = "Status prior (added by user)", check.names = FALSE, stringsAsFactors = FALSE))
    }
    out
  })

  observeEvent(input$st_add, {
    y <- num_or_na(input$st_year); m <- num_or_na(input$st_med); cv <- num_or_na(input$st_cv)
    if (anyNA(c(y, m, cv)) || m <= 0 || cv <= 0) { showNotification("Enter a year, a median above 0, and a CV above 0.", type = "warning"); return() }
    if (!is.null(rv$long) && !(y %in% rv$long$year[rv$long$type == "Catch"])) {
      showNotification("The year must be within the catch years.", type = "warning"); return()
    }
    rv$status <- rbind(rv$status, data.frame(year = y, type = input$st_type, median = m, cv = cv, stringsAsFactors = FALSE))
  })

  output$st_rm_ui <- renderUI({
    req(!is.null(rv$status), nrow(rv$status) > 0)
    lab <- c(bbmsy = "B/Bmsy", bk = "B/K", ffmsy = "F/Fmsy")
    ch <- seq_len(nrow(rv$status)); names(ch) <- paste(lab[rv$status$type], "in", rv$status$year)
    fluidRow(column(4, selectInput("st_rm", "Remove a status prior", ch)), column(2, br(), actionButton("st_rm_go", "Remove")))
  })

  observeEvent(input$st_rm_go, {
    k <- as.integer(input$st_rm)
    if (!is.na(k) && !is.null(rv$status)) {
      s <- rv$status[-k, , drop = FALSE]
      rv$status <- if (nrow(s)) s else NULL
    }
  })
}
