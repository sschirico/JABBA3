# Step 2: Explore data

explore_ui <- function() {
  tagList(
    about_box(
      p("Explore data shows the catch and index series before any model is fitted, so problems can be found early.
        Where there are several overlapping indices, it checks whether they tell the same story and can combine them into a joint index.
        This step does not change the model unless the joint index is ticked.")),
    tabsetPanel(id = "explore_tabs",
      tabPanel("Catch and indices",
        fluidRow(box(width = 12, title = "Catch and indices", plot_dl("ex_data", 420))),
        fluidRow(box(width = 12, title = "Indices scaled to their mean", plot_dl("ex_indices", 360),
          p(class = "note", "Each index relative to its own mean, with 95% intervals from the standard errors."))),
        fluidRow(box(width = 12, title = "What to look for",
          tableOutput("ex_checks")))),
      tabPanel("Index agreement",
        uiOutput("ex_agree_msg"),
        fluidRow(box(width = 12, title = "Common trend across indices",
          p("Fits one shared trend to all indices (the JARA method built into JABBA3), and shows how each index compares with it."),
          fluidRow(
            column(4, selectInput("tr_type", "Index type", c("Relative (index of abundance)" = "relative", "Census (absolute estimates)" = "census"))),
            column(4, selectInput("tr_state", "Trend model", c("Random walk (default)" = "rw", "Independent year effects" = "iid")))),
          actionButton("tr_run", "Estimate common trend", class = "btn-primary"),
          uiOutput("tr_out")))),
      tabPanel("Joint index",
        fluidRow(box(width = 12, title = "Joint index (optional)",
          p("A joint index combines several indices into one series with its own standard errors. It can replace the separate indices in the model fit, which helps when indices conflict."),
          uiOutput("ji_out"),
          checkboxInput("use_joint", "Use the joint index instead of the separate indices in the model fit", FALSE),
          p(class = "note", "Ticking this changes the data the model uses; the Setup data stay as loaded."))))
    )
  )
}

explore_server <- function(input, output, session, rv, r) {

  observeEvent(input$step, { if (identical(input$step, "explore")) rv$explored <- TRUE })

  rplot("ex_data", { require_data(rv); jbplot_data(r$jbdata()) })
  rplot("ex_indices", { require_data(rv); jbplot_indices(r$jbdata()) })

  output$ex_checks <- renderTable(data.frame(
    What = c("Contrast", "Index overlap", "Standard errors", "Catch"),
    `Warning sign` = c("Indices flat while catch changes, or the reverse",
                       "Indices disagree where they overlap",
                       "Very small values (below 0.05)",
                       "Gaps, or early catch that has been reconstructed"),
    `What it means` = c("Growth rate (r) and carrying capacity (K) are hard to separate; a tighter r prior or a status prior may help",
                        "Consider running each index separately, or a joint index (next tabs)",
                        "Check where the standard errors came from",
                        "Catch error is on by default; a later start year is an option"),
    check.names = FALSE))

  n_index <- reactive({ req(rv$long); length(unique(rv$long$series[rv$long$type == "Index"])) })

  # Do at least two indices overlap in time?
  overlap <- reactive({
    req(rv$long)
    idx <- rv$long[rv$long$type == "Index", ]
    tab <- table(idx$year)
    any(tab >= 2)
  })

  output$ex_agree_msg <- renderUI({
    if (is.null(rv$long)) return(div(class = "infobox", "Load data in Setup first."))
    if (n_index() < 2) return(div(class = "infobox", "The data have one index, so there is nothing to compare."))
    if (!overlap()) return(div(class = "infobox", "The indices do not overlap in time, so their agreement cannot be checked. A common trend can still be estimated."))
  })

  observeEvent(input$tr_run, {
    req(rv$long)
    p <- long_to_jb3(rv$long)
    withProgress(message = "Estimating the common trend.", value = 0.5, {
      tr <- tryCatch(jb3_trend(p$cpue, p$se, type = input$tr_type, state = input$tr_state, run = "common trend"),
                     error = function(e) e)
    })
    if (inherits(tr, "error")) { showNotification(paste("The trend could not be estimated:", conditionMessage(tr)), type = "error", duration = 12); return() }
    rv$trend <- tr
    rv$joint <- tryCatch(jb3_jointindex(tr), error = function(e) NULL)
  })

  output$tr_out <- renderUI({
    req(rv$trend)
    tagList(
      if (n_index() >= 2 && overlap()) tagList(tags$h4("Correlation between indices"), plot_dl("ex_indexcor", 340)),
      tags$h4("Common trend with each index"), plot_dl("ex_trend", 380),
      if (n_index() >= 2) tagList(
        tags$h4("Catchability of each index relative to the first"), plot_dl("ex_q", 320), tableOutput("ex_qtable"),
        p(class = "note", "A shift in relative catchability often points to a change in vessels, gear, or fishing method.")))
  })

  rplot("ex_indexcor", { req(rv$trend); jbplot_indexcor(rv$trend) })
  rplot("ex_trend", { req(rv$trend); jbplot_trend(rv$trend) })
  rplot("ex_q", { req(rv$trend); jbplot_q(rv$trend) })
  output$ex_qtable <- renderTable({ req(rv$trend); jb3_qtable(rv$trend, digits = 3) })

  output$ji_out <- renderUI({
    if (is.null(rv$long)) return(div(class = "infobox", "Load data in Setup first."))
    if (is.null(rv$trend)) return(div(class = "infobox", "Estimate the common trend in the Index agreement tab first."))
    if (is.null(rv$joint)) return(div(class = "warnbox", "The joint index could not be built from this trend."))
    tagList(plot_dl("ex_joint", 360), dl_btn("dl_joint"))
  })

  rplot("ex_joint", { req(rv$trend); jbplot_jointindex(rv$trend) })
  csv_dl(output, "dl_joint", function() rv$joint, "joint_index")

  # A new trend or new data switches the joint index off until ticked again
  observeEvent(rv$joint, { if (is.null(rv$joint)) updateCheckboxInput(session, "use_joint", value = FALSE) }, ignoreNULL = FALSE)
}
