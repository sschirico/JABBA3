# Small helper functions used across the app.

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

num_or_na <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  if (length(v) == 0) NA_real_ else v[1]
}

# ---- data ------------------------------------------------------------------

# Example data: Atlantic bigeye tuna (ICCAT), shipped with JABBA3, as a long table
# with one record per row: year, type (Catch or Index), series, value, se.
example_long <- function() {
  e <- new.env()
  utils::data("iccat", package = "JABBA3", envir = e)
  bet <- e$iccat$bet
  wide_to_long(bet$catch, bet$cpue, bet$se)
}

# JABBA-style data frames (catch, cpue, se) -> long table
wide_to_long <- function(catch, cpue, se = NULL) {
  out <- list()
  for (nm in names(catch)[-1]) {
    v <- catch[[nm]]
    ok <- is.finite(v)
    out[[length(out) + 1]] <- data.frame(year = catch$year[ok], type = "Catch",
      series = if (ncol(catch) == 2) "Total catch" else nm, value = v[ok], se = NA_real_,
      stringsAsFactors = FALSE)
  }
  inames <- names(cpue)[-1]
  for (j in seq_along(inames)) {
    v <- cpue[[inames[j]]]
    s <- if (!is.null(se) && ncol(se) >= j + 1) se[[j + 1]][match(cpue$year, se$year)] else rep(NA_real_, length(v))
    ok <- is.finite(v)
    out[[length(out) + 1]] <- data.frame(year = cpue$year[ok], type = "Index", series = inames[j],
      value = v[ok], se = s[ok], stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

# Read an uploaded data csv and return list(ok, df, msg).
# The file needs: year, type (Catch or Index), series, value, and optionally se.
read_upload <- function(path) {
  df <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE),
                 error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0)
    return(list(ok = FALSE, msg = "The file could not be read as a csv table."))
  names(df) <- tolower(trimws(names(df)))
  pick <- function(cands) { hit <- intersect(cands, names(df)); if (length(hit)) hit[1] else NA }
  cy <- pick(c("year", "yr"))
  ct <- pick(c("type", "data_type", "datatype"))
  cs <- pick(c("series", "name", "fleet", "index", "gear"))
  cv <- pick(c("value", "obs", "observation", "data"))
  ce <- pick(c("se", "log.se", "log_se", "cv"))
  miss <- c(year = cy, type = ct, series = cs, value = cv)
  if (anyNA(miss))
    return(list(ok = FALSE, msg = paste0("Column not found: ", paste(names(miss)[is.na(miss)], collapse = ", "),
      ". The file needs the columns year, type, series, value, and se (se may be blank).")))
  out <- data.frame(year = suppressWarnings(as.numeric(df[[cy]])),
                    type = tools::toTitleCase(tolower(trimws(as.character(df[[ct]])))),
                    series = trimws(as.character(df[[cs]])),
                    value = suppressWarnings(as.numeric(df[[cv]])),
                    se = if (is.na(ce)) NA_real_ else suppressWarnings(as.numeric(df[[ce]])),
                    stringsAsFactors = FALSE)
  if (anyNA(out$year))
    return(list(ok = FALSE, msg = "Some years are blank or not numbers."))
  if (!all(out$type %in% c("Catch", "Index")))
    return(list(ok = FALSE, msg = "The type column must say Catch or Index in every row."))
  out <- out[is.finite(out$value), ]
  if (!any(out$type == "Catch"))
    return(list(ok = FALSE, msg = "The file has no catch rows (type = Catch)."))
  if (!any(out$type == "Index"))
    return(list(ok = FALSE, msg = "The file has no index rows (type = Index). This version of the app needs at least one abundance index."))
  if (any(out$value[out$type == "Catch"] < 0) || any(out$value[out$type == "Index"] <= 0))
    return(list(ok = FALSE, msg = "Catch cannot be negative, and index values must be above zero."))
  if (anyDuplicated(out[, c("year", "type", "series")]))
    return(list(ok = FALSE, msg = "Some series have more than one row for the same year."))
  list(ok = TRUE, df = out)
}

# Long table -> one column per series (year first), as JABBA3 expects
long_pivot <- function(df, col = "value") {
  yrs <- sort(unique(df$year))
  ser <- unique(df$series)
  out <- data.frame(year = yrs)
  for (s in ser) {
    d <- df[df$series == s, ]
    out[[s]] <- d[[col]][match(yrs, d$year)]
  }
  out
}

# Long table -> list(catch, cpue, se) data frames for jb3_data()
long_to_jb3 <- function(df) {
  cdf <- df[df$type == "Catch", ]
  idf <- df[df$type == "Index", ]
  catch <- long_pivot(cdf)
  cpue <- long_pivot(idf)
  se <- if (any(is.finite(idf$se))) long_pivot(idf, "se") else NULL
  list(catch = catch, cpue = cpue, se = se)
}

preview_text <- function(df) {
  cs <- unique(df$series[df$type == "Catch"])
  is <- unique(df$series[df$type == "Index"])
  yc <- range(df$year[df$type == "Catch"])
  idx <- vapply(is, function(s) { y <- range(df$year[df$type == "Index" & df$series == s]); paste0(s, " (", y[1], " to ", y[2], ")") }, "")
  has_se <- any(is.finite(df$se[df$type == "Index"]))
  paste0(length(cs), " catch series (", yc[1], " to ", yc[2], ") | ", length(is), " ind", if (length(is) == 1) "ex" else "ices",
         ": ", paste(idx, collapse = ", "), " | ", if (has_se) "standard errors supplied" else "no standard errors supplied")
}

# ---- life history -----------------------------------------------------------

lh_ids <- c(linf = "lh_linf", k = "lh_k", t0 = "lh_t0", M = "lh_M", L50 = "lh_L50", L95 = "lh_L95",
            a = "lh_a", b = "lh_b", s = "lh_h", amax = "lh_amax", SL50 = "lh_SL50", SL95 = "lh_SL95")

# Approximate bigeye biology from the JABBA3 user guide (Selex chapter); illustrative only
example_lh <- function() {
  Lb <- function(a) 217.3 * (1 - exp(-0.18 * (a + 0.709)))
  c(linf = 217.3, k = 0.18, t0 = -0.709, M = 0.35, L50 = round((Lb(2) + Lb(3)) / 2, 1), L95 = round(Lb(3), 1),
    a = 2.396e-5, b = 2.9774, s = 0.8, amax = 15, SL50 = NA, SL95 = NA)
}

# Read an uploaded life-history csv: either two columns (parameter, value) or one row with a column per parameter.
read_lh_upload <- function(path) {
  df <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0) return(list(ok = FALSE, msg = "The file could not be read as a csv table."))
  alias <- list(linf = c("linf", "l_inf", "loo", "linfinity"), k = c("k", "vbk", "vb_k"), t0 = c("t0", "to"),
                M = c("m", "natural_mortality", "natmort"), L50 = c("l50", "lmat", "l_50"), L95 = c("l95", "l_95"),
                a = c("a", "lwa", "lw_a"), b = c("b", "lwb", "lw_b"), s = c("h", "s", "steepness"),
                amax = c("amax", "tmax", "max_age", "maxage"), SL50 = c("sl50", "s50", "sel50"), SL95 = c("sl95", "s95", "sel95"))
  low <- tolower(trimws(names(df)))
  if (any(low %in% c("parameter", "param", "name")) && any(low %in% c("value", "estimate", "val"))) {
    pc <- names(df)[match(TRUE, low %in% c("parameter", "param", "name"))]
    vc <- names(df)[match(TRUE, low %in% c("value", "estimate", "val"))]
    keys <- tolower(trimws(as.character(df[[pc]]))); vals <- suppressWarnings(as.numeric(df[[vc]]))
  } else {
    keys <- low; vals <- suppressWarnings(as.numeric(unlist(df[1, ])))
  }
  out <- vapply(alias, function(al) { i <- match(TRUE, keys %in% al); if (is.na(i)) NA_real_ else vals[i] }, numeric(1))
  if (all(is.na(out))) return(list(ok = FALSE, msg = "No life-history parameters were recognised in the file."))
  list(ok = TRUE, lh = out)
}

# Plain checks on the life-history values (they never block a run)
lh_warnings <- function(lh) {
  w <- character(0)
  req <- c("linf", "k", "M", "L50", "a", "b")
  if (anyNA(lh[req]) || any(lh[req] <= 0, na.rm = TRUE))
    w <- c(w, "Linf, k, M, L50, a, and b must be positive numbers.")
  if (!anyNA(lh[c("linf", "L50")]) && lh[["L50"]] >= lh[["linf"]]) w <- c(w, "L50 should be below Linf.")
  if (!anyNA(lh[c("L50", "L95")]) && lh[["L95"]] <= lh[["L50"]]) w <- c(w, "L95 should be above L50.")
  if (!is.na(lh[["b"]]) && (lh[["b"]] < 2 || lh[["b"]] > 4)) w <- c(w, "b (weight-length) is usually about 2 to 4. Check the value and its units.")
  if (!is.na(lh[["s"]]) && (lh[["s"]] <= 0.2 || lh[["s"]] >= 1)) w <- c(w, "Steepness must be between 0.2 and 1.")
  if (xor(is.na(lh[["SL50"]]), is.na(lh[["SL95"]]))) w <- c(w, "Enter both SL50 and SL95, or neither.")
  if (!anyNA(lh[c("SL50", "SL95")]) && lh[["SL95"]] <= lh[["SL50"]]) w <- c(w, "SL95 should be above SL50.")
  w
}

# Age at 50% maturity from L50 and the growth curve (formula in the guide's thornback ray case study)
age_at_maturity <- function(lh) {
  t0 <- if (is.na(lh[["t0"]])) -0.5 else lh[["t0"]]
  t0 - log(1 - lh[["L50"]] / lh[["linf"]]) / lh[["k"]]
}

# Values derived from life history (run by the Calculate button in Setup).
# Returns list(lh, leslie, amat, lag, gt, rho, asem, err)
derive_lh <- function(lh) {
  base <- lh[c("linf", "k", "t0", "M", "L50", "L95", "a", "b", "s", "amax")]
  base <- base[!is.na(base)]
  les <- tryCatch(jb3_leslie(base), error = function(e) e)
  if (inherits(les, "error")) return(list(err = paste("Life-history calculation failed:", conditionMessage(les))))
  amat <- age_at_maturity(lh)
  out <- list(lh = lh, leslie = les, amat = amat, lag = max(0, round(amat)), gt = les[["gt"]],
              rho = jb3_rho_gt(les[["gt"]]), asem = NULL, asem_err = NULL)
  if (!anyNA(lh[c("SL50", "SL95")])) {
    # Age-structured productivity prior (the guide's preferred method). M.cv and h.sd as in the package example.
    a <- tryCatch(jb3_asem_prior(base, c(SL50 = lh[["SL50"]], SL95 = lh[["SL95"]]), state = "EB",
                                 M.cv = 0.3, h.sd = 0.064, nsim = 200),
                  error = function(e) e)
    if (inherits(a, "error")) out$asem_err <- conditionMessage(a) else out$asem <- a
  }
  out
}

# r prior (median, log-scale SD) from life history for a given production shape
r_prior_lh <- function(lhd, shape, BmsyK) {
  if (!is.null(lhd$asem)) {
    a <- lhd$asem
    lsd <- a$r[["log.sd"]]
    if (!is.finite(lsd) || lsd <= 0) lsd <- 0.5
    if (shape == "pella" && isTRUE(abs(BmsyK - a$BmsyK) < 1e-6)) return(c(unname(a$r[["median"]]), lsd))
    H <- stats::median(a$draws$Hmsy)
    return(c(jb3_fmsy2r(H, BmsyK = BmsyK, shape = shape), lsd))
  }
  c(jb3_fmsy2r(lhd$leslie[["r"]] / 2, BmsyK = BmsyK, shape = shape), 0.5)
}

# ---- small UI pieces -------------------------------------------------------

# (i) button: click to show the explanation
tip <- function(...) {
  tags$details(class = "tip", tags$summary(title = "More information", `aria-label` = "More information", "i"), div(...))
}

# Small value box
mini_box <- function(label, value, sub = NULL) {
  div(class = "minibox", div(class = "lab", label), div(class = "val", value), if (!is.null(sub)) div(class = "sub", sub))
}

fmt <- function(x, d = 3) if (is.null(x) || !is.finite(x)) "-" else format(signif(x, d), big.mark = " ")

# Message shown by outputs that need data or a run
require_data <- function(rv) validate(need(!is.null(rv$long), "Load data in Setup first."))

step_empty <- function(rv, run_text = "Run the model first, using the Run model button in the left panel.") {
  if (is.null(rv$long)) div(class = "infobox", "Load data in Setup first.")
  else if (!length(rv$runs)) div(class = "infobox", run_text)
}

# A data frame as an HTML table (for outputs built inside renderUI)
df_html <- function(d, digits = 3) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  for (j in seq_along(d)) if (is.numeric(d[[j]])) d[[j]] <- format(round(d[[j]], digits), big.mark = " ", trim = TRUE)
  tags$div(style = "overflow-x:auto;", tags$table(class = "table table-condensed",
    tags$thead(tags$tr(lapply(names(d), tags$th))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(lapply(d[i, ], function(v) tags$td(as.character(v))))))))
}

# Show any table-like output (data frame, or a list of data frames) in the page
show_tables <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) return(df_html(x))
  if (is.list(x)) {
    parts <- Filter(is.data.frame, x)
    if (length(parts)) {
      nms <- names(parts); if (is.null(nms)) nms <- paste("Table", seq_along(parts))
      return(tagList(lapply(seq_along(parts), function(i) tagList(tags$h5(nms[i]), df_html(parts[[i]])))))
    }
  }
  tags$pre(paste(utils::capture.output(print(x)), collapse = "\n"))
}

# ---- runs ------------------------------------------------------------------

unique_name <- function(name, others) {
  if (!(name %in% others)) return(name)
  k <- 2
  while (paste0(name, " (", k, ")") %in% others) k <- k + 1
  paste0(name, " (", k, ")")
}

# Which settings differ between two snapshots (shown in "What changed")
diff_text <- function(prev, now) {
  if (is.null(prev)) return("First run")
  lab <- c(data = "Data", joint = "Joint index", lh = "Life-history values", r = "r prior", K = "K prior",
           b1 = "Starting biomass prior", sdb = "Process error prior", status = "Status priors",
           start = "Starting point", shape = "Shape", BmsyK = "Bmsy/K", lag = "Lag", rho = "Persistence",
           cerr = "Catch error", obs = "Index error form", ndraws = "Draws", adv = "Advanced options")
  out <- character(0)
  for (k in names(lab)) if (!identical(prev[[k]], now[[k]])) out <- c(out, lab[[k]])
  if (length(out)) paste("Changed:", paste(out, collapse = ", ")) else "No settings changed"
}

# Final-year value of a quantity from a fit
last_val <- function(fit, q) {
  ts <- fit$ts
  d <- ts[ts$quant == q, ]
  d[d$year == max(d$year), , drop = FALSE]
}

# ---- CSV and PNG downloads ---------------------------------------------------

dl_btn <- function(id, label = "Download CSV") downloadButton(id, label, class = "btn-sm")

run_tag <- function(rv) {
  if (length(rv$runs) && rv$cur > 0) gsub("[^A-Za-z0-9]+", "_", rv$runs[[rv$cur]]$name) else "norun"
}

csv_dl <- function(output, id, data_fn, stem) {
  output[[id]] <- downloadHandler(
    filename = function() {
      st <- if (is.function(stem)) stem() else stem
      paste0("JABBA3_", st, "_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      d <- tryCatch(data_fn(), error = function(e) NULL)
      if (is.null(d) || NROW(d) == 0) d <- data.frame(Note = "No data available for this output.")
      utils::write.csv(as.data.frame(d), file, row.names = FALSE)
    })
}

# plot_dl() goes in the UI in place of plotOutput(): the plot plus a Download PNG button.
# rplot() goes in the server in place of output$id <- renderPlot(): it draws the plot
# and also makes the PNG file (300 dpi) named JABBA3_<item>_<run>_<date>.png.
.plot_h <- new.env()

plot_dl <- function(id, height = 340) {
  assign(id, if (is.numeric(height)) height else 480, envir = .plot_h)
  tagList(
    plotOutput(id, height = height),
    div(style = "text-align:right; margin-top:2px;",
        downloadButton(paste0("dlp_", id), "Download PNG", class = "btn-sm")))
}

rplot <- function(id, expr, ...) {
  q <- substitute(expr)
  env <- parent.frame()
  session <- shiny::getDefaultReactiveDomain()
  session$output[[paste0("dlp_", id)]] <- shiny::downloadHandler(
    filename = function() {
      rv <- get0("rv", envir = env)
      tag <- if (is.null(rv)) "norun" else run_tag(rv)
      paste0("JABBA3_", id, "_", tag, "_", format(Sys.Date(), "%Y%m%d"), ".png")
    },
    content = function(file) {
      h_px <- get0(id, envir = .plot_h, ifnotfound = 400)
      grDevices::png(file, width = 9, height = min(14, max(3, 9 * h_px / 720)), units = "in", res = 300)
      on.exit(grDevices::dev.off(), add = TRUE)
      ok <- tryCatch({
        v <- withVisible(eval(q, env))
        if (v$visible) print(v$value)
        TRUE
      }, error = function(e) FALSE)
      if (!ok) { graphics::plot.new(); graphics::text(0.5, 0.5, "No plot available. Run the step first.") }
    })
  session$output[[id]] <- shiny::renderPlot({
    v <- withVisible(eval(q, env))
    if (v$visible) print(v$value)
  }, ...)
  invisible(NULL)
}

# ---- shared reactive objects ----------------------------------------------

make_reactives <- function(input, rv) {
  r <- list()

  # Life-history values typed in Setup
  r$lh <- reactive(vapply(lh_ids, function(id) num_or_na(input[[id]]), numeric(1)))

  # Are the derived values up to date with the typed values?
  r$lhd_ok <- reactive(!is.null(rv$lhd) && is.null(rv$lhd$err) && identical(unname(rv$lhd$lh), unname(r$lh())))

  # Data object for the model (jb3_data), using the joint index if ticked in Explore data
  r$jbdata <- reactive({
    req(rv$long)
    p <- long_to_jb3(rv$long)
    if (isTRUE(input$use_joint) && !is.null(rv$joint)) {
      j <- rv$joint[is.finite(rv$joint$index), ]
      p$cpue <- data.frame(year = j$year, Joint = j$index)
      p$se <- data.frame(year = j$year, Joint = j$log.se)
    }
    nm <- trimws(input$stock_name %||% "")
    jb3_data(p$catch, p$cpue, p$se, stock = if (nzchar(nm)) nm else "stock")
  })

  # ---- model settings ----
  r$shape <- reactive(input$mo_shape %||% "pella")

  r$BmsyK <- reactive({
    s <- r$shape()
    if (s == "schaefer") return(0.5)
    if (s == "fox") return(exp(-1))
    src <- input$mo_bk_src %||% "lh"
    if (src == "manual") return(num_or_na(input$mo_bk))
    if (src == "lh" && r$lhd_ok() && !is.null(rv$lhd$asem)) return(rv$lhd$asem$BmsyK)
    0.4
  })

  r$lag <- reactive({
    if (identical(input$mo_start, "std")) return(0)
    if (identical(input$mo_lag_src, "manual")) return(num_or_na(input$mo_lag))
    if (r$lhd_ok()) rv$lhd$lag else NA_real_
  })

  r$rho <- reactive({
    if (identical(input$mo_start, "std")) return(0)
    if (identical(input$mo_rho_src, "manual")) return(num_or_na(input$mo_rho))
    if (r$lhd_ok()) rv$lhd$rho else NA_real_
  })

  # Group numbers typed as "1, 1, 2" (one per index); NULL when blank
  parse_groups <- function(txt) {
    txt <- trimws(txt %||% "")
    if (!nzchar(txt)) return(NULL)
    v <- suppressWarnings(as.integer(strsplit(txt, "[,; ]+")[[1]]))
    if (anyNA(v)) NULL else v
  }

  r$model_args <- reactive({
    list(shape = r$shape(), BmsyK = r$BmsyK(), lag = r$lag(), rho = r$rho(),
         catch.error = !identical(input$mo_cerr, "off"), sdc = num_or_na(input$mo_sdc %||% 0.1),
         obs.error = input$mo_obs %||% "additive",
         rw = isTRUE(input$mo_rw), sdb.form = if (isTRUE(input$mo_dyn)) "dyn" else "const",
         sets.q = parse_groups(input$mo_setsq), sets.var = parse_groups(input$mo_setsvar))
  })

  r$model <- reactive({
    a <- r$model_args()
    a <- a[!vapply(a, is.null, logical(1))]
    do.call(jb3_model, a)
  })

  # ---- priors ----
  r$r_prior <- reactive({
    if (identical(input$pr_r_src, "manual")) return(c(num_or_na(input$pr_r_med), num_or_na(input$pr_r_sd)))
    if (!r$lhd_ok()) return(c(NA_real_, NA_real_))
    r_prior_lh(rv$lhd, r$shape(), r$BmsyK())
  })

  r$prior_args <- reactive({
    a <- list(r = r$r_prior())
    ksrc <- input$pr_K_src %||% "lh"
    a$K <- switch(ksrc, lh = "half+r", half8 = "half8", jabba = "jabba",
                  manual = c(num_or_na(input$pr_K_med), num_or_na(input$pr_K_sd)))
    bsrc <- input$pr_b_src %||% "default"
    if (bsrc == "bk") a$bkinit <- c(num_or_na(input$pr_b_med), num_or_na(input$pr_b_sd), 1)
    if (bsrc == "bbmsy") a$bbmsyinit <- c(num_or_na(input$pr_b_med), num_or_na(input$pr_b_sd))
    a$sigR <- num_or_na(input$pr_sigR %||% 0.5)
    if (identical(input$pr_sdb_src, "manual")) a$sdb <- c(num_or_na(input$pr_sdb_med), num_or_na(input$pr_sdb_sd), 1)
    if (isTRUE(input$mo_estm)) a$m <- c(NA, 0.3, 1)
    if (!is.null(rv$status) && nrow(rv$status))
      a$status <- do.call(rbind, lapply(seq_len(nrow(rv$status)), function(i) {
        s <- rv$status[i, ]
        jb3_bprior(s$median, cv = s$cv, year = s$year, type = s$type)
      }))
    a
  })

  r$priors <- reactive({
    d <- r$jbdata()
    do.call(jb3_priors, c(list(data = d), r$prior_args()))
  })

  # ---- everything that needs a re-run if it changes ----
  r$snap <- reactive({
    pa <- r$prior_args()
    list(data = rv$file_name, joint = isTRUE(input$use_joint), lh = unname(r$lh()),
         r = pa$r, K = pa$K, b1 = c(input$pr_b_src, pa$bkinit, pa$bbmsyinit), sdb = c(pa$sdb, pa$sigR),
         status = rv$status, start = input$mo_start, shape = r$shape(), BmsyK = r$BmsyK(),
         lag = r$lag(), rho = r$rho(), cerr = c(input$mo_cerr, input$mo_sdc), obs = input$mo_obs,
         ndraws = input$mo_ndraws,
         adv = list(input$mo_wf, input$mo_estm, input$mo_rw, input$mo_dyn, input$mo_setsq, input$mo_setsvar))
  })

  # Can the model be run? (and what is missing)
  r$ready <- reactive({
    miss <- character(0)
    if (is.null(rv$long)) miss <- c(miss, "load data")
    needs_lh <- !identical(input$pr_r_src, "manual") || identical(input$pr_K_src %||% "lh", "lh") ||
      (!identical(input$mo_start, "std") && (!identical(input$mo_lag_src, "manual") || !identical(input$mo_rho_src, "manual")))
    if (needs_lh && !r$lhd_ok()) miss <- c(miss, "calculate the life-history values in Setup (or enter the values manually)")
    rp <- r$r_prior()
    if (!needs_lh || r$lhd_ok()) {
      if (anyNA(rp) || any(rp <= 0)) miss <- c(miss, "set the r prior")
      if (anyNA(c(r$lag(), r$rho()))) miss <- c(miss, "set the lag and persistence")
      if (!is.finite(r$BmsyK()) || r$BmsyK() <= 0 || r$BmsyK() >= 1) miss <- c(miss, "set Bmsy/K between 0 and 1")
    }
    list(ok = length(miss) == 0, missing = miss)
  })

  r$fit <- reactive({
    req(length(rv$runs) > 0, rv$cur > 0)
    rv$runs[[rv$cur]]$fit
  })

  r
}
