
library(shiny)

# One trusted, read-only fit per R process. No client-provided paths.
bundled_fit <- readRDS(file.path("results", "fit.rds"))
stopifnot(identical(bundled_fit$model, "fiscal"))

for (file in c("model", "data", "estimate", "forecast", "fiscal")) {
  source(file.path("R", paste0(file, ".R")), local = TRUE)
}

size_labels <- c(spending = "Innovation to real government consumption",
  monetary = "Innovation to the OPR rule", foreign_activity = "Innovation to US real activity level",
  foreign_policy = "Innovation to the US policy rate", premium = "Innovation to the external risk premium",
  tech = "Productivity innovation", demand = "Private demand innovation",
  markup = "Domestic inflation innovation", foreign_prices = "US inflation innovation",
  investment = "Investment demand wedge", employment = "Employment adjustment wedge",
  public_capex = "Real Federal development spending policy wedge", transfers = "Real subsidies/social assistance policy wedge",
  fiscal_tax = "Direct-tax collections policy wedge")
rate_shocks <- c("monetary", "foreign_policy", "premium")
shock_units <- setNames(rep("log points", length(size_labels)), names(size_labels))
shock_units[rate_shocks] <- "basis points, annualised"
shock_units[c("markup", "foreign_prices")] <- "quarterly log points"

shock_size <- function(key, size) {
  if (key %in% rate_shocks) size / 400 else size
}
editable <- c(sigma = "Intertemporal substitution (fixed in estimation)", eta = "Home/import substitution elasticity (fixed)",
  eta_x = "Export price elasticity (fixed)", kappa = "Phillips curve slope", rho_i = "OPR persistence",
  phi_pi = "OPR response to CPI inflation", phi_y = "OPR response to activity",
  rho_g = "Government consumption persistence", debt_g = "Spending feedback to fiscal index",
  debt_tax = "Tax feedback in fiscal index", alpha = "Effective import-price exposure",
  premium = "Risk premium response to net foreign assets", capital_share = "Capital share (fixed)",
  depreciation = "Quarterly capital depreciation (fixed)", investment_cost = "Investment adjustment cost (fixed)",
  rho_investment = "Investment-wedge persistence (fixed)", rho_employment = "Employment adjustment persistence (fixed)",
  employment_elasticity = "Employment response to labour input (fixed)", capex_investment_fraction = "Marginal DE-to-GFCF fraction (fixed assumption)",
  transfer_mpc = "Fiscal income-to-demand bridge (fixed assumption)")

chart_panel <- function(id, height = "350px") {
  div(class = "chart-card",
      div(class = "chart-export",
          tags$button(type = "button", class = "btn btn-default btn-sm", onclick = "copyDSGEChart(this)", "Copy chart"),
          downloadButton(paste0("png_", id), "Download PNG", class = "btn-sm"),
          tags$span(class = "chart-copy-status", role = "status", `aria-live` = "polite")),
      plotOutput(id, height = height))
}

ui <- fluidPage(
  tags$head(tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$script(src = "chart-copy.js"),
    tags$style(HTML("
      body { color:#172e37; background:#f5f8f7; font-size:15px; font-family:system-ui,sans-serif; }
      .container-fluid { max-width:1320px; margin:auto; padding:24px; }
      .mast { padding:24px 28px; background:#133c45; color:white; margin-bottom:18px; border-radius:9px; }
      .mast h1 { margin:0; font-size:31px; font-weight:650; }
      .mast p { margin:7px 0 0; color:#d9ebe6; }
      .well { background:#fff; border:1px solid #dce5e0; box-shadow:none; border-radius:8px; }
      .nav-tabs { margin-bottom:16px; }
      .nav-tabs a { color:#1b5b5c; font-weight:600; }
      .btn-primary { background:#186a62; border-color:#186a62; }
      .notice { padding:10px 13px; border-left:3px solid #789e93; background:#eaf2ee; margin-bottom:12px; }
      .shiny-output-error { color:#8e3422; }
      .shiny-plot-output img { max-width:100%; }
      .table { background:#fff; }
      .chart-card { background:white; margin-bottom:14px; border:1px solid #e0e8e4; border-radius:6px; }
      .chart-export { padding:8px 10px 0; display:flex; flex-wrap:wrap; align-items:center; gap:7px; }
      .chart-copy-status { font-size:12px; color:#425459; }
    "))),
  div(class = "mast", h1("Malaysia DSGE · Version 2"),
      p("Investment, observed employment and linked Federal fiscal accounts")),
  sidebarLayout(
    sidebarPanel(width = 3,
      selectInput("model", "Model", choices = c("Version 2 fiscal model" = "fiscal"), selected = "fiscal"),
      div(class = "notice", "Research demo using a fixed public-data snapshot and pre-estimated posterior. Not an official MOF forecast."),
      actionButton("load_fit", "Reload fitted model"),
      hr(),
      div(class = "notice", role = "status", textOutput("data_status")),
      textOutput("fit_status")
    ),
    mainPanel(width = 9,
      tabsetPanel(
        tabPanel("Forecast",
          div(class = "notice", "Forecasts use the selected model’s posterior and the data through the estimation end quarter."),
          fluidRow(
            column(5, selectInput("variable", "Series in detail", choices = setNames(names(forecast_labels),
              forecast_labels), selected = "gdp_yoy")),
            column(3, numericInput("horizon", "Quarters ahead", 8, min = 1, max = 20)),
            column(4, selectInput("interval", "Predictive interval", c("80%" = "80", "95%" = "95")))),
          actionButton("run_forecast", "Run forecast", class = "btn-primary"),
          downloadButton("forecast_csv", "Forecast CSV"),
          h4("Results dashboard"),
          selectInput("dashboard_variables", "Variables to display", multiple = TRUE,
            choices = setNames(names(forecast_labels), forecast_labels), selected = forecast_defaults),
          actionButton("reset_dashboard", "Show eight main variables"),
          div(class = "notice", "Choose any available series. Consumption, investment and employment growth use observed data. Model deviations are distinct from published levels. Detailed cash accounts are on the Fiscal accounts tab. Each chart shows its units."),
          uiOutput("forecast_dashboard"),
          h4("Detailed series"),
          chart_panel("forecast_plot"), tableOutput("forecast_table")
        ),
        tabPanel("Scenarios",
          div(class = "notice", "Apply up to two unexpected innovations in separate scenarios and compare them with a common baseline."),
          fluidRow(
            column(4, selectInput("shock", "Shock", choices = setNames(names(shock_labels), shock_labels))),
            column(5, uiOutput("scenario_size_ui")),
            column(3, numericInput("shock_quarter", "Impact quarter", 1, min = 1, max = 20))),
          checkboxInput("hold_opr", "Compare normal OPR response with OPR following baseline", value = FALSE),
          conditionalPanel("input.hold_opr",
            div(class = "notice", "Scenario A uses the normal policy rule. Scenario B applies the same shock and keeps its additional OPR effect at zero from the impact quarter to the end of the horizon. This rate path is anticipated from the impact quarter; the normal rule resumes afterwards.")),
          conditionalPanel("!input.hold_opr", checkboxInput("compare_scenarios", "Add scenario B", value = FALSE)),
          conditionalPanel("input.compare_scenarios && !input.hold_opr",
            fluidRow(
              column(4, selectInput("shock_b", "Scenario B shock", choices = setNames(names(shock_labels), shock_labels),
                                    selected = "monetary")),
              column(5, uiOutput("scenario_size_b_ui")),
              column(3, numericInput("shock_quarter_b", "Scenario B impact quarter", 1, min = 1, max = 20)))),
          fluidRow(
            column(6, selectInput("scenario_variable", "Series",
              choices = setNames(names(forecast_labels), forecast_labels), selected = "output")),
            column(6, selectInput("scenario_view", "View",
              c("Baseline and scenarios" = "paths", "Each scenario minus baseline" = "difference",
                "Scenario B minus scenario A" = "paired")))),
          textAreaInput("scenario_note", "Scenario note (optional)", width = "100%", rows = 2),
          actionButton("run_scenario", "Run scenario", class = "btn-primary"),
          downloadButton("scenario_csv", "Scenario CSV"),
          conditionalPanel("input.hold_opr", downloadButton("policy_offsets_csv", "Policy offsets CSV")),
          div(role = "status", textOutput("scenario_status")),
          uiOutput("applied_scenario"),
          h4("Scenario results dashboard"),
          selectInput("scenario_variables", "Scenario variables to display", multiple = TRUE,
            choices = setNames(names(forecast_labels), forecast_labels), selected = forecast_defaults),
          actionButton("reset_scenario_dashboard", "Show eight main variables"),
          uiOutput("scenario_dashboard"),
          h4("Detailed series"),
          chart_panel("scenario_plot"), tableOutput("scenario_table")
        ),
        tabPanel("Fiscal accounts",
          div(class = "notice", "Federal Government cash accounts linked to the structural macro model. These are central-path accounting projections, not separately estimated tax/spending equations or fiscal credible intervals."),
          selectInput("fiscal_source", "Macro paths", c("Baseline forecast" = "forecast", "Last scenario comparison" = "scenario")),
          numericInput("fiscal_rollover", "Quarterly refinancing pass-through fraction (assumption)", .05, min = 0, max = 1, step = .01),
          actionButton("run_fiscal", "Project fiscal accounts", class = "btn-primary"),
          downloadButton("fiscal_csv", "Fiscal accounts CSV"),
          uiOutput("fiscal_selectors"), textOutput("fiscal_status"),
          h4("Detailed accounts"), tableOutput("fiscal_table"),
          selectInput("fiscal_account", "Chart account", c("Overall balance"="overall_balance", "Revenue"="revenue_total", "Operating expenditure"="operating_total", "Gross development expenditure"="development_gross", "Debt service"="oe_debt_service", "Debt outstanding"="debt_closing")),
          chart_panel("fiscal_plot"),
          h4("Published-account reconciliation (RM million)"), tableOutput("fiscal_audit"),
          downloadButton("fiscal_history_csv", "Historical accounts CSV")),
        tabPanel("Parameters and IRFs",
          div(class = "notice", "Edit parameters to test local sensitivity. Values in this tab apply to impulse responses."),
          uiOutput("parameter_fields"),
          actionButton("use_posterior", "Use posterior medians"),
          actionButton("reset_parameters", "Reset starting values"),
          fluidRow(
            column(4, selectInput("irf_shock", "Shock", choices = setNames(names(shock_labels), shock_labels))),
            column(4, uiOutput("irf_size_ui")),
            column(4, selectInput("irf_variable", "Response",
              choices = setNames(setdiff(names(forecast_labels), grep("_yoy$", names(forecast_labels), value = TRUE)),
                                 forecast_labels[setdiff(names(forecast_labels), grep("_yoy$", names(forecast_labels), value = TRUE))]),
              selected = "output"))),
          actionButton("run_irf", "Calculate response", class = "btn-primary"),
          downloadButton("irf_csv", "Response CSV"),
          chart_panel("irf_plot", "330px"),
          textOutput("irf_status")
        ),
        tabPanel("Validation",
          h4("Data coverage in the selected estimation window"),
          tableOutput("coverage"),
          div(class = "notice", "For a holdout test, estimate through an earlier quarter first. The backtest keeps the posterior and data transformations fixed at that cutoff."),
          actionButton("run_backtest", "Run forecast backtest"),
          downloadButton("backtest_csv", "Backtest CSV"),
          tableOutput("scores"),
          h4("Recorded forecast validation"),
          textOutput("saved_validation_note"),
          tableOutput("saved_validation_scores"),
          h4("Estimation diagnostics"),
          textOutput("diagnostic_message"),
          tableOutput("diagnostics"),
          h4("Posterior parameter summary"),
          tableOutput("parameters")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  data <- reactiveVal(NULL)
  data_status <- reactiveVal("Load a snapshot or download the published series.")
  fit_error <- reactiveVal(NULL)
  fits <- reactiveVal(list())
  fiscal_run <- reactiveVal(NULL)
  fiscal_error <- reactiveVal(NULL)
  forecasts <- reactiveVal(NULL)
  scenario_run <- reactiveVal(NULL)
  scenario_error <- reactiveVal(NULL)
  backtest <- reactiveVal(NULL)
  irf <- reactiveVal(NULL)
  irf_status <- reactiveVal("Starting values are illustrative until a posterior is fitted.")
  lab_parameters <- reactiveVal(default_parameters())
  active_fit <- reactive(fits()[[input$model]])

  report_error <- function(e) showNotification(conditionMessage(e), type = "error", duration = NULL)
  clear_scenario <- function() {
    scenario_run(NULL)
    scenario_error(NULL)
  }
  output$data_status <- renderText(data_status())
  output$coverage <- renderTable({
    window <- req(active_fit())$training$raw
    counts <- observable_counts(window)
    labels <- c(forecast_labels, foreign_gdp = "US real GDP growth",
                foreign_cpi = "US CPI inflation", foreign_rate = "US policy rate")
    data.frame(Series = unname(labels[names(counts)]), Available = unname(counts),
               Missing = nrow(window) - unname(counts))
  }, digits = 0)

  load_bundled_fit <- function() {
    fit_error(NULL)
    tryCatch({
      fit <- bundled_fit
      if (!identical(fit$training$calibration_version, "2026-12-version2-capital-employment-fiscal")) {
        stop("This fit uses an older model specification. Estimate it again with the current version.")
      }
      if (!fit$model %in% names(model_labels) || !all(names(default_parameters()) %in% colnames(fit$draws))) {
        stop("The fitted model file has unexpected parameters.")
      }
      if (!identical(colnames(fit$training$y), observables) ||
          is.null(fit$training$counts[["pc_growth"]]) || fit$training$counts[["pc_growth"]] < 16L) {
        stop("Load a Version 2 fit from this package.")
      }
      fiscal_run(NULL)
      data(fit$training$raw)
      set_lab(apply(fit$draws, 2, median))
      irf_status("Parameter controls use medians from the loaded posterior.")
      current <- fits()
      current[[fit$model]] <- fit
      fits(current)
      forecasts(NULL)
      clear_scenario()
      backtest(NULL)
      updateSelectInput(session, "model", selected = fit$model)
      data_status(paste("Loaded fitted model through", quarter_label(max(fit$training$raw$date))))
    }, error = function(e) fit_error(conditionMessage(e)))
  }
  observeEvent(TRUE, load_bundled_fit(), once = TRUE)
  observeEvent(input$load_fit, load_bundled_fit(), ignoreInit = TRUE)
  output$fit_status <- renderText({
    if (!is.null(fit_error())) return(paste("Estimation failed.", fit_error()))
    fit <- active_fit()
    if (is.null(fit)) return("Selected model has no fitted posterior.")
    paste("Fitted through", quarter_label(max(fit$training$raw$date)), "·",
          if (fit$acceptable) "chain checks passed" else "provisional · chain checks need review")
  })
  output$diagnostic_message <- renderText({
    fit <- active_fit()
    if (is.null(fit)) return("Estimate the selected model to see chain diagnostics.")
    paste("Joint proposal acceptance by chain:", paste(sprintf("%.0f%%", 100 * fit$acceptance), collapse = ", "),
      "· screen: rank-normalised split R-hat < 1.01 and bulk and tail ESS ≥ 400 per estimated parameter.",
      if (identical(fit$training$seasonal_method, "none")) "Headline CPI uses published changes without a fixed seasonal adjustment." else if (!fit$training$has_cpi_season) "CPI seasonality could not be estimated for all four quarters." else "")
  })
  output$diagnostics <- renderTable({
    fit <- req(active_fit())
    data.frame(Parameter = rownames(fit$diagnostics), "R-hat" = fit$diagnostics[, "rhat"],
      "Bulk ESS" = round(fit$diagnostics[, "ess"]),
      "Tail ESS" = round(fit$diagnostics[, "ess_tail"]), check.names = FALSE)
  }, digits = 3)
  output$parameters <- renderTable({
    fit <- req(active_fit())
    d <- fit$parameters
    d$source <- ifelse(is.na(d$rhat), "Fixed", "Estimated")
    d$source[d$parameter %in% c("share_g", "share_i")] <- "DOSM nominal accounts"
    d$source[d$parameter %in% c("share_de", "share_transfers", "share_directtax")] <- "Federal accounts / nominal GDP, training window"
    d[, c("parameter", "5%", "50%", "95%", "source")]
  }, digits = 4)

  observeEvent(input$model, {
    fit_error(NULL)
    forecasts(NULL)
    clear_scenario()
    backtest(NULL)
    irf(NULL)
  }, ignoreInit = TRUE)

  observeEvent(input$run_forecast, {
    fit <- active_fit()
    if (is.null(fit)) return(showNotification("Estimate the selected model first.", type = "warning"))
    tryCatch({
      result <- withProgress(message = "Simulating posterior forecasts", value = .3,
                             posterior_forecast(fit, as.integer(input$horizon)))
      forecasts(result)
    }, error = report_error)
  })
  size_field <- function(id, key) {
    value <- if (key %in% rate_shocks) 25 else 1
    numericInput(id, paste0(size_labels[[key]], " (", shock_units[[key]], ")"), value)
  }
  output$scenario_size_ui <- renderUI(size_field("scenario_size", req(input$shock)))
  output$scenario_size_b_ui <- renderUI(size_field("scenario_size_b", req(input$shock_b)))
  output$irf_size_ui <- renderUI(size_field("irf_size", req(input$irf_shock)))

  scenario_inputs <- reactive({
    shocks <- list("Scenario A" = list(shock = input$shock, size = input$scenario_size,
                                      quarter = input$shock_quarter))
    if (isTRUE(input$hold_opr)) {
      shocks[["Scenario B"]] <- shocks[["Scenario A"]]
    } else if (isTRUE(input$compare_scenarios)) {
      shocks[["Scenario B"]] <- list(shock = input$shock_b, size = input$scenario_size_b,
                                     quarter = input$shock_quarter_b)
    }
    list(horizon = input$horizon, shocks = shocks, hold_opr = isTRUE(input$hold_opr), note = trimws(c(input$scenario_note, "")[1]))
  })

  observeEvent(input$run_scenario, {
    scenario_error(NULL)
    fit <- active_fit()
    if (is.null(fit)) return(scenario_error("Estimate the selected model first."))
    tryCatch({
      inputs <- scenario_inputs()
      if (inputs$hold_opr && identical(inputs$shocks[["Scenario A"]]$shock, "monetary")) {
        stop("Choose a non-monetary shock for this comparison. Holding OPR at baseline would offset an OPR shock itself.")
      }
      h <- inputs$horizon
      if (length(h) != 1L || !is.finite(h) || !h %in% seq_len(20L)) {
        stop("Set Quarters ahead on the Forecast tab to a whole number from 1 to 20.")
      }
      settings <- do.call(rbind, lapply(names(inputs$shocks), function(scenario) {
        x <- inputs$shocks[[scenario]]
        if (length(x$shock) != 1L || !x$shock %in% names(shock_labels)) {
          stop(paste("Select a shock for", scenario))
        }
        if (length(x$size) != 1L || !is.finite(x$size) || x$size == 0) {
          stop(paste("Enter a nonzero shock size for", scenario))
        }
        if (length(x$quarter) != 1L || !x$quarter %in% seq_len(h)) {
          stop(paste("Set the impact quarter within the forecast horizon for", scenario))
        }
        data.frame(scenario = scenario, shock = x$shock, size = x$size, quarter = x$quarter)
      }))
      settings$policy <- ifelse(inputs$hold_opr & settings$scenario == "Scenario B", "OPR follows baseline", "Normal OPR response")
      settings$unit <- unname(shock_units[settings$shock])
      settings$date <- forecast_dates(max(fit$training$raw$date), h)[settings$quarter]
      alternative <- setNames(lapply(seq_len(nrow(settings)), function(j) {
        x <- settings[j, ]
        scenario_matrix(h, x$shock, shock_size(x$shock, x$size), x$quarter)
      }), settings$scenario)
      result <- withProgress(message = "Simulating paired scenario paths", value = .3,
                             posterior_forecast(fit, h, alternative = alternative,
                               hold_opr = if (inputs$hold_opr) "Scenario B" else character()))
      for (j in seq_len(nrow(settings))) {
        result[[paste0("policy_", j)]] <- settings$policy[j]
        result[[paste0("shock_", j)]] <- settings$shock[j]
        result[[paste0("size_", j)]] <- settings$size[j]
        result[[paste0("impact_quarter_", j)]] <- settings$quarter[j]
        result[[paste0("shock_unit_", j)]] <- settings$unit[j]
        result[[paste0("impact_date_", j)]] <- settings$date[j]
      }
      result$scenario_note <- inputs$note
      scenario_run(list(inputs = inputs, settings = settings, results = result, policy_offsets = attr(result, "policy_offsets")))
    }, error = function(e) scenario_error(conditionMessage(e)))
  })

  observeEvent(scenario_run(), {
    label <- if (is.null(scenario_run())) "Run scenario" else "Refresh scenario"
    updateActionButton(session, "run_scenario", label = label)
  }, ignoreNULL = FALSE)

  output$scenario_status <- renderText({
    error <- scenario_error()
    if (!is.null(error)) return(error)
    run <- scenario_run()
    if (is.null(run)) return("")
    if (!identical(scenario_inputs(), run$inputs)) {
      return("Inputs have changed. Click Refresh scenario to apply them.")
    }
    ""
  })
  output$applied_scenario <- renderUI({
    run <- req(scenario_run())
    div(
      h4("Applied shocks"),
      div(class = "table-responsive", tableOutput("applied_shocks")),
      if (nzchar(run$inputs$note)) tags$p(style = "white-space: pre-wrap", run$inputs$note)
    )
  })
  output$applied_shocks <- renderTable({
    settings <- req(scenario_run())$settings
    data.frame(Scenario = settings$scenario, Policy = settings$policy, Shock = unname(shock_labels[settings$shock]),
               Size = paste(format(settings$size, trim = TRUE, digits = 15), settings$unit),
               "Impact quarter" = paste0(quarter_label(settings$date), " (quarter ", settings$quarter, ")"),
               check.names = FALSE)
  })

  draw_forecast <- function(rows, key, show_history = FALSE) {
    fit <- req(active_fit())
    rows <- rows[rows$variable == key, ]
    validate(need(nrow(rows) && any(is.finite(rows$median)), "This series is unavailable for the current model or forecast origin."))
    level <- input$interval
    low <- paste0("lo", level)
    high <- paste0("hi", level)
    limits <- c(rows[[low]], rows[[high]])
    d <- tail(fit$training$raw, 12)
    history <- historical_path(fit$training$raw, key)
    history <- tail(history, nrow(d))
    if (show_history) limits <- c(limits, history)
    dates <- if (show_history && any(is.finite(history))) c(d$date, rows$date) else rows$date
    par(mar = c(4.4, 4.3, 2.5, 1))
    difference <- all(grepl(" minus ", rows$path, fixed = TRUE))
    if (difference) limits <- c(limits, 0)
    plot(range(dates), range(limits, finite = TRUE), type = "n", xlab = "", ylab = "",
         main = forecast_labels[[key]], xaxs = "i")
    grid(col = "#e5ebe7")
    if (show_history && any(is.finite(history))) {
      lines(d$date, history, col = "#425459", lwd = 2)
      abline(v = max(d$date), lty = 3, col = "#8b9c9e")
    }
    keys <- unique(rows$path)
    colors <- c("Baseline" = "#186a62", "Scenario A" = "#ad4e24", "Scenario B" = "#4f62a0",
                "Scenario A minus baseline" = "#ad4e24", "Scenario B minus baseline" = "#4f62a0",
                "Scenario B minus Scenario A" = "#4f62a0")
    if (difference) abline(h = 0, lty = 3, col = "#8b9c9e")
    for (key in keys) {
      p <- rows[rows$path == key & is.finite(rows$median), ]
      polygon(c(p$date, rev(p$date)), c(p[[low]], rev(p[[high]])),
              border = NA, col = adjustcolor(colors[key], alpha.f = .16))
      lines(p$date, p$median, col = colors[key], lwd = 2)
      points(p$date, p$median, col = colors[key], pch = 16, cex = .55)
    }
    labels <- keys
    run <- scenario_run()
    if (!is.null(run) && isTRUE(run$inputs$hold_opr)) {
      policy_labels <- c("Baseline" = "Baseline", "Scenario A" = "A: normal OPR", "Scenario B" = "B: baseline OPR",
        "Scenario A minus baseline" = "A minus baseline: normal OPR", "Scenario B minus baseline" = "B minus baseline: held OPR",
        "Scenario B minus Scenario A" = "B minus A: held vs normal OPR")
      labels <- unname(policy_labels[keys])
    }
    legend("topleft", labels, col = colors[keys], lty = 1, lwd = 2, bty = "n", cex = .85)
  }

  format_path <- function(rows) {
    rows$date <- quarter_label(rows$date)
    rows[, c("date", "path", paste0("lo", input$interval), "median", paste0("hi", input$interval))]
  }
  observeEvent(active_fit()$model, {
    fit <- req(active_fit())
    available <- names(forecast_labels)
    if (fit$model == "soe") available <- setdiff(available, "debt")
    selected <- input$dashboard_variables
    if (is.null(selected)) selected <- forecast_defaults
    updateSelectInput(session, "dashboard_variables", choices = setNames(available, forecast_labels[available]),
      selected = forecast_dashboard_keys(selected, fit$model))
    scenario_selected <- input$scenario_variables
    if (is.null(scenario_selected)) scenario_selected <- forecast_defaults
    updateSelectInput(session, "scenario_variables", choices = setNames(available, forecast_labels[available]),
      selected = forecast_dashboard_keys(scenario_selected, fit$model))
    scenario_detail <- input$scenario_variable
    if (is.null(scenario_detail) || !scenario_detail %in% available) scenario_detail <- "output"
    updateSelectInput(session, "scenario_variable", choices = setNames(available, forecast_labels[available]), selected = scenario_detail)
    detail <- input$variable
    if (is.null(detail) || !detail %in% available) detail <- "gdp_yoy"
    updateSelectInput(session, "variable", choices = setNames(available, forecast_labels[available]), selected = detail)
  })
  observeEvent(input$reset_dashboard, {
    model <- if (is.null(active_fit())) input$model else active_fit()$model
    updateSelectInput(session, "dashboard_variables", selected = forecast_dashboard_keys(model = model))
  })
  dashboard_keys <- reactive({
    fit <- req(active_fit())
    selected <- input$dashboard_variables
    if (is.null(selected)) selected <- character()
    forecast_dashboard_keys(selected, fit$model)
  })
  output$forecast_dashboard <- renderUI({
    req(forecasts())
    keys <- dashboard_keys()
    validate(need(length(keys) > 0, "Select at least one variable to display."))
    tagList(lapply(split(keys, ceiling(seq_along(keys) / 2)), function(pair) {
      fluidRow(lapply(pair, function(key) column(6, chart_panel(paste0("dashboard_", key), "280px"))))
    }))
  })
  lapply(names(forecast_labels), function(key) {
    output[[paste0("dashboard_", key)]] <- renderPlot({
      req(key %in% dashboard_keys())
      draw_forecast(req(forecasts()), key, TRUE)
    })
  })

  output$forecast_plot <- renderPlot(draw_forecast(req(forecasts()), input$variable, TRUE))
  output$forecast_table <- renderTable({
    rows <- req(forecasts())
    format_path(rows[rows$variable == input$variable, ])
  }, digits = 2)
  scenario_rows <- reactive({
    rows <- req(scenario_run())$results
    keep <- switch(input$scenario_view,
      paths = rows$path %in% c("Baseline", "Scenario A", "Scenario B"),
      difference = endsWith(rows$path, "minus baseline"),
      paired = rows$path == "Scenario B minus Scenario A")
    validate(need(any(keep), "Run the comparison with scenario B enabled."))
    rows[keep, ]
  })
  observeEvent(input$reset_scenario_dashboard, {
    fit <- req(active_fit())
    updateSelectInput(session, "scenario_variables", selected = forecast_dashboard_keys(model = fit$model))
  })
  scenario_dashboard_keys <- reactive({
    fit <- req(active_fit())
    forecast_dashboard_keys(input$scenario_variables, fit$model)
  })
  output$scenario_dashboard <- renderUI({
    req(scenario_run())
    keys <- scenario_dashboard_keys()
    validate(need(length(keys) > 0, "Select at least one variable to display."))
    tagList(lapply(split(keys, ceiling(seq_along(keys) / 2)), function(pair) {
      fluidRow(lapply(pair, function(key) column(6, chart_panel(paste0("scenario_dashboard_", key), "280px"))))
    }))
  })
  lapply(names(forecast_labels), function(key) {
    output[[paste0("scenario_dashboard_", key)]] <- renderPlot({
      req(key %in% scenario_dashboard_keys())
      draw_forecast(scenario_rows(), key)
    })
  })
  output$scenario_plot <- renderPlot(draw_forecast(scenario_rows(), input$scenario_variable))
  output$scenario_table <- renderTable({
    rows <- scenario_rows()
    format_path(rows[rows$variable == input$scenario_variable, ])
  }, digits = 2)

  output$parameter_fields <- renderUI({
    p <- lab_parameters()
    fluidRow(lapply(names(editable), function(key) {
      column(4, numericInput(paste0("parameter_", key), editable[[key]], p[[key]], step = .01))
    }))
  })
  set_lab <- function(p) {
    lab_parameters(p)
    for (key in names(editable)) updateNumericInput(session, paste0("parameter_", key), value = p[[key]])
  }
  observeEvent(input$reset_parameters, set_lab(default_parameters()))
  observeEvent(input$use_posterior, {
    fit <- active_fit()
    if (is.null(fit)) return(showNotification("Estimate the selected model first.", type = "warning"))
    set_lab(apply(fit$draws, 2, median))
  })
  observeEvent(input$run_irf, {
    tryCatch({
      p <- lab_parameters()
      for (key in names(editable)) p[[key]] <- input[[paste0("parameter_", key)]]
      if (p[["rho_i"]] < 0 || p[["rho_i"]] >= 1 || p[["rho_g"]] < 0 || p[["rho_g"]] >= 1 ||
          any(p[c("sigma", "eta", "eta_x", "investment_cost", "employment_elasticity")] <= 0) ||
          any(p[c("capital_share", "depreciation")] <= 0 | p[c("capital_share", "depreciation")] >= 1) ||
          any(p[c("rho_investment", "rho_employment")] < 0 | p[c("rho_investment", "rho_employment")] >= 1) || p[["kappa"]] <= 0 || p[["premium"]] <= 0 || any(p[c("debt_g", "debt_tax")] < 0)) {
        stop("Enter admissible persistence, slope and fiscal feedback values.")
      }
      models <- if (isTRUE(input$compare_models)) names(model_labels) else input$model
      shocks <- lapply(models, function(model) {
        solution <- solve_dsge(p, model)
        r <- impulse(solution, input$irf_shock, shock_size(input$irf_shock, input$irf_size),
                     as.integer(input$horizon))
        if (model == "soe") r$debt <- NA_real_
        r$model <- model
        r$shock <- input$irf_shock
        r$size <- input$irf_size
        r
      })
      irf(do.call(rbind, shocks))
      irf_status("Determinacy and equilibrium residual checks passed for the displayed models.")
    }, error = function(e) {
      irf(NULL)
      irf_status(conditionMessage(e))
      report_error(e)
    })
  })
  output$irf_status <- renderText(irf_status())
  draw_irf <- function() {
    d <- req(irf())
    key <- input$irf_variable
    validate(need(any(is.finite(d[[key]])), "This response is unavailable for the selected model."))
    colors <- c(soe = "#547987", fiscal = "#ad4e24")
    plot(range(d$quarter), range(c(0, d[[key]]), finite = TRUE), type = "n",
         xlab = "Quarters after shock (impact = 1)", ylab = "", main = forecast_labels[[key]])
    grid(col = "#e5ebe7")
    abline(h = 0, col = "#8b9c9e")
    shown <- unique(d$model[is.finite(d[[key]])])
    for (model in shown) {
      s <- d[d$model == model, ]
      lines(s$quarter, s[[key]], type = "o", pch = 16, cex = .55, lwd = 2, col = colors[model])
    }
    legend("topright", model_labels[shown], col = colors[shown], lwd = 2, bty = "n", cex = .85)
  }
  output$irf_plot <- renderPlot(draw_irf())

  observeEvent(input$run_backtest, {
    fit <- active_fit()
    if (is.null(fit)) return(showNotification("Estimate the selected model on a training window first.", type = "warning"))
    tryCatch({
      result <- withProgress(message = "Checking held-out forecasts", value = .3,
                             {
                               req(fit$validation$scores)
                               list(scores = fit$validation$scores, paths = read.csv(file.path("results", "backtest-paths.csv")))
                             })
      backtest(result)
    }, error = report_error)
  })
  output$scores <- renderTable({
    d <- req(backtest())$scores
    d[, intersect(c("variable", "horizon", "n", "dsge_rmse", "benchmark_rmse", "coverage80", "mean_width80"), names(d))]
  }, digits = 3)
  output$saved_validation_note <- renderText({
    fit <- active_fit()
    if (is.null(fit) || is.null(fit$validation)) return("No recorded forecast validation is attached to this fit. Passing chain checks does not establish forecast accuracy.")
    fit$validation$note
  })
  output$saved_validation_scores <- renderTable({
    fit <- req(active_fit())
    req(fit$validation)
    d <- fit$validation$scores
    data.frame(Series = d$variable, Horizon = d$horizon, Errors = d$n,
      "DSGE RMSE" = d$dsge_rmse, "Benchmark RMSE" = d$benchmark_rmse, "80% coverage" = d$coverage80,
      Result = ifelse(d$dsge_rmse < d$benchmark_rmse, "Lower error", "Higher error"), check.names = FALSE)
  }, digits = 3)
  observeEvent(input$run_fiscal, {
    fiscal_error(NULL)
    tryCatch({
      fit <- active_fit()
      if (is.null(fit)) stop("Load or estimate a Version 2 model first.")
      if (identical(input$fiscal_source, "scenario")) {
        run <- scenario_run()
        if (is.null(run)) stop("Run a scenario comparison first, then project fiscal accounts.")
        paths <- run$results
      } else {
        paths <- forecasts()
        if (is.null(paths)) stop("Run the baseline forecast first, then project fiscal accounts.")
      }
      result <- fiscal_projection(fit, paths, rollover = input$fiscal_rollover)
      fiscal_run(list(data = result, model = fit$model, source = input$fiscal_source,
        rollover = input$fiscal_rollover, estimation_end = max(fit$training$raw$date),
        macro_paths = paths))
    }, error = function(e) fiscal_error(conditionMessage(e)))
  })
  output$fiscal_selectors <- renderUI({
    d <- req(fiscal_run())$data
    dates <- sort(unique(d$date));origin <- req(fiscal_run())$estimation_end
    future <- dates[dates>origin]
    fluidRow(column(6, selectInput("fiscal_path", "Path", unique(d$path))),
      column(6, selectInput("fiscal_date", "Quarter", setNames(as.character(dates), quarter_label(dates)),
        selected = as.character(if(length(future))future[1]else dates[1]))))
  })
  fiscal_rows <- reactive({
    d <- req(fiscal_run())$data
    req(input$fiscal_path, input$fiscal_date)
    d[d$path==input$fiscal_path & d$date==as.Date(input$fiscal_date), , drop = FALSE]
  })
  output$fiscal_status <- renderText({
    if(!is.null(fiscal_error())) return(fiscal_error())
    run <- fiscal_run();if(is.null(run))return("Run Forecast or Scenarios first, then Project fiscal accounts.")
    current <- if(identical(input$fiscal_source,"scenario")) {x<-scenario_run();if(is.null(x))NULL else x$results} else forecasts()
    stale <- !identical(run$source,input$fiscal_source)||!identical(run$rollover,input$fiscal_rollover)||!identical(run$macro_paths,current)
    if(stale)return("Inputs or macro paths changed. Click Project fiscal accounts to refresh.")
    d<-fiscal_rows()
    if(!nrow(d))return("")
    paste(unique(d$status),"· employment",format(round(d$employment_persons[1]),big.mark=","),
      "persons · debt", round(d$debt_to_annual_GDP_pct[1],2), "% of trailing annual GDP · employment difference from baseline",format(round(d$employment_difference_persons[1]),big.mark=","),"persons")
  })
  output$fiscal_table <- renderTable({
    d<-fiscal_rows();defs<-attr(req(fiscal_run())$data,"definitions")
    labels<-setNames(defs$label,defs$account)
    extra<-c(revenue_total="Total revenue",operating_total="Total operating expenditure",development_gross="Gross development expenditure",
      loan_recoveries="Loan recoveries",development_net="Net development expenditure",covid19="COVID-19 Fund expenditure",
      overall_balance="Overall balance (surplus positive)",primary_balance="Primary balance",net_financing="Net financing requirement",
      debt_opening="Opening debt stock",stock_flow_adjustment="Stock-flow adjustment",debt_closing="Closing debt stock",
      revenue_reconciliation="Revenue reconciliation",oe_reconciliation="Operating reconciliation",de_reconciliation="Development reconciliation")
    labels<-c(labels,extra);name<-unname(labels[d$account]);name[is.na(name)]<-d$account[is.na(name)]
    data.frame(Account=name,`RM billion`=d$value_RM_million/1000,check.names=FALSE)
  },digits=3)
  draw_fiscal <- function(){
    d<-req(fiscal_run())$data;d<-d[d$account==input$fiscal_account,]
    req(nrow(d)>0)
    colors<-c(Baseline="#186a62",`Scenario A`="#ad4e24",`Scenario B`="#4f62a0",Scenario="#ad4e24")
    plot(range(d$date),range(c(0,d$value_RM_million/1000)),type="n",xlab="",ylab="RM billion",main=gsub("_"," ",input$fiscal_account))
    grid();abline(h=0,lty=3,col="#899a9b")
    for(path in unique(d$path)){x<-d[d$path==path,];lines(x$date,x$value_RM_million/1000,col=colors[path],lwd=2,type="o",pch=16)}
    legend("topleft",unique(d$path),col=colors[unique(d$path)],lty=1,bty="n")
  }
  output$fiscal_plot <- renderPlot(draw_fiscal())
  output$fiscal_audit <- renderTable(fiscal_audit(fiscal_history(req(active_fit())$training$raw)),digits=2)
  output$fiscal_csv <- downloadHandler(filename=function()"fiscal-accounts-v2.csv",
    content=function(file)write.csv(req(fiscal_run())$data,file,row.names=FALSE))
  output$fiscal_history_csv <- downloadHandler(filename=function()"historical-fiscal-accounts-v2.csv",
    content=function(file)write.csv(fiscal_history(req(active_fit())$training$raw),file,row.names=FALSE))
  png_handler <- function(draw, name) downloadHandler(
    filename = function() paste0(name(), "-v2.png"), contentType = "image/png",
    content = function(file) {
      png(file, width = 1800, height = 1100, res = 180, bg = "white")
      on.exit(dev.off(), add = TRUE)
      draw()
    })
  output$png_fiscal_plot <- png_handler(draw_fiscal, function() paste0("fiscal-", input$fiscal_account))
  output$png_forecast_plot <- png_handler(function() draw_forecast(req(forecasts()), input$variable, TRUE),
                                         function() paste0("forecast-", input$variable))
  output$png_scenario_plot <- png_handler(function() draw_forecast(scenario_rows(), input$scenario_variable),
                                         function() paste0("scenario-", input$scenario_view, "-", input$scenario_variable))
  output$png_irf_plot <- png_handler(draw_irf, function() paste0("irf-", input$irf_variable))
  lapply(names(forecast_labels), function(key) {
    output[[paste0("png_dashboard_", key)]] <- png_handler(function() draw_forecast(req(forecasts()), key, TRUE),
                                                          function() paste0("forecast-", key))
    output[[paste0("png_scenario_dashboard_", key)]] <- png_handler(function() draw_forecast(scenario_rows(), key),
                                                                   function() paste0("scenario-", input$scenario_view, "-", key))
  })
  output$policy_offsets_csv <- downloadHandler(
    filename = function() "policy-offsets-v2.csv",
    content = function(file) {
      offsets <- req(scenario_run())$policy_offsets
      if (is.null(offsets)) stop("Run an OPR policy comparison first.")
      write.csv(offsets, file, row.names = FALSE)
    })
  csv_handler <- function(name, get_data) downloadHandler(
    filename = function() paste0(name, "-", input$model, ".csv"),
    content = function(file) write.csv(req(get_data()), file, row.names = FALSE))
  output$forecast_csv <- csv_handler("forecast", forecasts)
  output$scenario_csv <- csv_handler("scenario", function() req(scenario_run())$results)
  output$irf_csv <- csv_handler("impulse-response", irf)
  output$backtest_csv <- csv_handler("forecast-backtest", function() req(backtest())$paths)
}

shinyApp(ui, server, options = list(host = "127.0.0.1"))
