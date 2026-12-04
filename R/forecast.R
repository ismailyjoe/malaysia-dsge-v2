
forecast_labels <- c(gdp = "Real GDP growth, q/q (%)", gdp_yoy = "Real GDP growth, y/y (%)",
  cpi = "CPI inflation, q/q (%)", cpi_yoy = "CPI inflation, y/y (%)", opr = "OPR, quarterly average (% p.a.)",
  fx = "MYR per USD change, q/q (%)", gov = "Government consumption growth, q/q (%)",
  pc_growth = "Private consumption growth, q/q (%)", pc_growth_yoy = "Private consumption growth, y/y (%)",
  investment_growth = "Real GFCF growth, q/q (%)", investment_growth_yoy = "Real GFCF growth, y/y (%)",
  employment_growth = "Employment growth, q/q (%)", employment_growth_yoy = "Employment growth, y/y (%)", employment_persons = "Employed persons (persons)",
  deflator = "GDP deflator inflation, q/q (%)", output = "Real GDP deviation (log points)",
  government = "Government consumption deviation (log points)", fiscal_index = "Fiscal stabilisation index (model units)",
  real_fx = "Real exchange rate deviation (log points)", exports = "Exports deviation (log points)",
  consumption = "Private consumption deviation (log points)", investment_level = "Real investment deviation (log points)",
  capital = "Capital stock deviation (log points)", hours = "Labour input deviation (log points)",
  employment_level = "Employment deviation (log points)", capital_value = "Capital shadow value (log points)",
  rental = "Real capital rental deviation (log points)", public_capex_wedge = "Development-spending policy wedge (log points)",
  transfers_wedge = "Transfers policy wedge (log points)", tax_wedge = "Direct-tax collections policy wedge (log points)")
# Eight distinct economic measures shown on the forecast dashboard by default.
forecast_defaults <- c("gdp_yoy", "cpi_yoy", "opr", "fx", "pc_growth_yoy", "investment_growth_yoy", "employment_growth_yoy", "gov")
forecast_dashboard_keys <- function(selected = forecast_defaults, model = "fiscal") {
  selected <- unique(selected[selected %in% names(forecast_labels)])
  if (model == "soe") selected[selected == "debt"] <- "output"
  unique(selected)
}

shock_labels <- c(spending = "Government consumption", monetary = "Monetary policy (Malaysia OPR)",
                  foreign_activity = "US real activity level", foreign_policy = "US policy rate",
                  premium = "External risk premium", tech = "Productivity", demand = "Private demand",
                  markup = "Domestic markup", foreign_prices = "US inflation",
  investment = "Investment demand / capital adjustment wedge", employment = "Employment adjustment wedge",
  public_capex = "Federal development expenditure", transfers = "Federal subsidies and social assistance",
  fiscal_tax = "Federal direct-tax collections")

forecast_dates <- function(last, horizon) seq(last, by = "quarter", length.out = horizon + 1L)[-1L]

add_center <- function(y, dates, training) {
  y <- sweep(y, 2L, training$center, "+")
  group <- as.integer(format(dates, "%m")) %/% 3L + 1L
  y[, "cpi"] <- y[, "cpi"] + training$season[group]
  y
}

reported_forecast <- function(observations, details, history) {
  yoy <- function(key) {
    series <- c(tail(history[[key]], 3L), observations[, key])
    sapply(seq_len(nrow(observations)), function(h) 100 * expm1(sum(series[h:(h + 3L)]) / 100))
  }
  data <- cbind(observations[, c("gdp", "cpi", "opr", "fx", "gov", "pc_growth", "investment_growth", "employment_growth", "deflator"), drop = FALSE],
                gdp_yoy = yoy("gdp"), cpi_yoy = yoy("cpi"), pc_growth_yoy = yoy("pc_growth"), investment_growth_yoy = yoy("investment_growth"), employment_growth_yoy = yoy("employment_growth"), details)
  growth <- c("gdp", "cpi", "fx", "gov", "pc_growth", "investment_growth", "employment_growth", "deflator")
  data[, growth] <- 100 * expm1(data[, growth, drop = FALSE] / 100)
  data <- cbind(data, employment_persons = tail(history$employment_persons, 1) * exp(cumsum(observations[, "employment_growth"]) / 100))
  data
}

normal_state <- function(mean, cov) {
  roots <- eigen(cov, symmetric = TRUE)
  if (min(roots$values) < -1e-7) stop("Filtered covariance is not positive semidefinite.")
  mean + drop(roots$vectors %*% (sqrt(pmax(roots$values, 0)) * rnorm(length(mean))))
}

scenario_matrix <- function(horizon, shock = NULL, size = 0, quarter = 1L) {
  shocks <- matrix(0, horizon, length(shock_names), dimnames = list(NULL, shock_names))
  if (!is.null(shock)) {
    if (!shock %in% shock_names || !is.finite(size) || !quarter %in% seq_len(horizon)) {
      stop("Scenario needs a valid shock, size and impact quarter.")
    }
    shocks[quarter, shock] <- size
  }
  shocks
}

forecast_summary <- function(draws, dates, label) {
  do.call(rbind, lapply(seq_len(dim(draws)[2]), function(k) {
    q <- t(apply(draws[, k, , drop = FALSE], 1, function(x) {
      if (all(is.na(x))) return(rep(NA_real_, 5))
      quantile(x, c(.025, .10, .50, .90, .975), na.rm = TRUE, names = FALSE)
    }))
    data.frame(date = dates, variable = dimnames(draws)[[2]][k], path = label,
               lo95 = q[, 1], lo80 = q[, 2], median = q[, 3], hi80 = q[, 4], hi95 = q[, 5])
  }))
}

scenario_shift <- function(solution, alternative) {
  state <- numeric(nrow(solution$T))
  response <- rbind(solution$H, solution$details)
  path <- matrix(0, nrow(alternative), nrow(response), dimnames = list(NULL, rownames(response)))
  for (h in seq_len(nrow(alternative))) {
    state <- drop(solution$T %*% state + solution$impact %*% alternative[h, ])
    path[h, ] <- drop(response %*% state)
  }
  path
}

# Deterministic response to a shock sequence announced at announcement quarter.
# Backward recursion includes news about future policy offsets. After the horizon,
# the original stable policy rule resumes (no further announced innovations).
anticipated_shift <- function(solution, innovations, announcement = 1L) {
  stopifnot(is.matrix(innovations), identical(colnames(innovations), shock_names),
            all(is.finite(innovations)), length(announcement) == 1L,
            announcement %in% seq_len(nrow(innovations)))
  if (announcement > 1L && any(innovations[seq_len(announcement - 1L), ] != 0)) {
    stop("There are innovations before the announcement quarter.")
  }
  n <- nrow(solution$T); m <- nrow(solution$policy); horizon <- nrow(innovations)
  states <- seq_len(n); controls <- n + seq_len(m)
  A <- solution$system
  Asj <- A[states, controls, drop = FALSE]
  news_system <- A[controls, controls, drop = FALSE] - solution$policy %*% Asj
  if (rcond(news_system) < 1e-10) stop("The anticipated policy system is ill-conditioned.")
  news <- matrix(0, m, horizon)
  if (announcement < horizon) {
    for (t in seq.int(horizon - 1L, announcement)) {
      news[, t] <- solve(news_system, solution$policy %*% solution$impact %*% innovations[t + 1L, ] + news[, t + 1L])
    }
  }
  response <- model_blocks(solution$parameters, solution$model)
  C <- rbind(response$obs, response$detail)
  result <- matrix(0, horizon, nrow(C), dimnames = list(NULL, rownames(C)))
  state <- drop(solution$impact %*% innovations[announcement, ])
  for (t in seq.int(announcement, horizon)) {
    jumps <- drop(solution$policy %*% state) + news[, t]
    x <- c(state, jumps)
    result[t, ] <- drop(C %*% x)
    if (t < horizon) state <- drop(A[states, , drop = FALSE] %*% x + solution$impact %*% innovations[t + 1L, ])
  }
  result
}

# Keep the incremental OPR response to the selected shock at zero, draw by draw.
# This is a finite-horizon conditional policy path, not a re-estimated Taylor rule.
no_opr_response <- function(solution, alternative, announcement = NULL) {
  active <- which(rowSums(abs(alternative)) > 0)
  if (is.null(announcement)) announcement <- if (length(active)) min(active) else 1L
  horizon <- nrow(alternative); held <- seq.int(announcement, horizon)
  uncontrolled <- anticipated_shift(solution, alternative, announcement)
  control <- vapply(held, function(t) {
    unit <- scenario_matrix(horizon, "monetary", 1, t)
    anticipated_shift(solution, unit, announcement)[held, "opr"]
  }, numeric(length(held)))
  if (length(held) == 1L) control <- matrix(control, 1L, 1L)
  if (rcond(control) < 1e-10) stop("The requested OPR path is ill-conditioned. Try a shorter horizon.")
  offsets <- numeric(horizon)
  offsets[held] <- drop(solve(control, -uncontrolled[held, "opr"]))
  conditioned <- alternative
  conditioned[, "monetary"] <- conditioned[, "monetary"] + offsets
  path <- anticipated_shift(solution, conditioned, announcement)
  if (max(abs(path[held, "opr"])) > 1e-7) stop("The conditional OPR path failed its numerical check.")
  list(path = path, offsets = offsets, announcement = announcement)
}

posterior_forecast <- function(fit, horizon = 8L, simulations = 400L,
                               alternative = list(), seed = 437L, hold_opr = character()) {
  if (is.matrix(alternative)) alternative <- list(Scenario = alternative)
  stopifnot(horizon >= 1L, simulations >= 2L, is.list(alternative))
  if (length(alternative)) {
    stopifnot(!is.null(names(alternative)), all(nzchar(names(alternative))),
              !anyDuplicated(names(alternative)), !"Baseline" %in% names(alternative))
  }
  for (path in alternative) {
    stopifnot(nrow(path) == horizon, identical(colnames(path), shock_names), all(is.finite(path)))
  }
  if (any(!hold_opr %in% names(alternative)) || anyDuplicated(hold_opr)) stop("Invalid OPR-constrained scenario names.")
  set.seed(seed)
  training <- fit$training
  dates <- forecast_dates(max(training$raw$date), horizon)
  selected <- sample.int(nrow(fit$draws), simulations, replace = simulations > nrow(fit$draws))
  variables <- names(forecast_labels)
  if (fit$model == "soe") variables <- setdiff(variables, "debt")
  draw_array <- array(NA_real_, c(horizon, length(variables), simulations),
                      dimnames = list(NULL, variables, NULL))
  paths <- setNames(rep(list(draw_array), length(alternative) + 1L), c("Baseline", names(alternative)))
  offset_draws <- setNames(lapply(hold_opr, function(key) matrix(0, horizon, simulations)), hold_opr)
  for (j in seq_along(selected)) {
    solution <- solve_dsge(fit$draws[selected[j], ], fit$model)
    filtered <- kalman(training$y, solution, training$shock_scale)
    state <- normal_state(filtered$mean, filtered$cov)
    obs <- matrix(NA_real_, horizon, length(observables), dimnames = list(NULL, observables))
    detail <- matrix(NA_real_, horizon, nrow(solution$details),
                     dimnames = list(NULL, rownames(solution$details)))
    for (h in seq_len(horizon)) {
      state <- drop(solution$T %*% state + solution$load %*% rnorm(length(shock_names)))
      obs[h, ] <- drop(solution$H %*% state) + rnorm(length(observables), sd = measurement_sd)
      detail[h, ] <- drop(solution$details %*% state)
    }
    raw_obs <- add_center(obs, dates, training)
    paths$Baseline[, , j] <- reported_forecast(raw_obs, detail, training$raw)[, variables, drop = FALSE]
    for (key in names(alternative)) {
      if (key %in% hold_opr) {
        conditional <- no_opr_response(solution, alternative[[key]])
        delta <- conditional$path
        offset_draws[[key]][, j] <- 400 * conditional$offsets
      } else delta <- scenario_shift(solution, alternative[[key]])
      paths[[key]][, , j] <- reported_forecast(raw_obs + delta[, colnames(obs), drop = FALSE],
        detail + delta[, colnames(detail), drop = FALSE], training$raw)[, variables, drop = FALSE]
    }
  }
  summaries <- lapply(names(paths), function(key) forecast_summary(paths[[key]], dates, key))
  for (key in names(alternative)) {
    summaries[[length(summaries) + 1L]] <- forecast_summary(paths[[key]] - paths$Baseline, dates,
                                                           paste(key, "minus baseline"))
  }
  if (length(alternative) == 2L) {
    keys <- names(alternative)
    summaries[[length(summaries) + 1L]] <- forecast_summary(paths[[keys[2]]] - paths[[keys[1]]], dates,
                                                          paste(keys[2], "minus", keys[1]))
  }
  results <- do.call(rbind, summaries)
  results$model <- fit$model
  results$estimation_start <- min(training$raw$date)
  results$estimation_end <- max(training$raw$date)
  results$chain_checks_passed <- fit$acceptable
  results$policy_comparison <- if (length(hold_opr)) "Anticipated finite-horizon OPR offsets relative to baseline" else "Normal policy rule"
  offsets <- lapply(names(offset_draws), function(key) {
    q <- t(apply(offset_draws[[key]], 1L, quantile, probs = c(.025, .1, .5, .9, .975), names = FALSE))
    data.frame(date = dates, scenario = key, lo95 = q[, 1], lo80 = q[, 2], median = q[, 3],
               hi80 = q[, 4], hi95 = q[, 5], unit = "annualised basis points of monetary-rule innovation")
  })
  attr(results, "policy_offsets") <- if (length(offsets)) do.call(rbind, offsets) else NULL
  results
}

historical_path <- function(data, key) {
  if (key %in% c("gdp_yoy", "cpi_yoy", "pc_growth_yoy", "investment_growth_yoy", "employment_growth_yoy")) {
    original <- sub("_yoy$", "", key)
    raw <- c(rep(NA_real_, 3), data[[original]])
    return(vapply(seq_len(nrow(data)), function(h) 100 * expm1(sum(raw[h:(h + 3L)]) / 100), numeric(1)))
  }
  if (!key %in% names(data)) return(rep(NA_real_, nrow(data)))
  if (key %in% c("gdp", "cpi", "fx", "gov", "pc_growth", "investment_growth", "employment_growth", "deflator")) return(100 * expm1(data[[key]] / 100))
  data[[key]]
}

# Marginal quantiles of the equal-weight posterior predictive Gaussian mixture.
# Includes filtered-state uncertainty, future structural shocks and measurement error.
predictive_quantiles <- function(means, sds, probabilities = c(.025, .10, .90, .975)) {
  stopifnot(length(means) == length(sds), all(is.finite(means)),
            all(is.finite(sds)), all(sds > 0))
  vapply(probabilities, function(probability) {
    lower <- min(means + qnorm(probability) * sds)
    upper <- max(means + qnorm(probability) * sds)
    if (upper - lower < 1e-10) return((lower + upper) / 2)
    uniroot(function(value) mean(pnorm((value - means) / sds)) - probability,
            c(lower - 1e-9, upper + 1e-9), tol = 1e-8)$root
  }, numeric(1))
}

# Fixed-estimate, expanding-information backtest on the latest available vintage.
# The estimation window ends before the first target. Transforms and draws stay frozen.
backtest_dsge <- function(fit, data, horizons = c(1L, 4L, 8L), draws = 40L) {
  keys <- c("gdp", "cpi", "opr", "pc_growth", "investment_growth", "employment_growth", "deflator")
  train <- fit$training
  data <- data[data$date >= min(train$raw$date), ]
  if (anyDuplicated(data$date) || !all(data$date == seq(min(data$date), max(data$date), by = "quarter"))) {
    stop("Backtest data must have consecutive quarterly rows.")
  }
  first <- match(max(train$raw$date), data$date)
  if (is.na(first) || first >= nrow(data)) stop("Fit on an earlier quarter to run a backtest.")
  y <- as.matrix(data[, observables])
  groups <- as.integer(format(data$date, "%m")) %/% 3L + 1L
  y[, "cpi"] <- y[, "cpi"] - train$season[groups]
  y <- sweep(y, 2L, train$center, "-")
  benchmark_y <- y
  # Comparison-only benchmark may deliberately exclude consumption from filtering.
  if (!is.null(train$conditioning_observables)) {
    y[, setdiff(observables, train$conditioning_observables)] <- NA_real_
  }
  keep <- unique(round(seq(1, nrow(fit$draws), length.out = min(draws, nrow(fit$draws)))))
  solutions <- lapply(keep, function(j) solve_dsge(fit$draws[j, ], fit$model))
  results <- list()
  for (origin in seq.int(first, nrow(data) - 1L)) {
    h <- horizons[horizons <= nrow(data) - origin]
    if (!length(h)) next
    indices <- seq_len(origin)
    model_path <- array(NA_real_, c(max(h), length(observables), length(solutions)))
    model_sd <- model_path
    for (j in seq_along(solutions)) {
      solution <- solutions[[j]]
      scale <- ifelse(data$date[indices] >= as.Date("2020-04-01") &
                        data$date[indices] <= as.Date("2021-10-01"), train$pandemic_scale, 1)
      filtered <- kalman(y[indices, , drop = FALSE], solution, scale)
      state <- filtered$mean
      covariance <- filtered$cov
      for (step in seq_len(max(h))) {
        state <- drop(solution$T %*% state)
        model_path[step, , j] <- drop(solution$H %*% state)
        covariance <- solution$T %*% covariance %*% t(solution$T) + solution$Q
        variance <- rowSums((solution$H %*% covariance) * solution$H) + measurement_sd^2
        model_sd[step, , j] <- sqrt(pmax(variance, 1e-12))
      }
    }
    point <- apply(model_path, c(1, 2), median)
    dimnames(point) <- list(NULL, observables)
    point <- add_center(point, data$date[origin + seq_len(max(h))], train)
    for (key in keys) {
      series <- benchmark_y[indices, key]
      last <- tail(series[is.finite(series)], 1)
      if (!length(last)) next
      if (key == "opr") {
        benchmark <- rep(last + train$center[key], length(h))
      } else {
        lag <- head(series, -1)
        lead <- tail(series, -1)
        ok <- is.finite(lag) & is.finite(lead)
        ar_fit <- if (sum(ok) >= 8 && var(lag[ok]) > 0) lm(lead[ok] ~ lag[ok]) else NULL
        ar <- if (is.null(ar_fit)) 0 else max(-.98, min(.98, coef(ar_fit)[2]))
        intercept <- if (is.null(ar_fit)) mean(series, na.rm = TRUE) else coef(ar_fit)[1]
        path <- numeric(max(h))
        value <- last
        for (step in seq_len(max(h))) {
          value <- intercept + ar * value
          path[step] <- value
        }
        benchmark <- path[h] + train$center[key]
        if (key == "cpi") benchmark <- benchmark + train$season[groups[origin + h]]
      }
      index <- match(key, observables)
      bounds <- t(vapply(h, function(step) {
        predictive_quantiles(model_path[step, index, ], model_sd[step, index, ])
      }, numeric(4)))
      bounds <- bounds + train$center[key]
      if (key == "cpi") bounds <- bounds + train$season[groups[origin + h]]
      if (key != "opr") bounds <- 100 * expm1(bounds / 100)
      actual <- historical_path(data, key)[origin + h]
      dsge <- point[h, key]
      if (key != "opr") {
        dsge <- 100 * expm1(dsge / 100)
        benchmark <- 100 * expm1(benchmark / 100)
      }
      results[[length(results) + 1L]] <- data.frame(origin = data$date[origin],
        target = data$date[origin + h], horizon = h, variable = key,
        actual = actual, dsge = dsge, benchmark = benchmark,
        lo95 = bounds[, 1], lo80 = bounds[, 2], hi80 = bounds[, 3], hi95 = bounds[, 4])
    }
  }
  paths <- do.call(rbind, results)
  paths <- paths[is.finite(paths$actual), ]
  if (!nrow(paths)) stop("No finite observations available for backtest targets.")
  summaries <- lapply(split(paths, interaction(paths$variable, paths$horizon, drop = TRUE)), function(g) {
    difference <- g$dsge - g$actual
    reference <- g$benchmark - g$actual
    data.frame(variable = g$variable[1], horizon = g$horizon[1], n = nrow(g),
               dsge_rmse = sqrt(mean(difference^2)), benchmark_rmse = sqrt(mean(reference^2)),
               dsge_mae = mean(abs(difference)), benchmark_mae = mean(abs(reference)),
               coverage80 = mean(g$actual >= g$lo80 & g$actual <= g$hi80),
               coverage95 = mean(g$actual >= g$lo95 & g$actual <= g$hi95),
               mean_width80 = mean(g$hi80 - g$lo80), mean_width95 = mean(g$hi95 - g$lo95))
  })
  list(paths = paths, scores = do.call(rbind, summaries))
}
