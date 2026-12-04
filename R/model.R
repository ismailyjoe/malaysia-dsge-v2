
# All real deviations and quarterly rates use 100 log points unless noted.
observables <- c("gdp", "cpi", "opr", "fx", "gov", "foreign_gdp", "foreign_cpi", "foreign_rate", "pc_growth", "investment_growth", "employment_growth", "deflator")
shock_names <- c("tech", "demand", "markup", "monetary", "spending", "premium",
                 "foreign_activity", "foreign_prices", "foreign_policy", "investment", "employment",
                 "public_capex", "transfers", "fiscal_tax")
state_names <- c("lag_i", "lag_q", "lag_nfa", "lag_g", "lag_debt", "lag_y", "lag_foreign_y", "lag_c", "capital", "lag_investment", "lag_employment", shock_names)
jump_names <- c("c", "pi_h", "q", "q_capital")
model_labels <- c(fiscal = "Version 2: capital, employment and fiscal accounts")

default_parameters <- function() {
  c(beta = .99, sigma = 1, labor = 1, alpha = .22, eta = 1,
    eta_x = .85, share_g = .12, share_x = .24, trade = .30, premium = .02,
    kappa = .10, rho_i = .75, phi_pi = 1.70, phi_y = .10,
    rho_g = .65, debt_g = .25, debt_tax = .20, rho_tech = .80,
    rho_demand = .55, rho_markup = .50, rho_risk = .75,
    rho_fy = .75, rho_fp = .50, rho_fi = .92,
    sd_tech = 1.2, sd_demand = .65, sd_markup = .30, sd_monetary = .10,
    sd_spending = 1.25, sd_premium = .75, sd_fy = 1, sd_fp = .30, sd_fi = .15,
    capital_share = .30, depreciation = .025, investment_cost = 4, share_i = .22,
    rho_investment = .60, rho_employment = .70, employment_elasticity = .60,
    rho_fiscal = .65, share_de = .05, share_transfers = .035, share_directtax = .085,
    capex_investment_fraction = .60, transfer_mpc = .30,
    sd_investment = .50, sd_employment = .15, sd_public_capex = .50,
    sd_transfers = .50, sd_fiscal_tax = .50)
}

model_blocks <- function(parameters, model) {
  stopifnot(model %in% names(model_labels), all(is.finite(parameters)))
  p <- as.list(parameters)
  if (p$alpha <= 0 || p$alpha >= 1 || p$share_g <= 0 || p$share_x <= 0 ||
      p$share_g + p$share_x + p$share_i >= 1 || p$sigma <= 0 || p$beta <= 0 || p$beta >= 1) {
    stop("Invalid structural parameters or expenditure weights.")
  }
  variables <- c(state_names, jump_names)
  basis <- diag(length(variables))
  rownames(basis) <- variables
  z <- function(name) basis[name, ]
  home_price <- -p$alpha / (1 - p$alpha) * z("q")
  home_share <- p$alpha / (1 - p$alpha)
  c_home <- z("c") - p$eta * home_price
  imports <- z("c") - p$eta * z("q")
  exports <- z("foreign_activity") + p$eta_x * (z("q") - home_price)
  g <- p$rho_g * z("lag_g") + z("spending")
  debt <- 0 * g
  if (model == "fiscal") {
    g <- g - p$debt_g * z("lag_debt")
    net_tax <- p$debt_tax * z("lag_debt")
    debt <- z("lag_debt") / p$beta + (p$share_g * g - net_tax) / 4
  }
  private_share <- 1 - p$share_g - p$share_x - p$share_i
  # Total investment, with a calibrated marginal bridge from Federal development spending.
  investment <- z("capital") + (z("q_capital") + z("investment")) / p$investment_cost +
    p$capex_investment_fraction * p$share_de / p$share_i * z("public_capex")
  capital_next <- (1 - p$depreciation) * z("capital") + p$depreciation * investment
  y <- private_share * c_home + p$share_i * investment + p$share_x * exports + p$share_g * g
  hours <- (y - z("tech") - p$capital_share * z("capital")) / (1 - p$capital_share)
  employment <- p$rho_employment * z("lag_employment") +
    (1 - p$rho_employment) * p$employment_elasticity * hours + z("employment")
  nfa <- z("lag_nfa") / p$beta + p$trade * (exports + home_price - imports - z("q"))
  pi <- z("pi_h") + home_share * (z("q") - z("lag_q"))
  i <- p$rho_i * z("lag_i") + (1 - p$rho_i) * (p$phi_pi * pi + p$phi_y * y) + z("monetary")
  marginal_cost <- z("c") / p$sigma + p$labor * hours - (y - hours) - home_price
  rental <- marginal_cost + home_price + y - z("capital")
  # This is an explicit calibrated income-to-demand wedge, not household heterogeneity.
  demand <- z("demand") + p$transfer_mpc / private_share *
    (p$share_transfers * z("transfers") - p$share_directtax * z("fiscal_tax"))
  persistence <- c(p$rho_tech, p$rho_demand, p$rho_markup, 0, 0, p$rho_risk,
    p$rho_fy, p$rho_fp, p$rho_fi, p$rho_investment, 0, p$rho_fiscal, p$rho_fiscal, p$rho_fiscal)
  next_states <- rbind(i, z("q"), nfa, g, debt, y, z("foreign_activity"), z("c"),
    capital_next, investment, employment,
    sweep(basis[shock_names, , drop = FALSE], 1L, persistence, "*"))
  rownames(next_states) <- state_names
  # Specify economic equations on future full variables, then eliminate future states.
  # This avoids manually changing expected-inflation signs during state augmentation.
  rental_weight <- 1 - p$beta * (1 - p$depreciation)
  future <- rbind(z("c") + p$sigma * pi,
    p$beta * z("pi_h"), z("pi_h") + (1 + home_share) * z("q"),
    p$beta * (1 - p$depreciation) * z("q_capital") + rental_weight * rental + pi)
  current <- rbind(z("c") + p$sigma * i - demand,
    z("pi_h") - p$kappa * marginal_cost - z("markup"),
    (1 + home_share) * z("q") + i - z("foreign_policy") + p$rho_fp * z("foreign_prices") +
      p$premium * nfa - z("premium"), z("q_capital") + i)
  n <- length(state_names); controls <- n + seq_along(jump_names)
  lead <- future[, controls, drop = FALSE]
  right <- current - future[, seq_len(n), drop = FALSE] %*% next_states
  expectations <- solve(lead, right)
  rownames(expectations) <- jump_names
  obs <- rbind(gdp = y - z("lag_y"), cpi = pi, opr = 4 * i,
    fx = z("q") - z("lag_q") + pi - z("foreign_prices"), gov = g - z("lag_g"),
    foreign_gdp = z("foreign_activity") - z("lag_foreign_y"), foreign_cpi = z("foreign_prices"),
    foreign_rate = 4 * z("foreign_policy"), pc_growth = z("c") - z("lag_c"),
    investment_growth = investment - z("lag_investment"), employment_growth = employment - z("lag_employment"),
    deflator = z("pi_h"))
  detail <- rbind(output = y, government = g, fiscal_index = debt, real_fx = z("q"), exports = exports,
    consumption = z("c"), investment_level = investment, capital = z("capital"), hours = hours,
    employment_level = employment, capital_value = z("q_capital"), rental = rental,
    public_capex_wedge = z("public_capex"), transfers_wedge = z("transfers"), tax_wedge = z("fiscal_tax"))
  list(system = rbind(next_states, expectations), obs = obs, detail = detail)
}

solve_dsge <- function(parameters, model = "fiscal") {
  blocks <- model_blocks(parameters, model)
  n <- length(state_names)
  states <- seq_len(n)
  controls <- n + seq_along(jump_names)
  roots <- eigen(t(blocks$system))
  if (any(abs(Mod(roots$values) - 1) < 1e-7)) stop("A root is too close to the unit circle.")
  stable <- Mod(roots$values) < 1
  if (sum(stable) != n) {
    stop(sprintf("Equilibrium is not determinate: %d stable roots for %d predetermined states.",
                 sum(stable), n))
  }
  # Stable trajectories satisfy the restrictions from the unstable left eigenvectors.
  # This avoids forming a basis from repeated or defective stable eigenvalues.
  restrictions <- t(roots$vectors[, !stable, drop = FALSE])
  control_restrictions <- restrictions[, controls, drop = FALSE]
  if (rcond(control_restrictions) < 1e-10) stop("The equilibrium restrictions are ill-conditioned.")
  policy <- -solve(control_restrictions, restrictions[, states, drop = FALSE])
  if (max(abs(Im(policy))) > 1e-7) stop("Complex equilibrium solution.")
  policy <- Re(policy)
  embedding <- rbind(diag(n), policy)
  transition <- blocks$system[states, , drop = FALSE] %*% embedding
  residual <- blocks$system[controls, , drop = FALSE] %*% embedding - policy %*% transition
  if (max(abs(residual)) > 1e-7) stop("Equilibrium residual exceeds tolerance.")
  dimnames(transition) <- list(state_names, state_names)
  impact <- matrix(0, n, length(shock_names), dimnames = list(state_names, shock_names))
  impact[cbind(match(shock_names, state_names), seq_along(shock_names))] <- 1
  sd <- unname(parameters[c("sd_tech", "sd_demand", "sd_markup", "sd_monetary",
                            "sd_spending", "sd_premium", "sd_fy", "sd_fp", "sd_fi",
                            "sd_investment", "sd_employment", "sd_public_capex", "sd_transfers", "sd_fiscal_tax")])
  if (any(sd <= 0)) stop("Shock standard deviations must be positive.")
  load <- sweep(impact, 2L, sd, "*")
  list(T = transition, H = blocks$obs %*% embedding, details = blocks$detail %*% embedding,
       impact = impact, load = load, Q = tcrossprod(load), roots = roots$values,
       residual = max(abs(residual)), model = model, parameters = parameters,
       policy = policy, system = blocks$system, embedding = embedding)
}

# One-period surprise, in model innovation units. Quarter 1 is the impact quarter.
impulse <- function(solution, shock, size, horizon = 12L) {
  stopifnot(shock %in% shock_names, is.finite(size), horizon >= 1)
  state <- solution$impact[, shock] * size
  results <- matrix(NA_real_, horizon, nrow(solution$H) + nrow(solution$details),
                    dimnames = list(NULL, c(rownames(solution$H), rownames(solution$details))))
  for (h in seq_len(horizon)) {
    results[h, ] <- c(solution$H %*% state, solution$details %*% state)
    state <- drop(solution$T %*% state)
  }
  data.frame(quarter = seq_len(horizon), results, check.names = FALSE)
}
