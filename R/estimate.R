
# Measurement error in each series' published units, held fixed in this model.
measurement_sd <- c(gdp = .10, cpi = .06, opr = .025, fx = .15, gov = .20,
                    foreign_gdp = .06, foreign_cpi = .04, foreign_rate = .025, pc_growth = .20, investment_growth = .35, employment_growth = .10, deflator = .12)

initial_covariance <- function(solution) {
  power <- solution$T
  covariance <- solution$Q
  # Doubling sums Q + T Q T' + ... and converges rapidly even near unit roots.
  for (j in seq_len(26L)) {
    addition <- power %*% covariance %*% t(power)
    covariance <- covariance + addition
    if (max(abs(addition)) < 1e-10 * max(1, max(abs(covariance)))) {
      return((covariance + t(covariance)) / 2)
    }
    power <- power %*% power
  }
  stop("Stationary state covariance did not converge.")
}

kalman <- function(y, solution, shock_scale = rep(1, nrow(y)), diagnostics = FALSE) {
  stopifnot(identical(colnames(y), observables), nrow(y) > 0)
  T <- solution$T
  a <- numeric(nrow(T))
  P <- initial_covariance(solution) * shock_scale[1]^2
  loglik <- 0
  innovations <- if (diagnostics) matrix(NA_real_, nrow(y), ncol(y), dimnames = list(NULL, colnames(y)))
  for (row in seq_len(nrow(y))) {
    available <- which(is.finite(y[row, ]))
    if (length(available)) {
      H <- solution$H[available, , drop = FALSE]
      V <- diag(unname(measurement_sd[available]^2), length(available))
      PH <- P %*% t(H)
      F <- chol(H %*% PH + V)
      innovation <- y[row, available] - drop(H %*% a)
      scaled <- forwardsolve(t(F), innovation)
      if (diagnostics) innovations[row, available] <- innovation / sqrt(colSums(F^2))
      gain <- t(backsolve(F, forwardsolve(t(F), t(PH))))
      a <- a + drop(gain %*% innovation)
      update <- diag(nrow(T)) - gain %*% H
      P <- update %*% P %*% t(update) + gain %*% V %*% t(gain)
      loglik <- loglik - .5 * (length(available) * log(2 * pi) + 2 * sum(log(diag(F))) + sum(scaled^2))
    }
    if (row < nrow(y)) {
      a <- drop(T %*% a)
      P <- T %*% P %*% t(T) + solution$Q * shock_scale[row + 1L]^2
      P <- (P + t(P)) / 2
    }
  }
  list(loglik = loglik, mean = a, cov = (P + t(P)) / 2, innovations = innovations)
}

prior_spec <- function(parameters) {
  bounds <- rbind(kappa = c(.015, .45), rho_i = c(.25, .995), phi_pi = c(1.05, 3.50),
                  phi_y = c(.01, .50), rho_g = c(.10, .96), rho_demand = c(.05, .95),
                  rho_fy = c(.10, .98), rho_fp = c(.01, .95), rho_fi = c(.10, .995), alpha = c(.02, .70))
  sd_names <- grep("^sd_", names(parameters), value = TRUE)
  bounds <- rbind(bounds, matrix(rep(c(0, Inf), each = length(sd_names)), ncol = 2,
                                  dimnames = list(sd_names, NULL)))
  colnames(bounds) <- c("lower", "upper")
  center <- parameters[rownames(bounds)]
  bounded <- is.finite(bounds[, "upper"])
  location <- log(center)
  location[bounded] <- qlogis((center[bounded] - bounds[bounded, "lower"]) /
                               (bounds[bounded, "upper"] - bounds[bounded, "lower"]))
  width <- setNames(c(.65, .75, .65, .80, .75, .75, .65, .65, .55, .80, rep(.80, length(sd_names))), names(center))
  list(bounds = bounds, location = location, width = width)
}

decode <- function(x, prior, fixed) {
  bounds <- prior$bounds
  bounded <- is.finite(bounds[, "upper"])
  values <- exp(x)
  values[bounded] <- bounds[bounded, "lower"] + plogis(x[bounded]) *
    (bounds[bounded, "upper"] - bounds[bounded, "lower"])
  fixed[rownames(bounds)] <- values
  fixed
}

split_diagnostics <- function(chains) {
  if (!requireNamespace("posterior", quietly = TRUE)) {
    stop("Install the posterior package for convergence and effective sample size diagnostics.")
  }
  draws <- do.call(cbind, lapply(chains, as.numeric))
  c(rhat = posterior::rhat(draws), ess = posterior::ess_bulk(draws),
    ess_tail = posterior::ess_tail(draws))
}

estimate_dsge <- function(training, model = "fiscal", iterations = 5000L,
                          warmup = floor(iterations / 2), chains = 4L, seed = 2206L,
                          progress = function(...) NULL, cores = 1L, initial_parameters = NULL) {
  stopifnot(iterations - warmup >= 50L, warmup >= 50L, chains >= 2L)
  set.seed(seed)
  fixed <- training$parameters
  prior <- prior_spec(fixed)
  posterior <- function(x) {
    logprior <- sum(dnorm(x, prior$location, prior$width, log = TRUE))
    if (!is.finite(logprior) || logprior < -1e4) return(-Inf)
    tryCatch({
      solution <- solve_dsge(decode(x, prior, fixed), model)
      logprior + kalman(training$y, solution, training$shock_scale)$loglik
    }, error = function(e) -Inf)
  }
  if (!is.finite(posterior(prior$location))) stop("The initial prior parameters do not solve and filter.")
  loss <- function(x) {
    score <- posterior(x)
    if (is.finite(score)) -score else 1e10
  }
  progress(0, "Locating the posterior mode")
  encode <- function(values) {
    bounds <- prior$bounds
    v <- values[rownames(bounds)]
    bounded <- is.finite(bounds[, "upper"])
    x <- log(v)
    x[bounded] <- qlogis((v[bounded] - bounds[bounded,"lower"]) /
                           (bounds[bounded,"upper"] - bounds[bounded,"lower"]))
    x
  }
  candidates <- list(prior$location)
  if (!is.null(initial_parameters)) candidates[[length(candidates)+1L]] <- encode(initial_parameters)
  # Search points change initialization only; the prior and likelihood stay fixed.
  for (investment_sd in c(5, 15)) {
    values <- fixed
    values[c("rho_i","alpha","sd_investment")] <- c(.95,.035,investment_sd)
    candidates[[length(candidates)+1L]] <- encode(values)
  }
  scores <- vapply(candidates, posterior, numeric(1))
  start <- candidates[[which.max(scores)]]
  candidate <- optim(start, loss, method = "BFGS", control = list(maxit = 250))$par
  if (posterior(candidate) >= max(scores)) mode <- candidate else mode <- start
  mode_score <- posterior(mode)
  progress(0, paste("Starting mode log posterior", round(mode_score, 2)))
  hessian <- tryCatch(optimHess(mode, loss), error = function(e) NULL)
  proposal <- diag(prior$width^2)
  if (!is.null(hessian) && all(is.finite(hessian))) {
    eig <- eigen(hessian, symmetric = TRUE)
    if (min(eig$values) > 0) {
      proposal <- eig$vectors %*% (t(eig$vectors) / pmax(eig$values, .20))
    }
  }
  root <- t(chol(proposal))
  k <- length(mode)
  retained <- vector("list", chains)
  acceptance <- numeric(chains)
  sample_chain <- function(chain) {
    set.seed(seed + chain * 1009L)
    progress((chain - 1) / chains, paste("Sampling chain", chain, "of", chains))
    current <- mode
    current_score <- posterior(current)
    for (attempt in seq_len(50L)) {
      jitter <- mode + drop(root %*% rnorm(k)) * .20
      jitter_score <- posterior(jitter)
      if (is.finite(jitter_score) && jitter_score >= mode_score - 8) {
        current <- jitter
        current_score <- jitter_score
        break
      }
    }
    samples <- matrix(NA_real_, iterations - warmup, length(fixed), dimnames = list(NULL, names(fixed)))
    log_scale <- log(2.38 / sqrt(k))
    accepted <- 0L
    recent <- 0L
    history <- matrix(NA_real_, warmup, k)
    for (j in seq_len(iterations)) {
      candidate <- current + drop(root %*% rnorm(k)) * exp(log_scale)
      score <- posterior(candidate)
      moved <- is.finite(score) && log(runif(1)) < score - current_score
      if (moved) {
        current <- candidate
        current_score <- score
        recent <- recent + 1L
      }
      if (j <= warmup) history[j, ] <- current
      if (j <= warmup && j >= 1000L && j %% 500L == 0L) {
        empirical <- cov(history[seq_len(j), , drop = FALSE])
        proposal <- .9 * empirical + .1 * proposal + diag(1e-6, k)
        root <- t(chol(proposal))
      }
      if (j <= warmup && j %% 50L == 0L) {
        log_scale <- min(1, max(-5, log_scale + min(.5, sqrt(50 / j)) * (recent / 50 - .234)))
        recent <- 0L
      }
      if (j > warmup) {
        samples[j - warmup, ] <- decode(current, prior, fixed)
        accepted <- accepted + moved
      }
    }
    list(samples = samples, acceptance = accepted / (iterations - warmup))
  }
  sampled <- if (cores > 1L && .Platform$OS.type != "windows") {
    parallel::mclapply(seq_len(chains), sample_chain, mc.cores = min(cores, chains))
  } else lapply(seq_len(chains), sample_chain)
  if (any(vapply(sampled, inherits, logical(1), what = "try-error"))) stop("A sampling chain failed.")
  retained <- lapply(sampled, `[[`, "samples")
  acceptance <- vapply(sampled, `[[`, numeric(1), "acceptance")
  estimated <- rownames(prior$bounds)
  diagnostics <- t(vapply(estimated, function(key) {
    split_diagnostics(lapply(retained, function(chain) chain[, key, drop = FALSE]))
  }, numeric(3)))
  draws <- do.call(rbind, retained)
  quantiles <- t(apply(draws, 2, quantile, c(.05, .5, .95)))
  parameters <- data.frame(parameter = rownames(quantiles), quantiles, row.names = NULL, check.names = FALSE)
  parameters$rhat <- diagnostics[match(parameters$parameter, rownames(diagnostics)), "rhat"]
  parameters$ess <- diagnostics[match(parameters$parameter, rownames(diagnostics)), "ess"]
  pass <- all(is.finite(diagnostics)) && all(diagnostics[, "rhat"] < 1.01 &
              diagnostics[, "ess"] >= 400 & diagnostics[, "ess_tail"] >= 400)
  progress(1, "Estimation complete")
  list(draws = draws, chain_draws = retained, parameters = parameters, diagnostics = diagnostics, acceptable = pass,
       acceptance = acceptance, model = model, training = training, seed = seed,
       iterations = iterations, warmup = warmup, chains = chains, fitted_at = Sys.time(),
       initialization = "Multiple-start mode search; dispersed starts within 8 log posterior units", mode_transformed = mode, mode_score = mode_score)
}
