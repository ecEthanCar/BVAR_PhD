# =============================================================================
# 02_analysis.R
# BVAR / VAR / random walk forecast comparison and lambda sensitivity.
# =============================================================================

library(vars)

# [ADDED]: load the transformed series saved by 01_data.R
Y_small_ts <- readRDS("Y_small_ts.rds")

# -----------------------------------------------------------------------------
# 7.3 BVAR model with Minnesota prior using dummy observations
# -----------------------------------------------------------------------------

bvar_minnesota <- function(Y, p = 13, lambda = 1.0, delta = NULL,
                           include_sum_prior = FALSE) {
  T <- nrow(Y)
  n <- ncol(Y)
  if (is.null(delta)) delta <- rep(0, n)
  Y_lags <- embed(Y, p + 1)
  y <- Y_lags[, 1:n]
  X <- cbind(1, Y_lags[, -(1:n)])

  # Estimate residual variances for scaling
  sigma_sq <- numeric(n)
  for (i in 1:n) {
    ar_model <- ar(Y[, i], aic = FALSE, order.max = p)
    sigma_sq[i] <- ar_model$var.pred
  }

  sigma <- sqrt(sigma_sq)
  Y_d2 <- matrix(0, n * p, n)
  X_d2 <- matrix(0, n * p, ncol(X))
  for (l in 1:p) for (j in 1:n) {
    r <- (l - 1) * n + j
    X_d2[r, 1 + (l - 1) * n + j] <- sigma[j] * l / lambda
    if (l == 1) Y_d2[r, j] <- delta[j] * sigma[j] / lambda
  }
  # Third dummy block: sum-of-coefficients prior (when include_sum_prior = T)
  # (Unchanged, but now off by default. If turned back on, note that it is not
  # scaled by sample means as in Banbura et al.)
  if (include_sum_prior) {
    sum_weight <- 10 # Weight for the sum-of-coefficients prior
    Y_d3 <- diag(n) * sum_weight / lambda
    X_d3 <- matrix(0, n, ncol(X))
    for (i in 1:n) {
      for (k in 1:p) {
        col_idx <- 1 + (k - 1) * n + i
        X_d3[i, col_idx] <- sum_weight / lambda
      }
    }
  } else {
    Y_d3 <- NULL
    X_d3 <- NULL
  }

  # Augment data with all dummy observations
  Y_star <- rbind(y, Y_d2)
  X_star <- rbind(X, X_d2)

  if (include_sum_prior) {
    Y_star <- rbind(Y_star, Y_d3)
    X_star <- rbind(X_star, X_d3)
  }

  # Estimate coefficients using the augmented data
  beta_hat <- solve(crossprod(X_star), crossprod(X_star, Y_star))
  resid <- y - X %*% beta_hat
  Sigma_hat <- crossprod(resid) / (nrow(y) - ncol(X))

  # Extract coefficients into structured form
  A0 <- beta_hat[1, ]  # Intercept terms
  A <- array(0, dim = c(p, n, n))  # Lag coefficients
  for (l in 1:p) {
    for (i in 1:n) {
      for (j in 1:n) {
        A[l, i, j] <- beta_hat[1 + (l - 1) * n + j, i]
      }
    }
  }

  return(list(A0 = A0, A = A, Sigma = Sigma_hat, beta = beta_hat))
}

# -----------------------------------------------------------------------------
# 7.4 Model comparison forecast function
# -----------------------------------------------------------------------------

forecast_compare_models <- function(Y, p = 4, h_max = 12, window_size = 120,
                                    lambda = 1.0, include_sum_prior = FALSE) {
  T <- nrow(Y)
  n <- ncol(Y)
  n_fore <- T - window_size - h_max + 1

  # Storage for results: [model, variable, horizon]
  models <- c("BVAR", "VAR", "RandomWalk")
  rmsfe <- array(0, dim = c(length(models), n, h_max))
  dimnames(rmsfe) <- list(models, colnames(Y), paste0("h", 1:h_max))

  # For each forecast horizon
  for (h in 1:h_max) {
    err <- list(BVAR = matrix(NA, n_fore, n),
                VAR = matrix(NA, n_fore, n),
                RandomWalk = matrix(NA, n_fore, n))

    # Rolling window forecasts
    for (t in 1:n_fore) {
      Y_train <- Y[t:(t + window_size - 1), ]
      Y_test <- Y[t + window_size + h - 1, ]

      # 1. BVAR forecast
      bvar_model <- bvar_minnesota(Y_train, p = p, lambda = lambda,
                                  include_sum_prior = include_sum_prior)
      Y_recent <- Y[(t + window_size - p):(t + window_size - 1), ]

      hist <- Y_recent # last p rows, oldest first
      for (s in 1:h) {
        x_s  <- c(1, as.vector(t(hist[rev(1:p), ])))
        y_s  <- as.vector(x_s %*% bvar_model$beta)
        hist <- rbind(hist[-1, ], y_s)
      }
      err$BVAR[t, ] <- Y_test - y_s

      # 2. Classical VAR forecast
      var_model <- tryCatch({
        vars::VAR(Y_train, p = p, type = "const")
      }, error = function(e) NULL)

      if (!is.null(var_model)) {
        pred_var <- tryCatch({
          predict(var_model, n.ahead = h)$fcst
        }, error = function(e) NULL)

        if (!is.null(pred_var)) {
          forecast_h <- sapply(pred_var, function(x) x[h, 1])
          err$VAR[t, ] <- Y_test - forecast_h
        }
      }

      # 3. Random walk forecast
      rw_pred <- colMeans(Y_train)
      err$RandomWalk[t, ] <- Y_test - rw_pred
    }

    # Calculate RMSFE for this horizon
    for (model in models) {
      valid_errors <- !is.na(err[[model]][, 1])
      if (sum(valid_errors) > 0) {
        rmsfe[model, , h] <- sqrt(colMeans(err[[model]][valid_errors, ]^2,
                                           na.rm = TRUE))
      }
    }
  }

  return(rmsfe)
}

# -----------------------------------------------------------------------------
# 7.5 Run the model comparison
# -----------------------------------------------------------------------------

set.seed(123)
rmsfe_comparison <- forecast_compare_models(
  Y = Y_small_ts,
  p = 13,
  h_max = 24,
  window_size = 120,
  lambda = 1.0,
  include_sum_prior = FALSE
)

saveRDS(rmsfe_comparison, "rmsfe_comparison.rds")
print(round(rmsfe_comparison[, , c(1, 3, 6, 12, 24)], 3))

# -----------------------------------------------------------------------------
# Very small lambda shrinks all lag coefficients to zero, so the BVAR forecasts
# the window mean (= random walk with drift; ratio near 1). Large lambda
# approaches the unrestricted VAR.
# -----------------------------------------------------------------------------
lambda_grid <- c(0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5)
h_show <- c(1, 6, 12, 24)
rel_rmsfe <- array(NA, dim = c(length(lambda_grid), ncol(Y_small_ts), length(h_show)),
                   dimnames = list(paste0("lambda=", lambda_grid),
                                   colnames(Y_small_ts), paste0("h", h_show)))

for (k in seq_along(lambda_grid)) {
  r <- forecast_compare_models(Y = Y_small_ts, p = 13, h_max = 24, window_size = 120,
                               lambda = lambda_grid[k], include_sum_prior = FALSE)
  rel_rmsfe[k, , ] <- (r["BVAR", , ] / r["RandomWalk", , ])[, h_show]
  cat("Done: lambda =", lambda_grid[k], "\n")
}
saveRDS(rel_rmsfe, "lambda_sensitivity.rds")

print(round(rel_rmsfe, 3))
# Best lambda for each variable and horizon
apply(rel_rmsfe, c(2, 3), function(x) lambda_grid[which.min(x)])
