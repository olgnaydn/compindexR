#' Calculate sensitivity indices after VIF threshold filtering
#'
#' @name si_linear_exc_vif
#' @description Computes predictor Variance Inflation Factors directly from
#'   auxiliary linear regressions (`X_i ~ X_{-i}`), excludes variables above
#'   `vif_threshold`, and computes linear sensitivity indices on remaining variables.
#'
#' @param x A numeric data frame or matrix.
#' @param avg_type Aggregation rule: `"simple"`, `"geometric"`, or `"harmonic"`.
#' @param vif_threshold Numeric VIF cutoff above which variables are excluded (default `4.5`).
#'
#' @return A named list with `vif_calc`, `vif_index`, `si`, and `si_normalized`.
#' @export
#' @examples
#' x <- data.frame(a = runif(20), b = runif(20), c = runif(20))
#' si_linear_exc_vif(x, avg_type = "simple", vif_threshold = 4.5)
si_linear_exc_vif <- function(x, avg_type = "simple", vif_threshold = 4.5) {
  x_df <- as.data.frame(x, check.names = FALSE)
  x_mat <- as.matrix(x_df)
  n <- nrow(x_mat)
  d <- ncol(x_mat)
  if (d < 2) stop("`si_linear_exc_vif` requires at least 2 columns.")
  if (n <= d) {
    stop("Number of observations `nrow(x)` must exceed `ncol(x)` to compute finite VIFs.")
  }

  vif_calc <- numeric(d)
  names(vif_calc) <- colnames(x_df)
  for (j in seq_len(d)) {
    m_aux <- stats::lm(x_mat[, j] ~ x_mat[, -j, drop = FALSE])
    r2_j <- summary(m_aux)$r.squared
    vif_calc[j] <- if (r2_j >= 1 - 1e-12) Inf else 1 / (1 - r2_j)
  }

  y <- calc_average(x_df, avg_type = avg_type)
  vif_index <- which(vif_calc > vif_threshold)

  if (length(vif_index) > 0 && length(vif_index) < d) {
    x_n <- x_df[, -vif_index, drop = FALSE]
  } else {
    x_n <- x_df
  }

  x_n_mat <- as.matrix(x_n)
  d_n <- ncol(x_n_mat)
  si <- matrix(0, nrow = d_n, ncol = 1)
  for (i in seq_len(d_n)) {
    m <- stats::lm(y$ci ~ x_n_mat[, i])
    si[i, 1] <- summary(m)$r.squared
  }
  si_normalized <- if (sum(si) > 0) si / sum(si) else si

  return(list(
    vif_calc = vif_calc,
    vif_index = vif_index,
    si = si,
    si_normalized = si_normalized
  ))
}
