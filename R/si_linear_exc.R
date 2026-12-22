#' Calculate leave-one-out linear R-squared contributions
#'
#' @name si_linear_exc
#' @description Computes multivariate R-squared when regressing the composite
#'   indicator on all variables except `X_i` (`x[, -i]`), enabling decomposition
#'   into uncorrelated (`S_i^u = 1 - R_{-i}^2` for linear models) and correlated parts.
#'
#' @param x A numeric data frame or matrix with at least 2 columns.
#' @param avg_type Aggregation rule: `"simple"`, `"geometric"`, or `"harmonic"`.
#'
#' @return A named list with elements `si` and `si_normalized`.
#' @export
#' @examples
#' x <- data.frame(a = runif(20), b = runif(20), c = runif(20))
#' si_linear_exc(x, avg_type = "simple")
si_linear_exc <- function(x, avg_type = "simple") {
  y <- calc_average(x, avg_type = avg_type)
  x_mat <- as.matrix(x)
  d <- ncol(x_mat)
  if (d < 2) stop("`si_linear_exc` requires at least 2 columns.")
  s_i_exc <- matrix(0, nrow = d, ncol = 1)

  for (i in seq_len(d)) {
    xx <- x_mat[, -i, drop = FALSE]
    m <- stats::lm(y$ci ~ xx)
    s_i_exc[i, 1] <- summary(m)$r.squared
  }

  si_normalized <- if (sum(s_i_exc) > 0) s_i_exc / sum(s_i_exc) else s_i_exc
  return(list(si = s_i_exc, si_normalized = si_normalized))
}
