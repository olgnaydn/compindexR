#' Calculate first-order sensitivity indices using linear regression
#'
#' @name si_linear
#' @description Computes unnormalized (`S_i`) and normalized (`S_i / sum(S_i)`)
#'   linear first-order sensitivity indices under equal baseline weights.
#'
#' @param x A numeric data frame or matrix.
#' @param avg_type Aggregation rule: `"simple"`, `"geometric"`, or `"harmonic"`.
#'
#' @return A named list with elements `si` and `si_normalized`.
#' @export
#' @examples
#' x <- data.frame(a = runif(20), b = runif(20), c = runif(20))
#' si_linear(x, avg_type = "simple")
si_linear <- function(x, avg_type = "simple") {
  y <- calc_average(x, avg_type = avg_type)
  x_mat <- as.matrix(x)
  d <- ncol(x_mat)
  s_i <- matrix(0, nrow = d, ncol = 1)

  for (i in seq_len(d)) {
    m <- stats::lm(y$ci ~ x_mat[, i])
    s_i[i, 1] <- summary(m)$r.squared
  }

  si_normalized <- if (sum(s_i) > 0) s_i / sum(s_i) else s_i
  colnames(s_i) <- "si"
  colnames(si_normalized) <- "si_normalized"
  return(list(si = s_i, si_normalized = si_normalized))
}
