#' Calculate weighted or unweighted composite averages
#'
#' @name calc_average
#' @description Aggregates a data frame of diagnostic variables using arithmetic
#'   (`"simple"`), `"geometric"`, or `"harmonic"` aggregation.
#'
#' @param x A numeric data frame or matrix.
#' @param avg_type Aggregation rule: `"simple"` (arithmetic, default),
#'   `"geometric"`, or `"harmonic"`.
#' @param weights Optional numeric weight vector of length `ncol(x)` summing to 1.
#'   Defaults to equal weights (`1 / ncol(x)`).
#' @param zero_floor Small positive constant (`1e-6` by default) substituted for
#'   zeros in geometric and harmonic aggregation after non-positivity checks.
#'
#' @return A single-column data frame named `"ci"`.
#' @export
#' @examples
#' x <- data.frame(a = runif(20, 0.1, 1), b = runif(20, 0.1, 1))
#' calc_average(x, avg_type = "simple")
#' calc_average(x, avg_type = "geometric")
#' calc_average(x, avg_type = "harmonic")
calc_average <- function(x, avg_type = "simple", weights = NULL, zero_floor = 1e-6) {
  if (!is.data.frame(x) && !is.matrix(x)) {
    stop("`x` must be a data.frame or matrix.")
  }
  x_mat <- as.matrix(x)
  if (!is.numeric(x_mat) || any(!is.finite(x_mat))) {
    stop("`x` must contain finite numeric values.")
  }
  avg_type <- match.arg(avg_type, choices = c("simple", "geometric", "harmonic"))

  d <- ncol(x_mat)
  if (is.null(weights)) {
    w <- rep(1 / d, d)
  } else {
    w <- as.numeric(weights)
    if (length(w) != d) stop("Length of `weights` must equal `ncol(x)`.")
    if (any(w < 0) || sum(w) <= 0) stop("`weights` must be non-negative with positive sum.")
    w <- w / sum(w)
  }

  if (avg_type == "simple") {
    ci_vec <- as.numeric(x_mat %*% w)
  } else if (avg_type == "geometric") {
    if (any(x_mat < 0)) {
      min_val <- min(x_mat)
      x_pos <- x_mat - min_val + zero_floor
    } else {
      x_pos <- pmax(x_mat, zero_floor)
    }
    ci_vec <- as.numeric(exp(log(x_pos) %*% w))
  } else if (avg_type == "harmonic") {
    if (any(x_mat < 0)) {
      min_val <- min(x_mat)
      x_pos <- x_mat - min_val + zero_floor
    } else {
      x_pos <- pmax(x_mat, zero_floor)
    }
    ci_vec <- as.numeric(1 / ((1 / x_pos) %*% w))
  }

  y <- data.frame(ci = ci_vec)
  row.names(y) <- NULL
  return(y)
}
