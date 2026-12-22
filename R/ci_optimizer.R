#' SQP weight optimization for target normalized sensitivity alignment
#'
#' @name ci_optimizer
#' @description Solves the constrained nonlinear least-squares weight calibration
#'   problem via Sequential Quadratic Programming (`pracma::fmincon` / `NlcOptim::solnl`).
#'
#' @param x A numeric data frame or matrix of scaled diagnostic variables.
#' @param w0 Optional starting weight vector of length `ncol(x)`. Defaults to uniform `1/ncol(x)`.
#' @param target_si Optional target normalized sensitivity vector of length `ncol(x)`.
#'   Defaults to equal target importance `1/ncol(x)`.
#' @param avg_type Aggregation method used inside objective evaluation:
#'   `"simple"` (default), `"geometric"`, or `"harmonic"`.
#' @param lb_val Scalar lower bound per weight (default `1e-4`).
#' @param ub_val Scalar upper bound per weight (default `0.9999`).
#' @param tol Convergence tolerance passed to `pracma::fmincon` (default `1e-4`).
#' @param zero_floor Positive floor for geometric/harmonic aggregation (default `1e-6`).
#'
#' @return The optimization result list returned by `pracma::fmincon`.
#' @export
#' @examples
#' set.seed(42)
#' x <- data.frame(a = runif(25), b = runif(25), c = runif(25))
#' res <- ci_optimizer(x)
#' res$par
ci_optimizer <- function(x,
                         w0 = NULL,
                         target_si = NULL,
                         avg_type = "simple",
                         lb_val = 0.0001,
                         ub_val = 0.9999,
                         tol = 1e-04,
                         zero_floor = 1e-6) {
  x_mat <- as.matrix(x)
  d <- ncol(x_mat)
  if (d < 2) {
    stop("`ci_optimizer` requires at least 2 variables.")
  }
  avg_type <- match.arg(avg_type, choices = c("simple", "geometric", "harmonic"))

  if (is.null(w0)) {
    x0 <- rep(1 / d, d)
  } else {
    x0 <- as.numeric(w0)
    if (length(x0) != d) stop("Length of `w0` must equal `ncol(x)`.")
    x0 <- pmin(pmax(x0, lb_val), ub_val)
    x0 <- x0 / sum(x0)
  }

  if (is.null(target_si)) {
    s_d <- rep(1 / d, d)
  } else {
    s_d <- as.numeric(target_si)
    if (length(s_d) != d || any(s_d < 0) || sum(s_d) <= 0) {
      stop("`target_si` must be a non-negative vector of length `ncol(x)` with positive sum.")
    }
    s_d <- s_d / sum(s_d)
  }

  objective_function <- function(w_w) {
    we <- as.numeric(w_w)
    if (avg_type == "simple") {
      x_w <- as.numeric(x_mat %*% we)
    } else {
      x_w <- calc_average(x_mat, avg_type = avg_type, weights = we, zero_floor = zero_floor)$ci
    }

    if (stats::var(x_w) == 0) {
      return(1e6)
    }

    s_i <- numeric(d)
    for (i in seq_len(d)) {
      m <- stats::lm(x_w ~ x_mat[, i])
      s_i[i] <- summary(m)$r.squared
    }

    sum_si <- sum(s_i)
    if (sum_si <= 0) {
      return(1e6)
    }
    s_i_norm <- s_i / sum_si
    sum((s_i_norm - s_d)^2)
  }

  Aeq1 <- matrix(1, nrow = 1, ncol = d)
  beq1 <- 1
  lb <- rep(lb_val, d)
  ub <- rep(ub_val, d)

  res <- pracma::fmincon(
    x0 = x0,
    fn = objective_function,
    lb = lb,
    ub = ub,
    Aeq = Aeq1,
    beq = beq1,
    tol = tol
  )
  res$par <- as.numeric(res$par)
  return(res)
}
