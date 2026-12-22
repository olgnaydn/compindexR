#' Calculate composite indicator via SQP weight optimization and iterative variable reduction
#'
#' @name calc_compindex
#' @description Scales input indicators, optimizes weights via SQP to match target
#'   normalized sensitivity indices, and—whenever target tolerance bounds are not
#'   satisfied—iteratively excludes one variable per step (either the variable with
#'   the highest VIF when `vif_based_calc = TRUE`, or the lowest normalized sensitivity
#'   index when `vif_based_calc = FALSE`) until convergence or two variables remain.
#'
#' @param x A numeric data frame or matrix of polarity-aligned diagnostic variables.
#' @param avg_type Aggregation rule: `"simple"` (default), `"geometric"`, or `"harmonic"`.
#' @param scaling_method Scaling rule: `"min-max"` (default), `"standardization"`
#'   (or `"z-score"`), `"rank"`, or `"none"`.
#' @param vif_based_calc Logical; if `TRUE`, iteratively excludes the non-protected
#'   variable with the highest VIF when normalized sensitivity bounds are violated.
#' @param si_diff Numeric tolerance (`0 < si_diff < 1`) around target normalized
#'   sensitivity `tilde{S}_i^*` (default `0.05`).
#' @param w0 Optional initial weight vector for the full `d`-variable optimization.
#' @param target_si Optional target normalized sensitivity vector of length `ncol(x)`.
#'   Defaults to equal importance (`1 / ncol(x_k)` at each step `k`).
#' @param protected_vars Optional character vector of column names (or integer indices)
#'   that must not be excluded during variable reduction.
#' @param round_digits Integer number of decimal places used when rounding `S_i` and
#'   normalized `tilde{S}_i` in the stopping check (`3` by default for backward
#'   compatibility with v0.1.4; set `NULL` for unrounded double precision).
#' @param tol Solver tolerance passed to `ci_optimizer` / `pracma::fmincon` (default `1e-4`).
#' @param zero_floor Positive floor for geometric/harmonic aggregation (default `1e-6`).
#'
#' @return A named list containing:
#'   `no_of_iteration`, `si_all`, `x_excluded_all`, `vif_all`, `weights_all`,
#'   `x_all`, `ci`, and `obj_all`.
#' @export
#' @examples
#' set.seed(123)
#' x <- data.frame(v1 = runif(25), v2 = runif(25), v3 = runif(25), v4 = runif(25))
#' res <- calc_compindex(x, avg_type = "simple", scaling_method = "min-max", si_diff = 0.05)
calc_compindex <- function(x,
                           avg_type = "simple",
                           scaling_method = "min-max",
                           vif_based_calc = FALSE,
                           si_diff = 0.05,
                           w0 = NULL,
                           target_si = NULL,
                           protected_vars = NULL,
                           round_digits = 3,
                           tol = 1e-04,
                           zero_floor = 1e-6) {
  if (!is.numeric(si_diff) || length(si_diff) != 1 || si_diff <= 0 || si_diff >= 1) {
    stop("`si_diff` must be a single numeric scalar strictly between 0 and 1.")
  }

  x_df <- as.data.frame(x, check.names = FALSE)
  if (ncol(x_df) < 2) {
    stop("`x` must contain at least 2 diagnostic variables.")
  }
  if (vif_based_calc && nrow(x_df) <= ncol(x_df)) {
    stop("When `vif_based_calc = TRUE`, `nrow(x)` must strictly exceed `ncol(x)` to avoid singular auxiliary regressions.")
  }

  if (is.numeric(protected_vars)) {
    protected_names <- colnames(x_df)[protected_vars]
  } else if (is.character(protected_vars)) {
    missing_prot <- setdiff(protected_vars, colnames(x_df))
    if (length(missing_prot) > 0) {
      stop(sprintf("Protected variable(s) not found in `x`: %s", paste(missing_prot, collapse = ", ")))
    }
    protected_names <- protected_vars
  } else {
    protected_names <- character(0)
  }

  target_vec <- NULL
  if (!is.null(target_si)) {
    if (length(target_si) != ncol(x_df) || any(target_si < 0) || sum(target_si) <= 0) {
      stop("`target_si` must be a non-negative numeric vector of length `ncol(x)` with positive sum.")
    }
    target_vec <- as.numeric(target_si) / sum(target_si)
    names(target_vec) <- colnames(x_df)
  }

  compute_vif_vec <- function(df_sub) {
    mat <- as.matrix(df_sub)
    d_sub <- ncol(mat)
    v_out <- numeric(d_sub)
    names(v_out) <- colnames(df_sub)
    for (j in seq_len(d_sub)) {
      r2_j <- summary(stats::lm(mat[, j] ~ mat[, -j, drop = FALSE]))$r.squared
      v_out[j] <- if (r2_j >= 1 - 1e-12) Inf else 1 / (1 - r2_j)
    }
    v_out
  }

  eval_si <- function(df_sub, w_vec) {
    mat <- as.matrix(df_sub)
    y_vec <- calc_average(mat, avg_type = avg_type, weights = w_vec, zero_floor = zero_floor)$ci
    d_sub <- ncol(mat)
    si_raw <- numeric(d_sub)
    for (j in seq_len(d_sub)) {
      r2 <- summary(stats::lm(y_vec ~ mat[, j]))$r.squared
      si_raw[j] <- if (is.null(round_digits)) r2 else round(r2, round_digits)
    }
    si_norm <- if (sum(si_raw) > 0) si_raw / sum(si_raw) else rep(0, d_sub)
    if (!is.null(round_digits)) {
      si_norm <- round(si_norm, round_digits)
    }
    list(y = y_vec, si = matrix(si_raw, ncol = 1), si_normalized = matrix(si_norm, ncol = 1))
  }

  get_current_target <- function(cols_curr) {
    if (is.null(target_vec)) {
      rep(1 / length(cols_curr), length(cols_curr))
    } else {
      t_sub <- target_vec[cols_curr]
      t_sub / sum(t_sub)
    }
  }

  x_scaled <- scaling(x_df, method = scaling_method)
  si_ini <- si_linear(x_scaled, avg_type = avg_type)

  curr_target <- get_current_target(colnames(x_scaled))
  we_opt_ini <- ci_optimizer(
    x_scaled,
    w0 = w0,
    target_si = curr_target,
    avg_type = avg_type,
    tol = tol,
    zero_floor = zero_floor
  )

  eval0 <- eval_si(x_scaled, we_opt_ini$par)
  si <- eval0$si
  si_normalized <- eval0$si_normalized

  x_all <- list(x0 = x_scaled)
  weight_all <- list(w0 = data.frame(we_opt_new.par = we_opt_ini$par))
  colnames(weight_all$w0) <- "we_opt_ini.par"
  si_all <- list(
    si_initial = data.frame(si_ini),
    si0 = data.frame(si = as.numeric(si), si_normalized = as.numeric(si_normalized))
  )
  get_obj_val <- function(opt) {
    v <- if (!is.null(opt$value)) opt$value else opt$fn
    if (length(v) == 0) NA_real_ else as.numeric(v)[1]
  }
  obj_all <- c(step0 = get_obj_val(we_opt_ini))

  we_opt_curr <- we_opt_ini
  x_new <- x_scaled
  x_excluded <- NULL
  vif_all <- NULL
  iter <- 0L
  max_removals <- ncol(x_scaled) - 2L

  if (max_removals >= 1L) {
    for (i in seq_len(max_removals)) {
      curr_target <- get_current_target(colnames(x_new))
      upper_threshold <- curr_target + si_diff
      lower_threshold <- curr_target - si_diff

      in_bounds <- all(as.numeric(si_normalized) >= lower_threshold &
                         as.numeric(si_normalized) <= upper_threshold)
      if (in_bounds) break

      eligible_idx <- which(!(colnames(x_new) %in% protected_names))
      if (length(eligible_idx) == 0L) break

      if (vif_based_calc) {
        vif_calc <- compute_vif_vec(x_new)
        if (is.null(vif_all)) vif_all <- list()
        vif_all[[paste0("vif", i)]] <- data.frame(vif_calc = vif_calc)
        sub_pick <- which.max(vif_calc[eligible_idx])[1]
        ind_exclude <- eligible_idx[sub_pick]
      } else {
        si_vals <- as.numeric(si_normalized)[eligible_idx]
        sub_pick <- which(si_vals == min(si_vals))[1]
        ind_exclude <- eligible_idx[sub_pick]
      }

      col_excluded <- colnames(x_new)[ind_exclude]
      x_new <- x_new[, -ind_exclude, drop = FALSE]
      x_excluded <- rbind(x_excluded, col_excluded)
      x_all[[paste0("x", i)]] <- x_new

      curr_target <- get_current_target(colnames(x_new))
      we_opt_curr <- ci_optimizer(
        x_new,
        w0 = NULL,
        target_si = curr_target,
        avg_type = avg_type,
        tol = tol,
        zero_floor = zero_floor
      )

      w_df <- data.frame(we_opt_curr$par)
      colnames(w_df) <- "we_opt_new.par"
      weight_all[[paste0("w", i)]] <- w_df
      obj_all[paste0("step", i)] <- get_obj_val(we_opt_curr)

      eval_i <- eval_si(x_new, we_opt_curr$par)
      si <- eval_i$si
      si_normalized <- eval_i$si_normalized
      si_all[[paste0("si", i)]] <- data.frame(
        si = as.numeric(si),
        si_normalized = as.numeric(si_normalized)
      )
      iter <- i
    }
  }

  if (!is.null(x_excluded)) row.names(x_excluded) <- NULL
  ci_vec <- calc_average(
    x_new,
    avg_type = avg_type,
    weights = we_opt_curr$par,
    zero_floor = zero_floor
  )$ci
  ranks <- rank(-ci_vec)
  ci_sorted <- data.frame(ci = ci_vec, ranks = ranks)

  return(list(
    no_of_iteration = if (iter == 0L) 1L else iter,
    si_all = si_all,
    x_excluded_all = x_excluded,
    vif_all = vif_all,
    weights_all = weight_all,
    x_all = x_all,
    ci = ci_sorted,
    obj_all = obj_all
  ))
}
