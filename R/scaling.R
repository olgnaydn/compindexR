#' Normalization and standardization techniques
#'
#' @name scaling
#' @description Scales numeric indicator columns using min-max normalization,
#'   z-score standardization, or rank transformation, with validation for
#'   missing values and zero-variance columns.
#'
#' @param x A numeric data frame or matrix of diagnostic variables.
#' @param method Scaling method: `"min-max"` (default), `"standardization"`
#'   (or alias `"z-score"`), `"rank"`, or `"none"`.
#'
#' @return A data frame of scaled diagnostic variables preserving column names.
#' @export
#' @examples
#' x <- data.frame(a = c(1, 2, 4, 8), b = c(10, 20, 30, 40))
#' scaling(x, method = "min-max")
scaling <- function(x, method = "min-max") {
  if (!is.data.frame(x) && !is.matrix(x)) {
    stop("`x` must be a data.frame or matrix.")
  }
  x_df <- as.data.frame(x, check.names = FALSE)
  if (ncol(x_df) < 1 || nrow(x_df) < 2) {
    stop("`x` must have at least 2 rows and 1 column.")
  }
  if (!all(vapply(x_df, is.numeric, logical(1)))) {
    stop("All columns in `x` must be numeric. Remove ID/text columns before scaling.")
  }
  if (any(!is.finite(as.matrix(x_df)))) {
    stop("`x` contains NA, NaN, or infinite values. Impute or omit missing observations first.")
  }

  col_sds <- vapply(x_df, stats::sd, numeric(1))
  if (any(col_sds == 0)) {
    zero_cols <- colnames(x_df)[col_sds == 0]
    stop(sprintf("Zero-variance (constant) column(s) detected: %s", paste(zero_cols, collapse = ", ")))
  }

  method <- match.arg(method, choices = c("min-max", "standardization", "z-score", "rank", "none"))

  if (method == "min-max") {
    x_new <- lapply(x_df, function(v) (v - min(v)) / (max(v) - min(v)))
  } else if (method %in% c("standardization", "z-score")) {
    x_new <- lapply(x_df, function(v) (v - mean(v)) / stats::sd(v))
  } else if (method == "rank") {
    n <- nrow(x_df)
    x_new <- lapply(x_df, function(v) (rank(v, ties.method = "average") - 1) / (n - 1))
  } else {
    x_new <- x_df
  }

  res <- as.data.frame(x_new, check.names = FALSE)
  colnames(res) <- colnames(x_df)
  return(res)
}
