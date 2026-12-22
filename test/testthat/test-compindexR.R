library(testthat)
library(compindexR)

test_that("scaling validates edge cases and supports all methods", {
  df <- data.frame(a = c(1, 2, 3, 4), b = c(10, 20, 40, 80))
  expect_equal(min(scaling(df, "min-max")$a), 0)
  expect_equal(max(scaling(df, "min-max")$b), 1)
  expect_equal(mean(scaling(df, "standardization")$a), 0, tolerance = 1e-12)
  expect_equal(scaling(df, "standardization"), scaling(df, "z-score"))
  expect_equal(range(scaling(df, "rank")$a), c(0, 1))

  expect_error(scaling(data.frame(a = c(1, 1, 1), b = 1:3)), "Zero-variance")
  expect_error(scaling(data.frame(a = c(1, NA, 3), b = 1:3)), "NA")
})

test_that("calc_average works for simple, geometric, and harmonic means", {
  df <- data.frame(a = c(0.2, 0.5, 0.8), b = c(0.4, 0.5, 0.9))
  for (m in c("simple", "geometric", "harmonic")) {
    out <- calc_average(df, avg_type = m)
    expect_s3_class(out, "data.frame")
    expect_named(out, "ci")
    expect_equal(nrow(out), 3)
  }
})

test_that("Analytical verification: orthogonal indicators recover w_i proportional to 1/sd_i", {
  # Construct exact sample-orthogonal columns with unequal std devs sigma = (1, 2, 4)
  u1 <- scale(sin(1:40))[, 1]
  u2_raw <- cos(1:40)
  u2 <- scale(resid(lm(u2_raw ~ u1)))[, 1]
  u3_raw <- (1:40)^2
  u3 <- scale(resid(lm(u3_raw ~ u1 + u2)))[, 1]

  sigmas <- c(1, 2, 4)
  X_orth <- data.frame(x1 = sigmas[1] * u1, x2 = sigmas[2] * u2, x3 = sigmas[3] * u3)
  # Theoretical exact weights for equal R^2 = 1/3: w_i* proportional to 1 / sigma_i
  w_exact <- (1 / sigmas) / sum(1 / sigmas)

  opt <- ci_optimizer(X_orth, tol = 1e-8)
  expect_equal(as.numeric(opt$par), w_exact, tolerance = 1e-3)
})

test_that("Perfect collinearity and protected_vars are handled safely", {
  set.seed(7)
  x1 <- runif(30)
  x2 <- x1 # exact duplicate -> VIF = Inf
  x3 <- runif(30)
  x4 <- runif(30)
  df_col <- data.frame(x1 = x1, x2 = x2, x3 = x3, x4 = x4)

  res <- calc_compindex(df_col, vif_based_calc = TRUE, si_diff = 0.001, protected_vars = "x1")
  expect_true("x1" %in% colnames(res$x_all[[length(res$x_all)]]))
  expect_true("x2" %in% res$x_excluded_all[, 1])
})
