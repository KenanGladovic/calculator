# Simpel lineær regression: fordelingen af hældningen β̂₁ ~ N(β₁, σ²/s_xx) og P(β̂₁ rammer forkert med mere end d)
rq2 <- function(type, a = "") list(type = type, a = a, b = "")
# Vinter 2025/26 Opg 7: alkohol og reaktionstid, ε ~ N(0, 40)
x7 <- c(0.01, 0.011, 0.011, 0.015, 0.03, 0.045, 0.055, 0.06, 0.09, 0.095)
y7 <- c(439, 447, 449, 452, 470, 498, 532, 538, 573, 603)

test_that("V25/26 Opg 7: Var = MSE = 4240.16 og standardafvigelse 65.12 med σ² under Data", {
  r <- solve_regression(x7, y7, list(rq2("mse1")), sigma2 = "40")
  sxx <- sum((x7 - mean(x7))^2)
  expect_equal(ans(r, "\\operatorname{MSE}(\\hat\\beta_1)"), 40 / sxx)
  expect_equal(ans(r, "\\operatorname{Var}(\\hat\\beta_1)"), 4240.16, tolerance = 1e-5)
  expect_equal(ans(r, "\\operatorname{sd}(\\hat\\beta_1)"), 65.12, tolerance = 1e-4)
  expect_equal(ans(r, "B(\\hat\\beta_1)"), 0)
  expect_match(ans(r, "\\hat\\beta_1 \\sim"), "N", fixed = TRUE)
  txt <- paste(vapply(r$steps, function(s) paste(s$text %||% "", s$tex %||% ""), ""), collapse = " ")
  expect_match(txt, "because the estimator is unbiased", fixed = TRUE)
  # Feltet i spørgsmålet virker stadig og vinder over feltet under Data
  r2 <- solve_regression(x7, y7, list(rq2("mse1", "40")))
  expect_equal(ans(r2, "\\operatorname{MSE}(\\hat\\beta_1)"), 40 / sxx)
})

test_that("V25/26 Opg 7: P(β̂₁ > β₁) = 1/2 af symmetri, også uden σ²", {
  for (s2 in c("40", "")) {
    r <- solve_regression(x7, y7, list(rq2("over", "")), sigma2 = s2)
    expect_equal(ans(r, "P(\\hat\\beta_1 > \\beta_1)"), 0.5)
  }
  r <- solve_regression(x7, y7, list(rq2("under", "0")))
  expect_equal(ans(r, "P(\\hat\\beta_1 < \\beta_1)"), 0.5)
  txt <- paste(vapply(r$steps, function(s) paste(s$text %||% "", s$tex %||% ""), ""), collapse = " ")
  expect_match(txt, "unknown", fixed = TRUE)
  expect_match(txt, "symmetr", fixed = TRUE)
})

test_that("V25/26 Opg 7: d = 100 overestimerer ca. 0.0623, inden for d ca. 0.8754", {
  r <- solve_regression(x7, y7, list(rq2("over", "100"), rq2("within", "100"), rq2("under", "100")), sigma2 = "40")
  expect_equal(ans(r, "P(\\hat\\beta_1 - \\beta_1 > 100)"), 0.0623, tolerance = 2e-3)
  expect_equal(ans(r, "P(|\\hat\\beta_1 - \\beta_1| < 100)"), 0.8754, tolerance = 2e-4)
  expect_equal(ans(r, "P(\\hat\\beta_1 - \\beta_1 < -100)"), ans(r, "P(\\hat\\beta_1 - \\beta_1 > 100)"))
  txt <- paste(vapply(r$steps, function(s) paste(s$text %||% "", s$tex %||% ""), ""), collapse = " ")
  expect_match(txt, "Z = \\frac{\\hat\\beta_1 - \\beta_1}{\\sqrt{\\sigma^2/s_{xx}}}", fixed = TRUE)
  expect_match(paste(r$code, collapse = "\n"), "pnorm(", fixed = TRUE)
  # d > 0 kræver σ², og "within" kræver d > 0
  expect_error(solve_regression(x7, y7, list(rq2("over", "100"))), "variance")
  expect_error(solve_regression(x7, y7, list(rq2("within", "0")), sigma2 = "40"), "d > 0")
})

test_that("Sommer 2025 Opg 8.2: σ² = 50 under Data giver MSE = 50/1500 = 0.0333", {
  x <- seq(1970, 2010, by = 5)
  y <- c(373, 298, 125, 252, 372, 451, 591, 679, 503)
  r <- solve_regression(x, y, list(rq2("mse1")), sigma2 = "50")
  expect_equal(ans(r, "\\operatorname{MSE}(\\hat\\beta_1)"), 50 / 1500)
  r <- solve_regression(x, y, list(rq2("mse0")), sigma2 = "50")
  X <- cbind(1, x)
  expect_equal(ans(r, "\\operatorname{MSE}(\\hat\\beta_0)"), 50 * solve(t(X) %*% X)[1, 1])
})
