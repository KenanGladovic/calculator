# Kapitel 8.2: bias og MSE for en estimator, når observationerne har en egen tæthed f(x; θ)

test_that("kap. 8: estimator med egen tæthed (V18/19 Opg 6)", {
  # f(x) = 2x/θ² på (0, θ), Θ̂ = (3/2)·X̄. E[X₁] = 2θ/3, Var(X₁) = θ²/18, Θ̂ er unbiased, MSE = θ²/(8n)
  r <- solve_estimator_density("2*x/theta^2", "0", "theta", "n", "3/2*xbar")
  expect_identical(r$main, 0)
  expect_match(ans(r, "E[X_1]"), "\\frac{2}{3} \\theta", fixed = TRUE)
  expect_match(ans(r, "\\operatorname{Var}(X_1)"), "\\frac{1}{18} \\theta^{2}", fixed = TRUE)
  expect_identical(ans(r, "B(\\hat\\theta)"), "0")
  # MSE-udtrykket regnet ud for θ = 2 og n = 5 skal være θ²/(8n) = 0.1
  expect_equal(r$check$mse(theta = 2, n = 5), 0.1, tolerance = 1e-10)
  # En biased estimator: Θ̂ = X̄ har bias 2θ/3 − θ = −θ/3
  r <- solve_estimator_density("2*x/theta^2", "0", "theta", "n", "xbar")
  expect_match(ans(r, "B(\\hat\\theta)"), "-\\frac{\\theta}{3}", fixed = TRUE)
  expect_equal(r$check$mse(theta = 3, n = 4), 9 / 18 / 4 + 1, tolerance = 1e-10)
})

test_that("kap. 8: estimator med egen tæthed, θ i eksponenten (S23 Opg 5)", {
  # f(x) = θ/(1 − θ)·x^((2θ − 1)/(1 − θ)) på (0, 1): E[X̄] = θ (unbiased), og for θ = 1/2 er MSE(X̄) = 1/(12n)
  r <- solve_estimator_density("theta/(1 - theta)*x^((2*theta - 1)/(1 - theta))", "0", "1", "n", "xbar", theta0 = 0.5)
  expect_match(ans(r, "E[X_1]"), "\\theta", fixed = TRUE)
  expect_identical(ans(r, "B(\\hat\\theta)"), "0")
  expect_match(ans(r, "\\operatorname{MSE}(\\hat\\theta) \\text{ for }"), "\\frac{1}{12n}", fixed = TRUE)   # MSE ved θ = 1/2
  expect_equal(r$check$var_at, 1 / 12, tolerance = 1e-8)
})

test_that("kap. 8: estimator med egen tæthed, fejl i input", {
  expect_error(solve_estimator_density("x/theta", "0", "theta", "n", "xbar"), "integrates")
  expect_error(solve_estimator_density("2*x", "0", "1", "n", "xbar"), "theta")
})
