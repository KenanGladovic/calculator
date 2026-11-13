# Kapitel 6 og 7: min, maks, summer og normalapproksimation

test_that("kapitel 6: min, maks, summer og tilfældige summer", {
  # Afleveringsopgave 9: min af Exponential(λ₁) og Exponential(λ₂) med bogstaver
  r <- solve_minmax("exponential", "lambda1, lambda2", "min")
  expect_identical(ans(r, "Y"), "\\text{Exponential}(\\lambda_{1} + \\lambda_{2})")
  # Vinter 2019/20 Opg 9: n ens Exponential(λ)
  r <- solve_minmax("exponential", "lambda", "min", n_txt = "n")
  expect_identical(ans(r, "E[Y]"), "\\frac{1}{n\\lambda}")
  r <- solve_minmax("exponential", "2", "min", n_txt = "3")
  expect_equal(ans(r, "E[Y]"), 1 / 6)
  # Vinter 2022/23 Opg 8: min af Geometric(p) og Geometric(q)
  r <- solve_minmax("geometric", "p, q", "min")
  expect_identical(ans(r, "Y"), "\\text{Geometric}(1 - (1 - p)(1 - q))")
  r <- solve_minmax("geometric", "1/2, 1/3", "min")
  expect_equal(ans(r, "p_Y"), 1 - (1/2) * (2/3))
  # Maks af Exp(1) og Exp(2): E = 1 + 1/2 - 1/3
  r <- solve_minmax("exponential", "1, 2", "max")
  expect_equal(ans(r, "E[Y]"), 1 + 1/2 - 1/3, tolerance = 1e-8)
  # Sætning B
  expect_identical(ans(solve_sum("gamma", "1, 2", "3"), "S"), "\\text{Gamma}(3, 3)")
  expect_identical(ans(solve_sum("exponential", "2", "lambda"), "S"), "\\text{Gamma}(2, \\lambda)")
  expect_identical(ans(solve_sum("poisson", "lambda1, lambda2"), "S"), "\\text{Poisson}(\\lambda_{1} + \\lambda_{2})")
  # Vinter 2020/21 Opg 10: V = Σ_{i=0}^X Yᵢ med X ~ Binomial(n, p) og Yᵢ ~ Geometric(r): E[V] = (np + 1)/r
  r <- solve_random_sum(list(kind = "dist", dist = "binomial", P = list(n = 10, p = 0.3)), list(kind = "dist", dist = "geometric", P = list(p = 0.5)), start = 0)
  expect_equal(ans(r, "E[V]"), (10 * 0.3 + 1) / 0.5)
})

test_that("kapitel 7: normalapproksimation og mindste n", {
  # Vinter 2022/23 Opg 1: Poisson(500) mellem 490 og 510
  r <- solve_clt("poisson", list(lambda = 500), 1, "sum", 490, 510)
  expect_equal(v(r, 1), ppois(510, 500) - ppois(489, 500))
  expect_equal(v(r, 2), pnorm(10 / sqrt(500)) - pnorm(-10 / sqrt(500)))
  expect_equal(v(r, 3), pnorm(10.5 / sqrt(500)) - pnorm(-10.5 / sqrt(500)))
  # Vinter 2020/21 Opg 6: mindst 3050 med Poisson(3000)
  r <- solve_clt("poisson", list(lambda = 3000), 1, "sum", 3050, Inf)
  expect_equal(v(r, 1), 1 - ppois(3049, 3000))
  # Sommer 2022 Opg 3: 180 eller færre med Poisson(200), og < omskrives til ≤
  r <- solve_clt("poisson", list(lambda = 200), 1, "sum", -Inf, 181, b_op = "lt")
  expect_equal(v(r, 1), ppois(180, 200))
  # Sum af 10 Exponential(2) er Gamma(10, 2) (Sætning B)
  r <- solve_clt("exponential", list(lambda = 2), 10, "mean", 0.4, Inf)
  expect_equal(v(r, 1), 1 - pgamma(4, 10, 2))
  # Sommer 2018 Opg 6: n så X̄ er højst 0.4 fra μ med 95 % sikkerhed, N(μ, 1)
  expect_equal(v(solve_min_n_mean(1, 0.4, 0.95)), 25)
})
