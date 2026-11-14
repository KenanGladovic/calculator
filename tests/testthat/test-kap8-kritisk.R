# Kapitel 8.4: test med kritisk værdi c, signifikansniveau, type II-fejl og styrke.
# Facit fra [IPSR] Example 8.23 og de gamle eksamenssæt, regnet med R's fordelingsfunktioner

test_that("kap. 8.4: kritisk værdi og type II-fejl ([IPSR] Example 8.23)", {
  # X ~ N(θ, 1/9), H₀: θ = 0 mod H₁: θ = 1, accepter H₀ hvis X ≤ c. α = 0.05 giver c = Φ⁻¹(0.95)/3 = 0.548
  r <- solve_crit_test("normal", p0 = 0, p1 = 1, sigma2 = 1 / 9, n = 1, alpha = 0.05)
  expect_equal(ans(r, "c"), qnorm(0.95) / 3)
  expect_equal(ans(r, "\\beta"), pnorm(3 * (qnorm(0.95) / 3 - 1)))       # β = Φ(3(c − 1)) = 0.088
  expect_equal(round(ans(r, "\\beta"), 3), 0.088)
  expect_equal(ans(r, "\\text{Styrke}"), 1 - ans(r, "\\beta"))
  expect_identical(r$main, 0)
  # (d) α = 0.01 giver c = 0.775, og x = 0.6 ligger under: H₀ kan ikke forkastes
  r <- solve_crit_test("normal", p0 = 0, p1 = 1, sigma2 = 1 / 9, n = 1, alpha = 0.01, obs = 0.6)
  expect_equal(round(ans(r, "c"), 3), 0.775)
  expect_identical(ans(r, "H_0"), "\\text{accepteres}")
  # (e) c = 0.452 er givet: α = 1 − Φ(3 · 0.452) = 0.0875
  r <- solve_crit_test("normal", p0 = 0, p1 = 1, sigma2 = 1 / 9, n = 1, crit = 0.452)
  expect_equal(ans(r, "\\alpha"), 1 - pnorm(3 * 0.452))
  expect_equal(round(ans(r, "\\beta"), 2), 0.05)
})

test_that("kap. 8.4: én observation (V18/19 Opg 7, V21/22 Opg 6, S25 Opg 7)", {
  # Vinter 2018/19 Opg 7: X ~ Exponential(λ), H₀: λ = 2, accepter hvis X ≤ c, α = 0.05, x = 2.3
  r <- solve_crit_test("exponential", p0 = 2, alpha = 0.05, obs = 2.3)
  expect_equal(ans(r, "c"), -log(0.05) / 2)
  expect_identical(ans(r, "H_0"), "\\text{forkastes}")
  expect_error(ans(r, "\\beta"))                                          # H₁: λ < 2 er sammensat: ingen styrke uden en værdi
  # Sommer 2025 Opg 7: X ~ χ²(θ), H₀: θ = 1 mod H₁: θ = 7, α = 0.06, x = 3.74
  r <- solve_crit_test("chisq", p0 = 1, p1 = 7, alpha = 0.06, obs = 3.74)
  cc <- qchisq(0.94, 1)
  expect_equal(ans(r, "c"), cc)
  expect_identical(ans(r, "H_0"), "\\text{forkastes}")
  expect_equal(ans(r, "\\text{Styrke}"), 1 - pchisq(cc, 7))
  expect_match(paste(r$code, collapse = "\n"), "qchisq(1 - 0.06, df = 1)", fixed = TRUE)
  # Vinter 2021/22 Opg 6: tæthed 2x under H₀ og 3x² under H₁ på (0, 1): c = √0.95, styrke 1 − 0.95^{3/2}
  r <- solve_crit_test("custom", f0 = "2*x", f1 = "3*x^2", lo = 0, hi = 1, alpha = 0.05)
  expect_equal(ans(r, "c"), sqrt(0.95), tolerance = 1e-8)
  expect_equal(ans(r, "\\text{Styrke}"), 1 - 0.95^1.5, tolerance = 1e-8)
  tex <- paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = " ")
  expect_match(tex, "1 - {c}^{2}", fixed = TRUE)                         # P(X > c | H₀) står som formel i c
  expect_match(tex, "\\sqrt{0.95}", fixed = TRUE)
  # Omvendt test: accepter H₀ hvis X ≥ c. Exponential(2): P(X < c) = 1 − e^{−2c} = 0.05
  r <- solve_crit_test("exponential", p0 = 2, p1 = 4, accept = "ge", alpha = 0.05)
  expect_equal(ans(r, "c"), -log(0.95) / 2)
  expect_equal(ans(r, "\\text{Styrke}"), pexp(-log(0.95) / 2, 4))
})

test_that("kap. 8.4: gennemsnit af normalfordelte (V20/21 Opg 9, V19/20 Opg 5)", {
  # Vinter 2020/21 Opg 9: n = 15, Xᵢ ~ N(μ, 1), H₀: μ = 0 mod H₁: μ = 0.5. c = 0.4247 giver α = 0.05
  x <- c(0.50, -0.15, 2.82, 0.68, 0.19, 1.23, -1.65, 2.38, -0.49, 1.59, 0.66, -0.12, 1.20, 1.08, 0.82)
  r <- solve_crit_test("normal", p0 = 0, p1 = 0.5, sigma2 = 1, alpha = 0.05, obs = x)
  expect_equal(round(ans(r, "c"), 4), 0.4247)
  expect_identical(ans(r, "H_0"), "\\text{forkastes}")                    # x̄ = 0.716 > c
  r <- solve_crit_test("normal", p0 = 0, p1 = 0.5, sigma2 = 1, n = 15, crit = 0.4247)
  expect_equal(round(ans(r, "\\alpha"), 2), 0.05)
  expect_equal(ans(r, "\\text{Styrke}"), 1 - pnorm((0.4247 - 0.5) * sqrt(15)))
  # Vinter 2019/20 Opg 5: Xᵢ ~ N(θ, 2), n som bogstav, α = 0.1: c = z₀.₁·√2/√n
  r <- solve_crit_test("normal", p0 = 0, p1 = 1, sigma2 = 2, n = NA, alpha = 0.1)
  expect_match(ans(r, "c"), fmt(qnorm(0.9) * sqrt(2)), fixed = TRUE)
  expect_match(ans(r, "c"), "\\sqrt{n}", fixed = TRUE)
})

test_that("kap. 8.4: fejlbeskeder", {
  expect_error(solve_crit_test("exponential", p0 = 2), "α")
  expect_error(solve_crit_test("exponential", p0 = 2, alpha = 1.5), "mellem 0 og 1")
  expect_error(solve_crit_test("exponential", p0 = -1, alpha = 0.05), "positiv")
  expect_error(solve_crit_test("normal", p0 = 0, n = 5, alpha = 0.05), "σ²")
  expect_error(solve_crit_test("normal", p0 = 0, sigma2 = 1, n = 3, alpha = 0.05, obs = c(1, 2)), "observationer")
  expect_error(solve_crit_test("custom", f0 = "x", lo = 0, hi = 1, alpha = 0.05), "integrerer")
})
