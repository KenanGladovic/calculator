# Kapitel 8: konfidensintervaller, test, estimatorer, MLE og pivot

test_that("kapitel 8: konfidensinterval og test (eksamenssæt)", {
  # Vinter 2017/18 Opg 5: t-test, H₀: μ = 4, samme som t.test
  x <- c(3.93, 3.41, 3.08, 4.72, 3.37, 4.03, 4.82)
  r <- solve_mean_test("t", x = x, mu0 = 4, alpha = 0.05, conf = 0.95)
  tt <- t.test(x, mu = 4)
  expect_equal(ans(r, "p\\text{-værdi}"), tt$p.value, tolerance = 1e-10)
  expect_equal(ans(r, "W"), unname(tt$statistic), tolerance = 1e-10)
  expect_identical(ans(r, "H_0"), "\\text{accepteres}")
  expect_match(ans(r, "KI"), fmt(tt$conf.int[1]), fixed = TRUE)
  # Sommer 2019 Opg 6: højder, H₀: μ = 1.84 på niveau 0.01
  h <- c(1.78, 1.82, 1.81, 1.78, 1.81, 1.79, 1.77, 1.73, 1.80, 1.88, 1.83, 1.67, 1.71, 1.83, 1.90, 1.84)
  r <- solve_mean_test("t", x = h, mu0 = 1.84, alpha = 0.01)
  expect_equal(ans(r, "p\\text{-værdi}"), t.test(h, mu = 1.84)$p.value, tolerance = 1e-10)
  # Sommer 2024 Opg 7: x̄ = 69, s = 17, n = 60, H₁: μ < 72 på niveau 0.04, 90 %-interval
  r <- solve_mean_test("t", xbar = 69, s2 = 17^2, n = 60, mu0 = 72, alt = "lt", alpha = 0.04, conf = 0.9)
  W <- (69 - 72) / (17 / sqrt(60))
  expect_equal(ans(r, "p\\text{-værdi}"), pt(W, 59), tolerance = 1e-10)
  expect_identical(ans(r, "H_0"), "\\text{accepteres}")
  # Sommer 2021 Opg 7: stor stikprøve, H₁: μ > 8.2
  r <- solve_mean_test("large", xbar = 8.26, s2 = 4.43, n = 200, mu0 = 8.2, alt = "gt")
  expect_equal(ans(r, "p\\text{-værdi}"), 1 - pnorm(0.06 / sqrt(4.43 / 200)), tolerance = 1e-10)
  # Vinter 2021/22 Opg 4: 515 af 1000, H₀: p = 1/2
  r <- solve_mean_test("prop", k = 515, n = 1000, mu0 = 0.5)
  expect_equal(ans(r, "W"), 0.015 / sqrt(0.25 / 1000), tolerance = 1e-10)
  expect_error(solve_mean_test("t", xbar = 1, n = 10), "s²")
})

test_that("kapitel 8: konfidensinterval for variansen σ² (χ², [IPSR] 8.3.3 Problem 14)", {
  # n = 36, S² = 12.5: [(n − 1)S²/χ²_{α/2, n−1}, (n − 1)S²/χ²_{1−α/2, n−1}]
  for (cf in c(0.90, 0.95, 0.99)) {
    a <- 1 - cf
    r <- solve_mean_test("var", s2 = 12.5, n = 36, conf = cf)
    lo <- 35 * 12.5 / qchisq(1 - a / 2, 35); hi <- 35 * 12.5 / qchisq(a / 2, 35)
    expect_match(ans(r, "(\\sigma^2)"), fmt(lo), fixed = TRUE)
    expect_match(ans(r, "(\\sigma^2)"), fmt(hi), fixed = TRUE)
    expect_match(ans(r, "(\\sigma)"), fmt(sqrt(hi)), fixed = TRUE)
  }
  expect_match(ans(solve_mean_test("var", s2 = 12.5, n = 36, conf = 0.95), "(\\sigma^2)"), "8.22317", fixed = TRUE)
  # Med data: samme som formlen med var(x)
  x <- c(3.93, 3.41, 3.08, 4.72, 3.37, 4.03, 4.82)
  r <- solve_mean_test("var", x = x, conf = 0.95)
  expect_match(ans(r, "(\\sigma^2)"), fmt(6 * var(x) / qchisq(0.975, 6)), fixed = TRUE)
  expect_error(solve_mean_test("var", n = 10), "s²")
})

test_that("kapitel 8: estimatorer med n som bogstav og ikke-lineære estimatorer (Ugeseddel 10)", {
  # Øvelse A: E[X̄] = μ og Var(X̄) = σ²/n
  r <- solve_estimator("normal", "n", "xbar")
  expect_identical(ans(r, "B("), "0")
  expect_identical(ans(r, "MSE"), "\\frac{\\sigma^{2}}{n}")
  expect_true(any(grepl("konsistent", vapply(r$steps, `[[`, "", "text"))))
  # [IPSR] 8.6 Problem 2: X̄² er biased for μ², og X̄² − S²/n er unbiased (bonusspørgsmålet)
  r <- solve_estimator("normal", "n", "xbar^2", "xbar^2 - s2/n", target = "mu^2")
  expect_identical(ans(r, "B(\\hat\\theta_1)"), "\\frac{\\sigma^{2}}{n}")
  expect_identical(ans(r, "B(\\hat\\theta_2)"), "0")
  # Uniform(0, θ): 2X̄ er unbiased med MSE θ²/(3n)
  r <- solve_estimator("uniform", "n", "2*xbar")
  expect_identical(ans(r, "MSE"), "\\frac{\\theta^{2}}{3n}")
  # Ugeseddel 10, Del 1.1: s som svar
  r <- solve_mean_test("t", x = c(165.5, 175.4, 144.1, 178.5, 168.0, 157.9, 170.1, 202.5, 145.5, 135.7))
  expect_equal(Filter(function(a) a$label == "s", r$answers)[[1]]$value, sd(c(165.5, 175.4, 144.1, 178.5, 168.0, 157.9, 170.1, 202.5, 145.5, 135.7)))
})

test_that("kapitel 8: MLE skrevet ud for et generelt n (Ugeseddel 10)", {
  frm <- function(r) Filter(function(a) grepl("formel", a$label, fixed = TRUE), r$answers)[[1]]$value
  txt <- function(r) paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = " ")
  # Vinter 2019/20 Opg 7: θx^(θ − 1) giver θ̂ = −n / Σ ln xᵢ
  x <- c(0.62, 0.91, 0.35, 0.78, 0.55)
  r <- solve_mle("custom", x = x, f_expr = "theta*x^(theta - 1)", th_lo = 0.01, th_hi = 50)
  expect_identical(frm(r), "-\\frac{n}{\\sum_{i=1}^{n} \\ln x_i}")
  expect_equal(v(r), -length(x) / sum(log(x)), tolerance = 1e-6)
  expect_match(txt(r), "n\\,\\ln\\theta + \\left(\\theta - 1\\right) \\sum_{i=1}^{n} \\ln x_i", fixed = TRUE)
  # Afleveringsopgave 10: Poisson giver λ̂ = Σ xᵢ / n
  r <- solve_mle("custom", x = c(2, 0, 3, 1), f_expr = "exp(-theta)*theta^x/factorial(x)", th_lo = 0.01, th_hi = 20)
  expect_identical(frm(r), "\\frac{\\sum_{i=1}^{n} x_i}{n} = \\bar x")
  # [IPSR] 8.6 Problem 4: L(p) = p^4 (1 − p)^9 for data 2, 3, 3, 5
  r <- solve_mle("custom", x = c(2, 3, 3, 5), f_expr = "theta*(1 - theta)^(x - 1)", th_lo = 0.001, th_hi = 0.999)
  expect_match(txt(r), "L(\\theta) = \\theta^{4} \\cdot \\left(1 - \\theta\\right)^{9}", fixed = TRUE)
  expect_equal(v(r), 4 / 13, tolerance = 1e-6)
  # [IPSR] 8.6 Problem 7: σ̂ = √(Σ xᵢ² / n), for én observation |x|
  r <- solve_mle("custom", x = -1.7, f_expr = "exp(-x^2/(2*theta^2))/(sqrt(2*pi)*theta)", th_lo = 0.01, th_hi = 20)
  expect_identical(frm(r), "\\sqrt{\\frac{\\sum_{i=1}^{n} {x_i}^{2}}{n}}")
  expect_equal(v(r), 1.7, tolerance = 1e-6)
})

test_that("kapitel 8: MLE-fremgangsmåden uden data (Afleveringsopgave 10)", {
  frm <- function(r) Filter(function(a) grepl("formel", a$label, fixed = TRUE), r$answers)[[1]]$value
  txt <- function(r) paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = " ")
  # Poisson(θ): L, ℓ, ℓ' = 0, θ̂ = x̄ og ℓ'' < 0, uden observationer
  r <- solve_mle("custom", x = NULL, f_expr = "theta^x*exp(-theta)/factorial(x)", th_lo = 0.01, th_hi = 20)
  expect_identical(frm(r), "\\frac{\\sum_{i=1}^{n} x_i}{n} = \\bar x")
  expect_match(txt(r), "\\frac{\\theta^{\\sum_{i=1}^{n} x_i} \\cdot e^{-n\\,\\theta}}{\\prod_{i=1}^{n} x_i!}", fixed = TRUE)
  expect_match(txt(r), "\\ell''(\\theta) = -\\frac{\\sum_{i=1}^{n} x_i}{\\theta^{2}}", fixed = TRUE)
  expect_null(r$plot)
  # Med data får L(θ) også formen for et generelt n, og ℓ''(θ̂) < 0 står i teksten
  r <- solve_mle("custom", x = c(2, 0, 3, 1), f_expr = "theta^x*exp(-theta)/factorial(x)", th_lo = 0.01, th_hi = 20)
  expect_match(txt(r), "\\prod_{i=1}^{n} x_i!}", fixed = TRUE)
  expect_true(any(grepl("< 0", vapply(r$steps, `[[`, "", "text"), fixed = TRUE)))
  # θx^(θ − 1): L = θⁿ ∏ xᵢ^(θ − 1)
  r <- solve_mle("custom", x = NULL, f_expr = "theta*x^(theta - 1)", th_lo = 0.01, th_hi = 50)
  expect_match(txt(r), "\\theta^{n} \\cdot \\prod_{i=1}^{n} x_i^{\\theta - 1}", fixed = TRUE)
  expect_identical(frm(r), "-\\frac{n}{\\sum_{i=1}^{n} \\ln x_i}")
  # Geometric: n/θ = Σ(xᵢ − 1)/(1 − θ) isoleres nu symbolsk
  r <- solve_mle("custom", x = NULL, f_expr = "theta*(1 - theta)^(x - 1)", th_lo = 0.001, th_hi = 0.999)
  expect_match(frm(r), "\\frac{1}{\\bar x}", fixed = TRUE)
  r <- solve_mle("custom", x = c(2, 3, 3, 5), f_expr = "theta*(1 - theta)^(x - 1)", th_lo = 0.001, th_hi = 0.999)
  expect_match(frm(r), "\\frac{n}{n + \\sum_{i=1}^{n} \\left(x_i - 1\\right)}", fixed = TRUE)
  # Normal(0, θ²): ingen overflødig parentes i 1/(2θ²)
  r <- solve_mle("custom", x = NULL, f_expr = "exp(-x^2/(2*theta^2))/(sqrt(2*pi)*theta)", th_lo = 0.01, th_hi = 50)
  expect_false(grepl("\\frac{1}{\\left(", txt(r), fixed = TRUE))
})

test_that("kapitel 8: estimatorer og MLE (eksamenssæt)", {
  # Sommer 2024 Opg 6: X̄ og (X1 + 2X2 + 3X3 + 4X4)/10 for Poisson(λ)
  r <- solve_estimator("poisson", 4, "xbar", "(x1 + 2*x2 + 3*x3 + 4*x4)/10")
  expect_identical(ans(r, "MSE}(\\hat{\\lambda}_1)"), "\\frac{1}{4} \\lambda")
  expect_identical(ans(r, "MSE}(\\hat{\\lambda}_2)"), "\\frac{3}{10} \\lambda")
  expect_identical(ans(r, "bedst"), "\\hat{\\lambda}_1")
  # Vinter 2023/24 Opg 7: p̂ = (X1 + … + X600)/1800 for Binomial(3, p)
  r <- solve_estimator("binomial", 600, "S/1800", m = 3)
  expect_identical(ans(r, "B("), "0")
  expect_identical(ans(r, "MSE"), "\\frac{1}{1800} p(1 - p)")
  r <- solve_estimator("poisson", 2, "x1 + x2")
  expect_identical(ans(r, "B("), "\\lambda")
  # Sommer 2024 Opg 5.3: (θ + 1)x^θ med x = 0.91
  r <- solve_mle("custom", x = 0.91, f_expr = "(theta + 1)*x^theta", th_lo = -0.99, th_hi = 50)
  expect_equal(v(r), -1 / log(0.91) - 1, tolerance = 1e-6)
  # Normal: μ̂ = x̄ og σ̂² med 1/n
  x <- c(3.93, 3.41, 3.08, 4.72, 3.37, 4.03, 4.82)
  r <- solve_mle("normal", x = x)
  expect_equal(ans(r, "sigma^2_{ML}"), mean((x - mean(x))^2))
  # Bernoulli med kun n og x̄
  expect_equal(v(solve_mle("bernoulli", n = 1000, xbar = 0.54)), 0.54)
  expect_equal(v(solve_mle("exponential", x = c(1, 2, 3))), 0.5)
})

test_that("kapitel 8: pivot og konfidensinterval for θ (Vinter 2024/25 Opg 5, [IPSR] 8.3.2)", {
  z <- qnorm(0.975)
  # 5.1–5.2 uden data: Q = 3X̄/θ − 12 ~ N(0, 1), KI = [3/(12 + z) X̄, 3/(12 − z) X̄]
  r <- solve_pivot("norm_scale", a = 4, b = 1, n = 9)
  expect_match(ans(r, "Q"), "\\frac{3\\bar X}{\\theta} - 12", fixed = TRUE)
  expect_match(ans(r, "Q"), "N(0, 1)", fixed = TRUE)
  expect_match(ans(r, "(\\theta)"), "12 + z_{0.025}", fixed = TRUE)
  expect_match(ans(r, "(\\theta)"), "12 - z_{0.025}", fixed = TRUE)
  # 5.3 med data: θ₀ = 1 ligger ikke i intervallet, så H₀ forkastes
  x <- c(3.20, 3.53, 2.8, 3.36, 2.37, 3.11, 3.76, 2.31, 2.97)
  r <- solve_pivot("norm_scale", a = 4, b = 1, x = x, theta0 = 1)
  lo <- 3 * mean(x) / (12 + z); hi <- 3 * mean(x) / (12 - z)
  expect_match(ans(r, "\\text{KI}"), fmt(lo), fixed = TRUE)
  expect_match(ans(r, "\\text{KI}"), fmt(hi), fixed = TRUE)
  expect_identical(ans(r, "H_0"), "\\text{forkastes}")
  expect_identical(ans(solve_pivot("norm_scale", a = 4, b = 1, x = x, theta0 = 0.8), "H_0"), "\\text{accepteres}")
  # Ikke-pæn kvadratrod: N(2θ, 3θ²), n = 5. Q = √(5/3)·X̄/θ − 2√(5/3)
  r <- solve_pivot("norm_scale", a = 2, b = 3, n = 5, xbar = 4)
  cc <- sqrt(5 / 3)
  expect_match(ans(r, "\\text{KI}"), fmt(cc * 4 / (2 * cc + z)), fixed = TRUE)
  # Kendt varians: N(2θ, 4), n = 16, x̄ = 6: θ ∈ [(x̄ − z·2/4)/2, (x̄ + z·2/4)/2]
  r <- solve_pivot("norm_loc", a = 2, sigma2 = 4, n = 16, xbar = 6)
  expect_match(ans(r, "\\text{KI}"), fmt((6 - z / 2) / 2), fixed = TRUE)
  # Exponential(θ): θ·ΣXᵢ ~ Gamma(n, 1), KI = [γ_{1−α/2, n}/ΣXᵢ, γ_{α/2, n}/ΣXᵢ] ([IPSR] 8.3)
  r <- solve_pivot("exp", n = 10, xbar = 2, conf = 0.9)
  expect_match(ans(r, "\\text{KI}"), fmt(qgamma(0.05, 10) / 20), fixed = TRUE)
  expect_match(ans(r, "\\text{KI}"), fmt(qgamma(0.95, 10) / 20), fixed = TRUE)
  # Når 12 − z ≤ 0 er intervallet ubegrænset opad
  r <- solve_pivot("norm_scale", a = 1, b = 4, n = 4, xbar = 3)
  expect_match(ans(r, "\\text{KI}"), "\\infty", fixed = TRUE)
  expect_error(solve_pivot("norm_scale", a = 4, b = 1), "n")
})
