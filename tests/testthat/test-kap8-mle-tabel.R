# Kapitel 8.2.3: MLE for en PMF givet som tabel i parameteren, og tætheder hvor (x − θ)² skal ganges ud

step_tex <- function(r) paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = " ")

test_that("kap. 8: MLE for en PMF givet som tabel (V20/21 Opg 8, V21/22 Opg 5, S22 Opg 8)", {
  # Vinter 2020/21 Opg 8: P(1) = θ/4, P(2) = θ/2, P(3) = 1 − 3θ/4 og data 2, 3, 1, 3.
  # L(θ) = (θ/4)(θ/2)(1 − 3θ/4)², ℓ'(θ) = 2/θ − (3/2)/(1 − 3θ/4) = 0 giver θ̂ = 2/3
  r <- solve_mle_table("1, 2, 3", "theta/4; theta/2; 1 - 3*theta/4", c(2, 3, 1, 3))
  expect_equal(ans(r, "\\hat\\theta_{ML}"), 2 / 3, tolerance = 1e-10)
  expect_identical(r$main, 0)
  expect_equal(r$table[[3]], c(1, 1, 2))                                   # antal af hver værdi
  tex <- step_tex(r)
  expect_match(tex, "\\ell'(\\theta)", fixed = TRUE)
  expect_match(tex, "\\frac{2}{3}", fixed = TRUE)
  # Vinter 2021/22 Opg 5: P(0) = 3θ(1 − θ)², P(1) = (1 − θ)³ (ikke binomialens rækkefølge), data 0, 1, 0, 3, 2, 3:
  # L(θ) ∝ θ¹⁰ (1 − θ)⁸, så θ̂ = 10/18 = 5/9 (facit, Kiderlen: 0.555)
  r <- solve_mle_table("0, 1, 2, 3", "3*theta*(1 - theta)^2; (1 - theta)^3; 3*theta^2*(1 - theta); theta^3",
                       c(0, 1, 0, 3, 2, 3))
  expect_equal(ans(r, "\\hat\\theta_{ML}"), 5 / 9, tolerance = 1e-6)
  expect_match(step_tex(r), "10\\ln \\theta + 8\\ln\\left(1 - \\theta\\right)", fixed = TRUE)
  # Sommer 2022 Opg 8: parameteren hedder p. Data 0, 1, 1, −1, 1, −1, 2: L(p) ∝ (1 − p)⁶ p, så p̂ = 1/7
  r <- solve_mle_table("-1, 0, 1, 2", "(1 - p)/2; (1 - p)/4; (1 - p)/4; p", c(0, 1, 1, -1, 1, -1, 2), mean_target = 0)
  expect_equal(ans(r, "\\hat p_{ML}"), 1 / 7, tolerance = 1e-10)
  # Delspørgsmål 1: E[X] = −(1 − p)/4 + 2p = 0 giver p = 1/9
  expect_equal(ans(r, "p \\text{ with } E[X] = 0"), 1 / 9, tolerance = 1e-10)
  expect_match(paste(r$code, collapse = "\n"), "optimize(ell, c(0, 1), maximum = TRUE)", fixed = TRUE)
})

test_that("kap. 8: MLE for en PMF givet som tabel, fejl i input", {
  expect_error(solve_mle_table("1, 2, 3", "theta/4; theta/2", c(1, 2)), "one probability per value")
  expect_error(solve_mle_table("1, 2, 3", "theta/4; theta/2; 1 - 3*theta/4", c(2, 5)), "5")
  expect_error(solve_mle_table("1, 2, 3", "theta/4; theta/2; theta", c(1, 2)), "sum to")
  expect_error(solve_mle_table("1, 2", "1/2; 1/2", c(1, 2)), "parameter")
  expect_error(solve_mle_table("1, 2, 3", "theta/4; theta/2; 1 - 3*theta/4", NULL), "observations")
})

test_that("kap. 8: MLE når (x − θ)² skal ganges ud (S26 Opg 8)", {
  # Sommer 2026 Opg 8: f(x; θ) = π^{−1/2} e^{−(x − θ)²}. ℓ(θ) = −(n/2) ln π − Σ(xᵢ − θ)², og θ̂ = x̄
  r <- solve_mle("custom", f_expr = "pi^(-1/2)*exp(-(x - theta)^2)", th_lo = -50, th_hi = 50)
  expect_match(ans(r, "formula"), "\\bar x", fixed = TRUE)
  expect_match(step_tex(r), "\\ell'(\\theta)", fixed = TRUE)
  # Med data, og med en faktor foran kvadratet: N(θ, 1)
  r <- solve_mle("custom", x = c(1, 2, 6), f_expr = "1/sqrt(2*pi)*exp(-(x - theta)^2/2)", th_lo = -50, th_hi = 50)
  expect_equal(ans(r, "\\hat\\theta_{ML}"), 3, tolerance = 1e-6)
  expect_match(ans(r, "formula"), "\\bar x", fixed = TRUE)
})
