# Kapitel 8.5: simpel lineær regression. Facit fra [IPSR] og fra lm() på eksamenssættenes data

rq <- function(type, a = "") list(type = type, a = a, b = "")

test_that("kap. 8.5: regressionslinjen og r² ([IPSR] Example 8.31, 8.32 og 8.5.5 Problem 1)", {
  # Example 8.31: ŷ = 0.5 + 2.2x. Example 8.32: r² = 11²/(5·26)
  r <- solve_regression(1:4, c(3, 4, 8, 9), list(rq("r2"), rq("resid")))
  expect_equal(ans(r, "\\hat\\beta_1"), 2.2)
  expect_equal(ans(r, "\\hat\\beta_0"), 0.5)
  expect_equal(ans(r, "r^2"), 121 / 130)
  expect_identical(r$main, 0)
  # Fittede værdier 2.7, 4.9, 7.1, 9.3 og residualer 0.3, −0.9, 0.9, −0.3 (sum 0)
  tab <- r$extra[[1]]$df
  expect_equal(tab[[4]], c(2.7, 4.9, 7.1, 9.3))
  expect_equal(tab[[5]], c(0.3, -0.9, 0.9, -0.3))
  # 8.5.5 Problem 1: ŷ = 3.6 − 2.2x og r² = 0.968
  r <- solve_regression(c(-1, 0, 1, 2), c(6, 3, 2, -1), list(rq("r2")))
  expect_equal(c(ans(r, "\\hat\\beta_0"), ans(r, "\\hat\\beta_1"), ans(r, "r^2")), c(3.6, -2.2, 0.968))
  # Uden spørgsmål gives kun linjen
  r <- solve_regression(1:4, c(3, 4, 8, 9))
  expect_error(ans(r, "r^2"))
  expect_match(ans(r, "\\hat y"), "0.5 + 2.2", fixed = TRUE)
})

test_that("kap. 8.5: forudsigelse (S20 Opg 6, S22 Opg 9, V23/24 Opg 8)", {
  # Sommer 2020 Opg 6: ŷ ved x = 2. Data indsat fra PDF (med − som minus og punktum til sidst)
  d <- parse_pairs("(1.1, 4.5) (0.0, −0.1) (5.3, 11.6) (3.8, 5.9)\n(9.2, 16.4) (6.9, 16.1) (0.7, 1.8) (9.2, 20.6).")
  expect_equal(d$x, c(1.1, 0, 5.3, 3.8, 9.2, 6.9, 0.7, 9.2))
  expect_equal(d$y, c(4.5, -0.1, 11.6, 5.9, 16.4, 16.1, 1.8, 20.6))
  r <- solve_regression(d$x, d$y, list(rq("pred", "2")))
  m <- coef(lm(d$y ~ d$x))
  expect_equal(ans(r, "\\hat\\beta_0"), unname(m[1]))
  expect_equal(ans(r, "\\hat\\beta_1"), unname(m[2]))
  expect_equal(ans(r, "\\hat y(2)"), 4.564270667, tolerance = 1e-9)
  # Sommer 2022 Opg 9: ŷ ved x = 5
  d <- parse_pairs("(8.17, 28.01), (8.31, 24.21), (4.11, 16.80) (6.51, 23.10), (3.94, 12.28),
                    (7.22, 24.20), (8.18, 24.85), (6.06, 17.95), (6.52, 23.07), (7.16, 22.86).")
  expect_length(d$x, 10)
  r <- solve_regression(d$x, d$y, list(rq("pred", "5")))
  expect_equal(ans(r, "\\hat y(5)"), 17.32207231, tolerance = 1e-9)
  # Vinter 2023/24 Opg 8: højden af et 8 år gammelt træ, og væksten pr. år er hældningen
  d <- parse_pairs("(1.3, 0.8) (1.7, 0.9) (3.3, 4.8) (4.3, 2.6) (5.9, 3.2) (12.1, 5.5) (13.3, 6.2) (17.3, 16.8) (18.5, 10.7)")
  r <- solve_regression(d$x, d$y, list(rq("pred", "8")))
  expect_equal(ans(r, "\\hat y(8)"), 5.300721548, tolerance = 1e-9)
  expect_equal(ans(r, "\\hat\\beta_1"), 0.6655273796, tolerance = 1e-9)
})

test_that("kap. 8.5: bias, MSE og r² (V20/21 Opg 7, V22/23 Opg 7, S25 Opg 8)", {
  # Vinter 2020/21 Opg 7: ε ~ N(0, 1). Estimat for hældningen, bias 0 og MSE = σ²/s_xx
  x <- c(0.93, 0.47, 0.26, 0.16, 0.97, 0.74, 0.93, 0.36, 0.48, 0.49, 0.84, 0.77)
  y <- c(8.56, 5.98, 6.83, 5.26, 9.78, 7.51, 8.41, 6.72, 6.82, 5.14, 7.56, 6.64)
  r <- solve_regression(x, y, list(rq("mse1", "1")))
  expect_equal(ans(r, "\\hat\\beta_1"), 3.898424894, tolerance = 1e-9)
  expect_equal(ans(r, "B(\\hat\\beta_1)"), 0)
  expect_equal(ans(r, "\\operatorname{MSE}(\\hat\\beta_1)"), 1 / sum((x - mean(x))^2))
  # Vinter 2022/23 Opg 7: temperatur i Berlin, ε ~ N(0, 0.5)
  x <- c(1890, 1900, 1911, 1922, 1930, 1943, 1966, 1967, 1983, 1998, 2000, 2019)
  y <- c(8.1, 8.8, 9.7, 7.4, 9.2, 9.3, 8.8, 9.6, 9.7, 9.5, 10.5, 11.1)
  r <- solve_regression(x, y, list(rq("mse1", "0.5")))
  expect_equal(ans(r, "\\hat\\beta_0"), -23.95590609, tolerance = 1e-9)
  expect_equal(ans(r, "\\hat\\beta_1"), 0.01703746951, tolerance = 1e-9)
  expect_equal(ans(r, "\\operatorname{MSE}(\\hat\\beta_1)"), 0.5 / 19982.91667, tolerance = 1e-9)
  # Sommer 2025 Opg 8: blåmejser, ε ~ N(0, 50). Forventet antal i 2002, MSE(β̂₁) = 50/1500 og r²
  x <- seq(1970, 2010, by = 5)
  y <- c(373, 298, 125, 252, 372, 451, 591, 679, 503)
  r <- solve_regression(x, y, list(rq("pred", "2002"), rq("mse1", "50"), rq("r2"), rq("mse0", "50")))
  expect_equal(ans(r, "\\hat\\beta_1"), 1397 / 150)
  expect_equal(ans(r, "\\hat y(2002)"), 516.6488889, tolerance = 1e-9)
  expect_equal(ans(r, "\\operatorname{MSE}(\\hat\\beta_1)"), 1 / 30)
  expect_equal(ans(r, "r^2"), summary(lm(y ~ x))$r.squared)
  # Var(β̂₀) = σ² Σxᵢ²/(n s_xx) ([IPSR] kap. 8 Problem 24), samme som (X'X)⁻¹σ²
  X <- cbind(1, x)
  expect_equal(ans(r, "\\operatorname{MSE}(\\hat\\beta_0)"), 50 * solve(t(X) %*% X)[1, 1])
  # Med store x (årstal) flytter afrunding resultatet: trinnene skal bruge den centrerede form
  expect_true(any(grepl("\\bar y + \\hat\\beta_1", vapply(r$steps, function(s) s$tex %||% "", ""), fixed = TRUE)))
  # Uden tal for σ² står svaret med σ²
  r <- solve_regression(x, y, list(rq("mse1", "")))
  expect_match(ans(r, "\\operatorname{MSE}(\\hat\\beta_1)"), "\\sigma^2", fixed = TRUE)
  expect_match(paste(r$code, collapse = "\n"), "lm(y ~ x)", fixed = TRUE)
})

test_that("kap. 8.5: indlæsning af data og fejl", {
  expect_equal(parse_pairs("(1; 2,5) (2; 3,5) (3; 5)"), list(x = c(1, 2, 3), y = c(2.5, 3.5, 5)))
  expect_error(parse_pairs("(1, 2) (3)"), "pair")
  expect_error(parse_pairs("1 2 3"), "pair")
  expect_error(solve_regression(1:3, 1:4), "as many")
  expect_error(solve_regression(c(2, 2, 2), 1:3), "equal")
  expect_error(solve_regression(1:2, 1:2), "three")
  expect_error(solve_regression(1:4, c(3, 4, 8, 9), list(rq("pred", ""))), "x")
})

test_that("R-koden følger Kiderlens tavle: hældningen er cov(x, y) / var(x)", {
  r <- solve_regression(c(1, 2, 3, 4, 5), c(2.1, 3.9, 6.2, 7.8, 10.1), list(list(type = "pred", a = "2"), list(type = "r2")))
  kode <- paste(r$code, collapse = "\n")
  expect_match(kode, "h_beta1 <- cov(x, y) / var(x)", fixed = TRUE)
  expect_match(kode, "h_beta0 <- mean(y) - h_beta1 * mean(x)", fixed = TRUE)
  expect_match(kode, "cor(x, y)^2", fixed = TRUE)
  txt <- paste(vapply(r$steps, function(s) paste(s$text %||% "", s$tex %||% ""), ""), collapse = " ")
  expect_match(txt, "\\text{cov}(x, y)", fixed = TRUE)
  expect_equal(v(r, 2), cov(c(1, 2, 3, 4, 5), c(2.1, 3.9, 6.2, 7.8, 10.1)) / var(1:5))
})
