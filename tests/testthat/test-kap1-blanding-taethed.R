# Total sandsynlighed med fordelinger: tætheden f_X og fordelingsfunktionen F_X for blandingen

U <- function(a, b) list(a = a, b = b)
mix <- function(w, d, P, a = 0, b = 1) solve_mixture(paste0("B", seq_along(w)), w, d, P, a, b)
f_ans <- function(r) ans(r, "f_X(x)")
F_ans <- function(r) ans(r, "F_X(x)")

test_that("A: vægte 1/3 og 2/3 med Uniform(0, 2) og Uniform(1, 4)", {
  r <- mix(c(1 / 3, 2 / 3), c("uniform", "uniform"), list(U(0, 2), U(1, 4)))
  f <- r$density$f; Fx <- r$density$F
  expect_equal(f(c(0.5, 1.5, 3, 5, -1)), c(1 / 6, 7 / 18, 2 / 9, 0, 0))
  expect_equal(Fx(c(1, 2, 4)), c(1 / 6, 5 / 9, 1))
  expect_length(r$density$f_rows, 3)
  expect_match(f_ans(r), "\\frac{1}{6} & 0 \\le x < 1", fixed = TRUE)
  expect_match(f_ans(r), "\\frac{7}{18} & 1 \\le x < 2", fixed = TRUE)
  expect_match(f_ans(r), "\\frac{2}{9} & 2 \\le x \\le 4", fixed = TRUE)
  expect_match(f_ans(r), "0 & \\text{otherwise}", fixed = TRUE)
  # F forkortet på hvert stykke: 1/3 · x/2 + 2/3 · (x − 1)/3 = 7x/18 − 2/9
  expect_match(F_ans(r), "\\frac{7}{18}x - \\frac{2}{9}", fixed = TRUE)
  expect_match(F_ans(r), "\\frac{2}{9}x + \\frac{1}{9}", fixed = TRUE)
  expect_match(F_ans(r), "1 & x \\ge 4", fixed = TRUE)
  txt <- paste(vapply(r$steps, function(s) paste(s$text, s$tex %||% ""), ""), collapse = "\n")
  expect_match(txt, "F_X(x) = P(X \\le x) = \\sum_i P(B_i)\\,F_i(x)", fixed = TRUE)
  expect_match(txt, "continuous", fixed = TRUE)
  expect_match(txt, "f_X(x) = F_X'(x) = \\sum_i P(B_i)\\,f_i(x)", fixed = TRUE)
  expect_match(txt, "= 1", fixed = TRUE)
  expect_true(any(grepl("integrate(fX", r$code, fixed = TRUE)))
  expect_true(any(grepl("dunif(x, min = 0, max = 2)", r$code, fixed = TRUE)))
  expect_true(is.function(r$plot))
})

test_that("B: møntopgaven (Vinter 2023/24 Opg 4): areal 1, ∫_4^7 f = P(A), de gamle svar er uændrede", {
  r <- solve_mixture(c("Krone", "Plat"), c(0.5, 0.5), c("uniform", "uniform"), list(U(0, 5), U(0, 10)), 4, 7)
  expect_equal(v(r, 1), 0.25)
  expect_equal(v(r, 2), 0.4)
  expect_equal(ans(r, "E[X]"), 3.75)
  expect_equal(r$main, 0)
  expect_equal(integrate(r$density$f, 0, 10, subdivisions = 1000)$value, 1, tolerance = 1e-6)
  expect_equal(integrate(r$density$f, 4, 7)$value, v(r, 1), tolerance = 1e-8)
  expect_match(f_ans(r), "\\frac{3}{20} & 0 \\le x < 5", fixed = TRUE)
  expect_match(f_ans(r), "\\frac{1}{20} & 5 \\le x \\le 10", fixed = TRUE)
  # f_X og F_X står sidst
  n <- length(r$answers)
  expect_equal(r$answers[[n - 1]]$label, "f_X(x)")
  expect_equal(r$answers[[n]]$label, "F_X(x)")
})

test_that("C og D: adskilte intervaller og to ens komponenter", {
  r <- mix(c(0.5, 0.5), c("uniform", "uniform"), list(U(0, 1), U(2, 3)))
  expect_equal(r$density$f(1.5), 0)
  expect_length(r$density$f_rows, 2)
  expect_match(F_ans(r), "\\frac{1}{2} & 1 \\le x < 2", fixed = TRUE)
  r2 <- mix(c(0.5, 0.5), c("uniform", "uniform"), list(U(0, 4), U(0, 4)))
  expect_length(r2$density$f_rows, 1)
  expect_match(f_ans(r2), "\\frac{1}{4} & 0 \\le x \\le 4", fixed = TRUE)
  # Vægt 0 giver ingen ekstra stykker
  r3 <- mix(c(1, 0), c("uniform", "uniform"), list(U(0, 4), U(1, 2)))
  expect_length(r3$density$f_rows, 1)
})

test_that("E: Exponential og Uniform, og Normal med Φ", {
  r <- mix(c(0.5, 0.5), c("exponential", "uniform"), list(list(lambda = 2), U(0, 1)))
  expect_equal(integrate(r$density$f, 0, 1)$value + integrate(r$density$f, 1, Inf)$value, 1, tolerance = 1e-6)
  expect_match(f_ans(r), "e^{-2x}", fixed = TRUE)
  rn <- mix(c(0.5, 0.5), c("normal", "uniform"), list(list(mu = 0, sigma2 = 4), U(0, 1)))
  expect_match(F_ans(rn), "\\Phi", fixed = TRUE)
  expect_equal(rn$density$F(10) - rn$density$F(-10), 1, tolerance = 1e-5)
  rg <- mix(c(0.5, 0.5), c("gamma", "uniform"), list(list(alpha = 2.5, lambda = 1), U(0, 1)))
  expect_match(F_ans(rg), "\\int_{0}^{x}", fixed = TRUE)
  expect_equal(integrate(rg$density$f, 0, Inf, subdivisions = 1000)$value, 1, tolerance = 1e-5)
})

test_that("F: kun diskrete giver PMF, diskret og kontinuert giver en note", {
  r <- mix(c(0.5, 0.5), c("bernoulli", "binomial"), list(list(p = 0.5), list(n = 2, p = 0.5)), 1, 1)
  expect_match(ans(r, "P_X(x)"), "P_X(1)", fixed = TRUE)
  expect_equal(r$density$pmf(c(0, 1, 2)), c(0.375, 0.5, 0.125))
  r2 <- mix(c(0.5, 0.5), c("poisson", "uniform"), list(list(lambda = 1), U(0, 1)))
  expect_true(any(grepl("no ordinary PDF", unlist(r2$notes), fixed = TRUE)))
  expect_false(any(grepl("f_X(x)", vapply(r2$answers, `[[`, "", "label"), fixed = TRUE)))
})

test_that("G: P(A) = 0 giver ingen fejl, og f_X vises", {
  r <- mix(c(0.5, 0.5), c("uniform", "uniform"), list(U(0, 1), U(2, 3)), 5, 6)
  expect_equal(ans(r, "P(A)"), 0)
  expect_true(any(grepl("not defined", unlist(r$notes), fixed = TRUE)))
  expect_match(f_ans(r), "\\frac{1}{2}", fixed = TRUE)
})
