# Standardfordelinger, Exponential: CDF'en i trin 2 og λ = 1/E[X] i trin 1 ved P(X ≤ x), P(X > x) og P(a < X < b)

eksp <- function(query, ...) solve_cont("exponential", list(lambda = 0.5), query, ...)

test_that("P(X <= x), P(X > x) og P(a < X < b): CDF'en i trin 2 og λ = 1/E[X] i trin 1", {
  for (r in list(eksp("le", x = 3), eksp("gt", x = 3), eksp("between", a = 1, b = 3))) {
    expect_match(r$steps[[1]]$tex, "\\lambda = \\frac{1}{E[X]}", fixed = TRUE)
    expect_match(r$steps[[1]]$tex, "E[X] = \\frac{1}{\\lambda} = 2", fixed = TRUE)
    expect_match(r$steps[[2]]$text, "Cumulative distribution function (CDF)", fixed = TRUE)
    expect_identical(r$steps[[2]]$tex, "F_X(x) = 1 - e^{-\\lambda x}, \\quad x > 0")
  }
  # Resultaterne er uændrede
  expect_equal(v(eksp("le", x = 3)), pexp(3, 0.5))
  expect_equal(v(eksp("gt", x = 3)), 1 - pexp(3, 0.5))
  expect_equal(v(eksp("between", a = 1, b = 3)), pexp(3, 0.5) - pexp(1, 0.5))
})

test_that("andre spørgsmål og andre fordelinger viser stadig PDF'en", {
  expect_identical(eksp("quantile", q = 0.5)$steps[[2]]$tex, "f_X(x) = \\lambda e^{-\\lambda x}, \\quad x > 0")
  r <- solve_cont("normal", list(mu = 0, sigma2 = 1), "le", x = 1)
  expect_match(r$steps[[2]]$text, "Probability density function (PDF)", fixed = TRUE)
})

# P(X > s + t | X > s): CDF'en i trin 2, halesandsynlighederne før brøken, A og B i brøktrinnet
eksp_cond <- function() solve_cont("exponential", list(lambda = 1 / 100), "cond", s = 66, t = 80)
alle_tex_e <- function(r) vapply(r$steps, function(s) s$tex %||% "", "")
alle_tekst_e <- function(r) vapply(r$steps, function(s) s$text %||% "", "")

test_that("cond: λ = 1/100, s = 66, t = 80 giver 0.449329 med tæller og nævner før brøken", {
  r <- eksp_cond()
  expect_equal(v(r), exp(-1.46) / exp(-0.66))
  expect_equal(round(v(r), 6), 0.449329)
  expect_identical(r$steps[[2]]$tex, "F_X(x) = 1 - e^{-\\lambda x}, \\quad x > 0")
  expect_match(r$steps[[1]]$tex, "E[X] = \\frac{1}{\\lambda} = 100", fixed = TRUE)
  expect_match(r$steps[[1]]$tex, "\\lambda = \\frac{1}{E[X]} = \\frac{1}{100}", fixed = TRUE)
  tx <- alle_tex_e(r)
  i_hale <- which(tx == "P(X > x) = 1 - F_X(x) = e^{-\\lambda x}")
  i146 <- which(tx == "P(X > 146) = e^{-\\lambda \\cdot 146} = e^{-1.46} = 0.232236")
  i66 <- which(tx == "P(X > 66) = e^{-\\lambda \\cdot 66} = e^{-0.66} = 0.516851")
  i_brok <- grep("\\frac{P(A \\cap B)}{P(B)}", tx, fixed = TRUE)
  expect_length(c(i_hale, i146, i66, i_brok), 4)
  expect_true(i_hale < i146 && i146 < i66 && i66 < i_brok)
  expect_match(tx[i_brok], "= \\frac{P(A)}{P(B)} = \\frac{P(X > 146)}{P(X > 66)} = \\frac{0.232236}{0.516851} = 0.449329", fixed = TRUE)
  tekst <- alle_tekst_e(r)[i_brok]
  expect_match(tekst, "A = \\{X > 146\\}", fixed = TRUE)
  expect_match(tekst, "B = \\{X > 66\\}", fixed = TRUE)
  expect_match(tekst, "A \\cap B = A", fixed = TRUE)
  # Memoryless-trinnet er uændret og står efter brøken
  expect_match(alle_tekst_e(r)[i_brok + 1], "Memoryless property", fixed = TRUE)
  expect_identical(tx[i_brok + 1], "P(X > 80) = e^{-0.01 \\cdot 80} = 0.449329")
})

test_that("cond for en anden fordeling er uændret", {
  r <- solve_cont("normal", list(mu = 0, sigma2 = 1), "cond", s = 1, t = 1)
  expect_match(r$steps[[2]]$text, "Probability density function (PDF)", fixed = TRUE)
  expect_match(r$steps[[3]]$text, "The event \\(\\{X > s + t\\}\\) lies inside", fixed = TRUE)
})
