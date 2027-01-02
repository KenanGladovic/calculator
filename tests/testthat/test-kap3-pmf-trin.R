# Mellemregninger for PMF'en på Special distributions: én blok pr. k (30.12.2026)

tekster <- function(r) vapply(r$steps, function(s) s$text %||% "", "")
texer <- function(r) vapply(r$steps, function(s) s$tex %||% "", "")
blok <- function(r, k) {
  i <- which(startsWith(tekster(r), sprintf("\\(k = %s\\)", k)))
  if (length(i) != 1) return(NA_character_)
  texer(r)[i]
}

test_that("formlen med bogstaver og med n og p sat ind", {
  r <- solve_disc("binomial", list(n = 2, p = 2/3), "pmf")
  pmf <- texer(r)[2]
  expect_match(pmf, "P(X = k) = \\binom{n}{k} p^k (1-p)^{n-k}", fixed = TRUE)
  expect_match(pmf, "P(X = k) = \\binom{2}{k} \\left(\\frac{2}{3}\\right)^{k} \\left(\\frac{1}{3}\\right)^{2-k}", fixed = TRUE)
})

test_that("Binomial(2, 2/3), Whole PMF: 1/9, 4/9, 4/9", {
  r <- solve_disc("binomial", list(n = 2, p = 2/3), "pmf")
  expect_identical(r$main, 0)
  expect_equal(vapply(r$answers[1:3], `[[`, 0, "value"), c(1, 4, 4) / 9)
  expect_true(startsWith(tekster(r)[3], "\\(k = 0\\) (0 successes)"))
  expect_true(any(startsWith(tekster(r), "\\(k = 1\\) (1 success)")))
  expect_identical(blok(r, 0), paste0(
    "P(X = 0) = \\underbrace{\\binom{2}{0}}_{1} \\cdot \\underbrace{\\left(\\frac{2}{3}\\right)^{0}}_{1} \\cdot ",
    "\\left(\\frac{1}{3}\\right)^{2} = 1 \\cdot 1 \\cdot \\frac{1}{9} = \\frac{1}{9} \\approx 0.111111"))
  expect_identical(blok(r, 1), paste0(
    "P(X = 1) = \\underbrace{\\binom{2}{1}}_{2} \\cdot \\left(\\frac{2}{3}\\right)^{1} \\cdot ",
    "\\left(\\frac{1}{3}\\right)^{1} = 2 \\cdot \\frac{2}{3} \\cdot \\frac{1}{3} = \\frac{4}{9} \\approx 0.444444"))
  i <- which(startsWith(tekster(r), "Check: the probabilities sum to 1"))
  expect_length(i, 1)
  expect_match(texer(r)[i], "\\frac{1}{9} + \\frac{4}{9} + \\frac{4}{9} = 1", fixed = TRUE)
  # parametrene som variable, p som brøk (kode til E[X] og Var(X) i test-kap34-ev-kode.R)
  expect_identical(r$code[1], "n <- 2; p <- 2/3")
  expect_match(r$code[2], "dbinom(0:2, size = n, prob = p)", fixed = TRUE)
})

test_that("Binomial(3, 1/2), P(X = 1) = 3 * 1/2 * 1/4 = 3/8", {
  r <- solve_disc("binomial", list(n = 3, p = 1/2), "eq", x = 1, frac = TRUE)
  expect_equal(v(r, 1), 3 / 8)
  expect_match(blok(r, 1), "= 3 \\cdot \\frac{1}{2} \\cdot \\frac{1}{4} = \\frac{3}{8} = 0.375", fixed = TRUE)
  expect_length(grep("^\\\\\\(k = ", tekster(r)), 1)
  # Samme p som decimaltal: decimaltal hele vejen
  r2 <- solve_disc("binomial", list(n = 3, p = 0.5), "eq", x = 1)
  expect_match(blok(r2, 1), "0.5^{1} \\cdot 0.5^{2} = 3 \\cdot 0.5 \\cdot 0.25 = 0.375", fixed = TRUE)
  expect_false(grepl("frac", blok(r2, 1), fixed = TRUE))
})

test_that("Binomial(28, 0.14), P(X >= 7): samme svar, komplementet og ikke 22 blokke", {
  r <- solve_disc("binomial", list(n = 28, p = 0.14), "ge", x = 7)
  expect_equal(v(r, 1), 1 - pbinom(6, 28, 0.14))
  ks <- grep("^\\\\\\(k = ", tekster(r))
  expect_length(ks, 3)
  expect_false(is.na(blok(r, 0))); expect_false(is.na(blok(r, 1))); expect_false(is.na(blok(r, 6)))
  expect_true(any(grepl("k = 2, \\ldots, 5", tekster(r), fixed = TRUE)))
  expect_match(blok(r, 0), "\\underbrace{0.14^{0}}_{1}", fixed = TRUE)
  i <- which(texer(r) != "" & grepl("P(X \\le 6) = P(X = 0) + P(X = 1) + \\dots + P(X = 6)", texer(r), fixed = TRUE))
  expect_length(i, 1)
})

test_that("direkte, når hændelsen har færre led end komplementet", {
  r <- solve_disc("binomial", list(n = 10, p = 0.3), "ge", x = 9)
  expect_equal(v(r, 1), 1 - pbinom(8, 10, 0.3))
  expect_false(is.na(blok(r, 9))); expect_false(is.na(blok(r, 10)))
  expect_length(grep("^\\\\\\(k = ", tekster(r)), 2)
  r2 <- solve_disc("binomial", list(n = 10, p = 0.3), "le", x = 8)
  expect_equal(v(r2, 1), pbinom(8, 10, 0.3))
  expect_false(is.na(blok(r2, 9))); expect_false(is.na(blok(r2, 10)))
})

test_that("Poisson(1), P(X = 0) = e^{-1} = 0.367879, med lambda^k, k! og e^{-lambda} hver for sig", {
  r <- solve_disc("poisson", list(lambda = 1), "eq", x = 0)
  expect_equal(v(r, 1), exp(-1))
  b <- blok(r, 0)
  expect_match(b, "\\underbrace{1^{0}}_{1}", fixed = TRUE)
  expect_match(b, "\\underbrace{0!}_{1}", fixed = TRUE)
  expect_match(b, "\\underbrace{e^{-1}}_{0.367879}", fixed = TRUE)
  expect_match(b, "= 0.367879$")
  expect_match(texer(r)[2], "P(X = k) = \\frac{\\lambda^k}{k!} e^{-\\lambda}", fixed = TRUE)
})

test_that("Geometric og Pascal har deres egne blokke", {
  r <- solve_disc("geometric", list(p = 1/6), "eq", x = 3, frac = TRUE)
  expect_match(blok(r, 3), "\\left(\\frac{5}{6}\\right)^{2} \\cdot \\frac{1}{6} = \\frac{25}{36} \\cdot \\frac{1}{6} = \\frac{25}{216}", fixed = TRUE)
  r2 <- solve_disc("pascal", list(m = 2, p = 0.5), "eq", x = 3)
  expect_equal(v(r2, 1), dnbinom(1, 2, 0.5))
  expect_match(blok(r2, 3), "\\underbrace{\\binom{2}{1}}_{2} \\cdot 0.5^{2} \\cdot 0.5^{1} = 2 \\cdot 0.25 \\cdot 0.5 = 0.25", fixed = TRUE)
  # Uendeligt mange værdier: P(X > 2) bruger komplementet
  r3 <- solve_disc("geometric", list(p = 0.3), "gt", x = 2)
  expect_equal(v(r3, 1), 1 - pgeom(1, 0.3))
  expect_false(is.na(blok(r3, 1))); expect_false(is.na(blok(r3, 2)))
})

test_that("binomialkoefficienten har en sammenklappelig note", {
  r <- solve_disc("binomial", list(n = 2, p = 2/3), "eq", x = 1)
  fold <- Filter(is.list, r$notes)
  expect_length(fold, 1)
  expect_match(fold[[1]]$text, "It is not a fraction.", fixed = TRUE)
  expect_length(Filter(is.list, solve_disc("poisson", list(lambda = 1), "eq", x = 0)$notes), 0)
})
