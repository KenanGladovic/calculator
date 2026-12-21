# Kapitel 3: diskrete stokastiske variable

test_that("diskrete fordelinger følger bogens parametrisering", {
  P <- list(p = 0.3)
  expect_equal(v(solve_disc("geometric", P, "eq", x = 1)), 0.3)          # første forsøg
  expect_equal(v(solve_disc("geometric", P, "le", x = 3)), 1 - 0.7^3)
  expect_equal(v(solve_disc("geometric", P, "eq", x = 1), 2), 1 / 0.3)  # E[X] = 1/p
  expect_equal(v(solve_disc("pascal", list(m = 3, p = 0.5), "eq", x = 3)), 0.125)
  expect_equal(v(solve_disc("binomial", list(n = 10, p = 0.3), "ge", x = 3)), 1 - pbinom(2, 10, 0.3))
  expect_equal(v(solve_disc("binomial", list(n = 10, p = 0.3), "between", a = 2, b = 4)),
               sum(dbinom(2:4, 10, 0.3)))
  expect_equal(v(solve_disc("hypergeometric", list(b = 10, r = 15, k = 5), "eq", x = 2)),
               choose(10, 2) * choose(15, 3) / choose(25, 5))
  expect_equal(v(solve_disc("poisson", list(lambda = 3), "lt", x = 2)), dpois(0, 3) + dpois(1, 3))
})

test_that("egen diskret fordeling", {
  r <- solve_custom_disc(1:4, "formel", p_expr = "c*x", g_expr = "x^2", event_expr = "x >= 3")
  expect_equal(v(r, 1), 0.1)          # c = 1/10
  expect_equal(v(r, 2), 3)            # E[X] = (1+4+9+16)/10
  expect_equal(v(r, 3), 1)            # Var = 10 - 9
  expect_equal(v(r, 5), 10)           # E[X^2]
  expect_equal(v(r, 7), 0.7)          # P(X >= 3)
  expect_error(solve_custom_disc(1:3, "liste", probs = c(.2, .2, .2)), "sum to")
})

test_that("egen fordeling: trappe-CDF og betingelser", {
  # Trappe-CDF: F = 0.2, 0.7, 1 i 0, 1, 2 -> PMF 0.2, 0.5, 0.3
  r <- solve_custom_disc(c(0, 1, 2), "cdf", probs = c(0.2, 0.7, 1))
  expect_equal(r$table[["P(X = x)"]], c(0.2, 0.5, 0.3))
  expect_equal(ans(r, "E[X]"), 1.1)
  expect_error(solve_custom_disc(c(0, 1), "cdf", probs = c(0.6, 0.5)), "increasing")

  # 2026-typen: P(X >= 3 | X >= 2) for P(X = x) = c x, x = 1..4
  r <- solve_custom_disc(1:4, "formel", p_expr = "c*x", event_expr = "x >= 3", cond_expr = "x >= 2")
  expect_equal(ans(r, "\\mid"), 7 / 9)
})

test_that("standardfordelinger: diskret fraktil og f(x) i et punkt", {
  r <- solve_disc("binomial", list(n = 10, p = 0.3), "quantile", q = 0.5)
  expect_equal(v(r), qbinom(0.5, 10, 0.3))
  # 18/19: mindste antal kast, så P(første sekser senest i kast n) >= 1/2
  expect_equal(v(solve_disc("geometric", list(p = 1/6), "quantile", q = 0.5)), 4)
  r <- solve_cont("normal", list(mu = 0, sigma2 = 1), "le", x = 0)
  expect_equal(ans(r, "f_X(0)"), dnorm(0))
})

test_that("to uafhængige variable (19/20)", {
  # X ~ Poisson(1), Y ~ Geometric(1/2): P(Y = 2 | X + Y = 2) = 1/3
  r <- solve_two_indep(list(kind = "dist", dist = "poisson", P = list(lambda = 1)),
                       list(kind = "dist", dist = "geometric", P = list(p = 0.5)),
                       event_expr = "y == 2", cond_expr = "x + y == 2", z_expr = "x + y")
  expect_equal(ans(r, "\\mid"), 1 / 3, tolerance = 1e-10)
  expect_equal(ans(r, "E[X + Y]"), 3, tolerance = 1e-8)
  # Egne lister og en simultan tabel
  r <- solve_two_indep(list(kind = "liste", x = c(-1, 0, 1), p = c(0.25, 0.5, 0.25)),
                       list(kind = "liste", x = c(0, 1), p = c(0.5, 0.5)),
                       event_expr = "x < 1 | y > 0", z_expr = "abs(x) + y")
  expect_equal(ans(r, "text{or}"), 1 - 0.25 * 0.5)
  expect_false(is.null(r$table))
})

test_that("diskret interval med < eller ≤ ved hver grænse ([IPSR] 3.3 Problem 6)", {
  P <- list(lambda = 15)
  # P(10 < X <= 15) = F(15) - F(10)
  r <- solve_disc("poisson", P, "between", a = 10, b = 15, a_strict = TRUE)
  expect_equal(v(r), ppois(15, 15) - ppois(10, 15))
  expect_match(r$answers[[1]]$label, "10 < X \\le 15", fixed = TRUE)
  # standard er stadig ≤ ved begge grænser
  expect_equal(v(solve_disc("poisson", P, "between", a = 10, b = 15)), ppois(15, 15) - ppois(9, 15))
  # P(10 < X < 15) og P(10 <= X < 15)
  expect_equal(v(solve_disc("poisson", P, "between", a = 10, b = 15, a_strict = TRUE, b_strict = TRUE)), ppois(14, 15) - ppois(10, 15))
  expect_equal(v(solve_disc("poisson", P, "between", a = 10, b = 15, b_strict = TRUE)), ppois(14, 15) - ppois(9, 15))
  expect_equal(v(solve_disc("poisson", P, "between", a = 5, b = 5, a_strict = TRUE)), 0)
})

test_that("kapitel 3: spørgsmål som rækker, intet hovedsvar og [IPSR]-henvisninger", {
  q <- function(type, a = "", b = "") list(type = type, a = a, b = b)
  # Sommer 2018, opg. 1: P(-1) = 0.2, P(0) = 0.3, P(1) = 0.5
  r <- solve_custom_disc(c(-1, 0, 1), "liste", probs = c(0.2, 0.3, 0.5), questions = list())
  expect_equal(ans(r, "E[X]"), 0.3)
  expect_equal(ans(r, "{Var}(X)"), 0.61)
  expect_equal(length(r$answers), 3)                      # kun E, Var og σ uden spørgsmål
  expect_identical(r$main, 0)
  r <- solve_custom_disc(c(-1, 0, 1), "liste", probs = c(0.2, 0.3, 0.5), questions = list(
    q("prob", "x > 0"), q("cond", "x == 1", "x >= 0"), q("eg", "x^2"), q("dist", "abs(x)")))
  expect_equal(ans(r, "P(X > 0)"), 0.5)
  expect_equal(ans(r, "\\mid"), 0.625)
  expect_equal(ans(r, "E[{X}^{2}]"), 0.7)                 # svarnavnet bruger funktionen, ikke g
  expect_equal(r$extra[[1]]$df[["P(Y = y)"]], c(0.3, 0.7))
  expect_match(paste(vapply(r$steps, function(s) s$text %||% "", ""), collapse = " "), "[IPSR] 3.2.3", fixed = TRUE)

  # Standardfordelinger: begrundelse for modellen og henvisning
  r <- solve_disc("poisson", list(lambda = 200), "le", x = 180)
  expect_match(r$steps[[1]]$text, "Poisson", fixed = TRUE)
  expect_match(r$steps[[1]]$text, "[IPSR] 3.1.5", fixed = TRUE)

  # Vinter 2017/18, opg. 1: X og Y uafhængige. Facit (Kiderlen): Var(X) = 0.61, 0.15, 0.85, Cov = -3.46
  X <- list(kind = "liste", x = 0:2, p = c(0.2, 0.3, 0.5)); Y <- list(kind = "liste", x = 0:2, p = c(0.3, 0.4, 0.3))
  r <- solve_two_indep(X, Y, questions = list(
    q("prob", "x < 2 & y > 1"), q("prob", "x < 2 | y < 2"), q("cov", "2*x - 5*y", "7*x + 4*y + 1")))
  expect_equal(ans(r, "E[X]"), 1.3)
  expect_equal(ans(r, "{Var}(X)"), 0.61, tolerance = 1e-12)
  expect_equal(ans(r, "{Var}(Y)"), 0.6, tolerance = 1e-12)
  expect_equal(ans(r, "\\text{and}"), 0.15)
  expect_equal(ans(r, "\\text{or}"), 0.85)
  expect_equal(ans(r, "Cov"), -3.46, tolerance = 1e-12)
  expect_identical(r$main, 0)
  expect_false(is.null(r$table_caption))
})

test_that("kap. 3: Cov(Y, Y/X) for to uafhængige (Sommer 2023 Opg 2)", {
  # Y/X er ikke lineær (og ikke defineret i x = 0), så regnereglen må ikke bruges, men kovariansen skal regnes
  X <- list(kind = "liste", x = c(-1, 1, 4), p = c(0.26, 0.1, 0.64))
  Y <- list(kind = "liste", x = c(-4, 4), p = c(0.5, 0.5))
  r <- solve_two_indep(X, Y, questions = list(q5("cov", "y", "y/x")))
  # E[Y] = 0, så Cov(Y, Y/X) = E[Y²/X] = 16 · E[1/X] = 16 · (−0.26 + 0.1 + 0.64/4)
  expect_equal(ans(r, "Cov"), 16 * (-0.26 + 0.1 + 0.64 / 4), tolerance = 1e-10)
})
