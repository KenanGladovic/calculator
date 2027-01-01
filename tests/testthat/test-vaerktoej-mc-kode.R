# Simulering: "R code: which integral?" (solve_mc_from_code) og integraltrinnet i E[g(X)]

mck_text <- function(r) paste(vapply(r$steps, function(s) {
  sub <- if (!is.null(s$sub)) paste(s$sub$summary, vapply(s$sub$steps, function(t) paste(c(t$text, t$tex), collapse = " "), ""), collapse = " ")
  pap <- if (!is.null(s$paper)) paste(unlist(s$paper), collapse = " ")
  paste(c(s$text, s$tex, sub, pap, ""), collapse = " ")
}, ""), collapse = "\n")

test_that("Sommer 2025 Opg 3: sin(X)/3 with X ~ Exponential(3) is the integral of sin(x) e^{-3x} from 0 to ∞", {
  r <- solve_mc_from_code("N = 1000000\nX = rexp(N,3)\nY = sin(X)/3\nmean(Y)")
  expect_match(v(r, 1), "\\int_{0}^{\\infty}", fixed = TRUE)
  expect_match(v(r, 1), "\\sin(x) e^{-3x}", fixed = TRUE)
  expect_false(grepl("3 e", v(r, 1), fixed = TRUE))
  expect_equal(v(r, 2), 0.1, tolerance = 1e-8)
  t <- mck_text(r)
  expect_match(t, "Exponential}(3)", fixed = TRUE)
  expect_match(t, "1.000.000", fixed = TRUE)
  expect_match(t, "3e^{-3x}", fixed = TRUE)
  expect_match(t, "law of large numbers", ignore.case = TRUE)
  expect_match(t, "\\varepsilon", fixed = TRUE)
  expect_match(t, "not needed for the answer", fixed = TRUE)
  expect_true(any(vapply(r$steps, function(s) !is.null(s$paper), TRUE)))
})

test_that("A factor outside mean() is multiplied in: (3 - -2) * mean(Y) with Uniform(-2, 3)", {
  r <- solve_mc_from_code("N <- 1e6\na = -2; b = 3\nX <- runif(N, a, b)\nY <- X*sqrt(X + 2)\n(b - a) * mean(Y)")
  expect_match(v(r, 1), "\\int_{-2}^{3} x \\sqrt{x + 2}", fixed = TRUE)
  expect_false(grepl("frac{1}{5}", v(r, 1), fixed = TRUE))
  expect_equal(v(r, 2), integrate(function(x) x * sqrt(x + 2), -2, 3)$value, tolerance = 1e-6)
  r2 <- solve_mc_from_code("X <- runif(1000000, -2, 3); Y <- X*sqrt(X + 2); (3 - -2) * mean(Y)")
  expect_equal(v(r2, 2), v(r, 2), tolerance = 1e-10)
})

test_that("mean(Y) / 3 and 5 * mean(Y)", {
  r <- solve_mc_from_code("X = rexp(1000, 1)\nmean(X^2) / 3")
  expect_equal(v(r, 2), 2 / 3, tolerance = 1e-8)
  r <- solve_mc_from_code("X = rexp(1000, 1)\n5 * mean(X)")
  expect_equal(v(r, 2), 5, tolerance = 1e-8)
})

test_that("rnorm takes the standard deviation: rnorm(N, 2, 3) is N(2, 9), and E[X^2] = 13", {
  r <- solve_mc_from_code("N = 100000\nX = rnorm(N, 2, 3)\nY = X^2\nmean(Y)")
  expect_equal(v(r, 2), 13, tolerance = 1e-7)
  t <- mck_text(r)
  expect_match(t, "N}(2,\\ 9)", fixed = TRUE)
  expect_match(t, "standard deviation", fixed = TRUE)
})

test_that("Discrete X gives a sum: rpois(N, 1) with exp(X) is e^(e - 1)", {
  r <- solve_mc_from_code("X = rpois(10000, 1); Y = exp(X); mean(Y)")
  expect_equal(v(r, 2), exp(exp(1) - 1), tolerance = 1e-8)
  expect_match(v(r, 1), "\\sum", fixed = TRUE)
  expect_match(mck_text(r), "a sum, not an integral", fixed = TRUE)
})

test_that("rgeom counts failures: without + 1 the mean is 1, with + 1 it is Geometric(1/2) with mean 2", {
  r0 <- solve_mc_from_code("X = rgeom(10000, 1/2)\nmean(X)")
  expect_equal(v(r0, 2), 1, tolerance = 1e-8)
  expect_match(mck_text(r0), "failures", fixed = TRUE)
  expect_match(v(r0, 1), "\\sum_{k=0}", fixed = TRUE)
  r1 <- solve_mc_from_code("X = rgeom(10000, 1/2) + 1\nmean(X)")
  expect_equal(v(r1, 2), 2, tolerance = 1e-8)
  expect_match(mck_text(r1), "Geometric}(\\frac{1}{2})", fixed = TRUE)
  expect_match(v(r1, 1), "\\sum_{k=1}", fixed = TRUE)
  r2 <- solve_mc_from_code("X = rnbinom(10000, size = 3, prob = 1/2) + 3\nmean(X)")
  expect_equal(v(r2, 2), 6, tolerance = 1e-8)
  expect_match(mck_text(r2), "Pascal", fixed = TRUE)
})

test_that("A probability: mean(X > 1) with X ~ Exponential(2) is e^{-2}", {
  r <- solve_mc_from_code("X = rexp(100000, 2)\nmean(X > 1)")
  expect_equal(v(r, 2), exp(-2), tolerance = 1e-8)
  expect_match(v(r, 1), "P(X > 1)", fixed = TRUE)
  expect_match(v(r, 1), "\\int_{1}^{\\infty}", fixed = TRUE)
})

test_that("Named arguments, defaults, scale in rgamma, intermediate variables, one line and other names", {
  r <- solve_mc_from_code("set.seed(1)  # seed\nn <- 1e5\nu <- runif(n)\nw <- exp(u^2)\nmean(w)")
  expect_equal(v(r, 2), integrate(function(x) exp(x^2), 0, 1)$value, tolerance = 1e-8)
  r <- solve_mc_from_code("mean(sin(rexp(1000000, 3)))")
  expect_equal(v(r, 2), 3 / 10, tolerance = 1e-8)
  r <- solve_mc_from_code("x <- rexp(n = 1000, rate = 4)\nmean(x)")
  expect_equal(v(r, 2), 1 / 4, tolerance = 1e-8)
  r <- solve_mc_from_code("X <- rexp(1000)\nmean(X^2)")
  expect_equal(v(r, 2), 2, tolerance = 1e-8)
  r <- solve_mc_from_code("G <- rgamma(1000, shape = 2, scale = 1/2)\nmean(G)")
  expect_equal(v(r, 2), 1, tolerance = 1e-8)
  expect_match(mck_text(r), "Gamma}(2,\\ 2)", fixed = TRUE)
  r <- solve_mc_from_code("X = runif(1000, min = 0, max = 2)\nY = X^2\nZ = exp(Y)\nmean(Z)")
  expect_equal(v(r, 2), integrate(function(x) exp(x^2) / 2, 0, 2)$value, tolerance = 1e-8)
  r <- solve_mc_from_code("B = rbinom(1000, size = 4, prob = 1/2); mean(B^2)")
  expect_equal(v(r, 2), 5, tolerance = 1e-8)
})

test_that("Other output lines are explained briefly", {
  r <- solve_mc_from_code("N = 1000\nX = rexp(N, 3)\nY = sin(X)/3\nmean(Y)\nvar(Y)\nsd(Y)/sqrt(N)")
  t <- mck_text(r)
  expect_match(t, "var(Y)", fixed = TRUE)
  expect_match(t, "standard error", fixed = TRUE)
})

test_that("Dangerous or unknown functions are rejected without being run", {
  f <- tempfile()
  expect_error(solve_mc_from_code(sprintf("file.create('%s')\nX = rexp(10)\nmean(X)", f)), "file.create")
  expect_false(file.exists(f))
  expect_error(solve_mc_from_code("system('ls')\nmean(rexp(10))"), "system")
  expect_error(solve_mc_from_code("file.remove('x')"), "file.remove")
  expect_error(solve_mc_from_code("X = rexp(10); mean(foo(X))"), "foo")
  expect_error(solve_mc_from_code("X = rexp(10); mean(X"), "Cannot read")
})

test_that("Two independent variables or Y given X give a clear error", {
  expect_error(solve_mc_from_code("X = rexp(10); Y = rexp(10); mean(X + Y)"), "two independent")
  expect_error(solve_mc_from_code("X = rexp(10); Y = rnorm(10, X, 1); mean(Y)"), "In two stages")
  expect_error(solve_mc_from_code("X = rexp(10)\nvar(X)"), "mean")
})

test_that("A diverging mean: the law of large numbers may not be used", {
  r <- solve_mc_from_code("X = runif(1000)\nY = 1/X\nmean(Y)")
  t <- mck_text(r)
  expect_match(t, "does not exist", fixed = TRUE)
  expect_false(grepl("\\varepsilon", t, fixed = TRUE))
  expect_false(is.finite(v(r, 2)))
})

test_that("The E[g(X)] mode shows the integral", {
  r <- solve_mc_expect("exponential", list(lambda = 3), "sin(x)/3", N = 1000, seed = 1)
  t <- mck_text(r)
  expect_match(t, "\\sin(x) e^{-3x}", fixed = TRUE)
  r <- solve_mc_expect("poisson", list(lambda = 1), "exp(x)", N = 1000, seed = 1)
  expect_match(mck_text(r), "\\sum", fixed = TRUE)
})
