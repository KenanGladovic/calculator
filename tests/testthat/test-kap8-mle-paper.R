# Estimatorer og MLE: boksen "Write this on paper" med estimaterne og argumentet for unbiased (30.12.2026)

mle_paper <- function(r) {
  i <- which(vapply(r$steps, function(s) !is.null(s$paper), TRUE))
  expect_length(i, 1)
  r$steps[[i]]$paper
}
paper_all <- function(p) paste(vapply(p$lines, function(l) paste(l[["text"]] %||% "", l[["tex"]] %||% ""), ""), collapse = "\n")

test_that("Sommer 2026 reeksamen Opg 7: N(μ, σ²) med tal indsat og faktoren 9/10", {
  x <- c(566.4, 606.1, 566.7, 568.1, 573.1, 574.9, 565.7, 559.2, 602.1, 566.7)
  r <- solve_mle("normal", x = x)
  # Resultaterne er uændrede
  expect_equal(ans(r, "\\hat\\mu_{ML}"), 574.9)
  expect_equal(ans(r, "\\hat\\sigma^2_{ML}"), 230.062)
  expect_equal(ans(r, "s^2"), 2300.62 / 9)
  p <- mle_paper(r)
  tx <- vapply(p$lines, `[[`, "", "tex")
  expect_true(any(endsWith(tx, "\\frac{5749}{10} = 574.9")))
  expect_true(any(endsWith(tx, "\\frac{2300.62}{10} = 230.062")))
  expect_true(any(endsWith(tx, "\\frac{2300.62}{9} = 255.624")))
  all <- paper_all(p)
  expect_match(all, "Not the ML estimate. Used in t tests and confidence intervals.", fixed = TRUE)
  expect_match(all, "is unbiased, since by linearity", fixed = TRUE)
  expect_match(all, "\\frac{1}{10}\\left(E[X_1] + \\dots + E[X_{10}]\\right) = \\frac{1}{10} \\cdot 10\\mu = \\mu", fixed = TRUE)
  expect_match(all, "is biased", fixed = TRUE)
  expect_match(all, "E[S^2] = \\sigma^2", fixed = TRUE)
  expect_match(all, "\\frac{9}{10}\\sigma^2 \\ne \\sigma^2", fixed = TRUE)
  expect_match(all, "= -\\frac{\\sigma^2}{10}", fixed = TRUE)
  # Den gamle tekst-trin er erstattet
  expect_false(any(grepl("because \\(E[\\hat\\sigma^2]", vapply(r$steps, function(s) s$text %||% "", ""), fixed = TRUE)))
  # R-koden viser begge varianser med kommentar
  expect_true(any(grepl("^mean\\(\\(x - mean\\(x\\)\\)\\^2\\) +# ML estimate, divides by n$", r$code)))
  expect_true(any(grepl("^var\\(x\\) +# s\\^2, divides by n - 1$", r$code)))
})

test_that("N(μ, σ²) med n = 1: ingen division med 0, og s² er ikke defineret", {
  r <- solve_mle("normal", x = 5)
  expect_equal(ans(r, "\\hat\\mu_{ML}"), 5)
  expect_equal(ans(r, "\\hat\\sigma^2_{ML}"), 0)
  all <- paper_all(mle_paper(r))
  expect_match(all, "not defined", fixed = TRUE)
  expect_false(grepl("\\frac{0}{0}", all, fixed = TRUE))
  expect_false(grepl("}{0}", all, fixed = TRUE))
  expect_false(grepl("Inf|NaN|NA", all))
  expect_silent(render_calc(r))
})

test_that("Poisson, Bernoulli og Binomial: unbiased ved linearitet", {
  p <- mle_paper(solve_mle("poisson", x = c(1, 2, 3, 2)))
  all <- paper_all(p)
  expect_match(all, "is unbiased, since by linearity", fixed = TRUE)
  expect_match(all, "\\frac{1}{4} \\cdot 4\\lambda = \\lambda", fixed = TRUE)
  all <- paper_all(mle_paper(solve_mle("bernoulli", n = 1000, xbar = 0.54)))
  expect_match(all, "\\frac{1}{1000} \\cdot 1000p = p", fixed = TRUE)
  r <- solve_mle("binomial", x = c(2, 3, 1), m = 5)
  expect_equal(v(r), 2 / 5)
  all <- paper_all(mle_paper(r))
  expect_match(all, "\\frac{1}{5} \\cdot \\frac{1}{3} \\cdot 3 \\cdot 5p = p", fixed = TRUE)
})

test_that("Exponential: 1/X̄ er biased med E[1/X̄] = nλ/(n − 1)", {
  r <- solve_mle("exponential", x = c(1, 2, 3))
  expect_equal(v(r), 0.5)
  all <- paper_all(mle_paper(r))
  expect_match(all, "is biased", fixed = TRUE)
  expect_match(all, "\\frac{3\\lambda}{2} \\ne \\lambda", fixed = TRUE)
  all1 <- paper_all(mle_paper(solve_mle("exponential", x = 2)))
  expect_match(all1, "n = 1", fixed = TRUE)
  expect_false(grepl("}{0}", all1, fixed = TRUE))
})

test_that("Geometric: bias er ikke kendt på siden, og der gættes ikke", {
  all <- paper_all(mle_paper(solve_mle("geometric", x = c(1, 3, 2))))
  expect_match(all, "not covered on this page", fixed = TRUE)
  expect_false(grepl("unbiased, since", all, fixed = TRUE))
})

test_that("Uniform(0, θ): max er biased med E = nθ/(n + 1) og bias −θ/(n + 1) (31.12.2026)", {
  r <- solve_mle("uniform", x = c(1, 3, 2))
  expect_equal(v(r), 3)
  all <- paper_all(mle_paper(r))
  expect_false(grepl("not covered", all, fixed = TRUE))
  expect_match(all, "is biased", fixed = TRUE)
  expect_match(all, "F(t) = P(X_1 \\le t) \\cdots P(X_n \\le t) = \\left(\\frac{t}{\\theta}\\right)^n", fixed = TRUE)
  expect_match(all, "\\int_0^\\theta t \\cdot \\frac{n t^{n-1}}{\\theta^n}\\,dt = ", fixed = TRUE)
  expect_match(all, "\\frac{\\theta^{n+1}}{n+1} = \\frac{n\\theta}{n+1}", fixed = TRUE)
  expect_match(all, "E[\\hat\\theta] = \\frac{3\\theta}{4} \\ne \\theta", fixed = TRUE)
  expect_match(all, "= -\\frac{\\theta}{n+1} = -\\frac{\\theta}{4}", fixed = TRUE)
  expect_match(all, "\\frac{n+1}{n}\\max", fixed = TRUE)
  # n = 1: E = θ/2
  all1 <- paper_all(mle_paper(solve_mle("uniform", x = 2)))
  expect_match(all1, "E[\\hat\\theta] = \\frac{\\theta}{2} \\ne \\theta", fixed = TRUE)
  expect_false(grepl("}{0}", all1, fixed = TRUE))
})
