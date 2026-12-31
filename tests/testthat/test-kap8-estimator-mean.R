# Estimatorer som gennemsnit af en funktion af observationerne, T = mean(g(x)) (Estimatorer og MLE, bias-delen)
lbls <- function(r) vapply(r$answers, `[[`, "", "label")
alltext <- function(r) paste(unlist(lapply(r$steps, function(s) c(s$text, s$tex, unlist(lapply(s$sub$steps, function(u) c(u$text, u$tex)))))), collapse = " ")

test_that("Vinter 2025/26 Opg 5: Uniform(0, sqrt(theta)) og T = mean(x^2)", {
  r <- solve_estimator_density("1/sqrt(theta)", "0", "sqrt(theta)", "n", "mean(x^2)")
  expect_identical(r$main, 0)
  expect_identical(ans(r, "E[\\hat\\theta]"), "\\frac{\\theta}{3}")
  expect_identical(ans(r, "B(\\hat\\theta)"), "-\\frac{2}{3} \\theta")
  expect_match(ans(r, "\\text{Unbiased}"), "3 \\hat\\theta", fixed = TRUE)
  expect_identical(ans(r, "\\operatorname{Var}(\\hat\\theta)"), "\\frac{4}{45n} \\theta^{2}")
  expect_identical(ans(r, "\\operatorname{MSE}(3 \\hat\\theta)"), "\\frac{4}{5n} \\theta^{2}")
  expect_equal(r$check$mse(theta = 2, n = 5), 4 * 4 / 45 / 5 + (2 * 2 / 3)^2, tolerance = 1e-10)
  # Rækkefølgen øverst: E, bias, biased/unbiased, unbiased estimator, MSE
  expect_identical(head(lbls(r), 4), c("E[\\hat\\theta]", "B(\\hat\\theta)", "\\hat\\theta", "\\text{Unbiased}"))
  expect_match(v(r, 3), "biased", fixed = TRUE)
  # Kun de trin, estimatoren bruger: E[X_1^2] med LOTUS, E[T] med linearitet, bias, unbiased; varians og MSE sammenklappet
  top <- paste(unlist(lapply(r$steps, function(s) c(s$text, s$tex))), collapse = " ")
  expect_false(grepl("E[X_1] =", top, fixed = TRUE))
  expect_false(grepl("S^2", top, fixed = TRUE))
  expect_match(top, "E[X_1^{2}] = \\int_{0}^{\\sqrt{\\theta}}", fixed = TRUE)
  expect_match(top, "\\frac{1}{n}\\sum_{i=1}^{n} E[X_i^{2}]", fixed = TRUE)
  expect_match(top, "the parameter", fixed = TRUE)
  expect_false(grepl("parameteren", alltext(r), fixed = TRUE))
  expect_false(grepl("^{\\frac{1}{2}}", alltext(r), fixed = TRUE))
  sub <- Filter(function(s) !is.null(s$sub), r$steps)
  expect_length(sub, 1)
  expect_match(alltext(r), "E[X_1^{4}]", fixed = TRUE)
})

test_that("mean(x^2), sum(x^2)/n og (n - 1)/n*s2 + xbar^2 giver samme E og bias", {
  a <- solve_estimator_density("1/sqrt(theta)", "0", "sqrt(theta)", "n", "mean(x^2)")
  b <- solve_estimator_density("1/sqrt(theta)", "0", "sqrt(theta)", "n", "(n - 1)/n*s2 + xbar^2")
  c <- solve_estimator_density("1/sqrt(theta)", "0", "sqrt(theta)", "n", "sum(x^2)/n")
  for (r in list(b, c)) {
    expect_identical(ans(r, "E[\\hat\\theta]"), ans(a, "E[\\hat\\theta]"))
    expect_identical(ans(r, "B(\\hat\\theta)"), ans(a, "B(\\hat\\theta)"))
  }
  # 3*mean(x^2) er unbiased, og n som tal virker
  r <- solve_estimator_density("1/sqrt(theta)", "0", "sqrt(theta)", "4", "3*mean(x^2)")
  expect_identical(ans(r, "B(\\hat\\theta)"), "0")
  expect_identical(ans(r, "\\operatorname{MSE}(\\hat\\theta)"), "\\frac{\\theta^{2}}{5}")
  expect_false(any(grepl("Unbiased", lbls(r))))
})

test_that("Uniform(a, b) med a og b i theta, og mean() for Uniform(0, θ)", {
  r <- solve_estimator("unif_ab", "n", "mean(x^2)", a = "0", b = "sqrt(theta)")
  expect_identical(ans(r, "E[\\hat\\theta]"), "\\frac{\\theta}{3}")
  r <- solve_estimator("unif_ab", "n", "xbar", a = "theta", b = "2*theta")
  expect_identical(ans(r, "B("), "\\frac{\\theta}{2}")
  expect_match(ans(r, "\\text{Unbiased}"), "\\frac{2}{3} \\bar X", fixed = TRUE)
  r <- solve_estimator("uniform", "n", "mean(x^2)")
  expect_identical(ans(r, "E[\\hat\\theta]"), "\\frac{\\theta^{2}}{3}")
  expect_error(solve_estimator("poisson", "n", "mean(x^2)"), "xbar")
  expect_error(solve_estimator_density("1/theta", "0", "theta", "n", "mean(x^2) + xbar"), "one")
})

test_that("Vinter 2018/19 Opg 6: f = 2x/θ² og T = xbar giver E = 2θ/3 og den unbiased 3/2·xbar", {
  r <- solve_estimator_density("2*x/theta^2", "0", "theta", "n", "xbar")
  expect_match(ans(r, "E[\\hat\\theta]"), "\\frac{2}{3} \\theta", fixed = TRUE)
  expect_match(ans(r, "\\text{Unbiased}"), "\\frac{3}{2} \\bar X", fixed = TRUE)
  # Den unbiased fra en standardfordeling: Poisson med x1 + x2
  r <- solve_estimator("poisson", 2, "x1 + x2")
  expect_match(ans(r, "\\text{Unbiased}"), "\\frac{1}{2}", fixed = TRUE)
})

test_that("sqrt i stedet for potensen 1/2", {
  expect_identical(tex_pretty_pow("\\frac{1}{2} \\theta^{\\frac{1}{2}}"), "\\frac{1}{2} \\sqrt{\\theta}")
  expect_identical(tex_pretty_pow("\\frac{1}{3} \\theta^{-\\frac{1}{2}} x^{3}"), "\\frac{x^{3}}{3 \\sqrt{\\theta}}")
  expect_identical(tex_pretty_pow("x^{2} \\theta^{-\\frac{1}{2}}"), "\\frac{x^{2}}{\\sqrt{\\theta}}")
  expect_identical(tex_pretty_pow("\\theta^{\\frac{3}{2}}"), "\\theta \\sqrt{\\theta}")
  expect_identical(tex_pretty_pow("\\frac{1}{5} \\theta^{2}"), "\\frac{1}{5} \\theta^{2}")
})
