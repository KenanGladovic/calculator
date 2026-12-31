# Fordelingen af Z = g(X, Y) med CDF-metoden (siden cdfz)

cz_has_step <- function(r, pat) any(vapply(r$steps, function(s) grepl(pat, paste(c(s$text, s$tex, ""), collapse = " "), fixed = TRUE), TRUE))
cz_ans_exact <- function(r, l) Filter(function(a) identical(a$label, l), r$answers)[[1]]$value

test_that("Exp(1), Exp(1), X/(X + Y): F = z on (0, 1), Uniform(0, 1) (Vinter 2025/26 Opg 10)", {
  r <- solve_cdfz("exp", "1", "exp", "1", "ratio_sum", show = "Uniform(0, 1)")
  for (z in c(0.1, 0.25, 0.5, 0.9)) expect_equal(r$cdf(z), z, tolerance = 1e-12)
  expect_equal(r$cdf(-1), 0); expect_equal(r$cdf(2), 1)
  expect_match(cz_ans_exact(r, "Z"), "Uniform}(0, 1)", fixed = TRUE)
  expect_match(ans(r, "Claim"), "true", fixed = TRUE)
  expect_true(cz_has_step(r, "c = \\frac{1 - z}{z}"))
  expect_true(cz_has_step(r, "X + Y > 0"))
  expect_true(cz_has_step(r, "f_X(x) f_Y(y)"))
})

test_that("Exp(1), Exp(2), X/(X + Y): F = z/(2 − z) on (0, 1)", {
  r <- solve_cdfz("exp", "1", "exp", "2", "ratio_sum")
  for (z in c(0.2, 0.5, 0.8)) expect_equal(r$cdf(z), z / (2 - z), tolerance = 1e-12)
  expect_match(ans(r, "F_Z(z)"), "\\frac{z}{2 - z}", fixed = TRUE)
  expect_match(ans(r, "f_Z(z)"), "\\frac{2}{(2 - z)^{2}}", fixed = TRUE)
  expect_false(any(grepl("Claim", vapply(r$answers, `[[`, "", "label"))))
})

test_that("Exp(1), Exp(1), X/Y: F = z/(1 + z) for z > 0", {
  r <- solve_cdfz("exp", "1", "exp", "1", "ratio")
  for (z in c(0.5, 1, 3)) expect_equal(r$cdf(z), z / (1 + z), tolerance = 1e-12)
  expect_equal(r$cdf(-2), 0)
  expect_true(cz_has_step(r, "c = \\frac{1}{z}"))
})

test_that("Exp(1), Exp(1), X + Y: F = 1 − (1 + z)e^{−z}, Gamma(2, 1)", {
  r <- solve_cdfz("exp", "1", "exp", "1", "sum", show = "Gamma(2, 1)")
  for (z in c(0.5, 1, 4)) expect_equal(r$cdf(z), 1 - (1 + z) * exp(-z), tolerance = 1e-12)
  expect_match(cz_ans_exact(r, "Z"), "Gamma}(2, 1)", fixed = TRUE)
  expect_match(ans(r, "Claim"), "true", fixed = TRUE)
  expect_true(cz_has_step(r, "Sætning B"))
})

test_that("Exp(1), Exp(3), X + Y: two different rates", {
  r <- solve_cdfz("exp", "1", "exp", "3", "sum")
  F <- function(z) 1 - (3 * exp(-z) - exp(-3 * z)) / 2
  for (z in c(0.3, 1, 2)) expect_equal(r$cdf(z), F(z), tolerance = 1e-12)
})

test_that("U(0, 1), U(0, 1), X/Y: z/2 for 0 < z ≤ 1 and 1 − 1/(2z) for z > 1 (Vinter 2020/21 Opg 11)", {
  r <- solve_cdfz("unif", "1", "unif", "1", "ratio")
  for (z in c(0.2, 0.5, 1)) expect_equal(r$cdf(z), z / 2, tolerance = 1e-12)
  for (z in c(1.5, 4)) expect_equal(r$cdf(z), 1 - 1 / (2 * z), tolerance = 1e-12)
  expect_true(cz_has_step(r, "Case"))
  expect_match(ans(r, "F_Z(z)"), "\\frac{z}{2}", fixed = TRUE)
  expect_match(ans(r, "f_Z(z)"), "\\frac{1}{2z^{2}}", fixed = TRUE)
})

test_that("Uniform with other b and X/(X + Y), X + Y and Exp X − Y match numerical integration", {
  r <- solve_cdfz("unif", "2", "unif", "3", "ratio_sum")
  num <- function(z) integrate(function(x) dunif(x, 0, 2) * (1 - punif((1 - z) / z * x, 0, 3)), 0, 2)$value
  for (z in c(0.2, 0.4, 0.7)) expect_equal(r$cdf(z), num(z), tolerance = 1e-7)
  r <- solve_cdfz("unif", "2", "unif", "2", "sum")
  for (z in c(1, 3)) expect_equal(r$cdf(z), integrate(function(x) dunif(x, 0, 2) * punif(z - x, 0, 2), 0, 2)$value,
                                  tolerance = 1e-7)
  r <- solve_cdfz("exp", "1", "exp", "2", "diff")
  for (z in c(-1, 0.5, 2)) expect_equal(r$cdf(z), integrate(function(x) dexp(x) * (1 - pexp(x - z, 2)), 0, Inf)$value,
                                        tolerance = 1e-7)
})

test_that("The collapsed check compares with numerical integration and says it is not part of the proof", {
  r <- solve_cdfz("exp", "1", "exp", "2", "ratio_sum")
  chk <- Filter(function(s) !is.null(s$sub), r$steps)
  expect_length(chk, 1)
  expect_match(chk[[1]]$sub$summary, "not part of the proof", fixed = TRUE)
})

test_that("A wrong claim is rejected", {
  r <- solve_cdfz("exp", "1", "exp", "2", "ratio_sum", show = "Uniform(0, 1)")
  expect_match(ans(r, "Claim"), "false", fixed = TRUE)
})

test_that("A combination without an exact solution says so and points to the Joint PDF page", {
  r <- solve_cdfz("exp", "1", "unif", "1", "ratio")
  expect_true(cz_has_step(r, "Joint PDF"))
  expect_null(r$cdf)
  r <- solve_cdfz("unif", "1", "unif", "2", "sum")
  expect_true(cz_has_step(r, "Joint PDF"))
})
