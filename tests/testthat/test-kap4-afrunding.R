# Kapitel 4: Y = ⌈X⌉ (der rundes op) eller ⌊X⌋ for en kontinuert X, og hændelser med både X og Y

pq <- function(a, b = "") list(type = "prob", a = a, b = b)

test_that("kap. 4: ⌈X⌉ for X ~ Exponential(λ) er Geometric(1 − e^{−λ}) (V23/24 Opg 8, S26 Opg 10)", {
  # λ som bogstav: P(Y = k) = e^{−λ(k−1)}(1 − e^{−λ}), så Y ~ Geometric(p) med p = 1 − e^{−λ}
  f <- "lambda*exp(-lambda*x)"
  r <- solve_round_transform(f, 0, Inf, "ceiling(x)")
  expect_identical(ans(r, "Y"), "\\text{Geometric}(p)")
  expect_match(ans(r, "p"), "1 - e^{-\\lambda}", fixed = TRUE)
  expect_identical(r$main, 0)
  tex <- paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = " ")
  expect_match(tex, "F_X(k) - F_X(k - 1)", fixed = TRUE)
  expect_match(tex, "R_Y = \\{1, 2, 3, \\dots\\}", fixed = TRUE)
  # Vinter 2023/24 Opg 8: P(K > 7 | X > 6) = P(X > 7)/P(X > 6) = e^{−λ}
  r2 <- add_transform_probs(r, f, 0, Inf, "ceiling(x)", list(pq("Y > 7", "X > 6")))
  expect_match(ans(r2, "P(Y > 7 \\mid X > 6)"), "e^{-\\lambda}", fixed = TRUE)
  # Med et tal for λ: p = 1 − e^{−2}, og tabellen er PMF'en for Geometric(p)
  f <- "2*exp(-2*x)"
  r <- solve_round_transform(f, 0, Inf, "ceiling(x)")
  expect_equal(ans(r, "p"), 1 - exp(-2))
  expect_equal(r$table[[2]][1:5], dgeom(0:4, 1 - exp(-2)), tolerance = 1e-9)
  r2 <- add_transform_probs(r, f, 0, Inf, "ceiling(x)", list(pq("y > 7", "x > 6"), pq("y == 3")))
  expect_equal(ans(r2, "P(Y > 7 \\mid X > 6)"), exp(-2), tolerance = 1e-8)
  expect_equal(ans(r2, "P(Y = 3)"), dgeom(2, 1 - exp(-2)), tolerance = 1e-8)
})

test_that("kap. 4: ⌊X⌋ og andre fordelinger", {
  # ⌊X⌋ for Exponential(2): P(Y = k) = e^{−2k}(1 − e^{−2}) for k = 0, 1, 2, …, så Y + 1 ~ Geometric(p)
  r <- solve_round_transform("2*exp(-2*x)", 0, Inf, "floor(x)")
  expect_identical(ans(r, "Y + 1"), "\\text{Geometric}(p)")
  expect_equal(r$table[[1]][1], 0)
  expect_equal(r$table[[2]][1:4], dgeom(0:3, 1 - exp(-2)), tolerance = 1e-9)
  # X ~ Uniform(0, 3): ⌈X⌉ er 1, 2 eller 3 med sandsynlighed 1/3 hver, og E[Y] = 2
  r <- solve_round_transform("1/3", 0, 3, "ceiling(x)")
  expect_equal(r$table[[1]], 1:3)
  expect_equal(r$table[[2]], rep(1 / 3, 3), tolerance = 1e-9)
  expect_equal(ans(r, "E[Y]"), 2, tolerance = 1e-9)
  expect_true(is_round_transform(" ceiling( x ) "))
  expect_true(is_round_transform("⌈x⌉"))                                   # tegnene fra PDF'en oversættes
  expect_false(is_round_transform("exp(2*x)"))
  # Hændelser med en almindelig transformation: Y = e^{2X}, X ~ Exponential(3): P(Y > e²) = P(X > 1) = e^{−3}
  r0 <- new_result(list(), list())
  r2 <- add_transform_probs(r0, "3*exp(-3*x)", 0, Inf, "exp(2*x)", list(pq("y > exp(2)")))
  expect_equal(ans(r2, "P(Y > "), exp(-3), tolerance = 1e-8)
  expect_error(add_transform_probs(r0, "3*exp(-3*x)", 0, Inf, "exp(2*x)", list(pq("y + 1"))), "betingelse")
})
