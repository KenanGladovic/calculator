# Simultan tæthed: X og Y uafhængige og givet hver for sig (standardfordeling, PDF eller CDF)

ex_X <- list(kind = "dist", dist = "exponential", P = list(lambda = 1 / 3))
ex_Y <- list(kind = "cdf", f = "y^2", lo = 0, hi = 1)
all_txt <- function(r) paste(vapply(r$steps, function(s) paste(s$text, s$tex %||% ""), ""), collapse = "\n")

test_that("uafhængige: Cov(X/Y, Y) = −1 for X ~ Exponential(1/3) og F_Y(y) = y² (Vinter 2024/25 Opg 11)", {
  r <- solve_joint_indep(ex_X, ex_Y, list(q5("cov", "x/y", "y")))
  expect_equal(ans(r, "\\operatorname{Cov}"), -1, tolerance = 1e-8)
  expect_equal(ans(r, "E[X]"), 3, tolerance = 1e-8)
  expect_equal(ans(r, "E[\\frac{1}{Y}]"), 2, tolerance = 1e-8)
  expect_equal(ans(r, "E[\\frac{X}{Y}]"), 6, tolerance = 1e-8)
  expect_equal(ans(r, "E[Y]"), 2 / 3, tolerance = 1e-8)
  txt <- all_txt(r)
  # CDF → PDF, simultan tæthed som produkt, UV forkortet, E[g(X)h(Y)] = E[g(X)]E[h(Y)] og kontrol
  expect_match(txt, "valid CDF", fixed = TRUE)
  expect_match(txt, "f_Y(y) = F_Y'(y)", fixed = TRUE)
  expect_match(txt, "f_{X,Y}(x, y) = f_X(x)\\, f_Y(y)", fixed = TRUE)
  expect_match(txt, "independent", fixed = TRUE)
  expect_match(txt, "\\frac{X}{Y} \\cdot Y = X", fixed = TRUE)
  expect_match(txt, "E[g(X)h(Y)] = E[g(X)]\\,E[h(Y)]", fixed = TRUE)
  expect_match(txt, "\\int_{0}^{1}", fixed = TRUE)
  expect_match(txt, "double integral", fixed = TRUE)
  expect_equal(r$main, 0)
})

test_that("uafhængige: PDF givet direkte og udtryk, der ikke kan skilles ad (dobbeltintegral)", {
  r <- solve_joint_indep(ex_X, list(kind = "pdf", f = "2*y", lo = 0, hi = 1), list(q5("expect", "x/y")))
  expect_equal(ans(r, "E[\\frac{X}{Y}]"), 6, tolerance = 1e-8)
  # E[(X + Y)^2] kan ikke skrives g(X)h(Y): dobbeltintegralet bruges
  r2 <- solve_joint_indep(list(kind = "dist", dist = "uniform", P = list(a = 0, b = 1)),
                          list(kind = "dist", dist = "uniform", P = list(a = 0, b = 1)),
                          list(q5("expect", "(x + y)^2")))
  expect_equal(ans(r2, "E["), 7 / 6, tolerance = 1e-8)
  expect_match(all_txt(r2), "\\iint", fixed = TRUE)
  # Summer deles med lineariteten: Cov(X + Y, X) = Var(X) = 1/12
  r3 <- solve_joint_indep(list(kind = "dist", dist = "uniform", P = list(a = 0, b = 1)),
                          list(kind = "dist", dist = "uniform", P = list(a = 0, b = 1)),
                          list(q5("cov", "x + y", "x")))
  expect_equal(ans(r3, "Cov"), 1 / 12, tolerance = 1e-8)
})

test_that("uafhængige: advarsel når en middelværdi ikke findes, og fejl ved ugyldig CDF/PDF", {
  r <- solve_joint_indep(ex_X, list(kind = "dist", dist = "uniform", P = list(a = 0, b = 1)), list(q5("expect", "x/y")))
  expect_true(any(grepl("does not exist", unlist(r$notes), fixed = TRUE)))
  expect_error(solve_joint_indep(ex_X, list(kind = "cdf", f = "y^2/2", lo = 0, hi = 1), list()), "not a valid CDF")
  expect_error(solve_joint_indep(ex_X, list(kind = "pdf", f = "3*y", lo = 0, hi = 1), list()), "integrate to 1")
})

test_that("uafhængige: P(A) og betinget PDF bruger den simultane tæthed", {
  U <- list(kind = "dist", dist = "uniform", P = list(a = 0, b = 1))
  r <- solve_joint_indep(U, U, list(q5("prob", "y < x"), q5("condx", "1/2")))
  expect_equal(ans(r, "P("), 1 / 2, tolerance = 1e-8)
  expect_match(all_txt(r), "f_{X|Y}(x \\mid y) = f_X(x)", fixed = TRUE)
})
