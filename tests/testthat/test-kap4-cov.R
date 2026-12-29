# Egen tæthed: spørgsmålstypen Cov(U, V) med U og V skrevet i x

cov_q <- function(f, lo, hi, U, V) solve_custom_cont(f, lo, hi, questions = list(list(type = "cov", a = U, b = V)))
cov_a <- function(r) Filter(function(a) startsWith(a$label, "\\operatorname{Cov}"), r$answers)[[1]]
cov_v <- function(r) cov_a(r)$value
alle_tex_c <- function(r) paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = "\n")

test_that("3x^2 på (0, 1), U = x, V = x^2: 1/2 - 3/4 * 3/5 = 0.05", {
  r <- cov_q("3*x^2", 0, 1, "x", "x^2")
  expect_identical(cov_a(r)$label, "\\operatorname{Cov}(X, {X}^{2})")
  expect_equal(cov_v(r), 0.05, tolerance = 1e-10)
  tx <- alle_tex_c(r)
  expect_match(tx, "\\operatorname{Cov}(X, {X}^{2}) = E[X \\cdot {X}^{2}] - E[X]\\,E[{X}^{2}]", fixed = TRUE)
  expect_match(tx, "E[X] = \\int_{0}^{1} x \\cdot 3{x}^{2}\\,dx = \\frac{3}{4}", fixed = TRUE)
  expect_match(tx, "= \\frac{1}{2} - \\frac{3}{4} \\cdot \\frac{3}{5} = \\frac{1}{20}", fixed = TRUE)
  expect_true(all(c("EU  <- integrate(function(x) (x) * f(x), lo, hi)$value",
                    "EV  <- integrate(function(x) (x^2) * f(x), lo, hi)$value",
                    "EUV <- integrate(function(x) (x) * (x^2) * f(x), lo, hi)$value",
                    "EUV - EU * EV   # Cov(U, V)") %in% r$code))
  expect_true(any(grepl("not independent", unlist(r$notes), fixed = TRUE)))
})

test_that("1/2 på (-1, 1), U = x, V = abs(x): 0, men afhængige; integralet deles ved 0", {
  r <- cov_q("1/2", -1, 1, "x", "abs(x)")
  expect_equal(cov_v(r), 0, tolerance = 1e-12)
  expect_match(alle_tex_c(r), "E[\\left|X\\right|] = \\int_{-1}^{0} \\left|x\\right| \\cdot \\frac{1}{2}\\,dx + \\int_{0}^{1} \\left|x\\right| \\cdot \\frac{1}{2}\\,dx",
               fixed = TRUE)
  expect_true(any(grepl("does not mean", unlist(r$notes), fixed = TRUE)))
})

test_that("U = V = x giver Var(X)", {
  r <- cov_q("3*x^2", 0, 1, "x", "x")
  expect_equal(cov_v(r), v(r, 2), tolerance = 1e-10)
  expect_equal(cov_v(r), 3 / 80, tolerance = 1e-10)
})

test_that("Sommer 2025 Opg 11: Cov(X, |X|) = E[X|X|] - 1/12", {
  f <- "x + 1 if -1 < x <= 0\nx if 0 < x < 1"
  r <- solve_custom_cont(f, 0, 1, questions = list(list(type = "eg", a = "x*abs(x)"), list(type = "cov", a = "x", b = "abs(x)")))
  expect_equal(cov_v(r), ans(r, "E[X \\cdot \\left|X\\right|]") - 1 / 12, tolerance = 1e-9)
  expect_equal(cov_v(r), 1 / 12, tolerance = 1e-9)
  # Stykkerne bruges i trinnene: ∫_{-1}^{0} … (x + 1) + ∫_0^1 … x
  expect_match(alle_tex_c(r), "E[\\left|X\\right|] = \\int_{-1}^{0} \\left|x\\right| \\cdot (x + 1)\\,dx + \\int_{0}^{1} \\left|x\\right| \\cdot x\\,dx",
               fixed = TRUE)
})

test_that("en middelværdi, der ikke findes, skrives som ord", {
  r <- cov_q("2*x", 0, 1, "1/x", "1/x")
  expect_identical(cov_v(r), "\\text{does not exist}")
  expect_match(alle_tex_c(r), "\\text{does not exist}", fixed = TRUE)
  expect_true(any(grepl("does not exist", r$code, fixed = TRUE)))
})
