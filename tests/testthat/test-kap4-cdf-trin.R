# Egen tæthed: fremgangsmåden til CDF'en med stamfunktionen G(t) før "The CDF is therefore"

cdf_trin <- function(r) {
  i <- which(vapply(r$steps, function(s) grepl("integration variable", s$text %||% ""), TRUE))
  if (length(i)) r$steps[[i[1]]]$tex else NA_character_
}
alle_tex <- function(r) paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = "\n")
alle_tekst <- function(r) paste(vapply(r$steps, function(s) s$text %||% "", ""), collapse = "\n")
trin_nr <- function(r, pat) which(vapply(r$steps, function(s) grepl(pat, s$text %||% ""), TRUE))[1]

test_that("3x^2 på (0, 1): [t^3]_0^x = x^3", {
  r <- solve_custom_cont("3*x^2", 0, 1)
  tx <- cdf_trin(r)
  expect_match(tx, "F_X(x) = P(X \\le x) = \\int_{0}^{x} 3{t}^{2}\\,dt", fixed = TRUE)
  expect_match(tx, "\\left[{t}^{3}\\right]_{0}^{x}", fixed = TRUE)
  expect_true(endsWith(tx, "= {x}^{3}"))
  # Trinnet står før "The CDF is therefore", og resultaterne er uændrede
  expect_lt(trin_nr(r, "integration variable"), trin_nr(r, "The CDF is therefore"))
  expect_equal(v(r, 1), 3 / 4)
})

test_that("x - x^3/4 på (0, 2): [t^2/2 - t^4/16]_0^x", {
  r <- solve_custom_cont("x - x^3/4", 0, 2)
  tx <- cdf_trin(r)
  expect_match(tx, "\\left[\\frac{1}{2}{t}^{2} - \\frac{1}{16}{t}^{4}\\right]_{0}^{x}", fixed = TRUE)
  expect_true(endsWith(tx, "= \\frac{1}{2}{x}^{2} - \\frac{1}{16}{x}^{4}"))
})

test_that("2x/3 på (1, 2): G(a) er ikke 0", {
  r <- solve_custom_cont("2*x/3", 1, 2)
  tx <- cdf_trin(r)
  expect_match(tx, "\\left[\\frac{1}{3}{t}^{2}\\right]_{1}^{x}", fixed = TRUE)
  expect_true(endsWith(tx, "\\right]_{1}^{x} = \\frac{1}{3}{x}^{2} - \\frac{1}{3}"))
  # Begrundelsen for 0 og 1 og kontrollen
  expect_match(alle_tekst(r), "all the probability lies in", fixed = TRUE)
  expect_match(alle_tex(r), "F_X(x) = 0 \\text{ for } x \\le 1", fixed = TRUE)
  expect_match(alle_tex(r), "F_X(x) = \\int_{1}^{2} f_X(t)\\,dt = 1 \\text{ for } x \\ge 2", fixed = TRUE)
  expect_match(alle_tex(r), "F_X'(x) = \\frac{2x}{3} = f_X(x)", fixed = TRUE)
  expect_match(alle_tex(r), "F_X(1) = 0, \\quad F_X(2) = 1", fixed = TRUE)
})

test_that("2exp(-2x) på (0, Inf): 1 - e^{-2x}, og grænseværdien ved uendelig", {
  r <- solve_custom_cont("2*exp(-2*x)", 0, Inf)
  tx <- cdf_trin(r)
  expect_match(tx, "\\left[-e^{-2t}\\right]_{0}^{x} = -e^{-2x} - (-1) = 1 - e^{-2x}", fixed = TRUE)
  expect_match(alle_tex(r), "\\lim_{x \\to \\infty} F_X(x) = 1", fixed = TRUE)
  expect_false(grepl("for } x \\ge \\infty", alle_tex(r), fixed = TRUE))
})

test_that("a = -Inf: grænseværdien i stedet for G(a)", {
  r <- solve_custom_cont("exp(x)", -Inf, 0)
  tx <- cdf_trin(r)
  expect_match(tx, "\\lim_{t \\to -\\infty} e^{t}", fixed = TRUE)
  expect_true(endsWith(tx, "= e^{x}"))
})

test_that("ingen pæn stamfunktion: kun det opstillede integral", {
  r <- solve_custom_cont("exp(-x^2)/sqrt(pi)", -Inf, Inf)
  tx <- cdf_trin(r)
  expect_match(tx, "F_X(x) = P(X \\le x) = \\int_{-\\infty}^{x}", fixed = TRUE)
  expect_false(grepl("\\left[", tx, fixed = TRUE))
  expect_match(alle_tekst(r), "no antiderivative", fixed = TRUE)
})

test_that("c findes først og sættes ind i stamfunktionen", {
  r <- solve_custom_cont("c*x^2", 0, 1)
  expect_match(cdf_trin(r), "\\left[{t}^{3}\\right]_{0}^{x}", fixed = TRUE)
})

# Spørgsmålstypen "eg": E[(g(X))^2] som eget trin og tallene i variansen
eg_res <- function(f, g) solve_custom_cont(f, 0, 1, questions = list(list(type = "eg", a = g)))

test_that("eg: 3x^2 på (0, 1) med g(x) = 3x^3 giver 1.5, 3 og 0.75", {
  r <- eg_res("3*x^2", "3*x^3")
  expect_equal(c(ans(r, "E[3{X}^{3}]"), ans(r, "{Var}(3{X}^{3})")), c(1.5, 0.75))
  tx <- alle_tex(r)
  expect_match(tx, "E[(3{X}^{3})^2] = \\int_{0}^{1} (3{x}^{3})^2 \\cdot f_X(x)\\,dx = 3", fixed = TRUE)
  expect_match(tx, "= E[(3{X}^{3})^2] - (E[3{X}^{3}])^2 = 3 - 1.5^2 = 0.75", fixed = TRUE)
  expect_true(all(c("Eg  <- integrate(function(x) (3*x^3) * f(x), lo, hi)$value",
                    "Eg2 <- integrate(function(x) (3*x^3)^2 * f(x), lo, hi)$value",
                    "Eg2 - Eg^2   # Var(g(X))") %in% r$code))
})

test_that("eg: 2x på (0, 1) med g(x) = 1/x giver E = 2 og uendelig varians", {
  r <- eg_res("2*x", "1/x")
  expect_equal(c(ans(r, "E[\\frac{1}{X}]"), ans(r, "{Var}(\\frac{1}{X})")), c(2, Inf))
  expect_match(alle_tekst(r), "diverges", fixed = TRUE)
  expect_match(alle_tex(r), "\\;\\Rightarrow\\; \\operatorname{Var}(\\frac{1}{X}) = \\infty", fixed = TRUE)
  expect_false(any(grepl("Eg2 <- integrate", r$code, fixed = TRUE)))
  expect_true(any(grepl("^# E\\[\\(g\\(X\\)\\)\\^2\\] = Inf", r$code)))
})
