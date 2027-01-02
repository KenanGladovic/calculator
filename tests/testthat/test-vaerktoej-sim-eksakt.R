# Simulation: tre ting hver for sig. (1) Simuleringen med R-kode, (2) "Exact value by hand" trin for trin,
# (3) "Check in R (no simulation)" med kode, der regner den eksakte værdi uden simulering.
# Sommer 2024 Opg 10: X ~ Exponential(3), Y | X = x ~ N(x, 1). 10.1 simulering, 10.2 E[Y] = 1/3.

# Kodeblokkene i trinnene (også i foldede grupper), efter titel
check_codes <- function(r) {
  st <- Filter(function(s) !is.null(s$code), flat_steps(r$steps))
  setNames(lapply(st, `[[`, "code"), vapply(st, function(s) s$code_title %||% "", ""))
}
# Kør koden og returnér værdien af sidste linje
run_code <- function(code) {
  env <- new.env(parent = globalenv())
  out <- NULL
  for (e in parse(text = paste(code, collapse = "\n"))) out <- eval(e, env)
  out
}
alltext <- function(r) paste(vapply(flat_steps(r$steps), function(s) paste(s$text %||% "", s$tex %||% ""), ""), collapse = "\n")
TWO <- function(distX, PX, distY, y, N = 20000) solve_mc_two_stage(distX, PX, distY, y, N = N, seed = 1)

test_that("Sommer 2024 Opg 10: Exp(3), Y | X ~ N(x, 1) giver E[Y] = 1/3 og Var(Y) = 10/9 med trin a–e", {
  r <- TWO("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = "1"))
  expect_equal(ans(r, "E[Y]\\ (\\text{exact})"), 1 / 3, tolerance = 1e-12)
  expect_identical(r$answers[[grep("E[Y]\\ (\\text{exact})", vapply(r$answers, `[[`, "", "label"), fixed = TRUE)]]$exact_tex,
                   "\\frac{1}{3}")
  expect_equal(ans(r, "\\operatorname{Var}(Y)\\ (\\text{exact})"), 10 / 9, tolerance = 1e-12)
  t <- alltext(r)
  expect_match(t, "E[Y \\mid X] = X", fixed = TRUE)
  expect_match(t, "The variance \\(1\\) is not used for \\(E[Y]\\)", fixed = TRUE)
  expect_match(t, "E[Y] = E\\big[E[Y \\mid X]\\big] = E[X]", fixed = TRUE)
  expect_match(t, "E[Y] = E[X] = \\frac{1}{\\lambda} = \\frac{1}{3}", fixed = TRUE)
  expect_match(t, "Law of iterated expectations", fixed = TRUE)
  # boksen "Write this on paper" har kun a–d
  pap <- Filter(function(s) !is.null(s$paper), r$steps)
  expect_length(pap, 1)
  expect_length(pap[[1]]$paper$lines, 4)
  # variansen i en foldet gruppe
  sub <- Filter(function(s) !is.null(s$sub) && grepl("Variance, only if the problem asks for it", s$sub$summary, fixed = TRUE), r$steps)
  expect_length(sub, 1)
  # overskrifterne i rækkefølge: eksakt i hånden, tjek i R, simulering
  h <- unlist(lapply(r$steps, `[[`, "heading"))
  expect_identical(h, c("Exact value by hand", "Check in R (no simulation)", "Simulation: law of large numbers and standard error"))
  # tjekkoden uden simulering
  cc <- check_codes(r)
  expect_true(all(c("Check in R (no simulation)", "Check in R: the variance") %in% names(cc)))
  expect_match(cc[["Check in R (no simulation)"]], "integrate(function(x) x * dexp(x, rate = 3), 0, Inf)$value", fixed = TRUE, all = FALSE)
  expect_equal(run_code(cc[["Check in R (no simulation)"]]), 1 / 3, tolerance = 1e-6)
  expect_equal(run_code(cc[["Check in R: the variance"]]), 10 / 9, tolerance = 1e-6)
  expect_false(any(grepl("rnorm|rexp|set.seed", unlist(cc))))
  # simuleringskoden er uden integrate(), og sd = sqrt(1) skrives sd = 1
  expect_false(any(grepl("integrate", r$code)))
  expect_true(any(grepl("Y <- rnorm(N, mean = X, sd = 1)", r$code, fixed = TRUE)))
  # sammenligningen på én linje
  expect_match(r$notes[[1]], "^Simulated [0-9.]+, exact 0.3333, difference [0-9.]+ standard errors\\.$")
})

test_that("X ~ Uniform(0, 1), Y | X ~ N(2x + 1, 4): E[Y] = 2, Var(Y) = 13/3", {
  r <- TWO("uniform", list(a = 0, b = 1), "normal", list(mu = "2*x+1", sigma2 = "4"))
  expect_equal(ans(r, "E[Y]\\ (\\text{exact})"), 2)
  expect_equal(ans(r, "\\operatorname{Var}(Y)\\ (\\text{exact})"), 13 / 3, tolerance = 1e-12)
  expect_match(alltext(r), "E[2X + 1] = 2E[X] + 1 = 2 \\cdot \\frac{1}{2} + 1 = 2", fixed = TRUE)
  cc <- check_codes(r)
  expect_equal(run_code(cc[["Check in R (no simulation)"]]), 2, tolerance = 1e-6)
  expect_equal(run_code(cc[["Check in R: the variance"]]), 13 / 3, tolerance = 1e-6)
  expect_true(any(grepl("sd = 2", r$code, fixed = TRUE)))
})

test_that("X ~ Poisson(2), Y | X ~ Binomial(10, 1/(x + 1)): E[Y] = 5(1 − e^{−2}), tjekket med en sum", {
  r <- TWO("poisson", list(lambda = 2), "binomial", list(n = "10", p = "1/(x+1)"))
  EY <- 5 * (1 - exp(-2))
  expect_equal(ans(r, "E[Y]\\ ("), EY, tolerance = 1e-9)
  cc <- check_codes(r)
  expect_match(cc[["Check in R (no simulation)"]], "sum(", fixed = TRUE, all = FALSE)
  expect_match(cc[["Check in R (no simulation)"]], "dpois(k, lambda = 2)", fixed = TRUE, all = FALSE)
  expect_equal(run_code(cc[["Check in R (no simulation)"]]), EY, tolerance = 1e-6)
  expect_equal(run_code(cc[["Check in R: the variance"]]), ans(r, "\\operatorname{Var}(Y)\\ ("), tolerance = 1e-6)
  # en numerisk sum kaldes ikke eksakt
  expect_false(any(grepl("exact", vapply(r$answers, `[[`, "", "label"))))
  expect_match(alltext(r), "No exact calculation by hand found. The value below is a numerical sum.", fixed = TRUE)
})

test_that("X ~ Uniform(1, 2), Y | X ~ Exponential(x): E[Y] = ln 2, ikke 1/E[X]", {
  r <- TWO("uniform", list(a = 1, b = 2), "exponential", list(lambda = "x"))
  expect_equal(ans(r, "E[Y]\\ (\\text{exact})"), log(2), tolerance = 1e-12)
  expect_false(isTRUE(all.equal(ans(r, "E[Y]\\ ("), 2 / 3)))
  a <- r$answers[[grep("E[Y]\\ (\\text{exact})", vapply(r$answers, `[[`, "", "label"), fixed = TRUE)]]
  expect_identical(a$exact_tex, "\\ln 2")
  expect_match(alltext(r), "G(x) = \\ln\\left(x\\right)", fixed = TRUE)
  expect_match(alltext(r), "\\Big[G(x)\\Big]_{1}^{2} = G(2) - G(1) = \\ln 2 - 0 = \\ln 2", fixed = TRUE)
  cc <- check_codes(r)
  expect_equal(run_code(cc[["Check in R (no simulation)"]]), log(2), tolerance = 1e-6)
  expect_equal(run_code(cc[["Check in R: the variance"]]), ans(r, "\\operatorname{Var}(Y)\\ ("), tolerance = 1e-6)
})

test_that("E[g(X)]: sin(X) med X ~ Exponential(3) er 0.3, numerisk, og tjekkoden giver det samme", {
  r <- solve_mc_expect("exponential", list(lambda = 3), "sin(x)", N = 20000, seed = 1)
  expect_equal(ans(r, "E[g(X)]\\ ("), 0.3, tolerance = 1e-8)
  expect_match(alltext(r), "No exact calculation by hand found. The value below is numerical integration.", fixed = TRUE)
  expect_false(any(grepl("exact", vapply(r$answers, `[[`, "", "label"))))
  cc <- check_codes(r)
  expect_equal(run_code(cc[["Check in R (no simulation)"]]), 0.3, tolerance = 1e-6)
  expect_false(any(grepl("integrate", r$code)))
})

test_that("E[g(X)] i hånden: X² med X ~ Exponential(3) ved E[X²] = Var + E², og X e^{−X} med en stamfunktion", {
  r <- solve_mc_expect("exponential", list(lambda = 3), "x^2", N = 20000, seed = 1)
  expect_equal(ans(r, "E[g(X)]\\ (\\text{exact})"), 2 / 9, tolerance = 1e-12)
  expect_match(alltext(r), "E[X^2] = \\operatorname{Var}(X) + (E[X])^2", fixed = TRUE)
  r <- solve_mc_expect("uniform", list(a = 0, b = 2), "x*exp(-x)", N = 20000, seed = 1)
  expect_equal(ans(r, "E[g(X)]\\ (\\text{exact})"), (1 - 3 * exp(-2)) / 2, tolerance = 1e-10)
  expect_match(alltext(r), "\\Big[", fixed = TRUE)
  cc <- check_codes(r)
  expect_equal(run_code(cc[["Check in R (no simulation)"]]), (1 - 3 * exp(-2)) / 2, tolerance = 1e-6)
})

test_that("middelværdien findes ikke: 1/X med X ~ Uniform(0, 1)", {
  r <- solve_mc_expect("uniform", list(a = 0, b = 1), "1/x", N = 20000, seed = 1)
  expect_false(any(grepl("exact|numerical", vapply(r$answers, `[[`, "", "label"))))
  expect_match(alltext(r), "does not exist", fixed = TRUE)
  expect_length(check_codes(r), 0)
})

test_that("integral: eksakt med stamfunktion og grænser, ellers numerisk", {
  r <- solve_mc_integral("x*exp(-x)", 0, 2, N = 20000, seed = 1)
  ex <- 1 - 3 * exp(-2)
  expect_equal(ans(r, "(\\text{exact})"), ex, tolerance = 1e-10)
  expect_match(alltext(r), "\\Big[", fixed = TRUE)
  cc <- check_codes(r)
  expect_equal(run_code(cc[["Check in R (no simulation)"]]), ex, tolerance = 1e-6)
  expect_false(any(grepl("integrate", r$code)))
  r <- solve_mc_integral("exp(x^2)", 0, 1, N = 20000, seed = 1)
  expect_match(alltext(r), "No exact calculation by hand found. The value below is numerical integration.", fixed = TRUE)
  expect_equal(ans(r, "(\\text{numerical})"), integrate(function(x) exp(x^2), 0, 1)$value, tolerance = 1e-8)
})

test_that("simuleringstallene er de samme for samme seed (før og efter 2.1.2027)", {
  r <- solve_mc_two_stage("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = "1"), N = 1e5, seed = 1)
  expect_equal(v(r, 1), 0.338552658854776, tolerance = 1e-12)
  expect_equal(v(r, 2), 1.10933468302175, tolerance = 1e-12)
  expect_equal(v(r, 3), 0.00333066762529939, tolerance = 1e-12)
  r <- solve_mc_two_stage("poisson", list(lambda = 2), "binomial", list(n = "10", p = "1/(x+1)"), N = 1e5, seed = 1)
  expect_equal(v(r, 1), 4.32973, tolerance = 1e-12)
  r <- solve_mc_expect("exponential", list(lambda = 3), "sin(x)", 1e5, 1)
  expect_equal(v(r, 1), 0.300740084771379, tolerance = 1e-12)
  expect_equal(v(r, 3), 0.000801345894135971, tolerance = 1e-12)
  r <- solve_mc_integral("exp(x^2)", 0, 1, 1e5, 1)
  expect_equal(v(r, 1), 1.46299391895165, tolerance = 1e-12)
  expect_equal(v(r, 2), 0.00150333474731266, tolerance = 1e-12)
})

test_that("solve_total_var giver de samme svar som før, og bruger samme trin som Simulation", {
  chk <- function(a, EY, VY) {
    r <- do.call(solve_total_var, a)
    expect_equal(ans(r, "E[Y]"), EY, tolerance = 1e-12)
    expect_equal(ans(r, "\\operatorname{Var}(Y)"), VY, tolerance = 1e-12)
    r
  }
  r <- chk(list("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = "1")), 1 / 3, 10 / 9)
  expect_identical(r$answers[[1]]$value, "X")
  expect_match(alltext(r), "E[Y] = E[X] = \\frac{1}{\\lambda} = \\frac{1}{3}", fixed = TRUE)
  chk(list("uniform", list(a = 0, b = 1), "normal", list(mu = "2*x+1", sigma2 = "4")), 2, 13 / 3)
  chk(list("poisson", list(lambda = 2), "binomial", list(n = "10", p = "1/(x+1)")), 4.32332358381694, 8.06729751567758)
  chk(list("uniform", list(a = 1, b = 2), "exponential", list(lambda = "x")), 0.693147180559945, 0.519546986081799)
  chk(list("poisson", list(lambda = 2), "binomial", list(n = "x", p = "1/2")), 1, 1)
  chk(list("exponential", list(lambda = 1), "uniform", list(a = "0", b = "x")), 0.5, 0.416666666666667)
  chk(list("gamma", list(alpha = 2, lambda = 1), "poisson", list(lambda = "x^2")), 6, 90)
})
