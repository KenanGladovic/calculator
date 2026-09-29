# Kør med: testthat::test_dir("tests/testthat") fra projektmappen

library(shiny)
library(bslib)
old <- setwd(file.path("..", ".."))   # så notes/ kan findes
for (f in list.files("R", full.names = TRUE)) source(f, encoding = "UTF-8")
setwd(old)

v <- function(res, i = 1) res$answers[[i]]$value

test_that("input accepterer brøker, komma og lister", {
  expect_equal(parse_num("1/3"), 1 / 3)
  expect_equal(parse_num("0,25"), 0.25)
  expect_equal(parse_vec("1:3, 5"), c(1, 2, 3, 5))
  expect_equal(parse_vec("0,5; 0,25; 0,25"), c(0.5, 0.25, 0.25))
  expect_error(parse_num("system('ls')"), "ikke tilladt")
  expect_error(make_fun("2x"), "\\*")
})

test_that("kombinatorik", {
  expect_equal(v(solve_komb("ordnet_med", 10, 3)), 1000)
  expect_equal(v(solve_komb("ordnet_uden", 10, 3)), 720)
  expect_equal(v(solve_komb("uordnet_uden", 10, 3)), 120)
  expect_equal(v(solve_komb("uordnet_med", 3, 5)), 21)          # bogens eksempel: 3 typer, 5 stk.
  expect_equal(v(solve_komb("multinomial", counts = c(1, 4, 4, 2))), 34650)  # MISSISSIPPI
  expect_error(solve_komb("ordnet_uden", 3, 5))
})

test_that("to hændelser og Bayes", {
  r <- solve_two_events(0.5, 0.4, "forening", 0.7)
  expect_equal(v(r, 1), 0.2)
  expect_equal(v(r, 3), 0.5)
  expect_true(abs(v(solve_two_events(0.5, 0.4, "uafh"), 1) - 0.2) < 1e-12)
  expect_error(solve_two_events(0.3, 0.3, "snit", 0.5), "hænger ikke sammen")
  # klassisk test: prævalens 1 %, sensitivitet 0.95, falsk positiv 0.05 (bogen 1.4.3-type)
  b <- solve_bayes(c(0.01, 0.99), c(0.95, 0.05))
  expect_equal(v(b, 1), 0.059)
  expect_equal(v(b, 2), 0.0095 / 0.059)
  expect_error(solve_bayes(c(0.5, 0.4), c(0.1, 0.2)), "summere til 1")
  t3 <- solve_three_events(.5, .5, .5, .25, .25, .25, .125)
  expect_equal(v(t3, 1), 0.875)
})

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
  expect_error(solve_custom_disc(1:3, "liste", probs = c(.2, .2, .2)), "summerer til")
})

test_that("kontinuerte fordelinger", {
  expect_equal(v(solve_cont("normal", list(mu = 0, sigma2 = 1), "le", x = 1.96)), pnorm(1.96))
  expect_equal(v(solve_cont("normal", list(mu = 10, sigma2 = 4), "gt", x = 12)), 1 - pnorm(1))
  expect_equal(v(solve_cont("exponential", list(lambda = 2), "cond", s = 1, t = 0.5)), exp(-1))
  expect_equal(v(solve_cont("uniform", list(a = 0, b = 10), "quantile", q = 0.25)), 2.5)
  expect_equal(v(solve_cont("gamma", list(alpha = 3, lambda = 0.5), "le", x = 4)), pgamma(4, 3, 0.5))
})

test_that("egen tæthed: f(x) = c x^2 på [0, 1]", {
  r <- solve_custom_cont("c*x^2", 0, 1, x0 = 0.5, a = 0.5, b = 1, q = 0.5, g_expr = "1/x")
  expect_equal(v(r, 1), 3, tolerance = 1e-8)
  expect_equal(v(r, 2), 0.75, tolerance = 1e-8)
  expect_equal(v(r, 3), 3 / 80, tolerance = 1e-8)
  expect_equal(v(r, 5), 1 / 8, tolerance = 1e-8)
  expect_equal(v(r, 6), 7 / 8, tolerance = 1e-8)
  expect_equal(v(r, 7), 0.5^(1 / 3), tolerance = 1e-6)
  expect_equal(v(r, 8), 1.5, tolerance = 1e-8)   # E[1/X] = ∫ 3x dx
  expect_error(solve_custom_cont("x", 0, 1), "integrerer til")
})

test_that("transformation: X ~ Unif(0,1), Y = -log(X) er Exp(1)", {
  r <- solve_transform("1", 0, 1, "-log(x)", "exp(-y)", y0 = 1)
  expect_equal(v(r, 1), 1, tolerance = 1e-6)
  expect_equal(v(r, 3), exp(-1), tolerance = 1e-6)      # f_Y(1)
  expect_equal(v(r, 4), 1 - exp(-1), tolerance = 1e-6)  # F_Y(1)
  r2 <- solve_transform("1/2", -1, 1, "x^2", "", y0 = 0.25)  # ikke monoton
  expect_equal(v(r2, 3), 0.5, tolerance = 1e-3)
})

test_that("to_tex og brøker", {
  expect_equal(to_tex("c*x^2"), "c \\cdot {x}^{2}")
  expect_equal(frac_tex(0.375), "\\frac{3}{8}")
  expect_null(frac_tex(pi))
})

test_that("parametre forveksles ikke (P$m vs P$mu)", {
  P <- parse_params(CONT_DISTS$normal, list(mu = "0", sigma2 = "1"))
  expect_equal(P$mu, 0)
})

test_that("noterne indlæses, og matematik overlever markdown", {
  expect_gt(length(NOTES), 20)
  expect_true(all(c("bayes", "normal", "diskrete-fordelinger") %in% names(NOTES)))
  expect_match(NOTES$bayes$html, "\\\\frac", fixed = FALSE)
  expect_false(grepl("MATHTOKEN|CODETOKEN", paste(sapply(NOTES, `[[`, "html"), collapse = "")))
  expect_match(NOTES[["r-kontinuert"]]$html, "\\$value", fixed = FALSE)
})
