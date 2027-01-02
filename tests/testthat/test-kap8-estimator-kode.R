# Estimatorer: skrivemåden fra opgaven (x1 + ... + xn) og R-koden under resultatet (2.1.2027)

run_code <- function(r, skip_sim = FALSE) {
  env <- new.env(parent = globalenv())
  code <- r$code
  if (skip_sim) code <- code[seq_len(grep("^# Check by simulation", code) - 1)]
  set.seed(1)
  last <- eval(parse(text = paste(code, collapse = "\n")), env)
  env$last <- last
  env
}

test_that("summen skrives som i opgaven", {
  a <- solve_estimator("binomial", 600, "(x1 + ... + x600)/1800", m = 3)
  b <- solve_estimator("binomial", 600, "S/1800", m = 3)
  expect_identical(a$answers, b$answers)
  for (t in c("(X1 + … + X600)/1800", "(x1 + x2 + ... + xn)/1800", "sum(x)/1800", "(X_1 + . . . + X_n)/(3*n)")) {
    expect_identical(solve_estimator("binomial", 600, t, m = 3)$answers, b$answers)
  }
  # Kun de første 50 af 100 (Sommer 2019)
  r <- solve_estimator("poisson", 100, "(x1 + ... + x50)/50", "xbar")
  expect_match(ans(r, "MSE}(\\hat{\\lambda}_1)"), "\\frac{1}{50} \\lambda", fixed = TRUE)
  # n som bogstav, og S^2 er stikprøvevariansen som i noterne
  expect_identical(ans(solve_estimator("normal", "n", "(x1 + ... + xn)/n"), "MSE"), "\\frac{\\sigma^{2}}{n}")
  expect_identical(ans(solve_estimator("normal", "n", "S^2", target = "sigma^2"), "B("), "0")
  expect_match(ans(solve_estimator_density("2*x/theta^2", "0", "theta", "n", "3/2*(x1 + ... + xn)/n"), "MSE"), "theta")
})

test_that("summen uden parentes eller med huller giver en klar fejl", {
  expect_error(solve_estimator("poisson", 9, "x1 + ... + x9/9"), "brackets")
  expect_error(solve_estimator("poisson", 9, "2*x1 + ... + x9"), "brackets")
  expect_error(solve_estimator("poisson", 9, "(x1 + x3 + ... + x9)/5"), "one at a time")
  expect_error(solve_estimator("poisson", 9, "(x1 + ... + x12)/12"), "x9")
  expect_error(solve_estimator("poisson", "n", "(x1 + ... + x12)/12"), "xn")
})

test_that("R-koden regner bias, varians og MSE, og simuleringen passer", {
  e <- run_code(solve_estimator("binomial", 600, "(x1 + ... + x600)/1800", m = 3))
  expect_equal(e$B, 0); expect_equal(e$MSE, e$p * (1 - e$p) / 1800)
  expect_equal(mean((e$est - e$p)^2), e$MSE, tolerance = 0.06)
  e <- run_code(solve_estimator("poisson", 4, "xbar", "(x1 + 2*x2 + 3*x3 + 4*x4)/10"))
  expect_equal(c(e$MSE1, e$MSE2), c(1 / 4, 3 / 10) * e$lambda)
  e <- run_code(solve_estimator("uniform", "n", "xbar + 1/n"), skip_sim = TRUE)
  expect_equal(e$B, e$theta / 2 + 1 / e$n - e$theta); expect_equal(e$MSE, e$theta^2 / 12 / e$n + e$B^2)
  # Ikke lineær: E og bias med formlen, MSE kun ved simulering
  r <- solve_estimator("normal", "n", "xbar^2", "xbar^2 - s2/n", target = "mu^2")
  e <- run_code(r)
  expect_equal(e$B1, e$sigma^2 / e$n); expect_equal(e$B2, 0)
  expect_equal(mean(e$est2) - e$mu^2, 0, tolerance = 0.05)
  for (d in setdiff(names(ESTIM_SYM), "binomial")) {
    e <- run_code(solve_estimator(d, 5, "x1/2 + x5/2"))
    expect_equal(mean((e$est - get(ESTIM_SYM[[d]]$par[1], e))^2), e$MSE, tolerance = 0.08)
  }
})

test_that("R-koden for egen tæthed og mean(g(x)) giver også bias og MSE", {
  r <- solve_estimator_density("2*x/theta^2", "0", "theta", "n", "xbar")
  e <- run_code(r)
  expect_equal(e$B, -e$theta / 3, tolerance = 1e-6)
  expect_equal(e$MSE, r$check$mse(theta = e$theta, n = e$n), tolerance = 1e-6)
  r <- solve_estimator("unif_ab", "n", "3*mean(x^2)", a = "0", b = "sqrt(theta)")
  e <- run_code(r)
  expect_equal(e$B, 0, tolerance = 1e-6); expect_equal(e$MSE, r$check$mse(theta = e$theta, n = e$n), tolerance = 1e-6)
})

test_that("variansen er et svar, og estimatoren vises som læst", {
  expect_identical(ans(solve_estimator("binomial", 600, "S/1800", m = 3), "\\operatorname{Var}"), "\\frac{1}{1800} p(1 - p)")
  expect_identical(ans(solve_estimator("normal", "n", "xbar"), "\\operatorname{Var}"), "\\frac{\\sigma^{2}}{n}")
  expect_identical(estim_read_tex("S/1800", "600", "binomial"), "\\frac{\\sum_{i=1}^{600} X_i}{1800}")
  expect_identical(estim_read_tex("(x1 + ... + xn)/1800", "600", "binomial"), "\\frac{\\sum_{i=1}^{600} X_i}{1800}")
  expect_match(estim_read_tex("(x1 + ... + x50)/50", "100", "poisson"), "\\sum_{i=1}^{50} X_i", fixed = TRUE)
  expect_match(estim_read_tex("(x1 + 2*x2)/3", "4", "poisson"), "X_{1}", fixed = TRUE)
  # Lige mange { og }, ellers kan KaTeX ikke vise formlen
  for (t in c("(x1 + 2*x2 + 3*x3 + 4*x4)/10", "x1/2 + x4/2", "(x1 + ... + x3)/3", "xbar^2 - s2/n", "x1^2")) {
    k <- strsplit(estim_read_tex(t, "4", "poisson"), "")[[1]]
    expect_equal(sum(k == "{"), sum(k == "}"), info = t)
  }
  expect_match(estim_read_tex("3*mean(x^2)", "n", "custom"), "X_i^{2}", fixed = TRUE)
  expect_null(estim_read_tex("(x1 + ", "4", "poisson"))
})
