# Værktøjer: opslag, simulering, integraler, lommeregner og tegn mængde

test_that("hurtige opslag: Φ, Φ⁻¹ og (n k)", {
  # Kendte tabelværdier
  expect_equal(v(solve_phi(1.96)), 0.9750021, tolerance = 1e-6)
  expect_equal(v(solve_phi(-1)), 1 - pnorm(1))
  expect_equal(v(solve_phi(1.96), 3), 0.9500042, tolerance = 1e-6)   # P(|Z| <= 1.96)
  # Standardisering: X ~ N(-5, 4), P(X < 0) = Φ(2.5)
  expect_equal(v(solve_phi(0, -5, 4)), pnorm(2.5))
  expect_equal(v(solve_phi(0, -5, 4), 2), 1 - pnorm(2.5))
  expect_error(solve_phi(1, 0, 0), "positiv")

  expect_equal(v(solve_phi_inv(0.975)), 1.959964, tolerance = 1e-6)
  expect_equal(v(solve_phi_inv(0.05)), -1.644854, tolerance = 1e-6)
  expect_equal(v(solve_phi_inv(0.975, 100, 225), 2), 100 + 15 * qnorm(0.975))  # x = μ + σz
  expect_error(solve_phi_inv(1), "between")

  expect_equal(v(solve_komb("uordnet_uden", 52, 5)), 2598960)   # pokerhænder
})

test_that("simulering og integraler (gamle eksamenssæt)", {
  # 18/19: E[sin X] med X ~ Exp(2). Eksakt: λ/(λ² + 1) = 2/5
  r <- solve_mc_expect("exponential", list(lambda = 2), "sin(x)", N = 20000, seed = 1)
  expect_equal(ans(r, "E[g(X)]\\ (\\text{numerical})"), 0.4, tolerance = 1e-8)   # ingen stamfunktion: numerisk
  expect_lt(abs(v(r) - 0.4), 5 * ans(r, "SE"))
  # 2019: E[e^X] med X ~ Poisson(1) er e^{e - 1}
  r <- solve_mc_expect("poisson", list(lambda = 1), "exp(x)", N = 20000, seed = 2)
  expect_equal(ans(r, "E[g(X)]\\ (\\text{numerical})"), exp(exp(1) - 1), tolerance = 1e-8)
  # 24/25: ∫_{-2}^{3} x sqrt(x + 2) dx
  r <- solve_mc_integral("x*sqrt(x+2)", -2, 3, N = 20000, seed = 1)
  ex <- integrate(function(x) x * sqrt(x + 2), -2, 3)$value
  expect_lt(abs(v(r) - ex), 5 * ans(r, "SE"))

  # 18/19: ∫_0^{π/2} x sin x dx = 1, og ∫_0^1 x e^x dx = 1
  r <- solve_integral("x*sin(x)", 0, pi / 2)
  expect_equal(v(r), 1, tolerance = 1e-10)
  expect_equal(r$answers[[1]]$exact_tex, "1")
  expect_equal(solve_integral("exp(x)", 0, 1)$answers[[1]]$exact_tex, "e - 1")
  expect_equal(solve_integral("1/(1+x^2)", 0, 1)$answers[[1]]$exact_tex, "\\frac{1}{4}\\pi")

  # 18/19: mindste n så 1 - (5/6)^n >= 1/2
  expect_equal(v(solve_min_n("1 - (5/6)^n", ">=", 0.5)), 4)
  # 2020: mindste n så E[e^{X_1 + ... + X_n}] = e^{n(e - 1)} > 100 for Poisson(1)
  expect_equal(v(solve_min_n("exp(n*(exp(1) - 1))", ">", 100)), 3)
})

test_that("Fordelinger i R: tabellen giver bogens tal (forsøg, ikke fiaskoer)", {
  run <- function(txt, env) eval(str2lang(gsub("λ", "lambda", gsub("μ", "mu", gsub("σ", "sigma", txt)))), env)
  # Geometric(p): P(X = 3), P(X <= 3), fraktil og simulering tæller forsøg (X >= 1)
  env <- list2env(list(x = 3, p = 0.3, q = 0.5, N = 2000))
  G <- DISC_DISTS$geometric; P <- list(p = 0.3)
  expect_equal(run(R_FUNS$geometric$pdf, env), 0.7^2 * 0.3)
  expect_equal(run(R_FUNS$geometric$cdf, env), G$p(3, P))
  expect_equal(run(R_FUNS$geometric$q, env), v(solve_disc("geometric", P, "quantile", q = 0.5)))
  set.seed(1); expect_gte(min(run(R_FUNS$geometric$r, env)), 1)
  # Pascal(m, p): X >= m
  env <- list2env(list(x = 5, m = 3, p = 0.4, q = 0.5, N = 2000))
  P <- list(m = 3, p = 0.4)
  expect_equal(run(R_FUNS$pascal$pdf, env), choose(4, 2) * 0.4^3 * 0.6^2)
  expect_equal(run(R_FUNS$pascal$cdf, env), DISC_DISTS$pascal$p(5, P))
  expect_equal(run(R_FUNS$pascal$q, env), v(solve_disc("pascal", P, "quantile", q = 0.5)))
  set.seed(1); expect_gte(min(run(R_FUNS$pascal$r, env)), 3)
  # Hjælpeteksten viser hele kaldet med x - 1 og en påmindelse
  expect_match(disc_query_help("eq", "3", "", "", "geometric"), "dgeom(x - 1, p)", fixed = TRUE)
  expect_match(disc_query_help("eq", "3", "", "", "geometric"), "failures", fixed = TRUE)
})

test_that("stamfunktioner med reglerne fra Kiderlens overblik over integrationsregler", {
  # Tjek en stamfunktion ved at differentiere den (samme "prøve" som i noterne)
  is_antideriv <- function(F, f, xs = c(0.3, 0.7, 1.1, 1.6, 2.3)) {
    Ff <- function(x) eval(D(F, "x"), list(x = x)); ff <- function(x) eval(str2lang(f), list(x = x))
    isTRUE(all.equal(Ff(xs), ff(xs), tolerance = 1e-8))
  }
  cases <- c("x^3", "sqrt(x)", "1/x", "exp(x)", "cos(x)", "sin(x)", "5",   # de 5 regler og slide 2
             "log(x)", "exp(3*x)", "2^x", "cos(2*x)",                        # (a)-(d)
             "(x + 1)*exp(x^2 + 2*x + 1)",                                    # øvelse (a): substitution
             "(x + 1)*log(x)", "x*sin(x)",                                     # øvelse (b), (c): partiel integration
             "x*exp(x)", "x^2*exp(-2*x)", "3*x^2 - 4*x + 1", "(2*x + 1)^3", "1/(2*x + 1)", "2*x/(x^2 + 1)")
  for (f in cases) {
    s <- antiderivative(f)
    expect_false(is.null(s), info = f)
    expect_true(is_antideriv(s$F, f), info = f)
  }
  # Regler der ikke rækker: ingen stamfunktion, men ingen fejl
  expect_null(antiderivative("exp(-x^2)"))

  # Øvelse (b): ∫_1^2 (x + 1) log(x) dx = 4 log(2) - 7/4
  r <- solve_integral("(x + 1)*log(x)", 1, 2)
  expect_equal(v(r), 4 * log(2) - 7 / 4, tolerance = 1e-10)
  expect_equal(r$answers[[1]]$exact_tex, "4\\ln 2 - \\frac{7}{4}")
  # Øvelse (c) og ubestemt integral: kun stamfunktionen
  r <- solve_integral("x*sin(x)")
  expect_match(r$answers[[1]]$value, "\\sin", fixed = TRUE)
})

test_that("simulering i to trin (Vinter 2024/25, opg. 10) og R-kode under svaret", {
  # X ~ Exponential(3), Y | X = x ~ N(x, 1): E[Y] = 1/3, Var(Y) = 1 + 1/9
  r <- solve_mc_two_stage("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = "1"), N = 20000, seed = 1)
  expect_equal(ans(r, "E[Y]"), 1 / 3, tolerance = 1e-8)
  expect_equal(ans(r, "exact}"), 1 / 3, tolerance = 1e-8)
  expect_equal(r$answers[[5]]$value, 1 + 1 / 9, tolerance = 1e-8)   # Var(Y) eksakt
  expect_lt(abs(v(r) - 1 / 3), 5 * ans(r, "SE"))
  expect_true(r$code_first)
  expect_match(paste(r$code, collapse = "\n"), "Y <- rnorm(N, mean = X, sd = 1)", fixed = TRUE)
  expect_error(solve_mc_two_stage("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = ""), N = 100), "sigma2")
  # Store tals lov står som en sætning i mellemregningerne
  r <- solve_mc_expect("exponential", list(lambda = 2), "sin(x)", N = 1000)
  expect_true(any(grepl("the law of large numbers, the mean", vapply(r$steps, function(s) s$text %||% "", ""), fixed = TRUE)))
  expect_true(r$code_first)
})

test_that("integraler: enkelt med plot og dobbelt i begge rækkefølger (Kiderlens slides, Example 6.3.1-6.3.2)", {
  # Enkeltintegral: areal under grafen, med plot
  r <- solve_single_integral("x*sin(x)", 0, "pi/2")
  expect_equal(v(r), 1, tolerance = 1e-10)
  expect_true(is.function(r$plot))
  pdf(NULL); r$plot(); dev.off()

  # Example 6.3.2: ∬ x²y² over D = {-1 ≤ x ≤ 1, x² ≤ y ≤ 1} = 4/27
  r <- solve_double_integral("x^2*y^2", "dydx", "-1", "1", "x^2", "1")
  expect_equal(v(r), 4 / 27, tolerance = 1e-10)
  expect_equal(r$answers[[1]]$exact_tex, "\\frac{4}{27}")
  tx <- vapply(r$steps, function(s) s$tex %||% "", "")
  expect_true(any(grepl("A(x) =", tx, fixed = TRUE)))                     # indre integral med x fast
  expect_true(any(grepl("\\frac{1}{3} x^{2} - \\frac{1}{3} x^{8}", tx, fixed = TRUE)))
  expect_true(is.function(r$plot))
  pdf(NULL); r$plot(); dev.off()
  # Samme område med y yderst: D = {0 ≤ y ≤ 1, -√y ≤ x ≤ √y}
  r2 <- solve_double_integral("x^2*y^2", "dxdy", "0", "1", "-sqrt(y)", "sqrt(y)")
  expect_equal(v(r2), 4 / 27, tolerance = 1e-10)
  expect_true(any(grepl("A(y) =", vapply(r2$steps, function(s) s$tex %||% "", ""), fixed = TRUE)))

  # Example 6.3.1: rektangel [-1, 1] × [0, 1], x³y giver 0
  expect_equal(v(solve_double_integral("x^3*y", "dydx", "-1", "1", "0", "1")), 0, tolerance = 1e-12)
  # Trekant 0 < y < x < 1 med f = 2: hele massen er 1
  expect_equal(v(solve_double_integral("2", "dydx", "0", "1", "0", "x")), 1, tolerance = 1e-10)
  # Uendelig grænse: ∫_0^∞ ∫_0^x e^{-x-y} dy dx = 1/2
  r3 <- solve_double_integral("exp(-x-y)", "dydx", "0", "Inf", "0", "x")
  expect_equal(v(r3), 1 / 2, tolerance = 1e-8)
  pdf(NULL); r3$plot(); dev.off()
  # Fejl: nedre grænse over øvre
  expect_error(solve_double_integral("1", "dydx", "0", "1", "1", "x"), "less than")
})

test_that("integraler: stamfunktion uden grænser og funktionen skrevet op først", {
  r <- solve_single_integral("x^2", "", "")
  expect_match(r$answers[[1]]$value, "+ k", fixed = TRUE)            # stamfunktion
  expect_true(is.function(r$plot))
  pdf(NULL); r$plot(); dev.off()
  expect_match(r$steps[[1]]$tex, "f(x) = ", fixed = TRUE)            # integranden står først
  r2 <- solve_double_integral("x^2*y^2", "dydx", "-1", "1", "x^2", "1")
  expect_match(r2$steps[[1]]$tex, "f(x, y) = x^{2} y^{2}", fixed = TRUE)
  txt <- vapply(r2$steps, function(s) s$text %||% "", "")
  expect_true(any(grepl("integrate \\(f(x, y) = x^{2} y^{2}\\) in \\(y\\)", txt, fixed = TRUE)))
})

test_that("integraler: plot med drejning og hældning", {
  r <- solve_double_integral("x^2*y^2", "dydx", "-1", "1", "x^2", "1")
  pdf(NULL)
  expect_no_error(r$plot(view = list(theta = 30, phi = 10)))
  expect_no_error(r$plot())
  dev.off()
})

test_that("regn og forenkl: forenkl, gang ud, værdi, differentiér", {
  r <- solve_cas("exp(2*log(x))*x^3", "simplify")
  expect_equal(r$answers[[1]]$value, "x^{5}")
  expect_match(r$steps[[1]]$tex, "e^{2\\ln", fixed = TRUE)                  # udtrykket som skrevet
  r <- solve_cas("(x+1)^2", "expand")
  expect_equal(r$answers[[1]]$value, "x^{2} + 2x + 1")
  r <- solve_cas("1/3 + 1/6", "value")
  expect_equal(v(r), 1 / 2)
  expect_equal(r$answers[[1]]$exact_tex, "\\frac{1}{2}")
  expect_equal(v(solve_cas("choose(52,5)", "value")), 2598960)
  expect_error(solve_cas("x + 1", "value"), "contains")
  r <- solve_cas("x^2*exp(-x)", "diff")
  expect_match(r$answers[[1]]$value, "e^{-x}", fixed = TRUE)
  expect_match(r$answers[[1]]$label, "f'(x)", fixed = TRUE)
  r2 <- solve_cas("x^3", "diff", n = "2")
  expect_equal(r2$answers[[1]]$value, "6x")
})

test_that("regn og forenkl: løs ligning, sum, grænseværdi, integrér, plot", {
  r <- solve_cas("exp(2*x) - 1 = 3", "solve")
  expect_equal(v(r), log(4) / 2, tolerance = 1e-10)
  expect_true(any(grepl("x &=", vapply(r$steps, function(s) s$tex %||% "", ""), fixed = TRUE)))  # isoleringen
  r <- solve_cas("x^2 = 4", "solve")
  roots <- vapply(r$answers, function(a) as.numeric(a$value), 0)
  expect_equal(sort(roots), c(-2, 2), tolerance = 1e-10)
  expect_error(solve_cas("x^2 = -1", "solve"), "no solution")
  expect_equal(v(solve_cas("1/2^k", "sum", a = "1", b = "Inf")), 1, tolerance = 1e-10)
  expect_equal(v(solve_cas("choose(5,k)*0.3^k*0.7^(5-k)", "sum", a = "0", b = "5")), 1, tolerance = 1e-12)
  r <- solve_cas("(1+1/n)^n", "limit", a = "Inf")
  expect_equal(v(r), exp(1), tolerance = 1e-5)
  expect_equal(v(solve_cas("sin(x)/x", "limit", a = "0")), 1, tolerance = 1e-8)
  expect_equal(v(solve_cas("x*sin(x)", "integrate", a = "0", b = "pi/2")), 1, tolerance = 1e-10)
  r <- solve_cas("x^2 - 2", "plot", a = "-3", b = "3")
  pdf(NULL); expect_no_error(r$plot()); dev.off()
  expect_error(solve_cas("x = 2", "simplify"), "equals sign")
})

test_that("regn og forenkl: eksakt svar ved ligning og plots i hver funktion", {
  r <- solve_cas("exp(2*x) - 1 = 3", "solve")
  expect_match(r$answers[[1]]$exact_tex, "ln", fixed = TRUE)                # ln(4)/2, ikke 0.693147
  for (m in c("simplify", "diff", "solve", "limit")) {
    rr <- solve_cas(if (m == "solve") "x^2 = 4" else if (m == "limit") "sin(x)/x" else "x^2*exp(-x)", m, a = if (m == "limit") "0" else "")
    pdf(NULL); expect_no_error(rr$plot()); dev.off()
  }
  rs <- solve_cas("1/2^k", "sum", a = "1", b = "Inf")
  pdf(NULL); expect_no_error(rs$plot()); dev.off()
})

test_that("regn og forenkl: hver kategori har tre eksempler, og de kan alle regnes", {
  for (m in unname(CAS_MODES)) {
    exs <- CAS_EXAMPLE_SETS[[m]]
    expect_length(exs, 3)
    for (ex in exs) {
      r <- solve_cas(ex$expr, m, var = ex$var %||% "", a = ex$a %||% "", b = ex$b %||% "",
                     n = ex$n %||% "1", idx = ex$idx %||% "k")
      expect_s3_class(r, "calc_result")
    }
  }
  # Mindste antal kast, så P(mindst én sekser) ≥ 1/2: 1 - (5/6)^x = 1/2 giver x ≈ 3.8
  r <- solve_cas("1 - (5/6)^x = 1/2", "solve", a = "0", b = "20")
  expect_equal(v(r), log(1/2) / log(5/6), tolerance = 1e-8)
})

test_that("lommeregner: navnet på den afledte følger antal gange", {
  expect_equal(deriv_label(1), "f'(x)")
  expect_equal(deriv_label(2), "f''(x)")
  expect_equal(deriv_label(3), "f'''(x)")
  expect_equal(deriv_label(4), "f^{(4)}(x)")
  expect_equal(solve_cas("x^4", "diff", n = "3")$answers[[1]]$label, "f'''(x)")
})

test_that("tegn mængde: grænser, hjørner og areal", {
  r <- solve_draw_region("0 <= y <= x <= 1", "y <= 2*x^2")
  expect_equal(ans(r, "Area}(D)"), 1 / 2, tolerance = 1e-9)
  expect_equal(ans(r, "D \\cap A"), 1 / 2 - (1 / 8 - 1 / 12), tolerance = 1e-9)   # A dækker alt undtagen mellem 2x² og x for x < 1/2
  expect_true(any(vapply(r$steps, function(s) grepl("0 \\le y \\le x", s$tex %||% "", fixed = TRUE), TRUE)))
  expect_true(any(vapply(r$steps, function(s) grepl("(\\frac{1}{2}, \\frac{1}{2})", s$tex %||% "", fixed = TRUE), TRUE)))   # hvor y = 2x² skærer y = x
  expect_true(is.function(r$plot))
  pdf(NULL); r$plot(); dev.off()
  # Kvartcirklen: areal π/4
  r <- solve_draw_region("x^2 + y^2 <= 1, x >= 0, y >= 0")
  expect_equal(ans(r, "Area"), pi / 4, tolerance = 1e-8)
  expect_identical(curve_label(region_atoms("y <= 2*x^2")[[1]]), "y = 2x²")
  expect_error(solve_draw_region("x > 1, x < 0"), "empty")
  # Hele tal ([IPSR] 5.1.6 Problem 9): 11 punkter, x ∈ {-1, 0, 1}
  r <- solve_draw_region("x^2 + abs(y) <= 2", integers = TRUE)
  expect_equal(ans(r, "|D|"), 11)
  expect_identical(ans(r, "R_X"), "\\{-1, 0, 1\\}")
  expect_identical(ans(r, "R_Y"), "\\{-2, -1, 0, 1, 2\\}")
  pdf(NULL); r$plot(); dev.off()
  r <- solve_draw_region("x^2 + abs(y) <= 2", "y >= 1", integers = TRUE)
  expect_equal(ans(r, "P(A)"), 4 / 11)
})
