# Kapitel 4: kontinuerte stokastiske variable og transformationer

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
  expect_error(solve_custom_cont("x", 0, 1), "integrates to")
})

test_that("transformation: X ~ Unif(0,1), Y = -log(X) er Exp(1)", {
  r <- solve_transform("1", 0, 1, "-log(x)", "exp(-y)", y0 = 1)
  expect_equal(ans(r, "E[Y]"), 1, tolerance = 1e-6)
  expect_equal(ans(r, "f_Y(1)"), exp(-1), tolerance = 1e-6)
  expect_equal(ans(r, "F_Y(1)"), 1 - exp(-1), tolerance = 1e-6)
  r2 <- solve_transform("1/2", -1, 1, "x^2", "", y0 = 0.25)  # ikke monoton: delt i to stykker
  expect_equal(ans(r2, "f_Y(0.25)"), 1, tolerance = 1e-6)      # f_Y(1/4) = 1/(2·sqrt(1/4))
  expect_equal(ans(r2, "F_Y(0.25)"), 0.5, tolerance = 1e-6)    # F_Y(1/4) = P(|X| <= 1/2)
})

test_that("egen tæthed: genkend fordelingen og giv CDF og eksakte svar", {
  lbl <- function(r) vapply(r$answers, function(a) a$label, "")
  get <- function(r, pat) r$answers[[grep(pat, lbl(r), fixed = TRUE)[1]]]

  # Opgaven: f(x) = c e^{-4x}, x >= 0. c = 4, F(x) = 1 - e^{-4x}, P(2 < X < 5) = e^{-8} - e^{-20}, E[X] = 1/4
  r <- solve_custom_cont("c*exp(-4*x)", 0, Inf, a = 2, b = 5)
  expect_equal(v(r), 4)
  expect_equal(r$recognized, "exponential")
  expect_match(get(r, "F_X(x)")$value, "1 - e^{-4x}", fixed = TRUE)
  p <- get(r, "P(2 < X < 5)")
  expect_equal(p$value, exp(-8) - exp(-20))
  expect_equal(p$exact_tex, "e^{-8} - e^{-20}")
  expect_equal(get(r, "E[X]")$value, 0.25)

  # Polynomium: c x^2 på [0, 1] -> c = 3, F(x) = x^3, P(1/2 < X < 1) = 7/8
  r <- solve_custom_cont("c*x^2", 0, 1, a = 0.5, b = 1)
  expect_equal(v(r), 3)
  expect_equal(r$recognized, "polynomial")
  expect_match(get(r, "F_X(x)")$value, "x^{3}", fixed = TRUE)
  expect_equal(get(r, "P(0.5 < X < 1)")$value, 7 / 8)

  # Uniform, normal og gamma
  expect_equal(solve_custom_cont("c", 2, 6)$recognized, "uniform")
  r <- solve_custom_cont("c*exp(-(x-1)^2/8)", -Inf, Inf, a = 0, b = 3)
  expect_equal(r$recognized, "normal")
  expect_equal(get(r, "P(0 < X < 3)")$value, pnorm(3, 1, 2) - pnorm(0, 1, 2), tolerance = 1e-8)
  expect_equal(solve_custom_cont("c*x^2*exp(-2*x)", 0, Inf)$recognized, "gamma")

  # Ikke en standardfordeling: ingen genkendelse, men CDF-tabel
  r <- solve_custom_cont("c*x*exp(-x^2)", 0, Inf)
  expect_null(r$recognized)
  expect_false(is.null(r$table))
})

test_that("transformation: færdigt udtryk for f_Y og genkendelse (gamle eksamenssæt)", {
  # 17/18: Y = e^{2X}, X ~ Exp(3) -> f_Y(y) = 3/2 y^{-5/2} for y > 1, E[Y] = 3
  r <- solve_transform("3*exp(-3*x)", 0, Inf, "exp(2*x)")
  expect_match(ans(r, "f_Y(y)"), "\\frac{3}{2} y^{-\\frac{5}{2}} & y > 1", fixed = TRUE)
  expect_match(ans(r, "F_Y(y)"), "1 - y^{-\\frac{3}{2}}", fixed = TRUE)
  expect_equal(ans(r, "E[Y]"), 3, tolerance = 1e-8)
  expect_equal(ans(r, "Var"), Inf)

  # 2019: Y = -log X med f(x) = 4x^3 på (0, 1) er Exp(4)
  r <- solve_transform("4*x^3", 0, 1, "-log(x)")
  expect_equal(r$recognized, "exponential")
  expect_match(ans(r, "f_Y(y)"), "4e^{-4y}", fixed = TRUE)

  # 21/22: Y = 1 + 1/X med X ~ Unif(0, 1) -> f_Y(y) = (y - 1)^{-2} for y > 2, E[Y] = ∞
  r <- solve_transform("1", 0, 1, "1 + 1/x")
  expect_match(ans(r, "f_Y(y)"), "\\left(y - 1\\right)^{-2} & y > 2", fixed = TRUE)
  expect_equal(ans(r, "E[Y]"), Inf)

  # 24/25: Y = -log(X^3) med X ~ Unif(0, 1) er Exp(1/3)
  expect_equal(solve_transform("1", 0, 1, "-log(x^3)")$recognized, "exponential")

  # 2025: Y = |X| med X ~ N(0, 1): halv-normal, F_Y(y) = 2Φ(y) - 1
  r <- solve_transform("exp(-x^2/2)/sqrt(2*pi)", -Inf, Inf, "abs(x)")
  expect_match(ans(r, "F_Y(y)"), "2\\Phi\\left(y\\right) - 1", fixed = TRUE)
})

test_that("transformation: symbolsk invers, forenkling og parametre som symboler", {
  # Den inverse findes symbolsk, med trin der kan skrives af
  inv <- sym_inverse(quote(exp(2 * x) - 1))
  expect_length(inv, 1)
  expect_equal(eval(inv[[1]]$h, list(y = 3)), log(4) / 2)
  expect_equal(inv[[1]]$eqs[[1]], c("y", "e^{2x} - 1"))
  expect_equal(eval(sym_inverse(quote(1 + 1/x))[[1]]$h, list(y = 3)), 1 / 2)
  expect_length(sym_inverse(quote(x^2)), 2)                          # ±√y, vælges pr. stykke
  expect_length(sym_inverse(quote(x + exp(x))), 0)                   # x to steder: ingen pæn invers

  # Øvelse A: X ~ Exponential(λ), Y = e^{2X} - 1 -> f_Y(y) = λ/2 (y + 1)^{-λ/2 - 1} for y > 0
  r <- solve_transform("lambda*exp(-lambda*x)", 0, Inf, "exp(2*x) - 1")   # λ får selv en testværdi
  fy <- ans(r, "f_Y(y)")
  expect_match(fy, "\\frac{\\lambda}{2} \\left(y + 1\\right)^{-\\frac{\\lambda}{2} - 1} & y > 0", fixed = TRUE)
  expect_match(fy, "\\text{otherwise}", fixed = TRUE)
  tx <- vapply(r$steps, function(s) s$tex %||% "", "")
  expect_true(any(grepl("x &= \\frac{\\ln\\left(y + 1\\right)}{2} = h(y)", tx, fixed = TRUE)))   # isoleringen af x
  lotus <- vapply(r$steps[[length(r$steps)]]$sub$steps, function(s) s$tex %||% "", "")
  expect_true(any(grepl("\\left(e^{2x} - 1\\right) \\cdot f_X(x)", lotus, fixed = TRUE)))  # parentes i LOTUS
  nt <- paste(unlist(r$notes), collapse = " ")
  expect_match(nt, "\\lambda = 3", fixed = TRUE)                  # testværdien nævnes
  expect_match(nt, "depend on the parameters", fixed = TRUE)          # E[Y] kan være ∞ for nogle λ

  # Standardfordeling med en parameter skrevet som navn
  sp <- split_params(CONT_DISTS$exponential, list(lambda = "lambda"), list())
  expect_equal(sp$consts$lambda, 3)
  d <- cont_density_expr("exponential", sp$P, sp$consts)
  expect_equal(d$f, "lambda*exp(-lambda*x)")
  r2 <- solve_transform(d$f, d$lo, d$hi, "exp(2*x) - 1", consts = sp$consts)
  expect_identical(ans(r2, "f_Y(y)"), fy)

  # 2019 med θ: f(x) = θ x^{θ-1} på (0, 1), Y = -log X -> θ e^{-θ y}
  r3 <- solve_transform("theta*x^(theta - 1)", 0, 1, "-log(x)", consts = list(theta = 4))
  expect_match(ans(r3, "f_Y(y)"), "\\theta e^{-\\theta y} & y > 0", fixed = TRUE)

  # Uden symboler: samme svar som før, nu også med isoleringen af x
  r4 <- solve_transform("3*exp(-3*x)", 0, Inf, "exp(2*x)")
  expect_match(ans(r4, "f_Y(y)"), "\\frac{3}{2} y^{-\\frac{5}{2}} & y > 1", fixed = TRUE)
  expect_true(any(grepl("x &= \\frac{\\ln\\left(y\\right)}{2} = h(y)", vapply(r4$steps, function(s) s$tex %||% "", ""), fixed = TRUE)))
})

test_that("transformation: trin 1-7 er Kiderlens syv punkter (opsamlingens slide 12, Afleveringsopgave 7)", {
  # f_X(x) = 3x^2 på (0, 1), Y = -1/2 ln X  ->  f_Y(y) = 6e^{-6y} for y > 0, Y ~ Exponential(6)
  r <- solve_transform("3*x^2", 0, 1, "-1/2*log(x)")
  expect_match(ans(r, "f_Y(y)"), "6e^{-6y} & y > 0", fixed = TRUE)
  expect_equal(r$recognized, "exponential")
  txt <- vapply(r$steps, function(s) s$text %||% "", "")
  tx <- vapply(r$steps, function(s) s$tex %||% "", "")
  expect_match(tx[1], "R_X = (0,\\ 1)", fixed = TRUE)                           # 1. R_X
  expect_match(txt[2], "strictly decreasing", fixed = TRUE)                     # 2. tjek g
  expect_match(txt[2], "Ugeseddel 6, Theorem 4.1′", fixed = TRUE)
  expect_match(tx[2], "g'(x) = -\\frac{1}{2x} < 0", fixed = TRUE)
  expect_match(tx[3], "x \\to 0: &\\quad g(x) \\to \\infty", fixed = TRUE)      # 3. R_Y fra enderne
  expect_match(tx[3], "R_Y = (0,\\ \\infty)", fixed = TRUE)
  expect_match(tx[4], "-2y &= \\ln\\left(x\\right)", fixed = TRUE)              # 4. den inverse h
  expect_match(tx[4], "x &= e^{-2y} = h(y)", fixed = TRUE)
  expect_match(tx[5], "h'(y) = -2e^{-2y}, \\qquad |h'(y)| = 2e^{-2y}", fixed = TRUE)   # 5. h'(y)
  expect_match(tx[6], "= 2e^{-2y} \\cdot 3e^{-4y} \\\\ &= 6e^{-6y}", fixed = TRUE)     # 6. indsæt
  expect_match(tx[6], "\\text{otherwise}", fixed = TRUE)
  expect_match(txt[6], "(e^a)^b = e^{ab}", fixed = TRUE)                        # reglen, der faktisk bruges
  expect_match(tx[7], "\\int_{0}^{\\infty} 6e^{-6y}\\,dy = 1", fixed = TRUE)    # 7. gør prøve
  expect_match(txt[8], "4.2.2", fixed = TRUE)                                   # derefter standardfordelingen
  # LOTUS er foldet sammen til sidst
  sub <- r$steps[[length(r$steps)]]$sub
  expect_match(sub$summary, "LOTUS", fixed = TRUE)
  expect_true(any(grepl("E[Y] = \\int_{0}^{1} -\\frac{1}{2}\\ln\\left(x\\right) \\cdot f_X(x)\\,dx = \\frac{1}{6}",
                        vapply(sub$steps, function(s) s$tex %||% "", ""), fixed = TRUE)))
  expect_equal(ans(r, "E[Y]"), 1 / 6, tolerance = 1e-8)
  expect_equal(ans(r, "Var"), 1 / 36, tolerance = 1e-8)
  expect_equal(to_tex("-1/2*log(x)"), "-\\frac{1}{2}\\ln\\left(x\\right)")
  expect_equal(to_tex("2*x"), "2x")
  # R-koden kan køres, og prøven giver 1
  e <- new.env(parent = globalenv())
  out <- lapply(r$code, function(l) eval(parse(text = l), e))
  expect_equal(out[[length(out)]], 1, tolerance = 1e-6)
  expect_equal(e$fY(0.5), 6 * exp(-3), tolerance = 1e-10)
})

test_that("transformation: samme syv punkter for voksende g, med parameter og for ikke-monoton g", {
  tx <- function(r) vapply(r$steps, function(s) s$tex %||% "", "")
  tt <- tx(solve_transform("3*exp(-3*x)", 0, Inf, "exp(2*x)"))
  expect_match(tt[5], "|h'(y)| = h'(y) = \\frac{1}{2y}", fixed = TRUE)          # voksende: intet fortegnsskift
  expect_match(tt[7], "= 1", fixed = TRUE)
  r <- solve_transform("lambda*exp(-lambda*x)", 0, Inf, "exp(2*x) - 1")         # testværdien skubber ikke numrene
  expect_match(tx(r)[1], "R_X = ", fixed = TRUE)
  expect_match(r$code[1], "lambda <- 3", fixed = TRUE)
  expect_match(tx(solve_transform("exp(-x^2/2)/sqrt(2*pi)", -Inf, Inf, "x^3"))[2], "\\ge 0", fixed = TRUE)   # g'(0) = 0
  tt <- tx(solve_transform("exp(-x^2/2)/sqrt(2*pi)", -Inf, Inf, "x^2"))         # CDF-metoden i trin 4-6
  expect_match(tt[2], "(-\\infty,\\ 0) \\text{ and } (0,\\ \\infty)", fixed = TRUE)
  expect_match(tt[4], "F_Y(y) = P(g(X) \\le y)", fixed = TRUE)
  expect_match(tt[5], "f_Y(y) = F_Y'(y)", fixed = TRUE)
  expect_match(tt[7], "= 1", fixed = TRUE)
})

test_that("par_sum og half_as_sqrt", {
  expect_equal(par_sum("y + 1"), "\\left(y + 1\\right)")
  expect_equal(par_sum("e^{y + 1}"), "e^{y + 1}")
  expect_equal(par_sum("\\left(y - 1\\right)^{-2}"), "\\left(y - 1\\right)^{-2}")
  expect_equal(half_as_sqrt("{y}^{\\frac{1}{2}}"), "\\sqrt{y}")
  expect_equal(half_as_sqrt("{y}^{-\\frac{1}{3}}"), "{y}^{-\\frac{1}{3}}")
})

test_that("egen tæthed: CDF som input, betingelser og symbolske parametre", {
  # 19/20: F(x) = x^3 på (0, 1) -> f(x) = 3x^2
  r <- solve_custom_cont_cdf("x^3", 0, 1, a = 0.5, b = 1)
  expect_equal(ans(r, "E[X]"), 3 / 4, tolerance = 1e-8)
  expect_equal(ans(r, "P(0.5 < X < 1)"), 7 / 8, tolerance = 1e-8)
  expect_error(solve_custom_cont_cdf("x^3 + ", 0, 1))

  # 2019: f(x) = 4x^3, P(X > 3/4 | X > 1/2) = (1 - (3/4)^4) / (1 - (1/2)^4) = 35/48
  r <- solve_custom_cont("4*x^3", 0, 1, event_expr = "x > 3/4", cond_expr = "x > 1/2")
  expect_equal(ans(r, "P(A \\mid B)"), 35 / 48, tolerance = 1e-8)
  expect_equal(ans(r, "P(B)"), 15 / 16, tolerance = 1e-8)

  # 21/22: median af (α - 1) x^{-α} på (1, ∞) er 2^{1/(α-1)}. Tjek med α = 3
  r <- solve_custom_cont("(alpha-1)*x^(-alpha)", 1, Inf, q = 0.5, consts = list(alpha = 3), check_expr = "2^(1/(alpha-1))")
  expect_equal(ans(r, "median"), sqrt(2), tolerance = 1e-6)
  expect_match(r$steps[[length(r$steps)]]$text, "It is correct", fixed = TRUE)
})

test_that("kapitel 4: spørgsmål som rækker, model, [IPSR] og X som standardfordeling", {
  q <- function(type, a = "", b = "") list(type = type, a = a, b = b)
  # Standardfordelinger: begrundelse og henvisning først, interval med < eller ≤
  r <- solve_cont("exponential", list(lambda = 2), "le", x = 1)
  expect_match(r$steps[[1]]$text, "Exponential", fixed = TRUE)
  expect_match(r$steps[[1]]$text, "[IPSR] 4.2.2", fixed = TRUE)
  r <- solve_cont("normal", list(mu = 0, sigma2 = 1), "between", a = -1, b = 1, a_strict = FALSE, b_strict = TRUE)
  expect_match(r$answers[[1]]$label, "-1 \\le X < 1", fixed = TRUE)
  expect_equal(v(r), pnorm(1) - pnorm(-1))

  # Egen tæthed uden spørgsmål: c, E, Var, σ og F som formel; intet hovedsvar
  r <- solve_custom_cont("c*x^2", 0, 1, questions = list())
  expect_identical(r$main, 0)
  expect_equal(length(r$answers), 5)
  expect_equal(ans(r, "c"), 3)
  # Med spørgsmål
  r <- solve_custom_cont("c*x^2", 0, 1, questions = list(
    q("point", "0.5"), q("interval", "0.5", "1"), q("quantile", "0.5"), q("eg", "1/x"),
    q("prob", "x > 1/2"), q("cond", "x > 3/4", "x > 1/2")))
  expect_equal(ans(r, "F_X(0.5)"), 1 / 8, tolerance = 1e-8)
  expect_equal(ans(r, "P(0.5 < X < 1)"), 7 / 8, tolerance = 1e-8)
  expect_equal(ans(r, "median"), 0.5^(1 / 3), tolerance = 1e-6)
  expect_equal(ans(r, "E[\\frac{1}{X}]"), 1.5, tolerance = 1e-8)
  expect_equal(ans(r, "P(X > \\frac{1}{2})"), 7 / 8, tolerance = 1e-8)
  expect_equal(ans(r, "\\mid"), (1 - (3/4)^3) / (1 - (1/2)^3), tolerance = 1e-8)

  # Transformation: X som standardfordeling (17/18: X ~ Exp(3), Y = e^{2X})
  d <- cont_density_expr("exponential", list(lambda = 3))
  r <- solve_transform(d$f, d$lo, d$hi, "exp(2*x)")
  expect_equal(r$answers[[1]]$label, "f_Y(y)")              # f_Y(y) står først
  expect_match(r$answers[[1]]$value, "\\frac{3}{2} y^{-\\frac{5}{2}} & y > 1", fixed = TRUE)
  expect_equal(r$main, 1)
  d <- cont_density_expr("normal", list(mu = 2, sigma2 = 4))
  expect_equal(integrate(make_fun(d$f, "x"), -Inf, Inf)$value, 1, tolerance = 1e-8)
  d <- cont_density_expr("gamma", list(alpha = 3, lambda = 0.5))
  expect_equal(make_fun(d$f, "x")(2), dgamma(2, 3, 0.5), tolerance = 1e-12)
})

test_that("kap. 4: f_Y som polynomium samles, og en sum står i parentes (Vinter 2023/24 Opg 5.2)", {
  # X har tæthed x − x³/4 på (0, 2), Z = 1 − X²/4 har tæthed 2z på (0, 1)
  r <- solve_transform("x - x^3/4", 0, 2, "1 - x^2/4")
  expect_match(r$answers[[1]]$value, "2y & 0 < y < 1", fixed = TRUE)
  expect_false(grepl("-\frac{1}{2} -4y", paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = " "), fixed = TRUE))
})

test_that("transformation: ikke-monoton g løses med CDF-metoden (Theorem 4.2 er ikke pensum)", {
  txt <- function(r) paste(vapply(r$steps, function(s) paste(s$text %||% "", s$tex %||% ""), ""), collapse = "\n")
  # Y = X² med X ~ Uniform(-1, 1): F_Y(y) = F_X(√y) − F_X(−√y), f_Y(y) = 1/(2√y)
  r <- solve_transform("1/2", -1, 1, "x^2", "", y0 = 0.25)
  t <- txt(r)
  expect_match(t, "CDF method", fixed = TRUE)
  expect_no_match(t, "Theorem 4.2", fixed = TRUE)
  expect_match(t, "F_Y(y) = P(g(X) \\le y)", fixed = TRUE)
  expect_match(t, "F_X\\left(\\sqrt{y}\\right) - F_X\\left(-\\sqrt{y}\\right)", fixed = TRUE)
  expect_equal(ans(r, "f_Y(0.25)"), 1, tolerance = 1e-6)
  expect_true(any(grepl("FY <- function(y)", r$code, fixed = TRUE)))
  # Forskellige værdimængder: X ~ Uniform(-1, 2), Y = X². For 1 < y < 4 er hele (-1, 0] med
  r2 <- solve_transform("1/3", -1, 2, "x^2", "", y0 = 2)
  t2 <- txt(r2)
  expect_match(t2, "y \\in (0,\\ 1)", fixed = TRUE)
  expect_match(t2, "y \\in (1,\\ 4)", fixed = TRUE)
  expect_equal(ans(r2, "f_Y(2)"), 1 / (6 * sqrt(2)), tolerance = 1e-6)
  # |X| med en tæthed på (-1, 1): F_Y(y) = F_X(y) − F_X(−y)
  r3 <- solve_transform("(x <= 0)*(x + 1) + (x > 0)*x", -1, 1, "abs(x)", "")
  expect_match(txt(r3), "F_X\\left(y\\right) - F_X\\left(-y\\right)", fixed = TRUE)
})
