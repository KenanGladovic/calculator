# Kør med: testthat::test_dir("tests/testthat") fra projektmappen

library(shiny)
library(bslib)
old <- setwd(file.path("..", ".."))   # så notes/ kan findes
for (f in list.files("R", full.names = TRUE)) source(f, encoding = "UTF-8")
setwd(old)

v <- function(res, i = 1) res$answers[[i]]$value

# Hjælper: find et svar ud fra dets label
ans <- function(r, pat) {
  lbl <- vapply(r$answers, function(a) a$label, "")
  i <- grep(pat, lbl, fixed = TRUE)
  if (!length(i)) stop("Intet svar med label ", pat)
  r$answers[[i[1]]]$value
}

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
  # afhængigt eksempel: P(A) = 0.5, P(B) = 0.4, P(A ∩ B) = 0.1. Alle oplysningstyper skal give samme snit
  for (k in list(list("snit", 0.1), list("forening", 0.8), list("a_givet_b", 0.25), list("b_givet_a", 0.2),
                 list("a_givet_bc", 2/3), list("b_givet_ac", 0.6), list("ingen", 0.2),
                 list("kun_a", 0.4), list("kun_b", 0.3), list("praecis_en", 0.7))) {
    expect_equal(v(solve_two_events(0.5, 0.4, k[[1]], k[[2]]), 1), 0.1, info = k[[1]])
  }
  r2 <- solve_two_events(0.5, 0.4, "snit", 0.1)
  expect_equal(v(r2, 6), 0.5)   # P(Aᶜ)
  expect_equal(v(r2, 7), 0.6)   # P(Bᶜ)
  expect_equal(v(r2, 8), 0.2)   # P(ingen) = P(Aᶜ ∩ Bᶜ)
  expect_equal(v(r2, 9), 0.7)   # P(præcis én)
  expect_identical(r2$main, 0)  # intet hovedsvar: alle svar vises ens

  # Flere oplysninger (plus-knappen): hver oplysning er en ligning i de fire felter
  f <- function(type, v = NA) list(type = type, v = v)
  # klassisk: P(A), P(B) og én mere går via solve_two_events
  expect_equal(v(solve_two_facts(list(f("pA", 0.5), f("pB", 0.4), f("forening", 0.8))), 1), 0.1)
  # total sandsynlighed uden P(B): P(A) = 0.5, P(B | A) = 0.2, P(B | Aᶜ) = 0.6 giver P(B) = 0.4
  r3 <- solve_two_facts(list(f("pA", 0.5), f("b_givet_a", 0.2), f("b_givet_ac", 0.6)))
  expect_equal(v(r3, 1), 0.1)
  expect_equal(v(r3, 7), 0.6)   # P(Bᶜ)
  expect_equal(v(r3, 4), 0.2)   # P(B | A)
  # uden P(A) og P(B): snit, kun A og kun B
  expect_equal(v(solve_two_facts(list(f("snit", 0.1), f("kun_a", 0.4), f("kun_b", 0.3))), 8), 0.2)
  # uafhængighed er ikke lineær: P(A) = 0.5 og P(A ∪ B) = 0.7 giver P(B) = 0.4
  r4 <- solve_two_facts(list(f("pA", 0.5), f("forening", 0.7), f("uafh")))
  expect_equal(v(r4, 1), 0.2)
  # en ekstra oplysning, der passer, er fin; en der modsiger giver fejl
  expect_equal(v(solve_two_facts(list(f("pA", 0.5), f("pB", 0.4), f("snit", 0.1), f("ingen", 0.2))), 2), 0.8)
  expect_error(solve_two_facts(list(f("pA", 0.5), f("pB", 0.4), f("snit", 0.1), f("ingen", 0.3))), "modsiger")
  expect_error(solve_two_facts(list(f("pA", 0.5), f("pB", 0.4))), "mangler")
  # tomme felter springes over
  expect_equal(v(solve_two_facts(list(f("pA", 0.5), f("pB", 0.4), f("snit", 0.1), f("kun_a", NA))), 1), 0.1)
  # klassisk test: prævalens 1 %, sensitivitet 0.95, falsk positiv 0.05 (bogen 1.4.3-type)
  b <- solve_bayes(c(0.01, 0.99), c(0.95, 0.05))
  expect_equal(v(b, 1), 0.059)
  expect_equal(v(b, 2), 0.0095 / 0.059)
  expect_error(solve_bayes(c(0.5, 0.4), c(0.1, 0.2)), "summere til 1")
  t3 <- solve_three_events(.5, .5, .5, .25, .25, .25, .125)
  expect_equal(v(t3, 1), 0.875)
  # Kapitel 1 følger To hændelser: intet hovedsvar, alle typiske spørgsmål som svar
  b2 <- solve_bayes(c(0.01, 0.99), c(0.95, 0.05))
  expect_identical(b2$main, 0)
  expect_equal(v(b2, 4), 0.941)                       # P(Aᶜ)
  expect_equal(v(b2, 5), 0.01 * 0.05 / 0.941)         # P(B₁ | Aᶜ)
  t4 <- solve_three_events(.5, .4, .3, .2, .15, .1, .05)
  expect_identical(t4$main, 0)
  expect_equal(v(t4, 4), 0.05)   # P(alle tre)
  expect_equal(v(t4, 5), 0.3)    # P(præcis to) = 0.45 − 3 · 0.05
  expect_equal(v(t4, 6), 0.35)   # P(mindst to) = 0.45 − 2 · 0.05
  expect_identical(solve_sample_space(1:6, 2, A = "x1 %% 2 == 0", B = "s >= 10")$main, 0)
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
  expect_equal(ans(r, "E[Y]"), 1, tolerance = 1e-6)
  expect_equal(ans(r, "f_Y(1)"), exp(-1), tolerance = 1e-6)
  expect_equal(ans(r, "F_Y(1)"), 1 - exp(-1), tolerance = 1e-6)
  r2 <- solve_transform("1/2", -1, 1, "x^2", "", y0 = 0.25)  # ikke monoton: delt i to stykker
  expect_equal(ans(r2, "f_Y(0.25)"), 1, tolerance = 1e-6)      # f_Y(1/4) = 1/(2·sqrt(1/4))
  expect_equal(ans(r2, "F_Y(0.25)"), 0.5, tolerance = 1e-6)    # F_Y(1/4) = P(|X| <= 1/2)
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
  expect_error(solve_phi_inv(1), "mellem")

  expect_equal(v(solve_komb("uordnet_uden", 52, 5)), 2598960)   # pokerhænder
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
  inv <- sym_inverse(quote(exp(2*x) - 1))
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
  expect_match(fy, "\\text{ellers}", fixed = TRUE)
  tx <- vapply(r$steps, function(s) s$tex %||% "", "")
  expect_true(any(grepl("x_1 &= \\frac{\\ln\\left(y + 1\\right)}{2}", tx, fixed = TRUE)))   # isoleringen af x
  expect_true(any(grepl("\\left(e^{2x} - 1\\right) \\cdot f_X(x)", tx, fixed = TRUE)))  # parentes i LOTUS
  nt <- paste(unlist(r$notes), collapse = " ")
  expect_match(nt, "\\lambda = 3", fixed = TRUE)                  # testværdien nævnes
  expect_match(nt, "afhænge af parametrene", fixed = TRUE)          # E[Y] kan være ∞ for nogle λ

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
  expect_true(any(grepl("x_1 &= \\frac{\\ln\\left(y\\right)}{2}", vapply(r4$steps, function(s) s$tex %||% "", ""), fixed = TRUE)))
})

test_that("transformation som i [IPSR] Example 4.9 (Afleveringsopgave 7)", {
  # f_X(x) = 3x^2 på (0, 1), Y = -1/2 ln X  ->  f_Y(y) = 6e^{-6y} for y > 0, Y ~ Exponential(6)
  r <- solve_transform("3*x^2", 0, 1, "-1/2*log(x)")
  expect_match(ans(r, "f_Y(y)"), "6e^{-6y} & y > 0", fixed = TRUE)
  expect_equal(r$recognized, "exponential")
  st <- r$steps
  txt <- vapply(st, function(s) s$text %||% "", "")
  tx <- vapply(st, function(s) s$tex %||% "", "")
  pos <- function(pat, v = txt) which(grepl(pat, v, fixed = TRUE))[1]
  # Bogens rækkefølge: R_Y, g' og monotoni, x_1, indsæt, udtryk i y, fordeling. LOTUS til sidst
  expect_true(pos("Værdimængden") < pos("monoton"))
  expect_equal(pos("g'(x) &= -\\frac{1}{2x}", tx), pos("monoton"))            # g' vist, før g kaldes aftagende
  expect_match(txt[pos("Tjek:")], "f_X(x) > 0", fixed = TRUE)                     # range R_X forklaret
  expect_match(txt[pos("Tjek:")], "R_X", fixed = TRUE)                            # bogens ord, ikke "støtte"
  expect_false(any(grepl("støtte", txt, fixed = TRUE)))
  expect_false(any(grepl("x₁", txt, fixed = TRUE)))                               # x_1 som formel, ikke x₁ som tekst
  expect_match(txt[pos("monoton")], "g'(x) < 0", fixed = TRUE)
  expect_match(txt[pos("monoton")], "Theorem 4.1", fixed = TRUE)
  expect_true(pos("monoton") < pos("x_1 &=", tx))
  expect_true(any(grepl("-2y &= \\ln\\left(x_1\\right)", tx, fixed = TRUE)))   # forenklet med det samme
  expect_true(any(grepl("x_1 &= e^{-2y}", tx, fixed = TRUE)))                  # ikke e^{y/(-1/2)}
  expect_true(any(grepl("f_X(x_1) = 3x_1^{2}", tx, fixed = TRUE)))              # x_1 ligger i støtten
  expect_true(any(grepl("\\left|g'(x_1)\\right| = \\frac{1}{2x_1}", tx, fixed = TRUE)))
  expect_true(any(grepl("= 3x_1^{2} \\cdot 2x_1 = 6x_1^{3}", tx, fixed = TRUE)))
  expect_true(any(grepl("6\\left(e^{-2y}\\right)^{3} = 6e^{-6y}", tx, fixed = TRUE)))
  rules <- txt[pos("Udtryk i y")]
  expect_match(rules, "(e^a)^b = e^{ab}", fixed = TRUE)                       # reglen, der faktisk bruges
  expect_false(grepl("\\ln b} = b^a", rules, fixed = TRUE))                      # e^{a ln b} bruges ikke her
  expect_match(txt[pos("Sammenlign")], "4.2.2", fixed = TRUE)
  expect_true(pos("Sammenlign") < pos("LOTUS"))                                  # kontrol til sidst
  expect_true(any(grepl("E[Y] = \\int_{0}^{1} -\\frac{1}{2}\\ln\\left(x\\right) \\cdot f_X(x)\\,dx = \\frac{1}{6}", tx, fixed = TRUE)))
  expect_equal(ans(r, "E[Y]"), 1 / 6, tolerance = 1e-8)
  expect_equal(ans(r, "Var"), 1 / 36, tolerance = 1e-8)
  expect_equal(to_tex("-1/2*log(x)"), "-\\frac{1}{2}\\ln\\left(x\\right)")
  expect_equal(to_tex("2*x"), "2x")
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
  expect_match(r$steps[[length(r$steps)]]$text, "Det passer", fixed = TRUE)
})

test_that("egen fordeling: trappe-CDF og betingelser", {
  # Trappe-CDF: F = 0.2, 0.7, 1 i 0, 1, 2 -> PMF 0.2, 0.5, 0.3
  r <- solve_custom_disc(c(0, 1, 2), "cdf", probs = c(0.2, 0.7, 1))
  expect_equal(r$table[["P(X = x)"]], c(0.2, 0.5, 0.3))
  expect_equal(ans(r, "E[X]"), 1.1)
  expect_error(solve_custom_disc(c(0, 1), "cdf", probs = c(0.6, 0.5)), "voksende")

  # 2026-typen: P(X >= 3 | X >= 2) for P(X = x) = c x, x = 1..4
  r <- solve_custom_disc(1:4, "formel", p_expr = "c*x", event_expr = "x >= 3", cond_expr = "x >= 2")
  expect_equal(ans(r, "\\mid"), 7 / 9)
})

test_that("standardfordelinger: diskret fraktil og f(x) i et punkt", {
  r <- solve_disc("binomial", list(n = 10, p = 0.3), "quantile", q = 0.5)
  expect_equal(v(r), qbinom(0.5, 10, 0.3))
  # 18/19: mindste antal kast, så P(første sekser senest i kast n) >= 1/2
  expect_equal(v(solve_disc("geometric", list(p = 1/6), "quantile", q = 0.5)), 4)
  r <- solve_cont("normal", list(mu = 0, sigma2 = 1), "le", x = 0)
  expect_equal(ans(r, "f_X(0)"), dnorm(0))
})

test_that("simulering og integraler (gamle eksamenssæt)", {
  # 18/19: E[sin X] med X ~ Exp(2). Eksakt: λ/(λ² + 1) = 2/5
  r <- solve_mc_expect("exponential", list(lambda = 2), "sin(x)", N = 20000, seed = 1)
  expect_equal(ans(r, "eksakt"), 0.4, tolerance = 1e-8)
  expect_lt(abs(v(r) - 0.4), 5 * ans(r, "SE"))
  # 2019: E[e^X] med X ~ Poisson(1) er e^{e - 1}
  r <- solve_mc_expect("poisson", list(lambda = 1), "exp(x)", N = 20000, seed = 2)
  expect_equal(ans(r, "eksakt"), exp(exp(1) - 1), tolerance = 1e-8)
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

test_that("blandingsfordeling og Bayes med fordelinger (23/24)", {
  # Krone -> Uniform(0, 5), plat -> Uniform(0, 10). P(krone | 4 <= X <= 7) = 0.1 / 0.25 = 0.4
  r <- solve_mixture(c("Krone", "Plat"), c(0.5, 0.5), c("uniform", "uniform"),
                     list(list(a = 0, b = 5), list(a = 0, b = 10)), 4, 7)
  expect_equal(v(r, 1), 0.25)
  expect_equal(v(r, 2), 0.4)
  expect_equal(ans(r, "E[X]"), 3.75)
})

test_that("to uafhængige variable (19/20)", {
  # X ~ Poisson(1), Y ~ Geometric(1/2): P(Y = 2 | X + Y = 2) = 1/3
  r <- solve_two_indep(list(kind = "dist", dist = "poisson", P = list(lambda = 1)),
                       list(kind = "dist", dist = "geometric", P = list(p = 0.5)),
                       event_expr = "y == 2", cond_expr = "x + y == 2", z_expr = "x + y")
  expect_equal(ans(r, "\\mid"), 1 / 3, tolerance = 1e-10)
  expect_equal(ans(r, "E[X + Y]"), 3, tolerance = 1e-8)
  # Egne lister og en simultan tabel
  r <- solve_two_indep(list(kind = "liste", x = c(-1, 0, 1), p = c(0.25, 0.5, 0.25)),
                       list(kind = "liste", x = c(0, 1), p = c(0.5, 0.5)),
                       event_expr = "x < 1 | y > 0", z_expr = "abs(x) + y")
  expect_equal(ans(r, "eller"), 1 - 0.25 * 0.5)
  expect_false(is.null(r$table))
})

test_that("endeligt udfaldsrum: to terninger (2024)", {
  r <- solve_sample_space(1:6, 2, A = "x1 %% 2 == 0", B = "s >= 10", C = "x1 == x2")
  expect_equal(ans(r, "P(A)"), 1 / 2)
  expect_equal(ans(r, "P(B)"), 1 / 6)
  expect_equal(ans(r, "P(A \\mid B)"), 2 / 3)
  expect_equal(ans(r, "A og B uafhængige"), "\\text{nej}")
  expect_equal(ans(r, "givet C"), "\\text{ja}")
  expect_error(solve_sample_space(1:6, 2, A = "x1 + 1"), "betingelse")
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
  expect_match(disc_query_help("eq", "3", "", "", "geometric"), "fiaskoer", fixed = TRUE)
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

test_that("diskret interval med < eller ≤ ved hver grænse ([IPSR] 3.3 Problem 6)", {
  P <- list(lambda = 15)
  # P(10 < X <= 15) = F(15) - F(10)
  r <- solve_disc("poisson", P, "between", a = 10, b = 15, a_strict = TRUE)
  expect_equal(v(r), ppois(15, 15) - ppois(10, 15))
  expect_match(r$answers[[1]]$label, "10 < X \\le 15", fixed = TRUE)
  # standard er stadig ≤ ved begge grænser
  expect_equal(v(solve_disc("poisson", P, "between", a = 10, b = 15)), ppois(15, 15) - ppois(9, 15))
  # P(10 < X < 15) og P(10 <= X < 15)
  expect_equal(v(solve_disc("poisson", P, "between", a = 10, b = 15, a_strict = TRUE, b_strict = TRUE)), ppois(14, 15) - ppois(10, 15))
  expect_equal(v(solve_disc("poisson", P, "between", a = 10, b = 15, b_strict = TRUE)), ppois(14, 15) - ppois(9, 15))
  expect_equal(v(solve_disc("poisson", P, "between", a = 5, b = 5, a_strict = TRUE)), 0)
})

test_that("kapitel 3: spørgsmål som rækker, intet hovedsvar og [IPSR]-henvisninger", {
  q <- function(type, a = "", b = "") list(type = type, a = a, b = b)
  # Sommer 2018, opg. 1: P(-1) = 0.2, P(0) = 0.3, P(1) = 0.5
  r <- solve_custom_disc(c(-1, 0, 1), "liste", probs = c(0.2, 0.3, 0.5), questions = list())
  expect_equal(ans(r, "E[X]"), 0.3)
  expect_equal(ans(r, "{Var}(X)"), 0.61)
  expect_equal(length(r$answers), 3)                      # kun E, Var og σ uden spørgsmål
  expect_identical(r$main, 0)
  r <- solve_custom_disc(c(-1, 0, 1), "liste", probs = c(0.2, 0.3, 0.5), questions = list(
    q("prob", "x > 0"), q("cond", "x == 1", "x >= 0"), q("eg", "x^2"), q("dist", "abs(x)")))
  expect_equal(ans(r, "P(X > 0)"), 0.5)
  expect_equal(ans(r, "\\mid"), 0.625)
  expect_equal(ans(r, "E[{X}^{2}]"), 0.7)                 # svarnavnet bruger funktionen, ikke g
  expect_equal(r$extra[[1]]$df[["P(Y = y)"]], c(0.3, 0.7))
  expect_match(paste(vapply(r$steps, function(s) s$text %||% "", ""), collapse = " "), "[IPSR] 3.2.3", fixed = TRUE)

  # Standardfordelinger: begrundelse for modellen og henvisning
  r <- solve_disc("poisson", list(lambda = 200), "le", x = 180)
  expect_match(r$steps[[1]]$text, "Poisson", fixed = TRUE)
  expect_match(r$steps[[1]]$text, "[IPSR] 3.1.5", fixed = TRUE)

  # Vinter 2017/18, opg. 1: X og Y uafhængige
  X <- list(kind = "liste", x = 0:2, p = c(0.2, 0.3, 0.5)); Y <- list(kind = "liste", x = 0:2, p = c(0.4, 0.3, 0.3))
  r <- solve_two_indep(X, Y, questions = list(
    q("prob", "x < 2 & y > 1"), q("prob", "x < 2 | y < 2"), q("cov", "2*x - 5*y", "7*x + 4*y + 1")))
  expect_equal(ans(r, "E[X]"), 1.3)
  expect_equal(ans(r, "{Var}(X)"), 0.61, tolerance = 1e-12)
  expect_equal(ans(r, "{Var}(Y)"), 0.69, tolerance = 1e-12)
  expect_equal(ans(r, "\\text{og}"), 0.15)
  expect_equal(ans(r, "\\text{eller}"), 0.85)
  expect_equal(ans(r, "Cov"), 14 * 0.61 - 20 * 0.69, tolerance = 1e-12)
  expect_identical(r$main, 0)
  expect_false(is.null(r$table_caption))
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

test_that("simulering i to trin (Vinter 2024/25, opg. 10) og R-kode under svaret", {
  # X ~ Exponential(3), Y | X = x ~ N(x, 1): E[Y] = 1/3, Var(Y) = 1 + 1/9
  r <- solve_mc_two_stage("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = "1"), N = 20000, seed = 1)
  expect_equal(ans(r, "E[Y]"), 1 / 3, tolerance = 1e-8)
  expect_equal(ans(r, "eksakt}"), 1 / 3, tolerance = 1e-8)
  expect_equal(r$answers[[5]]$value, 1 + 1 / 9, tolerance = 1e-8)   # Var(Y) eksakt
  expect_lt(abs(v(r) - 1 / 3), 5 * ans(r, "SE"))
  expect_true(r$code_first)
  expect_match(paste(r$code, collapse = "\n"), "rnorm(N, mean = x, sd = sqrt(1))", fixed = TRUE)
  expect_error(solve_mc_two_stage("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = ""), N = 100), "sigma2")
  # Store tals lov står som en sætning i mellemregningerne
  r <- solve_mc_expect("exponential", list(lambda = 2), "sin(x)", N = 1000)
  expect_true(any(grepl("store tals lov går gennemsnittet", vapply(r$steps, function(s) s$text %||% "", ""), fixed = TRUE)))
  expect_true(r$code_first)
})

test_that("integraler: enkelt med plot og dobbelt i begge rækkefølger (Kiderlens slides, Example 6.3.1-6.3.2)", {
  # Enkeltintegral: areal under grafen, med plot
  r <- solve_single_integral("x*sin(x)", 0, "pi/2")
  expect_equal(value_of(r), 1, tolerance = 1e-10)
  expect_true(is.function(r$plot))
  pdf(NULL); r$plot(); dev.off()

  # Example 6.3.2: ∬ x²y² over D = {-1 ≤ x ≤ 1, x² ≤ y ≤ 1} = 4/27
  r <- solve_double_integral("x^2*y^2", "dydx", "-1", "1", "x^2", "1")
  expect_equal(value_of(r), 4 / 27, tolerance = 1e-10)
  expect_equal(r$answers[[1]]$exact_tex, "\\frac{4}{27}")
  tx <- vapply(r$steps, function(s) s$tex %||% "", "")
  expect_true(any(grepl("A(x) =", tx, fixed = TRUE)))                     # indre integral med x fast
  expect_true(any(grepl("\\frac{1}{3} x^{2} - \\frac{1}{3} x^{8}", tx, fixed = TRUE)))
  expect_true(is.function(r$plot))
  pdf(NULL); r$plot(); dev.off()
  # Samme område med y yderst: D = {0 ≤ y ≤ 1, -√y ≤ x ≤ √y}
  r2 <- solve_double_integral("x^2*y^2", "dxdy", "0", "1", "-sqrt(y)", "sqrt(y)")
  expect_equal(value_of(r2), 4 / 27, tolerance = 1e-10)
  expect_true(any(grepl("A(y) =", vapply(r2$steps, function(s) s$tex %||% "", ""), fixed = TRUE)))

  # Example 6.3.1: rektangel [-1, 1] × [0, 1], x³y giver 0
  expect_equal(value_of(solve_double_integral("x^3*y", "dydx", "-1", "1", "0", "1")), 0, tolerance = 1e-12)
  # Trekant 0 < y < x < 1 med f = 2: hele massen er 1
  expect_equal(value_of(solve_double_integral("2", "dydx", "0", "1", "0", "x")), 1, tolerance = 1e-10)
  # Uendelig grænse: ∫_0^∞ ∫_0^x e^{-x-y} dy dx = 1/2
  r3 <- solve_double_integral("exp(-x-y)", "dydx", "0", "Inf", "0", "x")
  expect_equal(value_of(r3), 1 / 2, tolerance = 1e-8)
  pdf(NULL); r3$plot(); dev.off()
  # Fejl: nedre grænse over øvre
  expect_error(solve_double_integral("1", "dydx", "0", "1", "1", "x"), "mindre end")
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
  expect_true(any(grepl("integrér \\(f(x, y) = x^{2} y^{2}\\) i \\(y\\)", txt, fixed = TRUE)))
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
  expect_equal(value_of(r), 1 / 2)
  expect_equal(r$answers[[1]]$exact_tex, "\\frac{1}{2}")
  expect_equal(value_of(solve_cas("choose(52,5)", "value")), 2598960)
  expect_error(solve_cas("x + 1", "value"), "indeholder")
  r <- solve_cas("x^2*exp(-x)", "diff")
  expect_match(r$answers[[1]]$value, "e^{-x}", fixed = TRUE)
  expect_match(r$answers[[1]]$label, "f'(x)", fixed = TRUE)
  r2 <- solve_cas("x^3", "diff", n = "2")
  expect_equal(r2$answers[[1]]$value, "6x")
})

test_that("regn og forenkl: løs ligning, sum, grænseværdi, integrér, plot", {
  r <- solve_cas("exp(2*x) - 1 = 3", "solve")
  expect_equal(value_of(r), log(4) / 2, tolerance = 1e-10)
  expect_true(any(grepl("x &=", vapply(r$steps, function(s) s$tex %||% "", ""), fixed = TRUE)))  # isoleringen
  r <- solve_cas("x^2 = 4", "solve")
  roots <- vapply(r$answers, function(a) as.numeric(a$value), 0)
  expect_equal(sort(roots), c(-2, 2), tolerance = 1e-10)
  expect_error(solve_cas("x^2 = -1", "solve"), "ingen løsning")
  expect_equal(value_of(solve_cas("1/2^k", "sum", a = "1", b = "Inf")), 1, tolerance = 1e-10)
  expect_equal(value_of(solve_cas("choose(5,k)*0.3^k*0.7^(5-k)", "sum", a = "0", b = "5")), 1, tolerance = 1e-12)
  r <- solve_cas("(1+1/n)^n", "limit", a = "Inf")
  expect_equal(value_of(r), exp(1), tolerance = 1e-5)
  expect_equal(value_of(solve_cas("sin(x)/x", "limit", a = "0")), 1, tolerance = 1e-8)
  expect_equal(value_of(solve_cas("x*sin(x)", "integrate", a = "0", b = "pi/2")), 1, tolerance = 1e-10)
  r <- solve_cas("x^2 - 2", "plot", a = "-3", b = "3")
  pdf(NULL); expect_no_error(r$plot()); dev.off()
  expect_error(solve_cas("x = 2", "simplify"), "Lighedstegn")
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
  expect_equal(value_of(r), log(1/2) / log(5/6), tolerance = 1e-8)
})

test_that("lommeregner: navnet på den afledte følger antal gange", {
  expect_equal(deriv_label(1), "f'(x)")
  expect_equal(deriv_label(2), "f''(x)")
  expect_equal(deriv_label(3), "f'''(x)")
  expect_equal(deriv_label(4), "f^{(4)}(x)")
  expect_equal(solve_cas("x^4", "diff", n = "3")$answers[[1]]$label, "f'''(x)")
})

# Kapitel 5 -------------------------------------------------------------------------------------
q5 <- function(type, a, b = "") list(type = type, a = a, b = b)

test_that("kapitel 5: områder deles op i stykker med grænser", {
  p <- region_pieces(region_atoms("0 <= y <= x <= 1, y <= 2*x^2"), "y", "x")
  expect_length(p, 2)
  expect_equal(p[[1]]$b, 1 / 2)
  p <- region_pieces(region_atoms("0 <= x <= 1, 0 <= y <= x^2"), "x", "y")
  expect_length(p, 1)
  expect_identical(deparse(p[[1]]$lo), "sqrt(y)")
  p <- region_pieces(region_atoms("0 <= x <= 2, x <= y"), "x", "y")
  expect_length(p, 2)
  expect_true(is.infinite(p[[2]]$b))
  expect_error(region_atoms("0 < y == x"), "<, <=")
})

test_that("kapitel 5: simultan tæthed (eksamenssæt)", {
  # Vinter 2017/18: 2(x + y) på 0 < y < x < 1
  r <- solve_joint_pdf("2*(x + y)", "0 < y < x < 1", list(q5("expect", "y"), q5("expect", "x*y")))
  expect_match(ans(r, "f_X(x)"), "3x^{2}", fixed = TRUE)
  expect_match(ans(r, "f_Y(y)"), "3y^{2}", fixed = TRUE)
  expect_equal(ans(r, "E[Y]"), 5 / 12, tolerance = 1e-9)
  expect_equal(ans(r, "E[X \\cdot Y]"), 1 / 3, tolerance = 1e-9)
  expect_identical(ans(r, "uafhængige"), "\\text{nej}")
  expect_identical(r$main, 0)
  # Sommer 2019: uniform på enhedskvadratet, P(X < Y/2) = 1/4
  r <- solve_joint_pdf("1", "0 < x < 1, 0 < y < 1", list(q5("prob", "x < y/2")))
  expect_equal(ans(r, "P("), 1 / 4, tolerance = 1e-9)
  expect_identical(ans(r, "uafhængige"), "\\text{ja}")
  # Vinter 2022/23: 21y² på 0 ≤ x ≤ 1, 0 ≤ y ≤ x²
  r <- solve_joint_pdf("21*y^2", "0 <= x <= 1, 0 <= y <= x^2", list(q5("prob", "y <= x^3"), q5("var", "1/x^3")))
  expect_match(ans(r, "f_X(x)"), "7x^{6}", fixed = TRUE)
  expect_equal(ans(r, "P("), 7 / 10, tolerance = 1e-9)
  expect_equal(ans(r, "Var"), 63 / 16, tolerance = 1e-7)
  # Sommer 2024: 6y på 0 ≤ y ≤ x ≤ 1, P(Y ≤ 2X²) med to stykker
  r <- solve_joint_pdf("6*y", "0 <= y <= x <= 1", list(q5("prob", "y <= 2*x^2")))
  expect_equal(ans(r, "P("), 19 / 20, tolerance = 1e-9)
  # Sommer 2025: e^{x - y}/2 på 0 ≤ x ≤ 2, x ≤ y, betinget tæthed givet Y = 1
  r <- solve_joint_pdf("exp(x - y)/2", "0 <= x <= 2, x <= y", list(q5("condx", "1")))
  expect_match(ans(r, "f_{X|Y}"), "1 - e^{-1}", fixed = TRUE)
  expect_equal(ans(r, "E[X \\mid Y"), 1 / (exp(1) - 1), tolerance = 1e-8)
  # Sommer 2026 (reeksamen): y på [0, 2] × [0, 1], uafhængige, P(X² ≤ Y) = 2/5
  r <- solve_joint_pdf("y", "0 <= x <= 2, 0 <= y <= 1", list(q5("prob", "x^2 <= y")))
  expect_identical(ans(r, "uafhængige"), "\\text{ja}")
  expect_match(Filter(function(a) identical(a$rel, "\\sim"), r$answers)[[1]]$value, "Uniform", fixed = TRUE)
  expect_equal(ans(r, "P("), 2 / 5, tolerance = 1e-9)
  # Sommer 2021: c·xy² på kvartcirklen giver c = 15 og E[XY] = 2/7
  r <- solve_joint_pdf("c*x*y^2", "x^2 + y^2 <= 1, x >= 0, y >= 0", list(q5("expect", "x*y")))
  expect_equal(ans(r, "c"), 15, tolerance = 1e-8)
  expect_equal(ans(r, "E[X \\cdot Y]"), 2 / 7, tolerance = 1e-8)
  # Klar fejl, når tætheden ikke integrerer til 1
  expect_error(solve_joint_pdf("x", "0 < x < 1, 0 < y < 1"), "ikke 1")
})

test_that("kapitel 5: simultan PMF (eksamenssæt)", {
  # Sommer 2018: tabel i tyvendedele
  M <- parse_joint_table("1/20 3/20 2/20\n5/20 1/20 1/20\n3/20 2/20 2/20", 3, 3)
  r <- solve_joint_pmf(0:2, 0:2, M, questions = list(q5("expect", "2*x + 1"), q5("var", "2*x + 1"),
                                                     q5("cond", "x + y == 2", "y == 1"), q5("cond", "y == 1", "x + y == 2")))
  expect_equal(r$table[["0"]][4], "0.45")
  expect_equal(ans(r, "E[2X + 1]"), 3.1)
  expect_equal(ans(r, "Var}(2X + 1)"), 2.59, tolerance = 1e-12)
  expect_equal(v(r, 9), 1 / 6); expect_equal(v(r, 10), 1 / 6)
  # Sommer 2019: kovarians -0.05, ikke uafhængige
  M <- parse_joint_table("0.05 0.10 0.15; 0.20 0.05 0.15; 0.05 0.15 0.10", 3, 3)
  r <- solve_joint_pmf(0:2, 0:2, M, questions = list(q5("condx", "1")))
  expect_equal(ans(r, "Cov}(X, Y)"), -0.05, tolerance = 1e-12)
  expect_identical(ans(r, "uafhængige"), "\\text{nej}")
  expect_equal(ans(r, "E[X \\mid Y = 1]"), 0.35 / 0.3, tolerance = 1e-12)
  # Sommer 2026 (reeksamen): udfyld tabellen ud fra marginalerne
  M <- parse_joint_table("1/18 ? ?; ? ? 1/6", 2, 3)
  r <- solve_joint_pmf(0:1, 0:2, M, px = c(1/2, 1/2), py = c(1/9, 4/9, 4/9))
  expect_equal(r$table[["1"]][1:2], c("1/6", "5/18"))
  expect_identical(ans(r, "uafhængige"), "\\text{nej}")
  expect_error(solve_joint_pmf(0:1, 0:2, M), "entydigt")
  # Vinter 2023/24: formel, P(X = -1, Y = 0) = 1/7 og P(|X| = Y) = 13/21
  r <- solve_joint_pmf(c(-1, 0, 1), 0:1, p_expr = "(2*x^2 + y^2 + 2*x^2*y + 1)/21",
                       questions = list(q5("prob", "x == -1 & y == 0"), q5("prob", "abs(x) == y")))
  expect_equal(v(r, 7), 1 / 7); expect_equal(v(r, 8), 13 / 21)
  expect_identical(ans(r, "uafhængige"), "\\text{ja}")
  # Sommer 2024: A = {X = 1} og B = {Y = 2} uafhængige, Z = |X| + Y som tabel med Y
  M <- parse_joint_table("0.03 0.05; 0.10 0.02; 0.25 0.25; 0.12 0.18", 4, 2)
  r <- solve_joint_pmf(c(-2, -1, 1, 2), 2:3, M, questions = list(q5("indep", "x == 1", "y == 2"), q5("joint", "abs(x) + y", "y")))
  expect_identical(ans(r, "\\{X = 1\\}"), "\\text{ja}")
  expect_identical(ans(r, "X \\text{ og } Y"), "\\text{nej}")
  expect_equal(r$extra[[1]]$df[["2"]][1:3], c("0.35", "0.15", "0"))
  # Komma som decimaltegn
  M <- parse_joint_table("0,20 0,30 0,10\n0,15 0,10 0,15", 2, 3)
  expect_equal(sum(M[2, ]), 0.4)
})

test_that("ugesedlernes sætninger: noter uden [IPSR]-linje og navngivet i mellemregningerne", {
  for (id in c("distributiv", "saetning-a", "saetning-a2", "uafh-generelt", "saetning-b", "saetning-c", "median", "gamma-funktion", "analyse")) {
    expect_false(is.null(NOTES[[id]]), info = id)
    expect_match(NOTES[[id]]$html, "Ugeseddel", fixed = TRUE, info = id)
  }
  txt <- function(r) paste(vapply(r$steps, function(s) s$text %||% "", ""), collapse = " ")
  r <- solve_transform("3*x^2", 0, 1, "-1/2*log(x)")
  expect_match(txt(r), "Ugeseddel 6, Theorem 4.1′", fixed = TRUE)
  r <- solve_joint_pdf("y", "0 <= x <= 2, 0 <= y <= 1")
  expect_match(txt(r), "Uafhængighed generelt", fixed = TRUE)
  d <- function(dist, ...) list(kind = "dist", dist = dist, P = list(...))
  r <- solve_cov("x - y^2", "x + y^2", "fordelinger", dists = list(x = d("exponential", lambda = 1), y = d("exponential", lambda = 2)))
  expect_match(txt(r), "Sætning A′", fixed = TRUE)
  expect_match(txt(r), "Γ-funktionen", fixed = TRUE)
})

test_that("kapitel 5: punkt valgt tilfældigt fra en mængde ([IPSR] 5.1.6 Problem 9)", {
  r <- solve_joint_pmf(set_cond = "x^2 + abs(y) <= 2", questions = list(q5("condx", "1"), q5("expect", "x*y^2")))
  expect_equal(r$table[["P(X = x)"]], c("3/11", "5/11", "3/11", "1"))
  expect_equal(unname(unlist(r$table[4, 2:6])), c("1/11", "3/11", "3/11", "3/11", "1/11"))
  expect_equal(r$extra[[1]]$df[[2]], c("1/3", "1/3", "1/3"))
  expect_identical(ans(r, "uafhængige"), "\\text{nej}")
  expect_equal(ans(r, "E[X \\cdot {Y}^{2}]"), 0)
  # Formel uden værdier: x og y findes selv, og c findes
  r <- solve_joint_pmf(p_expr = "c*(x^2 + abs(y) <= 2)")
  expect_equal(ans(r, "c"), 1 / 11)
  expect_equal(r$table[[1]][1:3], c("-1", "0", "1"))
  expect_error(solve_joint_pmf(set_cond = "x >= 0 & y >= 0"), "uendelig")
  expect_error(solve_joint_pmf(set_cond = "x = 1"), "==")
  expect_error(solve_joint_pmf(set_cond = "x + y"), "betingelse")
})

test_that("tegn mængde: grænser, hjørner og areal", {
  r <- solve_draw_region("0 <= y <= x <= 1", "y <= 2*x^2")
  expect_equal(ans(r, "Areal}(D)"), 1 / 2, tolerance = 1e-9)
  expect_equal(ans(r, "D \\cap A"), 1 / 2 - (1 / 8 - 1 / 12), tolerance = 1e-9)   # A dækker alt undtagen mellem 2x² og x for x < 1/2
  expect_true(any(vapply(r$steps, function(s) grepl("0 \\le y \\le x", s$tex %||% "", fixed = TRUE), TRUE)))
  expect_true(any(vapply(r$steps, function(s) grepl("(\\frac{1}{2}, \\frac{1}{2})", s$tex %||% "", fixed = TRUE), TRUE)))   # hvor y = 2x² skærer y = x
  expect_true(is.function(r$plot))
  pdf(NULL); r$plot(); dev.off()
  # Kvartcirklen: areal π/4
  r <- solve_draw_region("x^2 + y^2 <= 1, x >= 0, y >= 0")
  expect_equal(ans(r, "Areal"), pi / 4, tolerance = 1e-8)
  expect_identical(curve_label(region_atoms("y <= 2*x^2")[[1]]), "y = 2x²")
  expect_error(solve_draw_region("x > 1, x < 0"), "tom")
  # Hele tal ([IPSR] 5.1.6 Problem 9): 11 punkter, x ∈ {-1, 0, 1}
  r <- solve_draw_region("x^2 + abs(y) <= 2", integers = TRUE)
  expect_equal(ans(r, "|D|"), 11)
  expect_identical(ans(r, "R_X"), "\\{-1, 0, 1\\}")
  expect_identical(ans(r, "R_Y"), "\\{-2, -1, 0, 1, 2\\}")
  pdf(NULL); r$plot(); dev.off()
  r <- solve_draw_region("x^2 + abs(y) <= 2", "y >= 1", integers = TRUE)
  expect_equal(ans(r, "P(A)"), 4 / 11)
})

test_that("kapitel 5: kovarians og total varians", {
  d <- function(dist, ...) list(kind = "dist", dist = dist, P = list(...))
  # Vinter 2017/18 med kendte varianser
  r <- solve_cov("2*x - 5*y", "7*x + 4*y + 1", "tal", VX = 0.61, VY = 0.69, CXY = 0)
  expect_equal(v(r), 14 * 0.61 - 20 * 0.69, tolerance = 1e-12)
  # Sommer 2018: X ~ Exp(1), Y ~ Exp(2)
  r <- solve_cov("x + y", "x - y", "fordelinger", dists = list(x = d("exponential", lambda = 1), y = d("exponential", lambda = 2)))
  expect_equal(v(r), 3 / 4, tolerance = 1e-9)
  # Vinter 2021/22: V = X - Y², W = X + Y² med N(0, 1)
  r <- solve_cov("x - y^2", "x + y^2", "fordelinger", dists = list(x = d("normal", mu = 0, sigma2 = 1), y = d("normal", mu = 0, sigma2 = 1)))
  expect_equal(v(r), -1, tolerance = 1e-8)
  # Sommer 2024: tre uafhængige Geometric(1/2)
  r <- solve_cov("3*x - 3*y + 2*z", "3*x + 2*y + z", "fordelinger",
                 dists = list(x = d("geometric", p = 0.5), y = d("geometric", p = 0.5), z = d("geometric", p = 0.5)))
  expect_equal(v(r), 10, tolerance = 1e-8)
  # Afhængige: Var(2X - Y) = 4 + 2 - 4·0.5 = 4
  r <- solve_cov("2*x - y", "x", "tal", VX = 1, VY = 2, CXY = 0.5)
  expect_equal(ans(r, "Var}(2X - Y)"), 4)
  expect_error(solve_cov("x^2", "y", "tal", VX = 1, VY = 1), "lineære")
  # Total varians: X ~ Exp(3), Y | X = x ~ N(x, 1)
  r <- solve_total_var("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = "1"))
  expect_equal(ans(r, "E[Y]"), 1 / 3, tolerance = 1e-9)
  expect_equal(ans(r, "Var}(Y)"), 10 / 9, tolerance = 1e-9)
  r <- solve_total_var("poisson", list(lambda = 2), "binomial", list(n = "x", p = "1/2"))
  expect_equal(ans(r, "Var}(Y)"), 1, tolerance = 1e-9)
})

# Kapitel 6-8 -----------------------------------------------------------------------------------
test_that("kapitel 6: min, maks, summer og tilfældige summer", {
  # Afleveringsopgave 9: min af Exponential(λ₁) og Exponential(λ₂) med bogstaver
  r <- solve_minmax("exponential", "lambda1, lambda2", "min")
  expect_identical(ans(r, "Y"), "\\text{Exponential}(\\lambda_{1} + \\lambda_{2})")
  # Vinter 2019/20 Opg 9: n ens Exponential(λ)
  r <- solve_minmax("exponential", "lambda", "min", n_txt = "n")
  expect_identical(ans(r, "E[Y]"), "\\frac{1}{n\\lambda}")
  r <- solve_minmax("exponential", "2", "min", n_txt = "3")
  expect_equal(ans(r, "E[Y]"), 1 / 6)
  # Vinter 2022/23 Opg 8: min af Geometric(p) og Geometric(q)
  r <- solve_minmax("geometric", "p, q", "min")
  expect_identical(ans(r, "Y"), "\\text{Geometric}(1 - (1 - p)(1 - q))")
  r <- solve_minmax("geometric", "1/2, 1/3", "min")
  expect_equal(ans(r, "p_Y"), 1 - (1/2) * (2/3))
  # Maks af Exp(1) og Exp(2): E = 1 + 1/2 - 1/3
  r <- solve_minmax("exponential", "1, 2", "max")
  expect_equal(ans(r, "E[Y]"), 1 + 1/2 - 1/3, tolerance = 1e-8)
  # Sætning B
  expect_identical(ans(solve_sum("gamma", "1, 2", "3"), "S"), "\\text{Gamma}(3, 3)")
  expect_identical(ans(solve_sum("exponential", "2", "lambda"), "S"), "\\text{Gamma}(2, \\lambda)")
  expect_identical(ans(solve_sum("poisson", "lambda1, lambda2"), "S"), "\\text{Poisson}(\\lambda_{1} + \\lambda_{2})")
  # Vinter 2020/21 Opg 10: V = Σ_{i=0}^X Yᵢ med X ~ Binomial(n, p) og Yᵢ ~ Geometric(r): E[V] = (np + 1)/r
  r <- solve_random_sum(list(kind = "dist", dist = "binomial", P = list(n = 10, p = 0.3)), list(kind = "dist", dist = "geometric", P = list(p = 0.5)), start = 0)
  expect_equal(ans(r, "E[V]"), (10 * 0.3 + 1) / 0.5)
})

test_that("kapitel 7: normalapproksimation og mindste n", {
  # Vinter 2022/23 Opg 1: Poisson(500) mellem 490 og 510
  r <- solve_clt("poisson", list(lambda = 500), 1, "sum", 490, 510)
  expect_equal(v(r, 1), ppois(510, 500) - ppois(489, 500))
  expect_equal(v(r, 2), pnorm(10 / sqrt(500)) - pnorm(-10 / sqrt(500)))
  expect_equal(v(r, 3), pnorm(10.5 / sqrt(500)) - pnorm(-10.5 / sqrt(500)))
  # Vinter 2020/21 Opg 6: mindst 3050 med Poisson(3000)
  r <- solve_clt("poisson", list(lambda = 3000), 1, "sum", 3050, Inf)
  expect_equal(v(r, 1), 1 - ppois(3049, 3000))
  # Sommer 2022 Opg 3: 180 eller færre med Poisson(200), og < omskrives til ≤
  r <- solve_clt("poisson", list(lambda = 200), 1, "sum", -Inf, 181, b_op = "lt")
  expect_equal(v(r, 1), ppois(180, 200))
  # Sum af 10 Exponential(2) er Gamma(10, 2) (Sætning B)
  r <- solve_clt("exponential", list(lambda = 2), 10, "mean", 0.4, Inf)
  expect_equal(v(r, 1), 1 - pgamma(4, 10, 2))
  # Sommer 2018 Opg 6: n så X̄ er højst 0.4 fra μ med 95 % sikkerhed, N(μ, 1)
  expect_equal(v(solve_min_n_mean(1, 0.4, 0.95)), 25)
})

test_that("kapitel 8: konfidensinterval og test (eksamenssæt)", {
  # Vinter 2017/18 Opg 5: t-test, H₀: μ = 4, samme som t.test
  x <- c(3.93, 3.41, 3.08, 4.72, 3.37, 4.03, 4.82)
  r <- solve_mean_test("t", x = x, mu0 = 4, alpha = 0.05, conf = 0.95)
  tt <- t.test(x, mu = 4)
  expect_equal(ans(r, "p\\text{-værdi}"), tt$p.value, tolerance = 1e-10)
  expect_equal(ans(r, "W"), unname(tt$statistic), tolerance = 1e-10)
  expect_identical(ans(r, "H_0"), "\\text{accepteres}")
  expect_match(ans(r, "KI"), fmt(tt$conf.int[1]), fixed = TRUE)
  # Sommer 2019 Opg 6: højder, H₀: μ = 1.84 på niveau 0.01
  h <- c(1.78, 1.82, 1.81, 1.78, 1.81, 1.79, 1.77, 1.73, 1.80, 1.88, 1.83, 1.67, 1.71, 1.83, 1.90, 1.84)
  r <- solve_mean_test("t", x = h, mu0 = 1.84, alpha = 0.01)
  expect_equal(ans(r, "p\\text{-værdi}"), t.test(h, mu = 1.84)$p.value, tolerance = 1e-10)
  # Sommer 2024 Opg 7: x̄ = 69, s = 17, n = 60, H₁: μ < 72 på niveau 0.04, 90 %-interval
  r <- solve_mean_test("t", xbar = 69, s2 = 17^2, n = 60, mu0 = 72, alt = "lt", alpha = 0.04, conf = 0.9)
  W <- (69 - 72) / (17 / sqrt(60))
  expect_equal(ans(r, "p\\text{-værdi}"), pt(W, 59), tolerance = 1e-10)
  expect_identical(ans(r, "H_0"), "\\text{accepteres}")
  # Sommer 2021 Opg 7: stor stikprøve, H₁: μ > 8.2
  r <- solve_mean_test("large", xbar = 8.26, s2 = 4.43, n = 200, mu0 = 8.2, alt = "gt")
  expect_equal(ans(r, "p\\text{-værdi}"), 1 - pnorm(0.06 / sqrt(4.43 / 200)), tolerance = 1e-10)
  # Vinter 2021/22 Opg 4: 515 af 1000, H₀: p = 1/2
  r <- solve_mean_test("prop", k = 515, n = 1000, mu0 = 0.5)
  expect_equal(ans(r, "W"), 0.015 / sqrt(0.25 / 1000), tolerance = 1e-10)
  expect_error(solve_mean_test("t", xbar = 1, n = 10), "s²")
})

test_that("kapitel 8: konfidensinterval for variansen σ² (χ², [IPSR] 8.3.3 Problem 14)", {
  # n = 36, S² = 12.5: [(n − 1)S²/χ²_{α/2, n−1}, (n − 1)S²/χ²_{1−α/2, n−1}]
  for (cf in c(0.90, 0.95, 0.99)) {
    a <- 1 - cf
    r <- solve_mean_test("var", s2 = 12.5, n = 36, conf = cf)
    lo <- 35 * 12.5 / qchisq(1 - a / 2, 35); hi <- 35 * 12.5 / qchisq(a / 2, 35)
    expect_match(ans(r, "(\\sigma^2)"), fmt(lo), fixed = TRUE)
    expect_match(ans(r, "(\\sigma^2)"), fmt(hi), fixed = TRUE)
    expect_match(ans(r, "(\\sigma)"), fmt(sqrt(hi)), fixed = TRUE)
  }
  expect_match(ans(solve_mean_test("var", s2 = 12.5, n = 36, conf = 0.95), "(\\sigma^2)"), "8.22317", fixed = TRUE)
  # Med data: samme som formlen med var(x)
  x <- c(3.93, 3.41, 3.08, 4.72, 3.37, 4.03, 4.82)
  r <- solve_mean_test("var", x = x, conf = 0.95)
  expect_match(ans(r, "(\\sigma^2)"), fmt(6 * var(x) / qchisq(0.975, 6)), fixed = TRUE)
  expect_error(solve_mean_test("var", n = 10), "s²")
})

test_that("felter: tegn kopieret fra PDF (−, ×, ≤, ², ∼) oversættes", {
  expect_identical(norm_math("Var(2*X − Y) == 3"), "Var(2*X - Y) == 3")
  expect_identical(norm_math("X² ≤ 2·Y – 1 ≠ 0"), "X^2 <= 2*Y - 1 != 0")
  expect_identical(norm_math("X ∼ N(0, 1)"), "X ~ N(0, 1)")
  expect_equal(parse_num("2 × 3 − 1"), 5)
  r <- solve_mc("X ∼ N(0, 1)\nY ~ N(0, 1)\nuafhængige: X, Y", "1: Var(2*X − Y) == 5\n2: Var(2*X − Y) == 3", N = 1e4)
  expect_match(ans(r, "Sikkert sande"), "(1)", fixed = TRUE)
  expect_match(ans(r, "Sikkert falske"), "(2)", fixed = TRUE)
})

test_that("felter: χ²- og t-fraktiler må bruges (stats::qt, ikke registrets qt)", {
  expect_equal(parse_num("35*12.5/qchisq(0.975, 35)"), 35 * 12.5 / stats::qchisq(0.975, 35))
  expect_equal(parse_num("qt(0.975, 35)"), stats::qt(0.975, 35))
  expect_equal(parse_num("1 - pchisq(40, 35)"), 1 - stats::pchisq(40, 35))
  expect_equal(parse_num("pt(2, 10)"), stats::pt(2, 10))
})

test_that("kapitel 8: estimatorer med n som bogstav og ikke-lineære estimatorer (Ugeseddel 10)", {
  # Øvelse A: E[X̄] = μ og Var(X̄) = σ²/n
  r <- solve_estimator("normal", "n", "xbar")
  expect_identical(ans(r, "B("), "0")
  expect_identical(ans(r, "MSE"), "\\frac{\\sigma^{2}}{n}")
  expect_true(any(grepl("konsistent", vapply(r$steps, `[[`, "", "text"))))
  # [IPSR] 8.6 Problem 2: X̄² er biased for μ², og X̄² − S²/n er unbiased (bonusspørgsmålet)
  r <- solve_estimator("normal", "n", "xbar^2", "xbar^2 - s2/n", target = "mu^2")
  expect_identical(ans(r, "B(\\hat\\theta_1)"), "\\frac{\\sigma^{2}}{n}")
  expect_identical(ans(r, "B(\\hat\\theta_2)"), "0")
  # Uniform(0, θ): 2X̄ er unbiased med MSE θ²/(3n)
  r <- solve_estimator("uniform", "n", "2*xbar")
  expect_identical(ans(r, "MSE"), "\\frac{\\theta^{2}}{3n}")
  # Ugeseddel 10, Del 1.1: s som svar
  r <- solve_mean_test("t", x = c(165.5, 175.4, 144.1, 178.5, 168.0, 157.9, 170.1, 202.5, 145.5, 135.7))
  expect_equal(Filter(function(a) a$label == "s", r$answers)[[1]]$value, sd(c(165.5, 175.4, 144.1, 178.5, 168.0, 157.9, 170.1, 202.5, 145.5, 135.7)))
})

test_that("kapitel 8: MLE skrevet ud for et generelt n (Ugeseddel 10)", {
  frm <- function(r) Filter(function(a) grepl("formel", a$label, fixed = TRUE), r$answers)[[1]]$value
  txt <- function(r) paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = " ")
  # Vinter 2019/20 Opg 7: θx^(θ − 1) giver θ̂ = −n / Σ ln xᵢ
  x <- c(0.62, 0.91, 0.35, 0.78, 0.55)
  r <- solve_mle("custom", x = x, f_expr = "theta*x^(theta - 1)", th_lo = 0.01, th_hi = 50)
  expect_identical(frm(r), "-\\frac{n}{\\sum_{i=1}^{n} \\ln x_i}")
  expect_equal(v(r), -length(x) / sum(log(x)), tolerance = 1e-6)
  expect_match(txt(r), "n\\,\\ln\\theta + \\left(\\theta - 1\\right) \\sum_{i=1}^{n} \\ln x_i", fixed = TRUE)
  # Afleveringsopgave 10: Poisson giver λ̂ = Σ xᵢ / n
  r <- solve_mle("custom", x = c(2, 0, 3, 1), f_expr = "exp(-theta)*theta^x/factorial(x)", th_lo = 0.01, th_hi = 20)
  expect_identical(frm(r), "\\frac{\\sum_{i=1}^{n} x_i}{n} = \\bar x")
  # [IPSR] 8.6 Problem 4: L(p) = p^4 (1 − p)^9 for data 2, 3, 3, 5
  r <- solve_mle("custom", x = c(2, 3, 3, 5), f_expr = "theta*(1 - theta)^(x - 1)", th_lo = 0.001, th_hi = 0.999)
  expect_match(txt(r), "L(\\theta) = \\theta^{4} \\cdot \\left(1 - \\theta\\right)^{9}", fixed = TRUE)
  expect_equal(v(r), 4 / 13, tolerance = 1e-6)
  # [IPSR] 8.6 Problem 7: σ̂ = √(Σ xᵢ² / n), for én observation |x|
  r <- solve_mle("custom", x = -1.7, f_expr = "exp(-x^2/(2*theta^2))/(sqrt(2*pi)*theta)", th_lo = 0.01, th_hi = 20)
  expect_identical(frm(r), "\\sqrt{\\frac{\\sum_{i=1}^{n} {x_i}^{2}}{n}}")
  expect_equal(v(r), 1.7, tolerance = 1e-6)
})

test_that("kapitel 8: MLE-fremgangsmåden uden data (Afleveringsopgave 10)", {
  frm <- function(r) Filter(function(a) grepl("formel", a$label, fixed = TRUE), r$answers)[[1]]$value
  txt <- function(r) paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = " ")
  # Poisson(θ): L, ℓ, ℓ' = 0, θ̂ = x̄ og ℓ'' < 0, uden observationer
  r <- solve_mle("custom", x = NULL, f_expr = "theta^x*exp(-theta)/factorial(x)", th_lo = 0.01, th_hi = 20)
  expect_identical(frm(r), "\\frac{\\sum_{i=1}^{n} x_i}{n} = \\bar x")
  expect_match(txt(r), "\\frac{\\theta^{\\sum_{i=1}^{n} x_i} \\cdot e^{-n\\,\\theta}}{\\prod_{i=1}^{n} x_i!}", fixed = TRUE)
  expect_match(txt(r), "\\ell''(\\theta) = -\\frac{\\sum_{i=1}^{n} x_i}{\\theta^{2}}", fixed = TRUE)
  expect_null(r$plot)
  # Med data får L(θ) også formen for et generelt n, og ℓ''(θ̂) < 0 står i teksten
  r <- solve_mle("custom", x = c(2, 0, 3, 1), f_expr = "theta^x*exp(-theta)/factorial(x)", th_lo = 0.01, th_hi = 20)
  expect_match(txt(r), "\\prod_{i=1}^{n} x_i!}", fixed = TRUE)
  expect_true(any(grepl("< 0", vapply(r$steps, `[[`, "", "text"), fixed = TRUE)))
  # θx^(θ − 1): L = θⁿ ∏ xᵢ^(θ − 1)
  r <- solve_mle("custom", x = NULL, f_expr = "theta*x^(theta - 1)", th_lo = 0.01, th_hi = 50)
  expect_match(txt(r), "\\theta^{n} \\cdot \\prod_{i=1}^{n} x_i^{\\theta - 1}", fixed = TRUE)
  expect_identical(frm(r), "-\\frac{n}{\\sum_{i=1}^{n} \\ln x_i}")
  # Geometric: n/θ = Σ(xᵢ − 1)/(1 − θ) isoleres nu symbolsk
  r <- solve_mle("custom", x = NULL, f_expr = "theta*(1 - theta)^(x - 1)", th_lo = 0.001, th_hi = 0.999)
  expect_match(frm(r), "\\frac{1}{\\bar x}", fixed = TRUE)
  r <- solve_mle("custom", x = c(2, 3, 3, 5), f_expr = "theta*(1 - theta)^(x - 1)", th_lo = 0.001, th_hi = 0.999)
  expect_match(frm(r), "\\frac{n}{n + \\sum_{i=1}^{n} \\left(x_i - 1\\right)}", fixed = TRUE)
  # Normal(0, θ²): ingen overflødig parentes i 1/(2θ²)
  r <- solve_mle("custom", x = NULL, f_expr = "exp(-x^2/(2*theta^2))/(sqrt(2*pi)*theta)", th_lo = 0.01, th_hi = 50)
  expect_false(grepl("\\frac{1}{\\left(", txt(r), fixed = TRUE))
})

test_that("kapitel 8: estimatorer og MLE (eksamenssæt)", {
  # Sommer 2024 Opg 6: X̄ og (X1 + 2X2 + 3X3 + 4X4)/10 for Poisson(λ)
  r <- solve_estimator("poisson", 4, "xbar", "(x1 + 2*x2 + 3*x3 + 4*x4)/10")
  expect_identical(ans(r, "MSE}(\\hat{\\lambda}_1)"), "\\frac{1}{4} \\lambda")
  expect_identical(ans(r, "MSE}(\\hat{\\lambda}_2)"), "\\frac{3}{10} \\lambda")
  expect_identical(ans(r, "bedst"), "\\hat{\\lambda}_1")
  # Vinter 2023/24 Opg 7: p̂ = (X1 + … + X600)/1800 for Binomial(3, p)
  r <- solve_estimator("binomial", 600, "S/1800", m = 3)
  expect_identical(ans(r, "B("), "0")
  expect_identical(ans(r, "MSE"), "\\frac{1}{1800} p(1 - p)")
  r <- solve_estimator("poisson", 2, "x1 + x2")
  expect_identical(ans(r, "B("), "\\lambda")
  # Sommer 2024 Opg 5.3: (θ + 1)x^θ med x = 0.91
  r <- solve_mle("custom", x = 0.91, f_expr = "(theta + 1)*x^theta", th_lo = -0.99, th_hi = 50)
  expect_equal(v(r), -1 / log(0.91) - 1, tolerance = 1e-6)
  # Normal: μ̂ = x̄ og σ̂² med 1/n
  x <- c(3.93, 3.41, 3.08, 4.72, 3.37, 4.03, 4.82)
  r <- solve_mle("normal", x = x)
  expect_equal(ans(r, "sigma^2_{ML}"), mean((x - mean(x))^2))
  # Bernoulli med kun n og x̄
  expect_equal(v(solve_mle("bernoulli", n = 1000, xbar = 0.54)), 0.54)
  expect_equal(v(solve_mle("exponential", x = c(1, 2, 3))), 0.5)
})

test_that("Ugeseddel 9: [IPSR] 5.4 Problem 25, 26, 31, 32 og Sommer 2024 Opg 5.2", {
  q5 <- function(type, a, b = "") list(type = type, a = a, b = b)
  # Problem 26: X, Y uafhængige Uniform(0, 1)
  r <- solve_joint_pdf("1", "0 < x < 1, 0 < y < 1",
    list(q5("expect", "x*y"), q5("expect", "exp(x+y)"), q5("expect", "x^2+y^2+x*y"), q5("expect", "y*exp(x*y)")))
  expect_equal(ans(r, "E[X \\cdot Y]"), 1 / 4)
  expect_equal(ans(r, "E[e^{X + Y}]"), (exp(1) - 1)^2, tolerance = 1e-9)
  expect_identical(r$answers[[grep("e^{X + Y}", vapply(r$answers, `[[`, "", "label"), fixed = TRUE)]]$exact_tex, "e^{2} - 2e + 1")
  expect_equal(ans(r, "{X}^{2} + {Y}^{2}"), 11 / 12, tolerance = 1e-9)
  expect_equal(ans(r, "Y \\cdot e^{X \\cdot Y}"), exp(1) - 2, tolerance = 1e-9)
  # Problem 31: tabel 5.6
  M <- matrix(c(1/6, 1/4, 1/8, 1/8, 1/6, 1/6), nrow = 2, byrow = TRUE)
  r <- solve_joint_pmf(0:1, 0:2, M, questions = list(q5("cov", "x", "y")))
  expect_equal(ans(r, "\\operatorname{Cov}(X, Y)"), 1 / 24, tolerance = 1e-12)
  # Problem 32: Cov(11 - X + X²Y, 3 - Y) med X, Y ~ N(0, 1) uafhængige
  d <- function(dist, ...) list(kind = "dist", dist = dist, P = list(...))
  r <- solve_cov("11 - x + x^2*y", "3 - y", "fordelinger", dists = list(x = d("normal", mu = 0, sigma2 = 1), y = d("normal", mu = 0, sigma2 = 1)))
  expect_equal(ans(r, "Cov"), -1)
  # Problem 25: X ~ Exp(1), Y | X ~ Uniform(0, X)
  r <- solve_total_var("exponential", list(lambda = 1), "uniform", list(a = "0", b = "x"))
  expect_equal(ans(r, "E[Y]"), 1 / 2)
  expect_equal(ans(r, "\\operatorname{Var}(Y)"), 5 / 12, tolerance = 1e-9)
  # Sommer 2024 Opg 5.2: θ = 2 giver f = 6y på 0 ≤ y ≤ x ≤ 1, P(Y ≤ 1 − X) = 1/4
  r <- solve_joint_pdf("6*y", "0 <= y <= x <= 1", list(q5("prob", "y <= 1 - x")))
  expect_equal(ans(r, "P("), 1 / 4, tolerance = 1e-9)
})

test_that("kapitel 8: pivot og konfidensinterval for θ (Vinter 2024/25 Opg 5, [IPSR] 8.3.2)", {
  z <- qnorm(0.975)
  # 5.1–5.2 uden data: Q = 3X̄/θ − 12 ~ N(0, 1), KI = [3/(12 + z) X̄, 3/(12 − z) X̄]
  r <- solve_pivot("norm_scale", a = 4, b = 1, n = 9)
  expect_match(ans(r, "Q"), "\\frac{3\\bar X}{\\theta} - 12", fixed = TRUE)
  expect_match(ans(r, "Q"), "N(0, 1)", fixed = TRUE)
  expect_match(ans(r, "(\\theta)"), "12 + z_{0.025}", fixed = TRUE)
  expect_match(ans(r, "(\\theta)"), "12 - z_{0.025}", fixed = TRUE)
  # 5.3 med data: θ₀ = 1 ligger ikke i intervallet, så H₀ forkastes
  x <- c(3.20, 3.53, 2.8, 3.36, 2.37, 3.11, 3.76, 2.31, 2.97)
  r <- solve_pivot("norm_scale", a = 4, b = 1, x = x, theta0 = 1)
  lo <- 3 * mean(x) / (12 + z); hi <- 3 * mean(x) / (12 - z)
  expect_match(ans(r, "\\text{KI}"), fmt(lo), fixed = TRUE)
  expect_match(ans(r, "\\text{KI}"), fmt(hi), fixed = TRUE)
  expect_identical(ans(r, "H_0"), "\\text{forkastes}")
  expect_identical(ans(solve_pivot("norm_scale", a = 4, b = 1, x = x, theta0 = 0.8), "H_0"), "\\text{accepteres}")
  # Ikke-pæn kvadratrod: N(2θ, 3θ²), n = 5. Q = √(5/3)·X̄/θ − 2√(5/3)
  r <- solve_pivot("norm_scale", a = 2, b = 3, n = 5, xbar = 4)
  cc <- sqrt(5 / 3)
  expect_match(ans(r, "\\text{KI}"), fmt(cc * 4 / (2 * cc + z)), fixed = TRUE)
  # Kendt varians: N(2θ, 4), n = 16, x̄ = 6: θ ∈ [(x̄ − z·2/4)/2, (x̄ + z·2/4)/2]
  r <- solve_pivot("norm_loc", a = 2, sigma2 = 4, n = 16, xbar = 6)
  expect_match(ans(r, "\\text{KI}"), fmt((6 - z / 2) / 2), fixed = TRUE)
  # Exponential(θ): θ·ΣXᵢ ~ Gamma(n, 1), KI = [γ_{1−α/2, n}/ΣXᵢ, γ_{α/2, n}/ΣXᵢ] ([IPSR] 8.3)
  r <- solve_pivot("exp", n = 10, xbar = 2, conf = 0.9)
  expect_match(ans(r, "\\text{KI}"), fmt(qgamma(0.05, 10) / 20), fixed = TRUE)
  expect_match(ans(r, "\\text{KI}"), fmt(qgamma(0.95, 10) / 20), fixed = TRUE)
  # Når 12 − z ≤ 0 er intervallet ubegrænset opad
  r <- solve_pivot("norm_scale", a = 1, b = 4, n = 4, xbar = 3)
  expect_match(ans(r, "\\text{KI}"), "\\infty", fixed = TRUE)
  expect_error(solve_pivot("norm_scale", a = 4, b = 1), "n")
})
