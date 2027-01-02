# Kapitel 5: to stokastiske variable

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
  expect_identical(ans(r, "independent"), "\\text{no}")
  expect_identical(r$main, 0)
  # Sommer 2019: uniform på enhedskvadratet, P(X < Y/2) = 1/4
  r <- solve_joint_pdf("1", "0 < x < 1, 0 < y < 1", list(q5("prob", "x < y/2")))
  expect_equal(ans(r, "P("), 1 / 4, tolerance = 1e-9)
  expect_identical(ans(r, "independent"), "\\text{yes}")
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
  expect_identical(ans(r, "independent"), "\\text{yes}")
  expect_match(Filter(function(a) identical(a$rel, "\\sim"), r$answers)[[1]]$value, "Uniform", fixed = TRUE)
  expect_equal(ans(r, "P("), 2 / 5, tolerance = 1e-9)
  # Sommer 2021: c·xy² på kvartcirklen giver c = 15 og E[XY] = 2/7
  r <- solve_joint_pdf("c*x*y^2", "x^2 + y^2 <= 1, x >= 0, y >= 0", list(q5("expect", "x*y")))
  expect_equal(ans(r, "c"), 15, tolerance = 1e-8)
  expect_equal(ans(r, "E[X \\cdot Y]"), 2 / 7, tolerance = 1e-8)
  # Klar fejl, når tætheden ikke integrerer til 1
  expect_error(solve_joint_pdf("x", "0 < x < 1, 0 < y < 1"), "not 1")
})

test_that("kapitel 5: simultan PMF (eksamenssæt)", {
  # Sommer 2018: tabel i tyvendedele
  M <- parse_joint_table("1/20 3/20 2/20\n5/20 1/20 1/20\n3/20 2/20 2/20", 3, 3)
  r <- solve_joint_pmf(0:2, 0:2, M, questions = list(q5("expect", "2*x + 1"), q5("var", "2*x + 1"),
                                                     q5("cond", "x + y == 2", "y == 1"), q5("cond", "y == 1", "x + y == 2")))
  expect_equal(r$table[["0"]][4], "0.45")
  expect_equal(ans(r, "E[2X + 1]"), 3.1)
  expect_equal(ans(r, "Var}(2X + 1)"), 2.59, tolerance = 1e-12)
  expect_equal(v(r, 3), 1 / 6); expect_equal(v(r, 4), 1 / 6)   # spørgsmålenes svar først
  # Sommer 2019: kovarians -0.05, ikke uafhængige
  M <- parse_joint_table("0.05 0.10 0.15; 0.20 0.05 0.15; 0.05 0.15 0.10", 3, 3)
  r <- solve_joint_pmf(0:2, 0:2, M, questions = list(q5("condx", "1")))
  expect_equal(ans(r, "Cov}(X, Y)"), -0.05, tolerance = 1e-12)
  expect_identical(ans(r, "independent"), "\\text{no}")
  expect_equal(ans(r, "E[X \\mid Y = 1]"), 0.35 / 0.3, tolerance = 1e-12)
  # Sommer 2026 (reeksamen): udfyld tabellen ud fra marginalerne
  M <- parse_joint_table("1/18 ? ?; ? ? 1/6", 2, 3)
  r <- solve_joint_pmf(0:1, 0:2, M, px = c(1/2, 1/2), py = c(1/9, 4/9, 4/9))
  expect_equal(r$table[["1"]][1:2], c("1/6", "5/18"))
  expect_identical(ans(r, "independent"), "\\text{no}")
  expect_error(solve_joint_pmf(0:1, 0:2, M), "uniquely")
  # Vinter 2023/24: formel, P(X = -1, Y = 0) = 1/7 og P(|X| = Y) = 13/21
  r <- solve_joint_pmf(c(-1, 0, 1), 0:1, p_expr = "(2*x^2 + y^2 + 2*x^2*y + 1)/21",
                       questions = list(q5("prob", "x == -1 & y == 0"), q5("prob", "abs(x) == y")))
  expect_equal(v(r, 1), 1 / 7); expect_equal(v(r, 2), 13 / 21)
  expect_identical(ans(r, "independent"), "\\text{yes}")
  # Sommer 2024: A = {X = 1} og B = {Y = 2} uafhængige, Z = |X| + Y som tabel med Y
  M <- parse_joint_table("0.03 0.05; 0.10 0.02; 0.25 0.25; 0.12 0.18", 4, 2)
  r <- solve_joint_pmf(c(-2, -1, 1, 2), 2:3, M, questions = list(q5("indep", "x == 1", "y == 2"), q5("joint", "abs(x) + y", "y")))
  expect_identical(ans(r, "\\{X = 1\\}"), "\\text{yes}")
  expect_identical(ans(r, "X \\text{ and } Y"), "\\text{no}")
  expect_equal(r$extra[[1]]$df[["2"]][1:3], c("0.35", "0.15", "0"))
  # Komma som decimaltegn
  M <- parse_joint_table("0,20 0,30 0,10\n0,15 0,10 0,15", 2, 3)
  expect_equal(sum(M[2, ]), 0.4)
})

test_that("kapitel 5: punkt valgt tilfældigt fra en mængde ([IPSR] 5.1.6 Problem 9)", {
  r <- solve_joint_pmf(set_cond = "x^2 + abs(y) <= 2", questions = list(q5("condx", "1"), q5("expect", "x*y^2")))
  expect_equal(r$table[["P(X = x)"]], c("3/11", "5/11", "3/11", "1"))
  expect_equal(unname(unlist(r$table[4, 2:6])), c("1/11", "3/11", "3/11", "3/11", "1/11"))
  expect_equal(r$extra[[1]]$df[[2]], c("1/3", "1/3", "1/3"))
  expect_identical(ans(r, "independent"), "\\text{no}")
  expect_equal(ans(r, "E[X \\cdot {Y}^{2}]"), 0)
  # Formel uden værdier: x og y findes selv, og c findes
  r <- solve_joint_pmf(p_expr = "c*(x^2 + abs(y) <= 2)")
  expect_equal(ans(r, "c"), 1 / 11)
  expect_equal(r$table[[1]][1:3], c("-1", "0", "1"))
  expect_error(solve_joint_pmf(set_cond = "x >= 0 & y >= 0"), "infinite")
  expect_error(solve_joint_pmf(set_cond = "x = 1"), "==")
  expect_error(solve_joint_pmf(set_cond = "x + y"), "condition")
})

test_that("kapitel 5: kovarians og total varians", {
  d <- function(dist, ...) list(kind = "dist", dist = dist, P = list(...))
  # Vinter 2017/18 med kendte varianser
  r <- solve_cov("2*x - 5*y", "7*x + 4*y + 1", "tal", VX = 0.61, VY = 0.6, CXY = 0)
  expect_equal(v(r), -3.46, tolerance = 1e-12)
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
  expect_error(solve_cov("x^2", "y", "tal", VX = 1, VY = 1), "linear")
  # Total varians: X ~ Exp(3), Y | X = x ~ N(x, 1)
  r <- solve_total_var("exponential", list(lambda = 3), "normal", list(mu = "x", sigma2 = "1"))
  expect_equal(ans(r, "E[Y]"), 1 / 3, tolerance = 1e-9)
  expect_equal(ans(r, "Var}(Y)"), 10 / 9, tolerance = 1e-9)
  r <- solve_total_var("poisson", list(lambda = 2), "binomial", list(n = "x", p = "1/2"))
  expect_equal(ans(r, "Var}(Y)"), 1, tolerance = 1e-9)
})

test_that("Ugeseddel 9: [IPSR] 5.4 Problem 25, 26, 31, 32 og Sommer 2024 Opg 5.2", {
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

test_that("kap. 5: Cov(X/Y, Y) for uafhængige X ~ Exponential(1/3) og Y med F(y) = y² (Vinter 2024/25 Opg 11)", {
  # Cov(X/Y, Y) = E[X] − E[X]E[1/Y]E[Y] = 3 − 3 · 2 · 2/3 = −1
  r <- solve_joint_pdf("1/3*exp(-x/3)*2*y", "x > 0, 0 < y < 1", questions = list(q5("cov", "x/y", "y")))
  expect_equal(ans(r, "Cov"), -1, tolerance = 1e-6)
})

test_that("simultan tæthed: R_XY for området med f > 0, A for hændelsen og D = R_XY ∩ A (V24/25 Opg 9.2)", {
  r <- solve_joint_pdf("6*y", "0 <= y <= x <= 1", list(q5("prob", "2*x^2 <= y")))
  expect_equal(ans(r, "P(2"), 0.05, tolerance = 1e-12)
  txt <- paste(vapply(r$steps, function(s) paste(s$text, s$tex %||% ""), ""), collapse = "\n")
  # Området, hvor f > 0, hedder R_XY overalt; D bruges kun om integrationsområdet
  expect_match(txt, "R_{XY} = \\{(x, y) : 0 \\le y \\le x \\le 1\\}", fixed = TRUE)
  expect_match(txt, "\\iint_{R_{XY}} f", fixed = TRUE)
  expect_false(grepl("outside \\(D\\)", txt, fixed = TRUE))
  expect_match(txt, "A = \\{(x, y) : 2x^{2} \\le y\\}", fixed = TRUE)
  expect_match(txt, "D = R_{XY} \\cap A", fixed = TRUE)
  expect_match(txt, "D = \\{(x, y) : 0 \\le x \\le \\frac{1}{2},\\; 2x^{2} \\le y \\le x\\}", fixed = TRUE)
  # Skæringspunkterne: 2x² = x giver x = 0 og x = 1/2
  expect_match(txt, "2x^{2} &= x", fixed = TRUE)
  expect_match(txt, "(\\frac{1}{2}, \\frac{1}{2})", fixed = TRUE)
  # Facit som brøk og decimaltal
  expect_match(txt, "= \\frac{1}{20} = 0.05", fixed = TRUE)
  # Plottet tegnes uden fejl
  f <- tempfile(fileext = ".png"); grDevices::png(f); on.exit(unlink(f))
  expect_silent(r$plot()); grDevices::dev.off()
})

test_that("simultan tæthed: P(A | B) navngiver A, B og områderne", {
  r <- solve_joint_pdf("1", "0 < x < 1, 0 < y < 1", list(q5("cond", "x < y", "y < 1/2")))
  expect_equal(ans(r, "mid"), 1 / 4, tolerance = 1e-9)   # (1/8)/(1/2)
  txt <- paste(vapply(r$steps, function(s) paste(s$text, s$tex %||% ""), ""), collapse = "\n")
  expect_match(txt, "B = \\{(x, y) : y < \\frac{1}{2}\\}", fixed = TRUE)
  expect_match(txt, "R_{XY} \\cap A \\cap B", fixed = TRUE)
})
