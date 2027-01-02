# Kapitel 11.2: Markovkæder. Alle Markov-opgaver fra eksamenssættene 2017/18 til 2026.
# Facit er regnet uafhængigt af solveren: i hånden (brøkerne) eller med rå matrixprodukter (mp).

mp <- function(P, n) { out <- diag(nrow(P)); for (k in seq_len(n)) out <- out %*% P; out }
M <- function(...) matrix(c(...), nrow = sqrt(length(c(...))), byrow = TRUE)
mq <- function(type, a, b = "") list(type = type, a = a, b = b)
# Den stationære fordeling som tal: uafhængig kontrol med egenvektoren for egenværdien 1
stat <- function(P) { v <- Re(eigen(t(P))$vectors[, 1]); v / sum(v) }
txt_of <- function(r) paste(vapply(r$answers, function(a) paste(a$label, a$value), ""), collapse = " | ")

test_that("kap. 11: n-trins-sandsynligheder (V17/18 Opg 5, S18 Opg 7, V18/19 Opg 4, S19 Opg 8, S25 Opg 9)", {
  P <- M(0.3, 0.3, 0.4,  0, 0.4, 0.6,  0, 0.2, 0.8)
  r <- solve_markov(P, questions = list(mq("prob", "X2 = 3 | X0 = 1")))
  expect_equal(ans(r, "P(X_{2} = 3 \\mid X_{0} = 1)"), 0.62)
  # Klasser: {1} transient, {2, 3} rekurrent
  expect_identical(ans(r, "Transient classes"), "\\{1\\}")
  expect_identical(ans(r, "Recurrent classes"), "\\{2, 3\\}")
  expect_identical(ans(r, "Irreducible"), "\\text{no}")
  # Sommer 2018 Opg 7: cyklen starter på Dokk1, P(X2 = 3) = 0.32
  P <- M(0.5, 0.2, 0.3,  0.4, 0.5, 0.1,  0.25, 0.25, 0.5)
  r <- solve_markov(P, pi0 = c(1, 0, 0), questions = list(mq("prob", "X2 = 3")))
  expect_equal(ans(r, "P(X_{2} = 3)"), 0.32)
  expect_match(ans(r, "\\pi = "), "\\frac", fixed = TRUE)
  # Vinter 2018/19 Opg 4: barnebarn højtuddannet givet ufaglært mormor (tilstande H, F, U)
  P <- M(0.8, 0.1, 0.1,  0.6, 0.2, 0.2,  0.25, 0.25, 0.5)
  r <- solve_markov(P, states = c("H", "F", "U"), questions = list(mq("prob", "X2 = H | X0 = U")))
  expect_equal(ans(r, "P(X_{2} = H"), 0.475)
  # Sommer 2019 Opg 8: P(X5 = 3 | X0 = 1)
  P <- M(0, 0.6, 0.4,  0.6, 0, 0.4,  0.6, 0.4, 0)
  r <- solve_markov(P, questions = list(mq("prob", "X5 = 3 | X0 = 1")))
  expect_equal(ans(r, "P(X_{5} = 3"), mp(P, 5)[1, 3])
  # Sommer 2025 Opg 9.1: Tom i sofaen i overmorgen
  P <- M(0.25, 0.25, 0.5,  0.5, 0.2, 0.3,  0.6, 0.3, 0.1)
  r <- solve_markov(P, questions = list(mq("prob", "X2 = 2 | X0 = 1")))
  expect_equal(ans(r, "P(X_{2} = 2"), 0.2625)
})

test_that("kap. 11: stationær fordeling og grænsefordeling (V17/18 Opg 6, V18/19 Opg 5, S19 Opg 8, V21/22 Opg 7, V22/23 Opg 9)", {
  # π som tal: den eksakte del før "≈", med \frac{a}{b} læst som a/b
  val <- function(r) eval(parse(text = sprintf("c(%s)", gsub("\\\\frac\\{([0-9]+)\\}\\{([0-9]+)\\}", "\\1/\\2",
    gsub(",\\\\ ", ", ", gsub("\\\\left\\(|\\\\right\\)", "", sub(" \\\\approx.*$", "", ans(r, "\\pi = "))))))))
  # Vinter 2017/18 Opg 6: irreducibel og aperiodisk, π = (3/8, 19/64, 21/64)
  r <- solve_markov(M(0.3, 0.3, 0.4,  0, 0.4, 0.6,  0.8, 0.2, 0))
  expect_equal(val(r), c(3 / 8, 19 / 64, 21 / 64), tolerance = 1e-6)
  expect_identical(ans(r, "Irreducible"), "\\text{yes}")
  expect_identical(ans(r, "Aperiodic"), "\\text{yes}")
  expect_match(ans(r, "Limiting distribution"), "yes", fixed = TRUE)
  # Vinter 2018/19 Opg 5: lim P(Xn = 3 | X0 = 1) = π3 = 10/27, alle tilstande rekurrente
  r <- solve_markov(M(0, 1 / 2, 1 / 2,  1 / 3, 0, 2 / 3,  1 / 2, 1 / 2, 0))
  expect_equal(val(r), c(8, 9, 10) / 27, tolerance = 1e-9)
  expect_match(ans(r, "Classes"), "\\{1, 2, 3\\} \\text{ (recurrent)}", fixed = TRUE)
  # Sommer 2019 Opg 8: π = (3/8, 19/56, 2/7), entydig
  r <- solve_markov(M(0, 0.6, 0.4,  0.6, 0, 0.4,  0.6, 0.4, 0))
  expect_equal(val(r), c(3 / 8, 19 / 56, 2 / 7), tolerance = 1e-9)
  expect_identical(ans(r, "unique"), "\\text{yes}")
  # Vinter 2021/22 Opg 7: Jylland og Øerne, 1/3 bor i Jylland i det lange løb
  r <- solve_markov(M(0.9, 0.1,  0.05, 0.95), states = c("J", "Ø"))
  expect_equal(val(r), c(1 / 3, 2 / 3), tolerance = 1e-9)
  # Vinter 2022/23 Opg 9: π = (82, 60, 95)/237
  P <- M(0, 0.5, 0.5,  0.1, 0, 0.9,  0.8, 0.2, 0)
  r <- solve_markov(P, pi0 = rep(1 / 3, 3), questions = list(mq("prob", "X5 = 2 | X4 = 3"), mq("prob", "X1 != 2 | X0 = 1"),
                                                             mq("cdist", "X2 = 2")))
  expect_equal(val(r), c(82, 60, 95) / 237, tolerance = 1e-6)
  expect_equal(ans(r, "P(X_{5} = 2"), 0.2)
  expect_equal(ans(r, "P(X_{1} \\ne 2"), 0.5)
  # 9.3: fordelingen af X0 givet X2 = 2 med ligelig start: (10, 23, 40)/73
  expect_equal(c(ans(r, "P(X_0 = 1 \\mid"), ans(r, "P(X_0 = 2 \\mid"), ans(r, "P(X_0 = 3 \\mid")), c(10, 23, 40) / 73)
  # Sommer 2022 Opg 10: marked med startfordeling, optimistisk efter tre tidsenheder og neutralt i det lange løb
  P <- M(0.90, 0.075, 0.025,  0.15, 0.80, 0.05,  0.25, 0.25, 0.50)
  r <- solve_markov(P, pi0 = c(0.25, 0.25, 0.5), questions = list(mq("prob", "X3 = 1")))
  expect_equal(ans(r, "P(X_{3} = 1)"), as.numeric(c(0.25, 0.25, 0.5) %*% mp(P, 3))[1])
  expect_equal(mp(P, 200)[1, ], stat(P), tolerance = 1e-8)
})

test_that("kap. 11: absorption og flere rekurrente klasser (V19/20 Opg 8, V21/22 Opg 8, V23/24 Opg 9)", {
  # Vinter 2019/20 Opg 8: to absorberende tilstande
  P <- M(1, 0, 0, 0,  0, 1, 0, 0,  0.3, 0.4, 0.2, 0.1,  0.2, 0.3, 0.1, 0.4)
  r <- solve_markov(P, questions = list(mq("prob", "X3 = 2 | X0 = 3"), mq("absorb", "1", "3")))
  expect_equal(ans(r, "P(X_{3} = 2"), mp(P, 3)[3, 2])
  expect_equal(ans(r, "a_{3 \\to 1}"), 20 / 47)
  expect_identical(ans(r, "unique"), "\\text{no}")          # stationære fordelinger findes, men ikke entydigt
  expect_identical(ans(r, "Limiting distribution"), "\\text{no}")  # afhænger af starten
  expect_match(ans(r, "Absorbing"), "\\{1, 2\\}", fixed = TRUE)
  # Vinter 2021/22 Opg 8: sandsynligheden for at besøge tilstand 1 fra tilstand 4 er 32/57
  P <- M(1, 0, 0, 0,  0.2, 0.3, 0.2, 0.3,  0, 0, 1, 0,  0.4, 0.2, 0.3, 0.1)
  r <- solve_markov(P, questions = list(mq("absorb", "1", "4")))
  expect_equal(ans(r, "a_{4 \\to 1}"), 32 / 57)
  # Vinter 2023/24 Opg 9: aktie med stop loss (1) og gevinst (4), købt til pris 2
  P <- M(1, 0, 0, 0,  0.4, 0, 0.6, 0,  0, 0.4, 0, 0.6,  0, 0, 0, 1)
  r <- solve_markov(P, pi0 = c(0, 1, 0, 0), questions = list(mq("prob", "X5 = 3"), mq("prob", "X4 > 1, X4 < 4"), mq("absorb", "4", "2"),
                                                             mq("absorb", "1", "2"), mq("tabs", "2")))
  expect_equal(ans(r, "P(X_{5} = 3)"), 0.03456)
  expect_equal(ans(r, "P(X_{4} > 1"), 0.0576)
  expect_equal(ans(r, "a_{2 \\to 4}"), 9 / 19)
  expect_equal(ans(r, "a_{2 \\to 1}"), 10 / 19)                # tilsammen 1: aktien bliver solgt med sandsynlighed 1
  expect_equal(1 * 10 / 19 + 4 * 9 / 19, 46 / 19)              # forventet salgspris ud fra de to svar
  expect_true(is.finite(ans(r, "t_{2}")))
})

test_that("kap. 11: middelventetider (S20 Opg 8, V20/21 Opg 5, S24 Opg 9, S25 Opg 9)", {
  # Sommer 2020 Opg 8: P(1 -> 4 på 7 skridt) og middelventetid tilbage til 2 = 83/20
  P <- M(0.2, 0.8, 0, 0,  0, 0.3, 0.7, 0,  0, 0, 0.5, 0.5,  0.8, 0, 0, 0.2)
  r <- solve_markov(P, questions = list(mq("prob", "X7 = 4 | X0 = 1"), mq("ret", "2")))
  expect_equal(ans(r, "P(X_{7} = 4"), mp(P, 7)[1, 4])
  expect_equal(ans(r, "r_{2}"), 83 / 20)
  # Vinter 2020/21 Opg 5 (diagram): start 1/2 i tilstand 1 og 1/2 i tilstand 2
  P <- M(0, 0.4, 0.6,  0.3, 0, 0.7,  0.8, 0.2, 0)
  r <- solve_markov(P, pi0 = c(0.5, 0.5, 0), questions = list(mq("prob", "X3 = 3"), mq("ret", "3"), mq("hit", "3", "2")))
  expect_equal(ans(r, "P(X_{3} = 3)"), as.numeric(c(0.5, 0.5, 0) %*% mp(P, 3))[3])
  expect_equal(ans(r, "r_{3}"), 1 / stat(P)[3])
  # Middelventetid fra 3 til 2: t3 = 1 + 0.8 t1, t1 = 1 + 0.6 t3  =>  t3 = 1.8/0.52 = 45/13
  expect_equal(ans(r, "t_{3 \\to 2}"), 45 / 13)
  # Sommer 2024 Opg 9: avissælgeren tilbage på Store Torv
  P <- M(0, 0.8, 0.2,  0.46, 0, 0.54,  0.14, 0.86, 0)
  r <- solve_markov(P, questions = list(mq("ret", "1")))
  expect_equal(ans(r, "r_{1}"), 1 / stat(P)[1])
  # Sommer 2025 Opg 9.2: dage, til Tom igen er i sengen
  P <- M(0.25, 0.25, 0.5,  0.5, 0.2, 0.3,  0.6, 0.3, 0.1)
  r <- solve_markov(P, questions = list(mq("ret", "1")))
  expect_equal(ans(r, "r_{1}"), 1 / stat(P)[1])
})

test_that("kap. 11: periode, Y_n = X_2n og seks tilstande (S21 Opg 8, S23 Opg 7, S24 Opg 8)", {
  # Sommer 2021 Opg 8: irreducibel og aperiodisk, start (0.7, 0.3, 0, 0), P(X8 = 3)
  P <- M(0, 1 / 3, 1 / 3, 1 / 3,  1 / 2, 0, 1 / 2, 0,  0, 1 / 2, 0, 1 / 2,  1 / 2, 0, 1 / 2, 0)
  r <- solve_markov(P, pi0 = c(0.7, 0.3, 0, 0), questions = list(mq("prob", "X8 = 3")))
  expect_identical(ans(r, "Irreducible"), "\\text{yes}")
  expect_identical(ans(r, "Aperiodic"), "\\text{yes}")
  expect_equal(ans(r, "P(X_{8} = 3)"), as.numeric(c(0.7, 0.3, 0, 0) %*% mp(P, 8))[3])
  # Sommer 2023 Opg 7 (diagram): {1, 2} transient, {3, 4} rekurrent med periode 2
  P <- M(0.4, 0.3, 0.3, 0,  0.5, 0, 0, 0.5,  0, 0, 0, 1,  0, 0, 1, 0)
  r <- solve_markov(P, questions = list(mq("prob", "X4 = 3 | X0 = 2"), mq("prob", "X5 < 3 | X2 = 1"), mq("power", "2")))
  expect_equal(ans(r, "P(X_{4} = 3"), mp(P, 4)[2, 3])
  expect_equal(ans(r, "P(X_{5} < 3"), sum(mp(P, 3)[1, 1:2]))
  expect_identical(ans(r, "Recurrent classes"), "\\{3, 4\\}")
  expect_match(ans(r, "Aperiodic"), "d(3) = 2", fixed = TRUE)
  expect_match(ans(r, "\\pi = "), "0,\\ 0,\\ 0.5,\\ 0.5", fixed = TRUE)   # stationær fordeling (0, 0, 1/2, 1/2)
  expect_identical(ans(r, "Limiting distribution"), "\\text{no}")               # periode 2
  expect_equal(nrow(r$extra[[1]]$df), sum(mp(P, 2) > 0))                   # pilene i diagrammet for Y
  # Sommer 2024 Opg 8 (multiple choice): korrekte udsagn er (4), (6), (8), (9), (10)
  P <- M(0, 1, 0, 0, 0, 0,   0, 0, 0.3, 0, 0.7, 0,   0.5, 0, 0, 0.5, 0, 0,
         0, 0, 0, 0.1, 0.9, 0,   0, 0, 0, 0.6, 0.4, 0,   0.15, 0, 0, 0, 0.8, 0.05)
  r <- solve_markov(P, pi0 = c(0, 0, 1, 0, 0, 0), questions = list(mq("prob", "X1 = 5 | X0 = 4"), mq("prob", "X10 <= 4 | X9 = 3"),
                                                                   mq("prob", "X0 = 3, X1 = 4, X2 = 4")))
  expect_identical(ans(r, "Irreducible"), "\\text{no}")                   # (1) falsk
  expect_identical(ans(r, "Transient classes"), "\\{1, 2, 3\\},\\ \\{6\\}")     # (2) falsk: tre klasser
  expect_match(ans(r, "Aperiodic"), "d(3) = 3", fixed = TRUE)             # (3) falsk
  expect_identical(ans(r, "Recurrent classes"), "\\{4, 5\\}")              # (4) sand
  expect_error(ans(r, "Absorbing"))                                     # (5) falsk: ingen absorberende tilstande
  expect_equal(ans(r, "P(X_{1} = 5"), 0.9)                                 # (6) sand
  expect_equal(ans(r, "P(X_{10} \\le 4"), 1)                               # (7) falsk (ikke 0.5)
  expect_equal(ans(r, "P(X_{0} = 3,\\ X_{1} = 4"), 0.05)                   # (9) sand
  expect_match(ans(r, "\\pi = "), "0,\\ 0,\\ 0,\\ 0.4,\\ 0.6,\\ 0", fixed = TRUE)  # (10) sand
})

test_that("kap. 11: billen på stigen og E[X_n] (V24/25 Opg 10, S26 Opg 9)", {
  # Vinter 2024/25 Opg 10 med p = 0.5: tilstande 0, 1, 2, 3
  p <- 0.5
  P <- M(1 - p, p, 0, 0,  1 - p, 0, p, 0,  1 - p, 0, 0, p,  1 - p, 0, 0, p)
  r <- solve_markov(P, states = 0:3, questions = list(mq("prob", "X5 = 2 | X0 = 0"), mq("hit", "0", "3")))
  expect_equal(ans(r, "P(X_{5} = 2"), 0.125)
  expect_equal(ans(r, "t_{0 \\to 3}"), (1 + p + p^2) / p^3)      # = 14
  expect_match(ans(r, "Limiting distribution"), "yes", fixed = TRUE)    # irreducibel, og p_00 > 0 giver aperiodisk
  # Sommer 2026 Opg 9 (diagram): start 1/2 i tilstand 1 og 1/2 i tilstand 3
  P <- M(0, 0.35, 0.65,  0.2, 0, 0.8,  0.75, 0.25, 0)
  p0 <- c(0.5, 0, 0.5)
  r <- solve_markov(P, pi0 = p0, questions = list(mq("prob", "X4 = 2"), mq("mean", "1"), mq("mean", "3", "1")))
  expect_equal(ans(r, "P(X_{4} = 2)"), as.numeric(p0 %*% mp(P, 4))[2])
  expect_equal(ans(r, "E[X_{1}]"), 1.95)
  expect_equal(ans(r, "E[X_{3} \\mid X_0 = 1]"), sum(1:3 * mp(P, 3)[1, ]))
  expect_match(ans(r, "Limiting distribution"), "yes", fixed = TRUE)
})

test_that("kap. 11: indlæsning af matrix og pile, og fejl på dansk", {
  m <- parse_markov("0 0.5 0.5\n0.1 0 0.9\n0.8 0.2 0")
  expect_equal(m$P[2, 3], 0.9)
  expect_identical(m$states, c("1", "2", "3"))
  # Pile fra et diagram (Vinter 2020/21 Opg 5) giver samme matrix
  a <- parse_markov("1 -> 2: 0.4\n1 -> 3: 0.6\n2 -> 1: 0.3\n2 -> 3: 0.7\n3 -> 1: 0.8\n3 -> 2: 0.2")
  expect_equal(a$P, M(0, 0.4, 0.6,  0.3, 0, 0.7,  0.8, 0.2, 0))
  # Brøker, parameter p og tilstande 0:3
  b <- parse_markov("1-p p 0 0; 1-p 0 p 0; 1-p 0 0 p; 1-p 0 0 p", "0:3", list(p = 0.5))
  expect_identical(b$states, c("0", "1", "2", "3"))
  expect_equal(b$P[1, 2], 0.5)
  expect_equal(parse_markov("0 1/2 1/2; 1/3 0 2/3; 1/2 1/2 0")$P[2, 3], 2 / 3)
  expect_equal(as.numeric(parse_markov_start("X0 = 2", c("1", "2", "3"))), c(0, 1, 0))
  expect_equal(as.numeric(parse_markov_start("1/2, 1/2, 0", c("1", "2", "3"))), c(0.5, 0.5, 0))
  expect_error(solve_markov(M(0.5, 0.4,  0.5, 0.5)), "sums to 0.9")
  expect_error(parse_markov("0.5 0.5\n1"), "square")
  expect_match(q_err(solve_markov(M(0, 1,  1, 0), questions = list(mq("prob", "X2 = 1")))), "initial distribution")
  expect_match(q_err(solve_markov(M(0, 1,  1, 0), questions = list(mq("prob", "X2 = 7 | X0 = 1")))), "is not a state")
})

test_that("Sætning E og F fra Ugeseddel 13 nævnes i mellemregningerne", {
  P <- matrix(c(1/4, 0, 3/4, 1/2, 0, 1/2, 1/2, 1/4, 1/4), 3, byrow = TRUE)
  r <- solve_markov(P, c("1", "2", "3"), c(1/2, 1/4, 1/4), list(list(type = "prob", a = "X0 = 3, X1 = 2, X2 = 1")))
  txt <- paste(vapply(r$steps, function(s) s$text %||% "", ""), collapse = " ")
  expect_match(txt, "Ugeseddel 13, Sætning E", fixed = TRUE)
  expect_match(txt, "Ugeseddel 13, Sætning F", fixed = TRUE)
})

test_that("R-koden følger Kiderlen: P %^% n fra expm og den stationære fordeling med A pi = b (Eksempel 11.15)", {
  P <- matrix(c(1/4, 1/2, 1/4, 1/3, 0, 2/3, 1/2, 0, 1/2), 3, byrow = TRUE)
  r <- solve_markov(P, c("1", "2", "3"), c(1, 0, 0), list(list(type = "dist", a = "10")))
  kode <- paste(r$code, collapse = "\n")
  expect_match(r$code[1], "library(expm)", fixed = TRUE)
  expect_match(kode, "pi0 %*% (P %^% 10)", fixed = TRUE)
  expect_match(kode, "A <- matrix(c(0.25 - 1, 1/3, 0.5,  0.5, -1, 0,  1, 1, 1), nrow = 3, byrow = TRUE)", fixed = TRUE)
  expect_match(kode, "pi <- solve(A, b)", fixed = TRUE)
  expect_match(kode, "1 / pi", fixed = TRUE)
  # Matricen A fra koden giver den stationære fordeling fra Eksempel 11.15
  A <- matrix(c(1/4 - 1, 1/3, 1/2, 1/2, -1, 0, 1, 1, 1), nrow = 3, byrow = TRUE)
  expect_equal(solve(A, c(0, 0, 1)), c(3/8, 3/16, 7/16), tolerance = 1e-12)
})

test_that("startfordeling til et senere tidspunkt og ? for den manglende sandsynlighed", {
  s <- parse_markov_start("X1: 1/2, 1/4, ?", c("1", "2", "3"))
  expect_equal(as.numeric(s), c(1/2, 1/4, 1/4))
  expect_identical(attr(s, "t"), 1L)
  expect_identical(attr(s, "missing"), 3L)
  expect_true(attr(s, "fractions"))
  expect_equal(as.numeric(parse_markov_start("X2 = 3", c("1", "2", "3"))), c(0, 0, 1))
  expect_identical(attr(parse_markov_start("X2 = 3", c("1", "2", "3")), "t"), 2L)
  expect_error(parse_markov_start("?, ?, 1/2", c("1", "2", "3")), "one")
  expect_error(parse_markov_start("3/4, 1/2, ?", c("1", "2", "3")), "more than 1")
})

test_that("[IPSR] 11.5 Øvelse 13 (Ugeseddel 13): diagram, start til tid 1, vejens sandsynlighed med mellemregninger", {
  m <- parse_markov("1 -> 1: 1/4\n1 -> 3: 3/4\n2 -> 1: 1/2\n2 -> 3: 1/2\n3 -> 1: 1/2\n3 -> 2: 1/4\n3 -> 3: 1/4")
  expect_true(m$arrows)
  expect_true(m$fractions)
  s <- parse_markov_start("X1: 1/2, 1/4, ?", m$states)
  r <- solve_markov(m$P, m$states, s, list(mq("prob", "X1 = 3, X2 = 2, X3 = 1"), mq("prob", "X1 = 3, X3 = 1")),
                    fractions = m$fractions, arrows = m$arrows)
  # Svarene, opgaven spørger om, står først og med opgavens tider
  expect_match(r$answers[[1]]$label, "X_{1} = 3", fixed = TRUE)
  expect_equal(r$answers[[1]]$value, 1 / 32)
  expect_equal(r$answers[[2]]$value, 3 / 32)
  txt <- paste(vapply(r$steps, function(s) paste(s$text %||% "", s$tex %||% ""), ""), collapse = " ")
  # Pilene bliver til matricen, og tallene står som brøker
  expect_match(txt, "arrow", fixed = TRUE)
  expect_match(r$steps[[1]]$tex, "\\dfrac{1}{4}", fixed = TRUE)   # brøker i matricen i fuld størrelse
  expect_false(grepl("0.25", r$steps[[1]]$tex, fixed = TRUE))
  # Den manglende sandsynlighed regnes ud
  expect_match(txt, "1 - \\frac{1}{2} - \\frac{1}{4} = \\frac{1}{4}", fixed = TRUE)
  # b: formel, indsatte tal og resultat
  expect_match(txt, "\\frac{1}{4} \\cdot \\frac{1}{4} \\cdot \\frac{1}{2} = \\frac{1}{32}", fixed = TRUE)
  # c: P² skrevet ud som en sum over mellemtilstanden
  expect_match(txt, "= \\frac{3}{8}", fixed = TRUE)
  expect_match(txt, "\\frac{1}{4} \\cdot \\frac{3}{8} = \\frac{3}{32}", fixed = TRUE)
  # R-koden har linjer til b og c
  kode <- paste(r$code, collapse = "\n")
  expect_match(kode, "pi1 <- c(1/2, 1/4, 1/4)", fixed = TRUE)
  expect_match(kode, "pi1[3] * P[3, 2] * P[2, 1]", fixed = TRUE)
  expect_match(kode, "pi1[3] * (P %^% 2)[3, 1]", fixed = TRUE)
  expect_match(kode, "P <- matrix(c(1/4, 0, 3/4", fixed = TRUE)
  # Tabellen har brøker
  expect_identical(r$table[[2]][1], "1/4")
})

test_that("startfordeling til tid 1: fordelingen af X3, middelværdi og fejl før starttidspunktet", {
  P <- M(1/4, 0, 3/4,  1/2, 0, 1/2,  1/2, 1/4, 1/4)
  s <- parse_markov_start("X1: 1/2, 1/4, ?", c("1", "2", "3"))
  r <- solve_markov(P, c("1", "2", "3"), s, list(mq("dist", "3"), mq("mean", "3")))
  # π⁽³⁾ = π⁽¹⁾P², og startfordelingen er tastet som brøker, så svaret står som brøker (13/32 = 0.40625)
  expect_match(ans(r, "\\pi^{(3)}"), "\\frac{13}{32}", fixed = TRUE)
  expect_equal(ans(r, "E[X_{3}]"), sum(1:3 * as.numeric(c(1/2, 1/4, 1/4) %*% P %*% P)))
  expect_match(q_err(solve_markov(P, c("1", "2", "3"), s, list(mq("prob", "X0 = 1")))), "time 1")
})
