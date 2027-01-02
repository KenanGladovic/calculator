# Kapitel 11.2: forventet værdi, hvor kæden ender, sikker absorption og langsigtet gennemsnit (2.1.2027)

vq <- function(type, a = "", b = "", c = "") list(type = type, a = a, b = b, c = c)
V24 <- matrix(c(1, 0, 0, 0, 0.4, 0, 0.6, 0, 0, 0.4, 0, 0.6, 0, 0, 0, 1), 4, byrow = TRUE)   # Vinter 2023/24 Opg 9
S2 <- c(0, 1, 0, 0)
v_txt <- function(r) paste(vapply(flat_steps(r$steps), function(s) paste(c(s$text, s$tex), collapse = " "), ""), collapse = "\n")
v_err <- function(r) r$q_errors[[1]]

test_that("Vinter 2023/24 Opg 9: forventet salgspris 46/19, og aktien bliver solgt med sandsynlighed 1", {
  for (r in list(solve_markov(V24, questions = list(vq("endval", "2"))), solve_markov(V24, pi0 = S2, questions = list(vq("endval"))))) {
    expect_equal(r$answers[[1]]$value, 46 / 19)
    expect_match(r$answers[[1]]$exact_tex, "\\frac{46}{19}", fixed = TRUE)
    expect_match(v_txt(r), "1 \\cdot \\frac{10}{19} + 4 \\cdot \\frac{9}{19} = \\frac{46}{19}", fixed = TRUE)
    expect_match(v_txt(r), "ends in an absorbing state with probability 1", fixed = TRUE)
    expect_match(v_txt(r), "\\frac{10}{19} + \\frac{9}{19} = 1", fixed = TRUE)
  }
  r <- solve_markov(V24, questions = list(vq("endval", "2", c = "1: 100, 4: 400")))
  expect_equal(r$answers[[1]]$value, 4600 / 19)
  r <- solve_markov(V24, questions = list(vq("certain", "2")))
  expect_match(r$answers[[1]]$value, "yes", fixed = TRUE)
  # Startfordeling over flere tilstande: 1/2 · E fra 2 + 1/2 · 4
  r <- solve_markov(V24, pi0 = c(0, 1/2, 0, 1/2), questions = list(vq("endval")))
  expect_equal(r$answers[[1]]$value, 23 / 19 + 2)
  # Uden start: et svar for hver transient tilstand
  r <- solve_markov(V24, questions = list(vq("endval")))
  expect_equal(r$answers[[2]]$value, 1 * 4 / 19 + 4 * 15 / 19)
  # De samme sandsynligheder regnes kun én gang
  r <- solve_markov(V24, questions = list(vq("absorb", "4", "2"), vq("endval", "2")))
  expect_match(v_txt(r), "See Q1 for the system of equations. The probability of ending in state 4", fixed = TRUE)
})

test_that("R-koden giver de samme tal", {
  last <- function(...) { r <- solve_markov(...); co <- r$code; k <- grep("^sum\\(", co)[1]; eval(parse(text = co[seq_len(k)]), new.env(parent = globalenv())) }
  expect_equal(last(V24, questions = list(vq("endval", "2"))), 46 / 19)
  expect_equal(last(V24, pi0 = c(0, 1/2, 0, 1/2), questions = list(vq("endval", c = "1: 100, 4: 400"))), 4600 / 38 + 200)
  expect_equal(last(rbind(c(0, 0.1, 0.9), c(0.7, 0, 0.3), c(0.4, 0.6, 0)), questions = list(vq("longavg"))), 489 / 239)
  expect_equal(last(rbind(c(1, 0), c(1/2, 1/2)), questions = list(vq("endval", "2", c = "1: 7"))), 7)   # kun én transient tilstand
})

test_that("E[X_n] og E[v(X_n)]", {
  r <- solve_markov(V24, pi0 = S2, questions = list(vq("mean", "5"), vq("mean", "100"), vq("mean", "5", c = "1: 100, 2: 200, 3: 300, 4: 400")))
  expect_equal(ans(r, "E[X_{5}]"), 2.40832)
  expect_equal(ans(r, "E[X_{100}]"), 46 / 19, tolerance = 1e-9)
  expect_equal(ans(r, "E[v(X_{5})]"), 240.832)
  expect_match(v_txt(r), "This is the expected value at time 5, not where the chain ends.", fixed = TRUE)
  expect_false(grepl("at time 100, not", v_txt(r), fixed = TRUE))
  # Tilstande med navne: værdier er nødvendige
  P <- rbind(c(0.9, 0.1), c(0.05, 0.95))
  expect_equal(ans(solve_markov(P, c("J", "B"), c(1, 0), list(vq("mean", "1", c = "J: 10, B: 20"))), "E[v(X_{1})]"), 11)
  expect_match(q_err(solve_markov(P, c("J", "B"), c(1, 0), list(vq("mean", "1")))), "numbers")
})

test_that("Vinter 2025/26 Opg 8: langsigtet gennemsnit 489/239, og ikke entydig med flere klasser", {
  P <- rbind(c(0, 0.1, 0.9), c(0.7, 0, 0.3), c(0.4, 0.6, 0))
  r <- solve_markov(P, questions = list(vq("longavg")))
  expect_equal(r$answers[[1]]$value, 489 / 239)
  expect_match(solve_markov(V24, questions = list(vq("longavg")))$answers[[1]]$value, "not unique", fixed = TRUE)
  # Kun én lukket klasse: en transient tilstand behøver ikke en værdi
  expect_equal(solve_markov(rbind(c(1, 0), c(1/2, 1/2)), questions = list(vq("longavg", c = "1: 7")))$answers[[1]]$value, 7)
})

test_that("Vinter 2019/20 Opg 8: to absorberende tilstande, start i 3", {
  P <- rbind(c(1, 0, 0, 0), c(0, 1, 0, 0), c(0.3, 0.4, 0.2, 0.1), c(0.2, 0.3, 0.1, 0.4))
  a <- solve(diag(2) - P[3:4, 3:4], P[3:4, 1:2])[1, ]
  r <- solve_markov(P, questions = list(vq("endval", "3"), vq("certain", "3"), vq("endval", "1")))
  expect_equal(r$answers[[1]]$value, sum(a * 1:2))
  expect_match(r$answers[[2]]$value, "yes", fixed = TRUE)
  expect_equal(r$answers[[3]]$value, 1)
})

test_that("En lukket klasse med flere tilstande giver en besked i stedet for et tal", {
  P <- rbind(c(1, 0, 0, 0), c(0.3, 0.2, 0.5, 0), c(0, 0, 0.5, 0.5), c(0, 0, 0.5, 0.5))
  r <- solve_markov(P, questions = list(vq("endval", "2"), vq("certain", "2"), vq("certain", "1")))
  expect_type(r$answers[[1]]$value, "character"); expect_match(r$answers[[1]]$value, "not defined", fixed = TRUE)
  expect_match(r$answers[[2]]$value, "no", fixed = TRUE)
  expect_match(r$answers[[3]]$value, "yes", fixed = TRUE)
  expect_match(v_txt(r), "\\{3, 4\\}", fixed = TRUE)
  # Slet ingen absorberende tilstand
  r <- solve_markov(rbind(c(0, 1), c(1, 0)), questions = list(vq("endval", "1")))
  expect_match(r$answers[[1]]$value, "not defined", fixed = TRUE)
})

test_that("fejl i værdierne hører til feltet og skjuler ikke de andre spørgsmål", {
  e <- function(c, ...) v_err(solve_markov(V24, questions = list(vq("prob", "X2 = 3 | X0 = 2"), c(vq("endval", "2", c = c), row = 7))))
  expect_match(e("5: 100, 1: 2, 4: 3")$message, "'5' is not a state", fixed = TRUE)
  expect_match(e("1: 100")$message, "State 4 has no value", fixed = TRUE)
  expect_match(e("1: 100, 1: 2, 4: 1")$message, "two values", fixed = TRUE)
  expect_match(e("100, 400")$message, "state: value", fixed = TRUE)
  expect_identical(e("1: 100")$field, "c"); expect_identical(e("1: 100")$row, 7); expect_identical(e("1: 100")$q, 2L)
  r <- solve_markov(V24, questions = list(vq("endval", "9"), vq("absorb", "4", "2")))
  expect_identical(v_err(r)$field, "a"); expect_equal(ans(r, "a_{2 \\to 4}"), 9 / 19)
  # E[v(X_5)] kræver en værdi for alle tilstande, kæden kan være i
  r <- solve_markov(V24, pi0 = S2, questions = list(vq("mean", "5", c = "1: 100, 4: 400")))
  expect_match(v_err(r)$message, "no value", fixed = TRUE)
})
