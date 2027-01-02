# Markovkæder: spørgsmålet "Long-run probability of state j (after a long time)" (31.12.2026)
lr_mat <- function(txt) parse_markov(txt)$P
lr_q <- function(a) list(list(type = "long", a = a, b = ""))
# Boksen til spørgsmålet (den med "Long-run" i introen) som én tekst
lr_box <- function(r) {
  i <- which(vapply(r$steps, function(s) !is.null(s$paper) && grepl("Long-run", s$paper$intro %||% "", fixed = TRUE), TRUE))
  expect_length(i, 1)
  p <- r$steps[[i]]$paper
  paste(c(p$intro, vapply(p$lines, function(l) paste(l[["text"]] %||% "", l[["tex"]] %||% "", l[["why"]] %||% ""), "")), collapse = "\n")
}

test_that("Vinter 2025/26 Opg 8.2: tilstand 2 giver 64/239, med rundtur, returveje, substitution og P^50", {
  P <- lr_mat("0 0.1 0.9\n0.7 0 0.3\n0.4 0.6 0")
  r <- solve_markov(P, questions = lr_q("2"))
  expect_equal(ans(r, "\\lim_{n \\to \\infty} P(X_n = 2)"), 64 / 239)
  expect_equal(r$answers[[1]]$value, 64 / 239)
  b <- lr_box(r)
  expect_match(b, "not for a particular", fixed = TRUE)
  expect_match(b, "1 \\to 2 \\to 3 \\to 1", fixed = TRUE)
  expect_match(b, "p_{12} = 0.1 > 0", fixed = TRUE)
  expect_match(b, "\\gcd(2, 3) = 1", fixed = TRUE)
  expect_match(b, "same period", fixed = TRUE)
  expect_match(b, "11.2.6", fixed = TRUE)
  expect_match(b, "\\frac{64}{93}", fixed = TRUE)
  expect_match(b, "\\frac{93}{239}", fixed = TRUE)
  expect_match(b, "P(X_n = 2) \\approx \\pi_{2} = \\frac{64}{239}", fixed = TRUE)
  expect_match(b, "P^{50}", fixed = TRUE)
  expect_match(b, "not a proof", fixed = TRUE)
  expect_match(b, "initial distribution does not", fixed = TRUE)
  # Flere tilstande: summen
  r <- solve_markov(P, questions = lr_q("1, 3"))
  expect_equal(r$answers[[1]]$value, 1 - 64 / 239)
  expect_match(lr_box(r), "\\pi_{1} + \\pi_{3}", fixed = TRUE)
  # Kædens egne svar er uændrede og står efter spørgsmålets
  r0 <- solve_markov(P)
  expect_identical(lapply(r$answers[-1], `[[`, "label"), lapply(r0$answers, `[[`, "label"))
})

test_that("P = (0 1 / 1 0): ingen grænsefordeling, periode 2, men andelen af tiden", {
  r <- solve_markov(lr_mat("0 1\n1 0"), questions = lr_q("1"))
  expect_match(r$answers[[1]]$value, "does not exist", fixed = TRUE)
  expect_equal(ans(r, "fraction of time"), 1 / 2)
  b <- lr_box(r)
  expect_match(b, "period 2", fixed = TRUE)
  expect_match(b, "fraction of time", fixed = TRUE)
})

test_that("Vinter 2021/22 Opg 7: tilstand 1 giver 1/3 (to tilstande)", {
  r <- solve_markov(lr_mat("0.9 0.1\n0.05 0.95"), questions = lr_q("1"))
  expect_equal(r$answers[[1]]$value, 1 / 3)
  expect_match(lr_box(r), "\\pi_{1} = 0.5\\,\\pi_{2}", fixed = TRUE)
})

test_that("Sommer 2024 Opg 8: én rekurrent klasse og transiente tilstande, tilstand 4 giver 0.4 og 1 giver 0", {
  P <- lr_mat("0 1 0 0 0 0\n0 0 0.3 0 0.7 0\n0.5 0 0 0.5 0 0\n0 0 0 0.1 0.9 0\n0 0 0 0.6 0.4 0\n0.15 0 0 0 0.8 0.05")
  r <- solve_markov(P, questions = lr_q("4"))
  expect_equal(r$answers[[1]]$value, 0.4)
  r <- solve_markov(P, questions = lr_q("1"))
  expect_equal(r$answers[[1]]$value, 0)
  expect_match(lr_box(r), "transient", fixed = TRUE)
})

test_that("Vinter 2019/20 Opg 8: to absorberende tilstande, start 3 giver 20/47, uden start bedes om en", {
  P <- lr_mat("1 0 0 0\n0 1 0 0\n0.3 0.4 0.2 0.1\n0.2 0.3 0.1 0.4")
  r <- solve_markov(P, pi0 = c(0, 0, 1, 0), questions = lr_q("1"))
  expect_equal(r$answers[[1]]$value, 20 / 47)
  expect_match(lr_box(r), "depends on", fixed = TRUE)
  r <- solve_markov(P, questions = lr_q("1"))
  expect_match(r$answers[[1]]$value, "depends", fixed = TRUE)
  expect_match(lr_box(r), "Start", fixed = TRUE)
})

test_that("Fire tilstande: A, b og solve(A, b) i stedet for substitution", {
  P <- lr_mat("0.2 0.8 0 0\n0 0.3 0.7 0\n0 0 0.5 0.5\n0.8 0 0 0.2")
  r <- solve_markov(P, questions = lr_q("3"))
  pi <- markov_stationary(P, rep(TRUE, 4))
  expect_equal(r$answers[[1]]$value, pi[3], tolerance = 1e-12)
  expect_match(lr_box(r), "solve(A, b)", fixed = TRUE)
  expect_match(q_err(solve_markov(P, questions = lr_q("7"))), "not a state")
})
