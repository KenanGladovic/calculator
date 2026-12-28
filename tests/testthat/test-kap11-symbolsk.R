# Markovkæder med en parameter p i matricen: symbolsk regning i base R (R/motor_rationel.R)

mk_sym_run <- function(P_txt, states = "", consts = "p = 0.5", questions = list(), start = "") {
  m <- parse_markov(P_txt, states, parse_consts(consts))
  solve_markov(m$P, m$states, parse_markov_start(start, m$states), questions, fractions = m$fractions,
               arrows = m$arrows, sym = markov_sym(m$cells, parse_consts(consts)))
}
steps_text <- function(r) paste(vapply(r$steps, function(s) paste(s$text, s$tex %||% ""), ""), collapse = "\n")
ans_val <- function(r, pat) {
  lbl <- vapply(r$answers, function(a) a$label, "")
  i <- grep(pat, lbl, fixed = TRUE)
  if (!length(i)) stop("Intet svar med label ", pat)
  r$answers[[i[1]]]$value
}

test_that("polynomier i p: læsning, regning og TeX", {
  x <- rp_of(str2lang("(1-p)/2"), "p")
  expect_equal(rp_eval(x, 0.5), 0.25)
  expect_identical(rp_tex(x, "p"), "\\frac{1}{2} - \\frac{1}{2}p")
  expect_identical(ip_tex(c(1, 1, 1), "p"), "1 + p + p^{2}")
  expect_true(rp_is_zero(rp_sub(rp_add(rp_of(quote(1 - p), "p"), rp_of(quote(p), "p")), rp_const(1))))
  expect_equal(ip_gcd(c(-1, 0, 1), c(1, 1)), c(1, 1))                   # gcd(p² − 1, p + 1) = p + 1
  expect_equal(ip_divexact(c(-1, 0, 1), c(1, 1)), c(-1, 1))
  # Faktorisering: 2p − 2p³ = 2p(1 − p)(1 + p)
  expect_identical(ip_factor_tex(c(0, 2, 0, -2), "p"), "2p(1 - p)(1 + p)")
  expect_error(rp_of(quote(1 / p), "p"), "polynomial")
})

test_that("V24/25 Opg 10: middelventetid fra 0 til 3 er (1 + p + p²)/p³, 14 for p = 1/2", {
  r <- mk_sym_run("1-p p 0 0\n1-p 0 p 0\n1-p 0 0 p\n1-p 0 0 p", "0:3", questions = list(q5("hit", "0", "3")))
  expect_equal(ans_val(r, "t_{0 \\to 3}"), 14, tolerance = 1e-9)
  txt <- steps_text(r)
  expect_match(txt, "\\frac{1 + p + p^{2}}{p^{3}}", fixed = TRUE)
  # Ligningerne står med p
  expect_match(txt, "t_{0} &= 1 + (1 - p)\\,t_{0} + p\\,t_{1}", fixed = TRUE)
  # Rækkesummerne tjekkes symbolsk
  expect_match(txt, "(1 - p) + p = 1", fixed = TRUE)
  # Sammenligning med den numeriske værdi
  expect_match(txt, "p = \\frac{1}{2}", fixed = TRUE)
  sym <- Filter(function(a) startsWith(a$label, "t_{") && grepl("(p)", a$label, fixed = TRUE), r$answers)
  expect_length(sym, 1)
  expect_match(sym[[1]]$value, "\\frac{1 + p + p^{2}}{p^{3}}", fixed = TRUE)
})

test_that("stationær fordeling og absorption med p", {
  r <- mk_sym_run("1-p p\n1/2 1/2", "0 1", consts = "p = 1/4")
  txt <- steps_text(r)
  expect_match(txt, "\\pi_{0} = \\frac{1}{1 + 2p}", fixed = TRUE)
  expect_match(txt, "\\pi_{1} = \\frac{2p}{1 + 2p}", fixed = TRUE)
  P <- "1 0 0 0\n1-p 0 p 0\n0 1-p 0 p\n0 0 0 1"
  r <- mk_sym_run(P, "0:3", consts = "p = 0.3", questions = list(q5("absorb", "3", "1")))
  expect_equal(ans_val(r, "a_{1 \\to 3}"), 0.09 / (1 - 0.3 + 0.09), tolerance = 1e-9)
  expect_match(steps_text(r), "\\frac{p^{2}}{1 - p + p^{2}}", fixed = TRUE)
  # Middelventetid tilbage som 1/π
  r <- mk_sym_run("1-p p\n1/2 1/2", "0 1", consts = "p = 1/4", questions = list(q5("ret", "0")))
  expect_match(steps_text(r), "r_{0} = 1 + 2p", fixed = TRUE)
})

test_that("rækker, der ikke summer til 1 for alle p, giver en fejl", {
  expect_error(mk_sym_run("1-p p\np 1/2", "0 1", consts = "p = 1/2"), "for all p")
})

test_that("rene tal: ingen symbolsk del", {
  m <- parse_markov("0 0.5 0.5\n0.1 0 0.9\n0.8 0.2 0")
  expect_null(markov_sym(m$cells, list()))
  # Parameteren står i feltet, men ikke i matricen: heller ingen symbolsk del
  expect_null(markov_sym(m$cells, list(p = 0.5)))
})
