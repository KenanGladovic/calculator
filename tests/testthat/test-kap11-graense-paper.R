# Markovkæder: boksen "Write this on paper" med argumentet for grænsefordelingen (30.12.2026)

mk_box <- function(r) {
  i <- which(vapply(r$steps, function(s) !is.null(s$paper), TRUE))
  expect_length(i, 1)
  # Boksen står før trinnet med π = πP
  j <- which(startsWith(vapply(r$steps, function(s) s$text %||% "", ""), "Stationary distribution"))
  expect_lt(i, j[1])
  r$steps[[i]]$paper
}
mk_all <- function(p) paste(c(p$intro, vapply(p$lines, function(l) paste(l[["text"]] %||% "", l[["tex"]] %||% "", l[["why"]] %||% ""), "")),
                            collapse = "\n")
mk_mat <- function(txt) parse_markov(txt)$P

test_that("Sommer 2026 reeksamen Opg 9: findes, rundtur og returveje på 2 og 3 skridt", {
  r <- solve_markov(mk_mat("0 0.35 0.65\n0.2 0 0.8\n0.75 0.25 0"))
  expect_match(ans(r, "\\text{Limiting distribution}"), "yes", fixed = TRUE)
  a <- mk_all(mk_box(r))
  expect_match(a, "S = \\{1, 2, 3\\} \\text{ is finite.}", fixed = TRUE)
  expect_match(a, "p_{12} = 0.35 > 0,\\quad p_{23} = 0.8 > 0,\\quad p_{31} = 0.75 > 0", fixed = TRUE)
  expect_match(a, "1 \\to 2 \\to 3 \\to 1", fixed = TRUE)
  expect_match(a, "Hence all states communicate", fixed = TRUE)
  expect_match(a, "1 \\to 2 \\to 1 \\quad (0.35 \\cdot 0.2 > 0)", fixed = TRUE)
  expect_match(a, "1 \\to 2 \\to 3 \\to 1 \\quad (0.35 \\cdot 0.8 \\cdot 0.75 > 0)", fixed = TRUE)
  expect_match(a, "\\(\\gcd(2, 3) = 1\\), so state 1 has period 1. As the chain is irreducible, all states have period 1.", fixed = TRUE)
  expect_match(a, "11.2.6", fixed = TRUE)
  expect_match(a, "\\pi_{1} &= 0.2\\,\\pi_{2} + 0.75\\,\\pi_{3}", fixed = TRUE)
  expect_match(a, "\\left(0.3567,\\ 0.2285,\\ 0.4147\\right)", fixed = TRUE)
})

test_that("Vinter 2024/25 Opg 10 (p = 0.5): findes, via løkken ved 0", {
  P <- matrix(c(0.5, 0.5, 0, 0, 0.5, 0, 0.5, 0, 0.5, 0, 0, 0.5, 0.5, 0, 0, 0.5), 4, byrow = TRUE)
  r <- solve_markov(P, states = 0:3)
  expect_match(ans(r, "\\text{Limiting distribution}"), "yes", fixed = TRUE)
  a <- mk_all(mk_box(r))
  expect_match(a, "p_{00} = 0.5 > 0", fixed = TRUE)
  expect_match(a, "state 0 has period 1. As the chain is irreducible, all states have period 1.", fixed = TRUE)
  expect_false(grepl("gcd", a, fixed = TRUE))
})

test_that("Sommer 2024 Opg 8: findes, ikke irreducibel, 0 på de transiente", {
  r <- solve_markov(mk_mat("0 1 0 0 0 0\n0 0 0.3 0 0.7 0\n0.5 0 0 0.5 0 0\n0 0 0 0.1 0.9 0\n0 0 0 0.6 0.4 0\n0.15 0 0 0 0.8 0.05"))
  expect_match(ans(r, "\\text{Limiting distribution}"), "yes", fixed = TRUE)
  a <- mk_all(mk_box(r))
  expect_match(a, "not irreducible", fixed = TRUE)
  expect_match(a, "exactly one recurrent class", fixed = TRUE)
  expect_match(a, "\\{4, 5\\}", fixed = TRUE)
  expect_match(a, "p_{44} = 0.1 > 0", fixed = TRUE)
  expect_match(a, "0 on the transient states", fixed = TRUE)
  expect_match(a, "\\left(0,\\ 0,\\ 0,\\ 0.4,\\ 0.6,\\ 0\\right)", fixed = TRUE)
  expect_false(grepl("hence no limiting", a, ignore.case = TRUE))
})

test_that("Sommer 2023 Opg 7: findes ikke, 3 og 4 skifter med periode 2", {
  r <- solve_markov(mk_mat("0.4 0.3 0.3 0\n0.5 0 0 0.5\n0 0 0 1\n0 0 1 0"))
  expect_match(ans(r, "\\text{Limiting distribution}"), "no", fixed = TRUE)
  a <- mk_all(mk_box(r))
  expect_match(a, "exactly one recurrent class", fixed = TRUE)
  expect_match(a, "3 \\to 4 \\to 3", fixed = TRUE)
  expect_match(a, "d(3) = 2", fixed = TRUE)
  expect_match(a, "No limiting distribution", fixed = TRUE)
  expect_match(a, "\\left(0,\\ 0,\\ 0.5,\\ 0.5\\right)", fixed = TRUE)
  expect_false(grepl("hence no limiting", a, ignore.case = TRUE))
})

test_that("Vinter 2019/20 Opg 8: findes ikke, to absorberende tilstande", {
  r <- solve_markov(mk_mat("1 0 0 0\n0 1 0 0\n0.3 0.4 0.2 0.1\n0.2 0.3 0.1 0.4"))
  expect_match(ans(r, "\\text{Limiting distribution}"), "no", fixed = TRUE)
  a <- mk_all(mk_box(r))
  expect_match(a, "2 recurrent classes", fixed = TRUE)
  expect_match(a, "depends on", fixed = TRUE)
  expect_match(a, "No limiting distribution", fixed = TRUE)
  expect_false(grepl("hence no limiting", a, ignore.case = TRUE))
})

test_that("P = (0 1; 1 0): findes ikke, periode 2, stationær (0.5, 0.5)", {
  r <- solve_markov(mk_mat("0 1\n1 0"))
  expect_match(ans(r, "\\text{Limiting distribution}"), "no", fixed = TRUE)
  a <- mk_all(mk_box(r))
  expect_match(a, "Hence all states communicate", fixed = TRUE)
  expect_match(a, "d(1) = 2", fixed = TRUE)
  expect_match(a, "No limiting distribution", fixed = TRUE)
  expect_match(a, "\\pi = \\left(0.5,\\ 0.5\\right)", fixed = TRUE)
})

test_that("Svarene er uændrede", {
  r <- solve_markov(mk_mat("0 0.35 0.65\n0.2 0 0.8\n0.75 0.25 0"))
  pi <- markov_stationary(mk_mat("0 0.35 0.65\n0.2 0 0.8\n0.75 0.25 0"), rep(TRUE, 3))
  expect_equal(pi, c(0.3567, 0.2285, 0.4147), tolerance = 1e-3)
})

test_that("En linje med kun tekst vises ikke også som formel (delvis matchning af $tex)", {
  p <- list(intro = NULL, lines = list(list(text = "Only text."), list(text = "A", tex = "x = 1")))
  html <- as.character(paper_tag(p))
  expect_equal(lengths(regmatches(html, gregexpr("step-math", html))), 1)
})
