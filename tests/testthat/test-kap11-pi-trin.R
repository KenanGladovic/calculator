# Markovkæder: fremgangsmåden til π trin for trin (Ugeseddel 14, Kiderlens Eksempel 11.15), 2.1.2027

pi_trin <- function(r) {
  tekst <- vapply(r$steps, function(s) s$text %||% "", "")
  keys <- c(def = "^Stationary distribution", kol = "^Multiply out, column by column", erstat = "^One of the equations is redundant",
            flyt = "^Move everything to the left side", loes = "^Solve the system", proeve = "^Check")
  vapply(keys, function(k) which(grepl(k, tekst))[1], 0L)
}
E1115 <- parse_markov("1/4 1/2 1/4\n1/3 0 2/3\n1/2 0 1/2")

test_that("Eksempel 11.15: de seks trin i rækkefølge og π = (3/8, 3/16, 7/16)", {
  r <- solve_markov(E1115$P, fractions = TRUE)
  o <- pi_trin(r)
  expect_false(any(is.na(o)))
  expect_true(all(diff(o) == 1))
  s <- r$steps
  # 1: πP = π med matricen
  expect_match(s[[o[["def"]]]]$tex, "\\left(\\pi_{1},\\ \\pi_{2},\\ \\pi_{3}\\right) \\begin{bmatrix}", fixed = TRUE)
  expect_match(s[[o[["def"]]]]$tex, "= \\left(\\pi_{1},\\ \\pi_{2},\\ \\pi_{3}\\right), \\qquad \\pi_{1} + \\pi_{2} + \\pi_{3} = 1", fixed = TRUE)
  # 2: én ligning pr. søjle
  expect_match(s[[o[["kol"]]]]$tex, "\\pi_{1} &= \\frac{1}{4}\\,\\pi_{1} + \\frac{1}{3}\\,\\pi_{2} + \\frac{1}{2}\\,\\pi_{3}", fixed = TRUE)
  expect_match(s[[o[["kol"]]]]$tex, "\\pi_{2} &= \\frac{1}{2}\\,\\pi_{1}", fixed = TRUE)
  # 3: den sidste ligning byttes ud med summen
  expect_false(grepl("\\pi_{3} &= \\frac{1}{4}", s[[o[["erstat"]]]]$tex, fixed = TRUE))
  expect_match(s[[o[["erstat"]]]]$tex, "\\pi_{1} + \\pi_{2} + \\pi_{3} &= 1", fixed = TRUE)
  # 4: alt på venstre side, og A og b som i Kiderlens R-kode
  expect_match(s[[o[["flyt"]]]]$tex, "-\\frac{3}{4}\\,\\pi_{1} + \\frac{1}{3}\\,\\pi_{2} + \\frac{1}{2}\\,\\pi_{3} &= 0", fixed = TRUE)
  expect_match(s[[o[["flyt"]]]]$tex, "\\frac{1}{2}\\,\\pi_{1} - \\pi_{2} &= 0", fixed = TRUE)
  expect_match(s[[o[["flyt"]]]]$tex, "A = \\begin{bmatrix} -\\dfrac{3}{4} & \\dfrac{1}{3} & \\dfrac{1}{2}", fixed = TRUE)
  expect_match(s[[o[["flyt"]]]]$tex, "b = \\begin{bmatrix} 0 \\\\ 0 \\\\ 1 \\end{bmatrix}", fixed = TRUE)
  expect_true("A <- matrix(c(1/4 - 1, 1/3, 1/2,  1/2, -1, 0,  1, 1, 1), nrow = 3, byrow = TRUE)" %in% r$code)
  # 5: løsningen, med substitutionen foldet ind og solve(A, b) nævnt
  expect_match(s[[o[["loes"]]]]$text, "solve(A, b)", fixed = TRUE)
  expect_match(s[[o[["loes"]]]]$tex, "= \\left(\\frac{3}{8},\\ \\frac{3}{16},\\ \\frac{7}{16}\\right)", fixed = TRUE)
  expect_false(is.null(s[[o[["loes"]]]]$sub))
  expect_match(s[[o[["loes"]]]]$sub$summary, "substitution", fixed = TRUE)
  # 6: prøven πP = π og summen 1
  expect_match(s[[o[["proeve"]]]]$tex, "\\pi P = \\left(\\frac{3}{8},\\ \\frac{3}{16},\\ \\frac{7}{16}\\right)", fixed = TRUE)
  expect_match(s[[o[["proeve"]]]]$tex, "\\frac{3}{8} + \\frac{3}{16} + \\frac{7}{16} = 1", fixed = TRUE)
  # Svaret er uændret
  expect_match(ans(r, "\\pi = "), "\\frac{3}{8},\\ \\frac{3}{16},\\ \\frac{7}{16}", fixed = TRUE)
})

test_that("standardeksemplet med decimaltal: π = (82/237, 20/79, 95/237)", {
  r <- solve_markov(parse_markov("0 0.5 0.5\n0.1 0 0.9\n0.8 0.2 0")$P)
  o <- pi_trin(r)
  expect_true(all(diff(o) == 1))
  expect_match(r$steps[[o[["flyt"]]]]$tex, "-\\pi_{1} + 0.1\\,\\pi_{2} + 0.8\\,\\pi_{3} &= 0", fixed = TRUE)
  expect_match(r$steps[[o[["loes"]]]]$tex, "\\frac{82}{237}", fixed = TRUE)
  expect_match(r$steps[[o[["proeve"]]]]$tex, "= 1", fixed = TRUE)
})

test_that("én rekurrent klasse og transiente tilstande: π = 0 på de transiente", {
  r <- solve_markov(parse_markov("0.5 0.5 0\n0 0.2 0.8\n0 0.6 0.4")$P)
  o <- pi_trin(r)
  expect_false(any(is.na(o)))
  expect_match(r$steps[[o[["loes"]]]]$text, "transient", fixed = TRUE)
  expect_match(r$steps[[o[["loes"]]]]$tex, "= \\left(0,\\ \\frac{3}{7},\\ \\frac{4}{7}\\right)", fixed = TRUE)
})

test_that("flere rekurrente klasser og symbolsk p: som før", {
  r <- solve_markov(parse_markov("1 0\n0 1")$P)
  expect_true(is.na(pi_trin(r)[["flyt"]]))
  expect_match(ans(r, "\\text{Stationary distribution unique}"), "no", fixed = TRUE)
})
