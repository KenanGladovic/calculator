# Siden Ugesedler: data og hjælpere (selve udfyldningen afprøves med tools/tjek_ugesedler.mjs)

test_that("alle 14 ugesedler har opgaver, og eksamensopgaverne findes på siden Eksamenssæt", {
  expect_length(UGESEDDEL_VEJLEDNING, 14)
  for (u in UGESEDDEL_VEJLEDNING) {
    expect_gt(length(u$opgaver), 0)
    for (o in u$opgaver) {
      if (o$type == "eks") {
        expect_false(is.null(EKSAMEN_VEJLEDNING[[o$saet]][[o$opg]]), info = paste(o$saet, o$opg))
      } else {
        expect_true(nzchar(o$tekst), info = o$kilde)
        # En opgave uden vejledning på en side skal være markeret som en, der regnes i hånden
        if (!length(o$dele)) expect_true(o$haand, info = o$kilde)
      }
    }
  }
})

test_that("vejledningen bruger kun sider og spørgsmålstyper, der findes", {
  ids <- names(all_pages())
  for (u in UGESEDDEL_VEJLEDNING) for (o in u$opgaver) for (d in c(o$dele, o$ekstra)) {
    expect_true(d$side %in% ids, info = paste(o$kilde, d$side))
    for (q in d$spm) expect_false(is.null(EX_QUESTIONS(d$side)[[q$type]]), info = paste(o$kilde, q$type))
  }
})

test_that("opgavelisten er grupperet i Del 1, Del 2 og afleveringsopgaven", {
  ch <- ug_choices(1)
  expect_equal(names(ch), c("Del 1", "Del 2", "Afleveringsopgave"))
  expect_match(names(ch[["Afleveringsopgave"]]), "1.5 Øvelse 14")
  expect_match(ug_label(UGESEDDEL_VEJLEDNING[[1]]$opgaver[[2]]), "by hand$")
})

test_that("Venn-diagrammet skraverer de rigtige områder", {
  s <- venn_svg(c("A", "B", "C"), c("AB", "C"))
  expect_match(s, "^<svg")
  # Område AB: inde i cirkel 1 og 2, uden for cirkel 3. Område C: kun inde i cirkel 3
  expect_match(s, 'mask="url\\(#venn[0-9]+-m3\\)"><g clip-path="url\\(#venn[0-9]+-c2\\)"><g clip-path="url\\(#venn[0-9]+-c1\\)">')
  expect_match(s, 'mask="url\\(#venn[0-9]+-m2\\)"><g mask="url\\(#venn[0-9]+-m1\\)"><g clip-path="url\\(#venn[0-9]+-c3\\)">')
  expect_match(venn_svg(c("B", "A", "C"), tal = c(BC = "0.05")), ">0.05</text>")
})

test_that("facit i ugesedlerne passer med værktøjet", {
  # 1.5 Øvelse 5: |A2 ∪ A3 ∪ A5| = 74
  r <- solve_sample_space(1:100, 1, A = "x1 %% 2 == 0 | x1 %% 3 == 0 | x1 %% 5 == 0")
  expect_equal(v(r, 1), 0.74)
  # 1.5 Øvelse 26 for n = 2: 2/36
  r <- solve_sample_space(1:6, 2, A = "(x1 == 1 | x2 == 1) & (x1 == 6 | x2 == 6)")
  expect_equal(v(r, 1), 2 / 36)
})

test_that("facit til ugeseddel 11–14 passer med værktøjet", {
  # 8.6 Øvelse 14 a: 90 %-interval for μ med t(35)
  r <- solve_mean_test("t", xbar = 35.8, s2 = 12.5, n = 36, conf = 0.9)
  expect_match(ans(r, "CI"), "34.8044", fixed = TRUE)
  # Afleveringsopgave 11 b: 90 %-interval for σ
  hub <- c(79.6, 75.3, 66.7, 76.7, 71.7, 66.3, 72.3, 68.5, 66.2, 80.1, 70.1)
  r <- solve_mean_test("var", x = hub, conf = 0.9)
  expect_match(ans(r, "(\\sigma)"), "3.81472", fixed = TRUE)
  # Afleveringsopgave 12: W = -1/3, H0 accepteres
  r <- solve_mean_test("prop", k = 21, n = 225, mu0 = 0.1, alt = "lt", alpha = 0.05)
  expect_equal(v(r, 3), -1 / 3, tolerance = 1e-9)
  # 11.5 Øvelse 13: 1/32 og 3/32
  P <- matrix(c(1/4, 0, 3/4, 1/2, 0, 1/2, 1/2, 1/4, 1/4), 3, byrow = TRUE)
  r <- solve_markov(P, c("1", "2", "3"), c(1/2, 1/4, 1/4),
                    list(list(type = "prob", a = "X0 = 3, X1 = 2, X2 = 1"), list(type = "prob", a = "X0 = 3, X2 = 1")))
  expect_equal(ans(r, "X_{1} = 2"), 1 / 32)
  expect_equal(ans(r, "P(X_{0} = 3,\\ X_{2} = 1)"), 3 / 32)
  # Øvelse A (uge 13): taxa, P(X3 = B | X0 = A) = 13/32
  m <- parse_markov("0 1/2 1/2; 3/4 0 1/4; 3/4 1/4 0", "A, B, C")
  r <- solve_markov(m$P, m$states, parse_markov_start("X0 = A", m$states), list(list(type = "prob", a = "X3 = B | X0 = A")))
  expect_equal(ans(r, "X_{3} = B"), 13 / 32)
  # Øvelse D (uge 14): absorption i 0 fra 1 og 2
  m <- parse_markov("1 0 0 0; 0.6 0 0.4 0; 0 0.6 0 0.4; 0 0 0 1", "0:3")
  r <- solve_markov(m$P, m$states, NULL, list(list(type = "absorb", a = "0", b = "1"), list(type = "absorb", a = "0", b = "2")))
  expect_equal(ans(r, "a_{1 \\to 0}"), 15 / 19)
  expect_equal(ans(r, "a_{2 \\to 0}"), 9 / 19)
})
