# Kapitel 1 og 2: hændelser, Bayes, udfaldsrum og kombinatorik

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

test_that("blandingsfordeling og Bayes med fordelinger (23/24)", {
  # Krone -> Uniform(0, 5), plat -> Uniform(0, 10). P(krone | 4 <= X <= 7) = 0.1 / 0.25 = 0.4
  r <- solve_mixture(c("Krone", "Plat"), c(0.5, 0.5), c("uniform", "uniform"),
                     list(list(a = 0, b = 5), list(a = 0, b = 10)), 4, 7)
  expect_equal(v(r, 1), 0.25)
  expect_equal(v(r, 2), 0.4)
  expect_equal(ans(r, "E[X]"), 3.75)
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
