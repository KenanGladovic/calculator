# Siden Ugesedler: data og hjælpere (selve udfyldningen afprøves med tools/tjek_ugesedler.mjs)

test_that("alle ti ugesedler har opgaver, og eksamensopgaverne findes på siden Eksamenssæt", {
  expect_length(UGESEDDEL_VEJLEDNING, 10)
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
  for (u in UGESEDDEL_VEJLEDNING) for (o in u$opgaver) for (d in o$dele) {
    expect_true(d$side %in% ids, info = paste(o$kilde, d$side))
    for (q in d$spm) expect_false(is.null(EX_QUESTIONS(d$side)[[q$type]]), info = paste(o$kilde, q$type))
  }
})

test_that("opgavelisten er grupperet i Del 1, Del 2 og afleveringsopgaven", {
  ch <- ug_choices(1)
  expect_equal(names(ch), c("Del 1", "Del 2", "Afleveringsopgave"))
  expect_match(names(ch[["Afleveringsopgave"]]), "1.5 Øvelse 14")
  expect_match(ug_label(UGESEDDEL_VEJLEDNING[[1]]$opgaver[[2]]), "i hånden$")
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
