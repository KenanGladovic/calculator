# Multiple choice: udsagn om hændelser, hvor kun nogle sandsynligheder er kendt (Sommer 2025, Opg 4)

MCE_SCEN <- "events: A, B, C\nP(A) = 0.6\nP(B) = 0.2\nP(A and B) = 0.05\nP(C) = 0.25"
MCE_CLAIMS <- paste(
  "1: A != empty", "2: P(A - B) == 0.4", "3: P(A or B) <= 0.75", "4: P(A and B and C) <= 0.05",
  "5: P(A or B or C) > 0.75", "6: not (C subset B)", "7: disjoint(A, B)", "8: independent(A, B)",
  "9: if P(C - A) == 0 then C subset A",
  "10: if all outcomes positive and P((A or B) and C) == 0 then partition(A or B, C)", sep = "\n")

mce_verdicts <- function(r) setNames(vapply(r$mc, `[[`, "", "verdict"), vapply(r$mc, `[[`, "", "nr"))
mce_true <- function(r) names(which(mce_verdicts(r) == "sand"))

test_that("Sommer 2025 Opg 4: exactly (1), (3), (4), (6), (10) are necessarily true", {
  r <- solve_mc(MCE_SCEN, MCE_CLAIMS)
  expect_equal(mce_true(r), c("1", "3", "4", "6", "10"))
  expect_match(r$answers[[1]]$value, "(1), (3), (4), (6), (10)", fixed = TRUE)
  v <- mce_verdicts(r)
  expect_equal(unname(v[c("2", "7")]), c("falsk", "falsk"))
  expect_equal(unname(v["5"]), "ikke_noedv")
  expect_equal(unname(v["9"]), "ikke_noedv")
})

test_that("The intervals are exact", {
  rng <- function(expr, scen = MCE_SCEN) mc_events_range(scen, expr)
  expect_equal(rng("P(A - B)"), c(0.55, 0.55), tolerance = 1e-9)
  expect_equal(rng("P(A or B)"), c(0.75, 0.75), tolerance = 1e-9)
  expect_equal(rng("P(A and B and C)"), c(0, 0.05), tolerance = 1e-9)
  expect_equal(rng("P(A or B or C)"), c(0.75, 1), tolerance = 1e-9)
  expect_equal(rng("P(C - B)"), c(0.05, 0.25), tolerance = 1e-9)
  expect_equal(rng("P(A ∩ B)", "events: A, B\nP(A) = 0.6\nP(B) = 0.7"), c(0.3, 0.6), tolerance = 1e-9)
})

test_that("The reasons show the interval, and a false statement gets a counterexample", {
  r <- solve_mc(MCE_SCEN, MCE_CLAIMS)
  why <- setNames(vapply(r$mc, `[[`, "", "why"), vapply(r$mc, `[[`, "", "nr"))
  expect_match(why[["5"]], "from 0.75 to 1", fixed = TRUE)
  expect_match(why[["5"]], "not certain", fixed = TRUE)
  expect_match(why[["5"]], "Counterexample", fixed = TRUE)
  expect_match(why[["9"]], "probability 0", fixed = TRUE)
  expect_false(is.null(r$extra[[1]]$df))
  expect_true(all(c("Atom", "Min", "Max") %in% names(r$extra[[1]]$df)))
})

test_that("All outcomes positive decides (9) and (10)", {
  r <- solve_mc(paste0(MCE_SCEN, "\nall outcomes positive"), "9: if P(C - A) == 0 then C subset A")
  expect_equal(mce_true(r), "9")
  r <- solve_mc(MCE_SCEN, "10: if P((A or B) and C) == 0 then partition(A or B, C)")
  expect_equal(unname(mce_verdicts(r)), "ikke_noedv")
})

test_that("Only P(A) and P(B) known: disjoint is false", {
  r <- solve_mc("events: A, B\nP(A) = 0.6\nP(B) = 0.7", "1: disjoint(A, B)\n2: P(A ∩ B) >= 0.3\n3: A ∩ B ≠ ∅")
  expect_equal(unname(mce_verdicts(r)), c("falsk", "sand", "sand"))
})

test_that(">= and > differ at the boundary", {
  r <- solve_mc(MCE_SCEN, "1: P(A or B or C) >= 0.75\n2: P(A or B or C) > 0.75")
  expect_equal(unname(mce_verdicts(r)), c("sand", "ikke_noedv"))
})

test_that("Independence in the scenario, conditional probabilities and other notation", {
  r <- solve_mc("events: A, B\nP(A) = 0.5\nP(B) = 0.4\nindependent: A, B",
                "1: P(A ∪ B) == 0.7\n2: P(A | B) == 0.5\n3: P(A^c ∩ B) == 0.2\n4: P(not A) = 0.5\n5: P(union(A, B)) <= 0.7")
  expect_equal(unname(mce_verdicts(r)), rep("sand", 5))
  r <- solve_mc("events: A, B\nP(A) = 0.5\nP(B) = 0.4", "1: independent(A, B)\n2: P(A \\ B) <= 0.5\n3: A ⊂ B")
  expect_equal(unname(mce_verdicts(r)), c("ikke_noedv", "sand", "falsk"))
  r <- solve_mc("events: A, B\nP(A) = 0.5\nP(B) = 0.4\ndisjoint(A, B)", "1: P(A or B) == 0.9\n2: A ∩ B == ∅\n3: P(A) - P(B) == 0.1")
  expect_equal(unname(mce_verdicts(r)), rep("sand", 3))
})

test_that("An impossible scenario gives an error, and an impossible condition is vacuously true", {
  expect_error(solve_mc("events: A, B\nP(A) = 0.2\nP(A and B) = 0.3", "1: A != empty"), "impossible")
  r <- solve_mc(MCE_SCEN, "1: if P(C) == 0.5 then A == empty")
  expect_equal(unname(mce_verdicts(r)), "sand")
  expect_match(r$mc[[1]]$why, "vacuously", fixed = TRUE)
})

test_that("Only whitelisted syntax: unknown functions and names are rejected", {
  r <- solve_mc("events: A, B\nP(A) = 0.5", "1: system('ls')\n2: P(D) == 0")
  expect_equal(unname(mce_verdicts(r)), c("fejl", "fejl"))
  expect_error(solve_mc("events: A, B\nfile.remove('x')", "1: A != empty"), "file.remove")
})
