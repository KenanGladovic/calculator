# Multiple choice: udsagn om Markovkæder. A: konkret kæde (eksakt). B: alle endelige kæder (modeksempeljagt)

MKT_S24 <- "markov:\n0 1 0 0 0 0\n0 0 0.3 0 0.7 0\n0.5 0 0 0.5 0 0\n0 0 0 0.1 0.9 0\n0 0 0 0.6 0.4 0\n0.15 0 0 0 0.8 0.05\nstart: X0 = 3"
MKT_C24 <- "1: irreducible\n2: classes == 2\n3: period(3) == 1\n4: recurrent(4)\n5: absorbing(5)\n6: P(X1 = 5 | X0 = 4) == 0.9\n7: P(X10 <= 4 | X9 = 3) == 0.5\n8: independent(X1, X3 | X2 = 3)\n9: P(X0 = 3, X1 = 4, X2 = 4) == 0.05\n10: stationary(0, 0, 0, 0.4, 0.6, 0)"
MKT_ANY <- "markov: any finite chain"
MKT_C25 <- "1: same(Xn, X0)\n2: independent(X10, X3 | X8 = 1)\n3: if has_absorbing then always_absorbed\n4: if r <= 2 then periodic or has_absorbing\n5: if aperiodic(i) and i -> j then aperiodic(j)\n6: if selfloop(i) then mean_return(i) == 1\n7: aperiodic(i) for some i\n8: if i -> j then steps(i, j) < r\n9: if has_selfloop then aperiodic\n10: if unique_stationary then has_limiting"
MKT_C26 <- "1: sample(X0, ..., Xn)\n2: stays_in_class(i)\n3: if irreducible then all_recurrent\n4: if all_recurrent then irreducible\n5: if absorbing(i) then mean_return(i) == 1\n6: has_transient\n7: n_stationary <= 1\n8: if irreducible and has_selfloop then aperiodic\n9: if has_limiting then irreducible\n10: if period(i) == 3 and X0 = i then P(X3 = i) == 1"

mkt_v <- function(r) setNames(vapply(r$mc, `[[`, "", "verdict"), vapply(r$mc, `[[`, "", "nr"))
mkt_true <- function(r) names(which(mkt_v(r) == "sand"))

test_that("Sommer 2024 Opg 8 (a given chain): (4), (6), (8), (9), (10)", {
  r <- solve_mc(MKT_S24, MKT_C24)
  expect_equal(mkt_true(r), c("4", "6", "8", "9", "10"))
  expect_equal(unname(mkt_v(r)[c("1", "2", "3", "5", "7")]), rep("falsk", 5))
  expect_match(r$mc[[8]]$why, "Markov property", fixed = TRUE)
  expect_match(r$answers[[1]]$value, "(4), (6), (8), (9), (10)", fixed = TRUE)
  expect_true(is.function(r$plot))
})

test_that("Sommer 2025 Opg 10 (all chains): (2), (8)", {
  r <- solve_mc(MKT_ANY, MKT_C25)
  expect_equal(mkt_true(r), c("2", "8"))
  expect_true(all(mkt_v(r)[-c(2, 8)] == "falsk"))
  expect_match(r$mc[[8]]$why, "Theorem", fixed = TRUE)
  # Diagrammerne af modeksemplerne: én gang pr. kæde
  expect_true(is.function(r$plot))
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  expect_error(r$plot(), NA)
})

test_that("Vinter 2025/26 Opg 9 (all chains): (3), (5), (8)", {
  r <- solve_mc(MKT_ANY, MKT_C26)
  expect_equal(mkt_true(r), c("3", "5", "8"))
  expect_true(all(mkt_v(r)[-c(3, 5, 8)] == "falsk"))
  expect_match(r$mc[[3]]$why, "Sætning F", fixed = TRUE)
})

# Modeksemplerne tjekkes uafhængigt af motoren: med markov_structure, markov_stationary og mat_pow direkte
test_that("Every counterexample shown is checked independently", {
  per <- function(P) { p <- markov_structure(P)$period; p[is.na(p)] <- Inf; p }
  chk <- list(
    "25.1" = function(P, e, s) any(abs(as.numeric(s %*% P) - s) > 1e-9),
    "25.3" = function(P, e, s) { st <- markov_structure(P); any(diag(P) == 1) && any(vapply(which(st$closed), function(k) sum(st$cls == k) > 1, TRUE)) },
    "25.4" = function(P, e, s) nrow(P) <= 2 && all(per(P) == 1) && !any(diag(P) == 1),
    "25.5" = function(P, e, s) { p <- per(P); p[e$i] == 1 && markov_structure(P)$reach[e$i, e$j] && p[e$j] != 1 },
    "25.6" = function(P, e, s) { st <- markov_structure(P); m <- st$cls == st$cls[e$i]; P[e$i, e$i] > 0 && (!st$recurrent[e$i] || 1 / markov_stationary(P, m)[e$i] != 1) },
    "25.7" = function(P, e, s) all(per(P) != 1),
    "25.9" = function(P, e, s) any(diag(P) > 0) && any(per(P) != 1),
    "25.10" = function(P, e, s) { st <- markov_structure(P); sum(st$closed) == 1 && any(per(P)[st$recurrent] != 1) },
    "26.1" = function(P, e, s) any(vapply(which(s > 0), function(k) any(abs(P[k, ] - s) > 1e-9), TRUE)),
    "26.2" = function(P, e, s) !markov_structure(P)$recurrent[e$i],
    "26.4" = function(P, e, s) { st <- markov_structure(P); all(st$recurrent) && st$n_cls > 1 },
    "26.6" = function(P, e, s) all(markov_structure(P)$recurrent),
    "26.7" = function(P, e, s) sum(markov_structure(P)$closed) > 1,
    "26.9" = function(P, e, s) { st <- markov_structure(P); sum(st$closed) == 1 && st$n_cls > 1 },
    "26.10" = function(P, e, s) per(P)[e$i] == 3 && mat_pow(P, 3)[e$i, e$i] < 1 - 1e-9)
  for (set in list(list("25", MKT_C25), list("26", MKT_C26))) {
    r <- solve_mc(MKT_ANY, set[[2]])
    for (m in r$mc) if (m$verdict == "falsk") {
      key <- paste(set[[1]], m$nr, sep = ".")
      expect_false(is.null(chk[[key]]), info = key)
      cx <- m$cex
      expect_true(chk[[key]](cx$ch$P, cx$env, as.numeric(cx$start)), info = key)
      expect_match(m$why, "Counterexample", fixed = TRUE)
    }
  }
})

test_that("Every rule holds for all structures with r <= 3 and gives Certainly true (theorem)", {
  rules <- c("if irreducible then all_recurrent", "if irreducible then unique_stationary", "if irreducible then n_stationary <= 1",
             "if irreducible and has_selfloop then aperiodic", "if irreducible and aperiodic then has_limiting",
             "if has_limiting then unique_stationary", "if i <-> j then period(i) == period(j)", "if recurrent(i) then stays_in_class(i)",
             "if absorbing(i) then mean_return(i) == 1", "if i -> j then steps(i, j) < r", "has_stationary", "recurrent(i) for some i",
             "independent(X1, X5 | X3 = i)")
  r <- solve_mc(MKT_ANY, paste(rules, collapse = "\n"))
  expect_equal(unname(mkt_v(r)), rep("sand", length(rules)))
  for (m in r$mc) expect_match(m$why, "Theorem", fixed = TRUE)
  # Reglens forudsætning i scenariet tæller også
  r <- solve_mc(paste(MKT_ANY, "irreducible", sep = "\n"), "1: all_recurrent")
  expect_equal(unname(mkt_v(r)), "sand")
})

test_that("Wrong implications are never true, and a true statement without a rule is not a proof", {
  r <- solve_mc(MKT_ANY, "1: if has_limiting then irreducible\n2: if has_selfloop then aperiodic\n3: if absorbing(i) then recurrent(i)")
  expect_equal(unname(mkt_v(r)), c("falsk", "falsk", "ingen_modeks"))
  expect_match(r$mc[[3]]$why, "This is not a proof", fixed = TRUE)
  expect_true(any(grepl("No counterexample found", vapply(r$answers, `[[`, "", "label"), fixed = TRUE)))
  expect_false(grepl("(3)", r$answers[[1]]$value, fixed = TRUE))
  # Forudsætningen er aldrig opfyldt i de afprøvede kæder
  r <- solve_mc(MKT_ANY, "1: if r >= 5 then irreducible")
  expect_equal(unname(mkt_v(r)), "ingen_modeks")
  expect_match(r$mc[[1]]$why, "never held", fixed = TRUE)
})

test_that("Arrows, state names, Danish words and the start", {
  r <- solve_mc("markov:\n1 -> 2: 0.4\n1 -> 1: 0.6\n2 -> 1: 1", "1: irreducible\n2: aperiodic\n3: has_limiting\n4: mean_return(2) == 3.5\n5: irreducibel and aperiodisk")
  expect_equal(unname(mkt_v(r)), rep("sand", 5))
  r <- solve_mc("markov:\n0.5 0.5\n1 0\nstates: 0, 1", "1: P(X1 = 0 | X0 = 1) == 1\n2: selfloop(0)\n3: P(X2 = 1) == 0.25")
  expect_equal(unname(mkt_v(r)), c("sand", "sand", "ikke"))
  expect_match(r$mc[[3]]$why, "start", fixed = TRUE)
  r <- solve_mc("markov:\n0.5 0.5\n1 0\nstates: 0, 1\nstart: X0 = 0", "1: P(X2 = 1) == 0.25\n2: same(X1, X0)\n3: independent(X0, X2)")
  expect_equal(unname(mkt_v(r)), c("sand", "falsk", "sand"))
})

test_that("Clear errors: row sums, unknown states and words, and code is never run", {
  expect_error(solve_mc("markov:\n0.5 0.4\n1 0", "1: irreducible"), "sums to 0.9")
  r <- solve_mc("markov:\n0.5 0.5\n1 0", "1: recurrent(9)\n2: system(\"ls\")\n3: irreducable\n4: absorbing(1)")
  expect_equal(unname(mkt_v(r)), c("fejl", "fejl", "fejl", "falsk"))
  expect_match(r$mc[[1]]$why, "not a state", fixed = TRUE)
  expect_match(r$mc[[2]]$why, "system() is not allowed", fixed = TRUE)
  expect_match(r$mc[[3]]$why, "Did you mean irreducible?", fixed = TRUE)
  r <- solve_mc(MKT_ANY, "1: recurrent(1)")
  expect_match(r$mc[[1]]$why, "i and j", fixed = TRUE)
})

test_that("Scenarios without markov: work as before", {
  expect_false(mc_is_markov("X ~ N(0, 1)"))
  expect_false(mc_is_markov("events: A, B"))
})

test_that("Read as: the matrix with row sums, the start and each claim in words", {
  v <- mc_view_scenario("markov:\n0.5 0.5\n1 0.2")
  expect_equal(v[[1]]$table[["sum"]], c("1", "1.2 ≠ 1"))
  expect_false(v[[1]]$diagram)
  expect_match(v[[2]]$error, "sums to 1.2", fixed = TRUE)
  expect_match(v[[3]]$note, "start: X0 = 3", fixed = TRUE)
  v <- mc_view_scenario(MKT_S24)
  expect_true(v[[1]]$diagram)
  expect_equal(v[[2]]$tex, "X_{0} = 3")
  v <- mc_view_scenario("markov: any finite chain\nirreducible\nr <= 2")
  expect_equal(v[[2]]$note, "Assumption: the chain is irreducible")
  cl <- mc_view_claims("1: recurrent(9)\n2: if i -> j then steps(i, j) < r\n3: rekurrent(4)", MKT_S24)
  expect_match(cl[[1]]$error, "'9' is not a state", fixed = TRUE)
  expect_match(cl[[3]]$note, "4 is recurrent", fixed = TRUE)
  cl <- mc_view_claims("1: if i -> j then steps(i, j) < r", MKT_ANY)
  expect_match(cl[[1]]$note, "(for all states i, j)", fixed = TRUE)
  expect_match(mc_view_scenario("markov:\n0.5 0.5\n1 0\nX ~ N(0, 1)")[[1]]$error, "Remove the line 'X ~ N(0, 1)'", fixed = TRUE)
})
