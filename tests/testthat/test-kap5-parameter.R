# Joint PMF (table): x i søjlerne, celler med en parameter s, Cov = 0 og genkendte marginaler (31.12.2026)

lbl_ans <- function(r, label) {
  i <- which(vapply(r$answers, function(a) a$label, "") == label)
  expect_length(i, 1)
  r$answers[[i]]$value
}
all_text <- function(r) paste(vapply(r$steps, function(s) paste(s$text %||% "", s$tex %||% ""), ""), collapse = "\n")
v2526 <- function(questions = list(), value = "", range = "0 < s < 0.48") {
  cells <- t(parse_joint_cells("0.48-s 0.06\ns 0.1\n0.27 0.09", 3, 2))
  solve_joint_pmf_param(0:1, 0:2, cells, range = range, value = value, questions = questions)
}

test_that("parse_joint_cells: x i søjlerne giver den transponerede tabel, og udtryk med mellemrum samles", {
  cells <- t(parse_joint_cells("0.48 - s 0.06\ns 0.1\n0.27 0.09", 3, 2))
  expect_identical(dim(cells), c(2L, 3L))
  expect_identical(cells[1, ], c("0.48 - s", "s", "0.27"))
  expect_identical(cells[2, ], c("0.06", "0.1", "0.09"))
  # Rene tal: som før
  expect_equal(parse_joint_table("0.1 0.2\n0.3 0.4", 2, 2), matrix(c(0.1, 0.2, 0.3, 0.4), 2, byrow = TRUE))
  expect_equal(t(parse_joint_table("0.1 0.2\n0.3 0.4", 2, 2, rows = "y")), matrix(c(0.1, 0.3, 0.2, 0.4), 2, byrow = TRUE))
  expect_error(parse_joint_table("0.1 0.2", 2, 2, rows = "y"), "values of y")
})

test_that("Vinter 2025/26 Opg 2: P(X = 0) = 0.75 og P(X = 0 eller Y >= 2) = 0.84 for alle s", {
  r <- v2526(list(q5("prob", "x == 0"), q5("prob", "x == 0 | y >= 2")))
  expect_equal(ans(r, "P(X = 0)"), 0.75)
  expect_equal(ans(r, "P(X = 0 \\;\\text{or}\\; Y \\ge 2)"), 0.84)
  tx <- all_text(r)
  expect_match(tx, "does not depend on \\(s\\)", fixed = TRUE)
  expect_match(tx, "sum to 1 for all \\(s\\)", fixed = TRUE)
  # "|" som eller: P(A) + P(B) − P(A og B)
  expect_match(tx, "P(A \\cup B) = P(A) + P(B) - P(A \\cap B)", fixed = TRUE)
  expect_match(tx, "0.75 + 0.36 - 0.27 = 0.84", fixed = TRUE)
  # E[Y] afhænger af s
  expect_match(ans(r, "E[Y]"), "s", fixed = TRUE)
  expect_equal(ans(r, "E[X]"), 0.25)
})

test_that("X ~ Bernoulli(0.25) for alle s, og Y ~ Binomial(2, 0.6) for s = 0.38", {
  r <- v2526(value = "0.38")
  expect_identical(lbl_ans(r, "X"), "\\text{Bernoulli}(0.25)")
  expect_identical(lbl_ans(r, "Y \\ (s = 0.38)"), "\\text{Binomial}(2, 0.6)")
  tx <- all_text(r)
  expect_match(tx, "P_Y(1) &= 0.48 = \\binom{2}{1} 0.6^{1} \\cdot 0.4^{1} = 0.48", fixed = TRUE)
  # Uden værdi af s genkendes Y ikke (marginalen afhænger af s)
  r0 <- v2526()
  expect_false(any(vapply(r0$answers, function(a) startsWith(a$label, "Y"), TRUE)))
  expect_match(all_text(r0), "depends on \\(s\\)", fixed = TRUE)
})

test_that("Find s med Cov(X, Y) = 0: s = 0.3 i intervallet, og Cov = 0, når den sættes ind", {
  r <- v2526(list(q5("cov0", "")))
  s0 <- lbl_ans(r, "s \\text{ with } \\operatorname{Cov}(X, Y) = 0")
  expect_equal(s0, 0.3)
  tx <- all_text(r)
  expect_match(tx, "E[XY]", fixed = TRUE)
  expect_match(tx, "= 0", fixed = TRUE)
  expect_match(tx, "independent", fixed = TRUE)
  # Sæt s ind i tabellen: Cov = 0 med de rene tal
  M <- matrix(c(0.48 - s0, s0, 0.27, 0.06, 0.1, 0.09), 2, byrow = TRUE)
  rn <- solve_joint_pmf(0:1, 0:2, M)
  expect_equal(ans(rn, "\\operatorname{Cov}(X, Y)"), 0, tolerance = 1e-12)
  # En løsning uden for intervallet forkastes
  r2 <- v2526(list(q5("cov0", "")), range = "0.31 < s < 0.48")
  expect_match(all_text(r2), "no solution", fixed = TRUE)
})

test_that("Fejl: summen er ikke 1 for alle s, og en negativ celle i intervallet", {
  cells <- matrix(c("0.5 - s", "0.2", "s", "0.4"), 2, byrow = TRUE)
  expect_error(solve_joint_pmf_param(0:1, 0:1, cells), "not 1 for all")
  expect_error(v2526(range = "0 < s < 0.6"), "negative")
  expect_error(solve_joint_pmf_param(0:1, 0:1, matrix(c("s", "t", "0.5", "0.5 - s - t"), 2)), "one parameter")
})

test_that("Rene tal: marginalerne genkendes også (2.1.2027), sidst i svarene", {
  M <- matrix(c(0.1, 0.38, 0.27, 0.06, 0.1, 0.09), 2, byrow = TRUE)
  r <- solve_joint_pmf(0:1, 0:2, M)
  expect_length(r$answers, 8)
  expect_identical(lbl_ans(r, "X"), "\\text{Bernoulli}(0.25)")
  expect_identical(lbl_ans(r, "Y"), "\\text{Binomial}(2, 0.6)")
  expect_error(solve_joint_pmf(0:1, 0:2, M, questions = list(q5("cov0", ""))), "letter")
})
