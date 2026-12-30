# Simultan PMF: summerne skrevet ud med tal (formel = tal indsat = produkter = facit)

s26 <- function(questions = list()) {
  M <- parse_joint_table("1/18 ? ?; ? ? 1/6", 2, 3)
  solve_joint_pmf(0:1, 0:2, M, px = c(1/2, 1/2), py = c(1/9, 4/9, 4/9), questions = questions)
}
tex_alle <- function(r) paste(vapply(r$steps, function(s) s$tex %||% "", ""), collapse = "\n")

test_that("Sommer 2026 Opg 2: E[Y] = 4/3 med leddene skrevet ud", {
  r <- s26()
  expect_equal(ans(r, "E[Y]"), 4 / 3)
  expect_equal(ans(r, "Cov}(X, Y)"), -1 / 18)
  tx <- tex_alle(r)
  expect_match(tx, "E[Y] &= \\sum y\\,P_Y(y) = 0 \\cdot \\frac{1}{9} + 1 \\cdot \\frac{4}{9} + 2 \\cdot \\frac{4}{9} = 0 + \\frac{4}{9} + \\frac{8}{9} = \\frac{12}{9} = \\frac{4}{3} \\approx 1.33333",
               fixed = TRUE)
  expect_match(tx, "E[Y^2] &= \\sum y^2\\,P_Y(y) = 0^2 \\cdot \\frac{1}{9} + 1^2 \\cdot \\frac{4}{9} + 2^2 \\cdot \\frac{4}{9}", fixed = TRUE)
  expect_match(tx, "E[X] &= \\sum x\\,P_X(x) = 0 \\cdot \\frac{1}{2} + 1 \\cdot \\frac{1}{2} = 0 + \\frac{1}{2} = \\frac{1}{2} = 0.5", fixed = TRUE)
  # Variansen står som før
  expect_match(tx, "\\operatorname{Var}(Y) &= E[Y^2] - (E[Y])^2 = 2.22222 - 1.33333^2 = 0.444444", fixed = TRUE)
  # E[XY]: kun celler, der ikke giver 0
  expect_match(tx, "E[XY] = 1 \\cdot 1 \\cdot \\frac{5}{18} + 1 \\cdot 2 \\cdot \\frac{1}{6} = \\frac{5}{18} + \\frac{6}{18} = \\frac{11}{18} \\approx 0.611111",
               fixed = TRUE)
})

test_that("Sommer 2026 Opg 2: E[(1 - 2Y)^2] = 41/9 med marginalen P_Y", {
  r <- s26(list(q5("expect", "(1 - 2*y)^2")))
  tx <- tex_alle(r)
  expect_match(paste(vapply(r$steps, function(s) s$text %||% "", ""), collapse = "\n"), "only depends on \\(y\\)", fixed = TRUE)
  expect_match(tx, "\\sum_y g(y)\\,P_Y(y)", fixed = TRUE)
  expect_match(tx, "= \\frac{1}{9} + \\frac{4}{9} + \\frac{36}{9} = \\frac{41}{9} \\approx 4.55556", fixed = TRUE)
  vals <- vapply(r$answers, function(a) if (is.numeric(a$value)) a$value else NA_real_, 0)
  expect_true(any(abs(vals - 41 / 9) < 1e-12, na.rm = TRUE))
})

test_that("g af både x og y: én term pr. celle, led med 0 udelades", {
  r <- s26(list(q5("expect", "x + y")))
  tx <- tex_alle(r)
  # Cellen (0, 0) giver 0 og udelades; 5 celler er tilbage
  expect_match(tx, "\\sum_{x}\\sum_{y}", fixed = TRUE)
  expect_false(grepl("(0 + 0) \\cdot", tx, fixed = TRUE))
  expect_match(tx, "= \\frac{33}{18} = \\frac{11}{6} \\approx 1.83333", fixed = TRUE)
})

test_that("decimaltal i tabellen giver decimaltal i summen", {
  M <- matrix(c(0.1, 0.2, 0.3, 0.4), 2, byrow = TRUE)
  r <- solve_joint_pmf(0:1, 0:1, M)
  expect_match(tex_alle(r), "E[X] &= \\sum x\\,P_X(x) = 0 \\cdot 0.3 + 1 \\cdot 0.7 = 0 + 0.7 = 0.7", fixed = TRUE)
})

test_that("mere end 12 led: de første 3, prikker og det sidste", {
  xv <- 1:14
  M <- matrix(1 / 14, 14, 1)
  r <- solve_joint_pmf(xv, 0, M)
  tx <- tex_alle(r)
  expect_match(tx, "E[X] &= \\sum x\\,P_X(x) = 1 \\cdot \\frac{1}{14} + 2 \\cdot \\frac{1}{14} + 3 \\cdot \\frac{1}{14} + \\dots + 14 \\cdot \\frac{1}{14}", fixed = TRUE)
})

test_that("givne marginaler: vist først, og trin 3 og 4 er kontroller", {
  tekst <- vapply(s26()$steps, function(s) s$text %||% "", "")
  i_giv <- which(tekst == "Given marginals (from the problem):")
  i_fyld <- grep("^Fill in the missing cells", tekst)
  expect_length(i_giv, 1)
  expect_true(i_giv < i_fyld)
  expect_identical(s26()$steps[[i_giv]]$tex,
                   "\\begin{aligned} P_X(0) = \\frac{1}{2},\\quad P_X(1) = \\frac{1}{2} \\\\ P_Y(0) = \\frac{1}{9},\\quad P_Y(1) = \\frac{4}{9},\\quad P_Y(2) = \\frac{4}{9} \\end{aligned}")
  expect_true("Check: the rows sum to the given marginals:" %in% tekst)
  expect_true("Check: the columns sum to the given marginals:" %in% tekst)
  # Hele tabellen givet: trinnene er som før
  t2 <- vapply(solve_joint_pmf(0:1, 0:1, matrix(c(0.1, 0.2, 0.3, 0.4), 2, byrow = TRUE))$steps, function(s) s$text %||% "", "")
  expect_false(any(grepl("Given marginals|Check: the", t2)))
  expect_true(any(startsWith(t2, "The marginal of \\(X\\)")))
})
