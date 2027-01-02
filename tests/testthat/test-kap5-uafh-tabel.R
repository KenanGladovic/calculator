# Uafhængighed på Joint PMF (table): tabel med alle celler, ✓/✗ og første modstrid (30.12.2026)

uafh_trin <- function(r) {
  i <- which(vapply(r$steps, function(s) !is.null(s$table), TRUE))
  expect_length(i, 1)
  i
}

test_that("S26 opgave 2: ✓ i (0,0) og (1,0), ✗ i resten, og den første modstrid", {
  M <- matrix(c(1/18, NA, NA, NA, NA, 1/6), 2, byrow = TRUE)
  r <- solve_joint_pmf(0:1, 0:2, M, px = c(1/2, 1/2), py = c(1/9, 4/9, 4/9))
  i <- uafh_trin(r)
  s <- r$steps[[i]]
  expect_match(s$text, "If \\(X\\) and \\(Y\\) were independent, then \\(p_{X,Y}(x, y) = P_X(x) P_Y(y)\\) would hold for all \\(x, y\\)", fixed = TRUE)
  tab <- s$table
  expect_equal(nrow(tab), 6)
  expect_identical(tab[[1]], c("(0, 0)", "(0, 1)", "(0, 2)", "(1, 0)", "(1, 1)", "(1, 2)"))
  expect_identical(tab[[4]], c("✓", "✗", "✗", "✓", "✗", "✗"))
  expect_identical(tab[[2]][2], "1/6")
  expect_identical(tab[[3]][2], "2/9")
  expect_false(isTRUE(s$fold))
  expect_identical(r$steps[[i + 1]]$tex,
    "p_{X,Y}(0, 1) = \\frac{1}{6} \\approx 0.167 \\ne 0.222 \\approx \\frac{2}{9} = \\frac{1}{2} \\cdot \\frac{4}{9} = P_X(0) P_Y(1)")
  expect_match(r$steps[[i + 2]]$text, "Hence \\(X\\) and \\(Y\\) are not independent", fixed = TRUE)
  expect_identical(ans(r, "X \\text{ and } Y \\text{ independent}"), "\\text{no}")
})

test_that("P_X = (1/2, 1/2), P_Y = (1/4, 3/4), celler = produkterne: uafhængige", {
  M <- outer(c(1/2, 1/2), c(1/4, 3/4))
  r <- solve_joint_pmf(0:1, 0:1, M)
  i <- uafh_trin(r)
  expect_true(all(r$steps[[i]]$table[[4]] == "✓"))
  expect_identical(r$steps[[i + 1]]$text, "All cells agree. Hence \\(X\\) and \\(Y\\) are independent.")
  expect_identical(ans(r, "X \\text{ and } Y \\text{ independent}"), "\\text{yes}")
  # Tolerance: en afvigelse på 1e-12 tæller ikke
  r2 <- solve_joint_pmf(0:1, 0:1, M + c(1e-12, -1e-12, 0, 0))
  expect_identical(ans(r2, "X \\text{ and } Y \\text{ independent}"), "\\text{yes}")
})

test_that("over 12 celler: tabellen er sammenklappelig", {
  M <- matrix(1 / 16, 4, 4)
  r <- solve_joint_pmf(1:4, 1:4, M)
  s <- r$steps[[uafh_trin(r)]]
  expect_equal(nrow(s$table), 16)
  expect_true(isTRUE(s$fold))
})

test_that("andre trin har ingen tabel- eller fold-felter", {
  r <- solve_joint_pmf(0:1, 0:1, matrix(c(0.1, 0.2, 0.3, 0.4), 2, byrow = TRUE))
  # Den foldede gruppe med standardfordelingerne (2.1.2027) tælles ikke med
  n <- vapply(Filter(function(s) is.null(s$sub), r$steps), function(s) paste(names(s), collapse = ","), "")
  expect_true(all(n %in% c("text,tex", "text,tex,table", "text,tex,table,fold")))
  expect_equal(sum(n != "text,tex"), 1)
})
