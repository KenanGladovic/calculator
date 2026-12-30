# Joint PDF: boksen "Write this on paper" med hele udregningen som én kæde (30.12.2026)

paper_of <- function(r) {
  i <- which(vapply(r$steps, function(s) !is.null(s$paper), TRUE))
  expect_gte(length(i), 1)
  r$steps[[i[1]]]$paper
}
lines_tex <- function(p) vapply(p$lines, `[[`, "", "tex")

test_that("f = y på 0<=x<=2, 0<=y<=1: P(X^2 <= Y) = 0.4 som én kæde", {
  r <- solve_joint_pdf("y", "0 <= x <= 2, 0 <= y <= 1", list(list(type = "prob", a = "x^2 <= y")))
  expect_equal(ans(r, "P(X^{2} \\le Y)"), 0.4)
  p <- paper_of(r)
  expect_match(p$intro, "\\(y\\) runs from \\(x^{2}\\) to \\(1\\)", fixed = TRUE)
  expect_match(p$intro, "\\(x^{2} \\le 1\\) requires \\(x \\le 1\\)", fixed = TRUE)
  tx <- lines_tex(p)
  expect_identical(tx[1], "P(X^{2} \\le Y) = \\int_{0}^{1} \\int_{x^{2}}^{1} y \\,dy\\,dx")
  expect_match(tx[2], "\\int_{0}^{1} \\Big[ \\frac{1}{2} y^{2} \\Big]_{y = x^{2}}^{y = 1} \\,dx", fixed = TRUE)
  expect_match(tx[3], "\\int_{0}^{1} \\left(\\frac{1}{2} - \\frac{1}{2} x^{4}\\right) \\,dx", fixed = TRUE)
  expect_match(tx[4], "\\Big[ \\frac{1}{2} x - \\frac{1}{10} x^{5} \\Big]_{0}^{1}", fixed = TRUE)
  expect_true(endsWith(tx[5], "= \\frac{1}{2} - \\frac{1}{10}"))
  expect_true(endsWith(tx[6], "= 0.4 \\quad \\left(= \\frac{2}{5}\\right)"))
  # Linjerne flugter: alle efter den første starter med en usynlig venstreside
  expect_true(all(startsWith(tx[-1], "\\phantom{P(X^{2} \\le Y)} = ")))
  # Reglerne står ikke i kæden, men under "Why?"
  expect_false(any(grepl("\\int k", tx, fixed = TRUE) | grepl("n+1", tx, fixed = TRUE)))
  whys <- vapply(p$lines, function(l) l$why %||% "", "")
  expect_match(whys[2], "\\int y^n\\,dy = \\frac{y^{n+1}}{n+1}", fixed = TRUE)
  expect_match(whys[4], "\\int k\\,dx = kx", fixed = TRUE)
  # De detaljerede trin er der stadig
  expect_true(any(startsWith(vapply(r$steps, function(s) s$text %||% "", ""), "Inner integral")))
})

test_that("f = 6y på 0<=y<=x<=1: P(2X^2 <= Y) = 0.05", {
  r <- solve_joint_pdf("6*y", "0 <= y <= x <= 1", list(list(type = "prob", a = "2*x^2 <= y")))
  expect_equal(ans(r, "P(2X^{2} \\le Y)"), 0.05)
  tx <- lines_tex(paper_of(r))
  expect_true(endsWith(tx[length(tx) - 1], "= \\frac{1}{8} - \\frac{3}{40}"))
  expect_true(endsWith(tx[length(tx)], "= 0.05 \\quad \\left(= \\frac{1}{20}\\right)"))
})

test_that("E[g] har også boksen, og resultaterne er uændrede", {
  r <- solve_joint_pdf("6*y", "0 <= y <= x <= 1", list(list(type = "expect", a = "x*y")))
  tx <- lines_tex(paper_of(r))
  expect_true(startsWith(tx[1], "E[X \\cdot Y] = \\int"))
  expect_equal(ans(r, "E[X \\cdot Y]"), integrate(function(x) sapply(x, function(x) integrate(function(y) x * y * 6 * y, 0, x)$value), 0, 1)$value)
})
