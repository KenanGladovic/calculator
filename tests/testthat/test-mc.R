# Værktøjer: multiple choice-tjek. Testcases fra docs/PLAN_multiple_choice.md, afsnit 8

# Dommene som en navngiven vektor: nr -> "sand", "falsk", "tvivl", "sand_alle" eller "ikke"
verdicts <- function(scen, claims, ...) {
  r <- solve_mc(scen, claims, ...)
  setNames(vapply(r$mc, `[[`, "", "verdict"), vapply(r$mc, `[[`, "", "nr"))
}

# Svaret i eksamensformat: numrene på de sikkert sande udsagn, fx "(3), (7), (9)"
ans_mc <- function(res) {
  nrs <- vapply(res$mc, `[[`, "", "nr")[vapply(res$mc, `[[`, "", "verdict") == "sand"]
  paste(sprintf("(%s)", nrs), collapse = ", ")
}

test_that("mc: dommen på tre niveauer", {
  expect_identical(mc_verdict(0.001, 0.0005, 0.0005, "=="), "tvivl")   # 0.250 mod 0.251
  expect_identical(mc_verdict(0, 0, 0, ">"), "falsk")                    # eksakt lighed, påstået >
  expect_identical(mc_verdict(0.4, 0.001, 0, "=="), "falsk")
  expect_identical(mc_verdict(0.4, 0.001, 0, ">"), "sand")
  expect_identical(mc_verdict(0, 0, 0, ">="), "sand")
  expect_identical(mc_verdict(-0.3, 0.01, 0, "<"), "sand")
})

test_that("mc: Vinter 2022/23 Opg 6 (normalfordelte)", {
  scen <- "X ~ N(2, 9)\nY ~ N(0, 1)\nZ ~ N(0, 1)\nuafhængige: X, Y, Z"
  claims <- "1: E(X^2) == 4
2: P(Z <= -1.96) == 1 - P(Z >= 1.96)
3: fraktil(Z, 0.5) == 0
4: X/3 + Y ~ N(2/3, 4)
5: X - Y ~ N(2, 8)
6: X^2 ~ chisq(1)
7: ((X - 2)/3)^2 + Y^2 ~ chisq(2)
8: cor(X, Z) > 0
9: Cov(Y + Z, Y - Z) == 0
10: cor(X + Y, X + Z) == 1"
  v <- verdicts(scen, claims)
  expect_identical(names(v)[v == "sand"], c("3", "7", "9"))
  expect_identical(unname(v[c("1", "2", "4", "5", "6", "8", "10")]), rep("falsk", 7))
  r <- solve_mc(scen, claims)
  expect_match(r$mc[[9]]$basis, "exact", fixed = TRUE)
  expect_match(r$mc[[8]]$basis, "exact", fixed = TRUE)
  expect_identical(ans_mc(r), "(3), (7), (9)")
})

test_that("mc: Vinter 2023/24 Opg 6 (Poisson)", {
  scen <- "X ~ Poisson(1)\nY ~ Poisson(2)\nuafhængige: X, Y\nparameter s heltal >= 1\nparameter t heltal >= 1"
  claims <- "1: P(X == 0) == 0
3: P(X > s + t | X > s) == P(X > t)
4: E(X^2) == 1
5: P(Y == 1 | Y <= 1) == 2/3
6: samme(X, Y/2)
7: Y - X ~ Poisson(1)
8: P(X + Y == 0) == exp(-3)
9: E(4^X) == exp(3)"
  v <- verdicts(scen, claims)
  expect_identical(unname(v), c("falsk", "falsk", "falsk", "sand", "falsk", "falsk", "sand", "sand"))
  # 10: Binomial(n, 1/n) mod Poisson(1) for stigende n
  v <- verdicts("Zn ~ Binomial(n, 1/n)\nparameter n stor", "10: Zn ~ Poisson(1)")
  expect_identical(unname(v), "sand_alle")
})

test_that("mc: Vinter 2024/25 Opg 3 (to standardnormale)", {
  scen <- "X ~ N(0, 1)\nY ~ N(0, 1)\nuafhængige: X, Y"
  claims <- "1: E(X^4 * cos(Y)) == E(X^4) * E(cos(Y))
2: E(X^2 * Y^2) == 1
3: E((2 + X^3)/(1 + Y^4)) == (2 + E(X^3))/(1 + E(Y^4))
4: Var(2*X - Y) == 3
5: cor(X, Y) > 0
6: Cov(X + 2, Y + 3) == Cov(X, Y) + Cov(X, 3) + Cov(2, Y) + 6
7: P(X <= 0 eller Y >= 0) == P(X <= 0) * P(Y >= 0)
8: P(X > 7) == P(Y <= -7)
9: P(X*Y > 0 | Y > 0) == 1/2
10: kontinuert(X^2 + Y^2)"
  v <- verdicts(scen, claims)
  expect_identical(names(v)[v == "sand"], c("1", "2", "8", "9", "10"))
  expect_identical(unname(v[c("3", "4", "5", "6", "7")]), rep("falsk", 5))
})

test_that("mc: Sommer 2026 Opg 3 (Z ikke uafhængig af X)", {
  scen <- "X ~ Poisson(1)\nY ~ Poisson(3)\nZ ~ Binomial(2, 1/2)\nuafhængige: X, Y"
  claims <- "1: P(3*X == Y) == 1
2: P(X > 0) > P(Z > 0)
3: E(X^2) == 1
4: E((X - 1)^2 * Y) == 3
5: Var(3*X + 33) == Var(Y)
7: P(X + Y == 0) == exp(-4)
8: P(X + Y > 5 | Y == 5) == 1 - exp(-1)
9: P(X == 0 | Z > 1) == 2/3"
  v <- verdicts(scen, claims)
  expect_identical(unname(v), c("falsk", "falsk", "falsk", "sand", "falsk", "sand", "sand", "ikke"))
  v <- verdicts(paste(scen, "parameter s > 0", sep = "\n"), "6: Cov(s*X - Y, X + s*Y) > 0")
  expect_identical(unname(v), "falsk")
  v <- verdicts(paste(scen, "parameter n stor", sep = "\n"), "10: P(mean_n(Y, n) > 2) > 0.9")
  expect_identical(unname(v), "sand_alle")
})

test_that("mc: Sommer 2026 Opg 5 (egen CDF)", {
  scen <- "X ~ cdf(x^3/8, 0, 2)\nY = ifelse(X <= 1, 1, 0)\nZ = X^3"
  claims <- "1: R(X) == (0, Inf)
2: kontinuert(X)
3: E(X) == 3/2
4: P(X <= 1 | X >= 1) == 0
5: P(X > 1/2 | X <= 3/2) == 26/27
6: Y ~ Bernoulli(1/2)
7: P(Y == Y^2) == 1/32
8: Z ~ Uniform(0, 8)
9: E(X/Z) >= 0.5"
  v <- verdicts(scen, claims)
  expect_identical(names(v)[v == "sand"], c("2", "3", "4", "5", "8", "9"))
  expect_identical(unname(v[c("1", "6", "7")]), rep("falsk", 3))
  v <- verdicts(paste(scen, "parameter n stor", sep = "\n"), "10: mean_n(X, n) ~ N(0, 1)")
  expect_identical(unname(v), "falsk")
})

test_that("mc: Sommer 2025 Opg 5 (simultan tabel)", {
  scen <- "(X, Y) ~ tabel(x = c(0, 1, 2), y = c(-1, 0, 2), p = c(0.5, 0, 0.14, 0.04, 0.2, 0.08, 0.03, 0.01, 0))
Z = X * abs(Y)
W = -log((1 + X^3)/(5 + X^2))"
  claims <- "1: P(Y == -1) == 0.57
2: P(X == 1 | Y == 0) < 0.9
3: P(X == 2 eller Y == -1) < 0.5
4: uafh(X, Y)
5: X ~ Binomial(2, 0.2)
6: Cov(X, Y) < 0
7: R(Z) == {0, 1, 2, 4}
8: P(Z == Z^2) < 0.8
9: P(Y == 2 | Z == 2) >= 0.75
10: diskret(W)"
  v <- verdicts(scen, claims)
  expect_identical(names(v)[v == "sand"], c("1", "5", "10"))
  expect_true(all(v[setdiff(names(v), c("1", "5", "10"))] == "falsk"))
})

test_that("mc: Ugeseddel 10, [IPSR] 8.6 Problem 3 (tæthed med parameter, bogstavnumre)", {
  scen <- "X ~ pdf(theta*(x - 1/2) + 1, 0, 1)\nparameter theta i (0, 1)"
  v <- verdicts(scen, "a: E(12*X - 6) == theta\nc: Var(12*X - 6) == 12 - theta^2\nd: E(12*X - 6) == 0")
  expect_identical(names(v), c("a", "c", "d"))
  expect_identical(unname(v), c("sand_alle", "sand_alle", "falsk"))
})

test_that("mc: determinisme og danske fejl", {
  scen <- "X ~ Exponential(1)\nY ~ Exponential(2)\nZ ~ Exponential(3)\nuafhængige: X, Y, Z"
  a <- solve_mc(scen, "1: E(pmin(X, Y, Z)) > 0.1", seed = 7)
  b <- solve_mc(scen, "1: E(pmin(X, Y, Z)) > 0.1", seed = 7)
  expect_identical(a$mc[[1]]$lhs, b$mc[[1]]$lhs)
  r <- solve_mc(scen, "1: E(W) == 1")
  expect_identical(r$mc[[1]]$verdict, "fejl")
  expect_match(r$mc[[1]]$why, "unknown", fixed = TRUE)
  expect_error(solve_mc("X ~ Foo(1)", "1: E(X) == 1"), "Unknown distribution")
})

test_that("mc: Ugeseddel 9 Øvelse A (binomial option pricing), afrunding tæller ikke som modeksempel", {
  scen <- "S ~ Binomial(n, p)\nparameter n heltal >= 1\nparameter p i (0, 1)\nparameter z > 0"
  v <- verdicts(scen, "a: E(z^(2*S - n)) == ((1 - p + p*z^2)/z)^n
b: Var(z^(2*S - n)) == ((1 - p + p*z^4)/z^2)^n - ((1 - p + p*z^2)/z)^(2*n)
c: E(z^(2*S - n)) == 1")
  expect_identical(unname(v), c("sand_alle", "sand_alle", "falsk"))
  r <- solve_mc(scen, "a: E(z^(2*S - n)) == ((1 - p + p*z^2)/z)^n")
  expect_match(r$mc[[1]]$why, "could not be computed precisely", fixed = TRUE)
  # (b): middelværdien er 1 for alle n, når p = 1/(1 + z)
  v <- verdicts("S ~ Binomial(n, 1/(1 + z))\nparameter n heltal >= 1\nparameter z > 0", "b: E(z^(2*S - n)) == 1")
  expect_identical(unname(v), "sand_alle")
})

test_that("normalfordelte stikprøver med μ og σ som parametre (S23-type Opg 7): ingen falske modeksempler", {
  # Momenterne af N(μ, σ²) er eksakte, også når μ er stor i forhold til σ (før gav integrationen ~0)
  expect_equal(mc_normal_mom(100, 4)(4), 100^4 + 6 * 100^2 * 4 + 3 * 16)
  sc <- paste("parameter mu > 0", "parameter s > 0", "X1 ~ N(mu, s^2)", "X2 ~ N(mu, s^2)", "X3 ~ N(mu, s^2)", "X4 ~ N(mu, s^2)",
              "uafhængige: X1, X2, X3, X4", "M = (X1 + X2 + X3 + X4)/4",
              "Q = ((X1 - M)^2 + (X2 - M)^2 + (X3 - M)^2 + (X4 - M)^2)/3",
              "V = ((X1 - M)^2 + (X2 - M)^2 + (X3 - M)^2 + (X4 - M)^2)/4", sep = "\n")
  v <- verdicts(sc, "1: ((X1 - mu)/s)^2 ~ chisq(1)\n3: E(V) == s^2\n4: E(Q) == s^2\n7: 3*Q/s^2 ~ chisq(3)", N = 1e5)
  expect_identical(unname(v[c("1", "3", "4")]), c("sand_alle", "falsk", "sand_alle"))
  expect_false(v[["7"]] == "falsk")
})

test_that("mc med en ukendt parameter (V24/25 Opg 5): svaret viser de sande udsagn, ikke \"Certainly true: none\"", {
  sc <- paste("X ~ Geometric(theta)", "Y ~ Geometric(theta)", "Z ~ Geometric(theta)", "independent: X, Y, Z",
              "parameter theta in (0, 1)", "U = 3*X - 3*Y + 2*Z", "V = 3*X + 2*Y + Z", sep = "\n")
  r <- solve_mc(sc, "1: E(U/6) == 1/theta\n2: E(V/6) == 1/theta\n9: P(X > 8 | X > 5) == P(X > 3)", N = 1e5)
  labs <- vapply(r$answers, `[[`, "", "label")
  expect_false(any(grepl("Certainly true", labs)))
  expect_identical(r$answers[[1]]$value, "\\text{(2), (9)}")
  expect_match(r$notes[[1]], "\"(2), (9)\"", fixed = TRUE)
})

test_that("mc: græske bogstaver og parameter mu in R (V24/25 Opg 7)", {
  sc <- paste("X ~ N(μ, σ^2)", "Y ~ N(μ, σ^2)", "Z ~ N(μ, σ^2)", "W ~ N(μ, σ^2)",
              "parameter μ ∈ ℝ", "parameter  σ > 0", "independent: X, Y, Z, W",
              "M = (X + Y + Z + W)/4", "Q = ((X - M)^2 + (Y - M)^2 + (Z - M)^2 + (W - M)^2)/3", sep = "\n")
  v <- verdicts(sc, "1: ((X - μ)/σ)^2 ~ chisq(1)\n4: E(Q) == σ^2\n6: P(abs(M - μ) <= 1.96*sqrt(Q)/2) == 0.95", N = 1e5)
  expect_identical(unname(v), c("sand_alle", "sand_alle", "falsk"))
  expect_identical(mc_parse_scenario("parameter mu in R")$params$mu, "real")
  expect_true(any(PARAM_VALUES$real < 0))
  # μ ∈ ℝ prøver også negative værdier: E(X) > 0 er falsk
  v2 <- verdicts("X ~ N(mu, 1)\nparameter mu in R", "1: E(X) > 0")
  expect_identical(unname(v2), "falsk")
})
