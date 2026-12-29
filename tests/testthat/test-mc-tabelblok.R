# Multiple choice-tjek: simultan tabel skrevet som blok, og |Y| i definitioner

mc_dom <- function(scen, claims) {
  r <- solve_mc(scen, claims)
  setNames(vapply(r$mc, `[[`, "", "verdict"), vapply(r$mc, `[[`, "", "nr"))
}
mc_fejl <- function(scen) tryCatch({ solve_mc(scen, "1: P(X == 0) > 0"); "" }, error = conditionMessage)

S25_CLAIMS <- "1: P(Y == -1) == 0.57
2: P(X == 1 | Y == 0) < 0.9
3: P(X == 2 or Y == -1) < 0.5
4: independent(X, Y)
5: X ~ Binomial(2, 0.2)
6: Cov(X, Y) < 0
7: R(Z) == {0, 1, 2, 4}
8: P(Z == Z^2) < 0.8
9: P(Y == 2 | Z == 2) >= 0.75
10: discrete(W)"

S25_BLOK <- "(X, Y) table:
      -1    0    2
0     0.5   0    0.14
1     0.04  0.2  0.08
2     0.03  0.01 0
Z = X * |Y|
W = -log((1 + X^3)/(5 + X^2))"

S25_GAMMEL <- "(X, Y) ~ table(x = c(0, 1, 2), y = c(-1, 0, 2), p = c(0.5, 0, 0.14, 0.04, 0.2, 0.08, 0.03, 0.01, 0))
Z = X * abs(Y)
W = -log((1 + X^3)/(5 + X^2))"

test_that("Sommer 2025 Opg 5: ny og gammel syntaks giver samme dom på alle 10", {
  ny <- mc_dom(S25_BLOK, S25_CLAIMS)
  gammel <- mc_dom(S25_GAMMEL, S25_CLAIMS)
  expect_identical(ny, gammel)
  expect_identical(names(ny)[ny == "sand"], c("1", "5", "10"))
  expect_length(ny, 10)
})

test_that("blokken oversættes til den gamle syntaks", {
  ud <- mc_table_blocks(S25_BLOK)
  expect_match(ud, "(X, Y) ~ table(x = c(0, 1, 2), y = c(-1, 0, 2), p = c(0.5, 0, 0.14, 0.04, 0.2, 0.08, 0.03, 0.01, 0))",
               fixed = TRUE)
  expect_match(ud, "Z = X * |Y|", fixed = TRUE)   # definitionen læses først senere
})

test_that("brøker, negative y-værdier, andre navne og en 2x3-tabel", {
  scen <- "(Y, Z) table:
   -2    -1    3
1  1/6   1/18  2/9
4  1/9   1/3   1/9"
  sp <- mc_parse_scenario(mc_table_blocks(scen))
  tb <- sp$tables[[1]]
  expect_identical(tb$vars, c("Y", "Z"))
  expect_equal(tb$x, c(1, 4))
  expect_equal(tb$y, c(-2, -1, 3))
  expect_equal(tb$p, matrix(c(1/6, 1/18, 2/9, 1/9, 1/3, 1/9), 2, byrow = TRUE))
  v <- mc_dom(scen, "1: P(Y == 1) == 4/9\n2: P(Z == -1) == 7/18\n3: E(Z) == 1/18\n4: E(Z) < 0")
  expect_identical(unname(v), c("sand", "sand", "sand", "falsk"))
})

test_that("blokken slutter ved første linje, der ikke kun er tal", {
  scen <- "(X, Y) table:\n 0 1\n 0 0.25 0.25\n 1 0.25 0.25\nZ = X + Y\nV ~ Bernoulli(1/2)"
  v <- mc_dom(scen, "1: E(Z) == 1\n2: P(V == 1) == 1/2\n3: independent(X, Y)")
  expect_identical(unname(v), c("sand", "sand", "sand"))
})

test_that("klare fejl: antal tal i en række, sum og negative sandsynligheder", {
  expect_match(mc_fejl("(X, Y) table:\n 0 1\n 0 0.5 0.25\n 1 0.25"), "x = 1", fixed = TRUE)
  expect_match(mc_fejl("(X, Y) table:\n 0 1\n 0 0.5 0.25\n 1 0.25"), "1 number", fixed = TRUE)
  expect_match(mc_fejl("(X, Y) table:\n 0 1\n 0 0.5 0.25\n 1 0.2 0.04"), "sum to 0.99", fixed = TRUE)
  expect_match(mc_fejl("(X, Y) table:\n 0 1\n 0 0.5 0.6\n 1 -0.1 0"), "negative", fixed = TRUE)
  expect_match(mc_fejl("(X, Y) table:\nZ = 1"), "first line", fixed = TRUE)
})

test_that("den læste tabel vises med marginaler", {
  r <- solve_mc(S25_BLOK, "1: P(Y == -1) == 0.57")
  tab <- r$extra[[1]]
  expect_match(tab$title, "table as read", fixed = TRUE)
  df <- tab$df
  expect_identical(names(df), c("x \\ y", "-1", "0", "2", "P(X = x)"))
  expect_identical(df[[1]], c("0", "1", "2", "P(Y = y)"))
  expect_identical(df[["P(X = x)"]], c("0.64", "0.32", "0.04", "1"))
  expect_identical(unlist(df[4, 2:4], use.names = FALSE), c("0.57", "0.21", "0.22"))
})

test_that("|Y| kun i definitioner; P(X == 1 | Y == 0) er uændret", {
  sp <- mc_parse_scenario(mc_table_blocks(S25_BLOK))
  expect_identical(deparse(sp$derived$Z), "X * abs(Y)")
  r <- solve_mc(S25_BLOK, "2: P(X == 1 | Y == 0) == 20/21")
  expect_identical(r$mc[[1]]$verdict, "sand")
  expect_equal(r$mc[[1]]$lhs, 0.2 / 0.21)
})
