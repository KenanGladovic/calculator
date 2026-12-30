# Multiple choice-tjek: parametre i afledte variable (U = s*X - Y), "=" i påstande og variable uden fordeling (30.12.2026)

SC_S <- "X ~ N(0, 1)\nY ~ N(0, 1)\nindependent: X, Y\nparameter s > 0\nU = s*X -Y\nV = X + s*Y"
dom <- function(r) r$table$Dom

test_that("en parameter, der kun står i en afledt variabel, afprøves med værdier", {
  r <- solve_mc(SC_S, "1: Cov(U, V) == 0\n2: Var(U) == Var(V)\n3: Var(U) == 2")
  expect_identical(dom(r), c("true for all values tried", "true for all values tried", "certainly false"))
})

test_that("et enkelt = i en påstand betyder ==", {
  r <- solve_mc(SC_S, "1: Cov(U, V) = 0\n2: E(U) = 0")
  expect_identical(dom(r), c("true for all values tried", "true for all values tried"))
})

test_that("en afledt variabel med en variabel uden fordeling giver en klar fejl", {
  err <- tryCatch(solve_mc("parameter s > 0\nU = s*X -Y\nV = X + s*Y", "1: Cov(U, V) == 0"), error = function(e) conditionMessage(e))
  expect_match(err, "'X' is used in U, but has no distribution", fixed = TRUE)
})

test_that("S26 reeksamen opgave 3: hele opgaven i ét scenarie, facit (4), (7), (8), (9), (10)", {
  sc <- "X ~ Poisson(1)\nY ~ Poisson(3)\nZ ~ Binomial(2, 1/2)\nindependent: X, Y\nparameter s > 0\nparameter n large\nU = s*X - Y\nV = X + s*Y"
  cl <- paste("1: P(3*X == Y) == 1", "2: P(X > 0) > P(Z > 0)", "3: E(X^2) == 1", "4: E((X - 1)^2 * Y) == 3",
              "5: Var(3*X + 33) == Var(Y)", "6: cor(U, V) > 0", "7: P(X + Y == 0) == exp(-4)",
              "8: P(X + Y > 5 | Y == 5) == 1 - exp(-1)", "9: 1 - 2/3 * P(Z > 1) / P(X == 0) == 1 - exp(1)/6",
              "10: P(mean_n(Y, n) > 2) > 0.99", sep = "\n")
  r <- solve_mc(sc, cl)
  expect_identical(r$answers[[1]]$value, "\\text{(4), (7), (8), (9)}")
  expect_identical(r$answers[[2]]$value, "\\text{(10)}")
  expect_identical(r$answers[[3]]$value, "\\text{(1), (2), (3), (5), (6)}")
  # n large: kun n >= 1000 tæller, selv om n = 10 giver under 0.99
  expect_match(r$steps[[10]]$text, "only the values from 1000 and up count", fixed = TRUE)
})
