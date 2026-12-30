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
