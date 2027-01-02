# Multiple choice: betinget middelværdi E(g | H), stavemåder (cov, corr, E[...]) og Cov/cor med samme dom

MCB_SCEN <- "X ~ Poisson(1)\nY ~ Poisson(3)\nindependent: X, Y"
mcb_verdicts <- function(r) vapply(r$mc, `[[`, "", "verdict")

test_that("E(X | Y == 0) is a conditional mean, not a logical or", {
  r <- solve_mc(MCB_SCEN, "1: E(X | Y == 0) == 1\n2: E(X | X >= 1) == 1/(1 - exp(-1))\n3: P(X > 0 | Y == 0) == 1 - exp(-1)")
  expect_equal(mcb_verdicts(r), c("sand", "sand", "sand"))
  expect_equal(r$mc[[1]]$lhs, 1, tolerance = 1e-9)
})

test_that("Var and sd given an event", {
  r <- solve_mc(MCB_SCEN, "1: Var(X | Y == 0) == 1\n2: sd(Y | X == 2) == sqrt(3)\n3: Var(X | X <= 1) == E(X^2 | X <= 1) - E(X | X <= 1)^2")
  expect_equal(mcb_verdicts(r), c("sand", "sand", "sand"))
})

test_that("Cov, cor and quantiles with | cannot be checked, and never give a number", {
  r <- solve_mc(MCB_SCEN, "1: Cov(X, Y | Y == 0) == 0\n2: cor(X, Y | X > 0) == 0\n3: median(X | Y == 0) == 1\n4: E((X | Y == 0)^2) == 1")
  expect_equal(mcb_verdicts(r), rep("ikke", 4))
  for (x in r$mc) expect_true(is.na(x$lhs))
  expect_match(r$mc[[1]]$why, "given", fixed = TRUE)
})

test_that("Other spellings: cov, Cor, corr, SD, var, E[...] and P[...]", {
  r <- solve_mc(MCB_SCEN, paste("1: cov(X, Y) == 0", "2: Cor(X, Y) == 0", "3: corr(X, Y) == 0", "4: SD(Y) == sqrt(3)",
                                "5: var(X) == 1", "6: E[X^2] == 2", "7: P[X == 0] == exp(-1)", "8: E[X | Y == 0] == 1",
                                "9: R(X + 1) == {1, 2, 3}", "10: P(X %in% c(0, 1)) == 2*exp(-1)", sep = "\n"))
  expect_equal(mcb_verdicts(r), c(rep("sand", 8), "falsk", "sand"))
  # Variabelnavne påvirkes ikke
  r <- solve_mc("var ~ Poisson(2)\ncorr ~ Poisson(1)\nindependent: var, corr", "1: E(var) == 2\n2: var(var + corr) == 3")
  expect_equal(mcb_verdicts(r), c("sand", "sand"))
})

test_that("Cov and cor give the same verdict for U = sX - Y and V = X + sY", {
  sc <- "X ~ Poisson(1)\nY ~ Poisson(3)\nindependent: X, Y\nparameter s > 0\nU = s*X - Y\nV = X + s*Y"
  r <- solve_mc(sc, "1: Cov(U, V) < 0\n2: cor(U, V) < 0\n3: Cov(U, V) == -2*s")
  v <- mcb_verdicts(r)
  expect_equal(v[1], v[2])
  expect_equal(v, rep("sand_alle", 3))
})

test_that("A discrete range is never an interval", {
  r <- solve_mc(MCB_SCEN, "1: R(X) == (0, Inf)\n2: R(X) != (0, Inf)")
  expect_equal(mcb_verdicts(r), c("falsk", "sand"))
})

test_that("An infinite range is written with dots (Vinter 2023/24, Opgave 6 (1))", {
  cl <- c("1: R(X) == {1, 2, 3, ...}", "2: R(X) == {0, 1, 2, ...}", "3: R(X) != {1, 2, 3, ...}", "4: R(X) == {0, 1, 2, …}",
          "5: R(X) == {1, 2, 3, . . .}", "6: R(X) == {0, 2, 4, ...}", "7: R(2*X) == {0, 1, 2, ...}", "8: R(2*X) == {1, 3, 5, ...}",
          "9: R(X) == {0, 1, 2}")
  r <- solve_mc(MCB_SCEN, paste(cl, collapse = "\n"))
  expect_equal(mcb_verdicts(r), c("falsk", "sand", "sand", "sand", "falsk", "falsk", "tvivl", "falsk", "falsk"))
  expect_match(r$mc[[1]]$why, "\\{0, 1, 2, \\ldots\\}", fixed = TRUE)
  expect_match(r$mc[[9]]$why, "\\{0, 1, 2, \\ldots\\}", fixed = TRUE)
  # Geometric og Pascal begynder ved 1 og m. En endelig værdimængde er aldrig uendelig. Poisson med stor λ begynder også ved 0
  r <- solve_mc("X ~ Geometric(1/2)\nY ~ Pascal(3, 1/2)\nZ ~ Binomial(5, 1/2)\nW ~ Poisson(3000)",
                "1: R(X) == {1, 2, 3, ...}\n2: R(Y) == {3, 4, 5, ...}\n3: R(Z) == {0, 1, 2, ...}\n4: R(W) == {0, 1, 2, ...}")
  expect_equal(mcb_verdicts(r), c("sand", "sand", "falsk", "sand"))
  # Mængden skal have et fast spring, ellers er den ikke entydig
  r <- solve_mc(MCB_SCEN, "1: R(X) == {1, 2, 4, ...}\n2: R(X) == {1, ...}")
  expect_equal(mcb_verdicts(r), c("fejl", "fejl"))
  # Intervallet (0, Inf) er noget andet end {1, 2, 3, …}, og siden siger hvordan mængden skrives
  expect_match(solve_mc(MCB_SCEN, "1: R(X) == (0, Inf)")$mc[[1]]$why, "R(X) == {1, 2, 3, ...}", fixed = TRUE)
  expect_match(mc_tex(mc_claim_lang("R(X) == {1, 2, 3, ...}")), "\\{1, 2, 3, \\ldots\\}", fixed = TRUE)
})

test_that("Vejledningen til Vinter 2023/24, Opgave 6 skriver (1) som i opgaven", {
  d <- EKSAMEN_VEJLEDNING$Vinter_2023_2024[["6"]]
  txt <- paste(deparse(d), collapse = " ")
  expect_match(txt, "R(X) == {1, 2, 3, ...}", fixed = TRUE)
})
