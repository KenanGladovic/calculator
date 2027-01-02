# Standardfordelinger (kap. 3 og 4): R-koden viser udregningen af E[X] og Var(X) med
# parametrene som variable (n <- 28; p <- 0.14, så n * p), ikke kun en kommentar med tal.

# Kør koden linje for linje i et nyt miljø og returnér værdien af hver linje
run_lines <- function(code) {
  env <- new.env(parent = globalenv())
  lines <- unlist(strsplit(code, "\n", fixed = TRUE))
  vals <- lapply(lines, function(l) {
    e <- parse(text = l)
    if (!length(e)) return(NULL)
    out <- NULL
    for (x in e) out <- eval(x, env)
    out
  })
  list(lines = lines, vals = vals)
}
line_val <- function(run, pattern) {
  i <- grep(pattern, run$lines, fixed = TRUE)
  expect_length(i, 1)
  run$vals[[i]]
}

disc_cases <- list(
  list("bernoulli", list(p = 0.3)), list("binomial", list(n = 28, p = 0.14)),
  list("geometric", list(p = 0.25)), list("pascal", list(m = 3, p = 0.4)), list("poisson", list(lambda = 2.5)))
cont_cases <- list(
  list("uniform", list(a = 2, b = 7)), list("exponential", list(lambda = 3)),
  list("normal", list(mu = 1, sigma2 = 4)), list("gamma", list(alpha = 3, lambda = 0.5)))

test_that("kap. 3: koden for E[X] og Var(X) giver D$mean(P) og D$var(P)", {
  for (cs in disc_cases) {
    D <- DISC_DISTS[[cs[[1]]]]; P <- cs[[2]]
    r <- solve_disc(cs[[1]], P, "ge", x = 2)
    run <- run_lines(r$code)
    expect_equal(line_val(run, "# E[X] = "), D$mean(P), tolerance = 1e-12, info = cs[[1]])
    expect_equal(line_val(run, "# Var(X) = "), D$var(P), tolerance = 1e-12, info = cs[[1]])
    # sandsynligheden regnet med de samme variable giver svaret
    expect_equal(line_val(run, "# P(X"), v(r, 1), tolerance = 1e-12, info = cs[[1]])
    expect_false(any(grepl("# E[X] = .*, Var", r$code)), info = cs[[1]])
  }
})

test_that("kap. 4: koden for E[X] og Var(X) giver D$mean(P) og D$var(P)", {
  for (cs in cont_cases) {
    D <- CONT_DISTS[[cs[[1]]]]; P <- cs[[2]]
    r <- solve_cont(cs[[1]], P, "gt", x = 3)
    run <- run_lines(r$code)
    expect_equal(line_val(run, "# E[X] = "), D$mean(P), tolerance = 1e-12, info = cs[[1]])
    expect_equal(line_val(run, "# Var(X) = "), D$var(P), tolerance = 1e-12, info = cs[[1]])
    expect_equal(line_val(run, "# P(X"), v(r, 1), tolerance = 1e-12, info = cs[[1]])
  }
})

test_that("Binomial(28, 0.14) og P(X >= 7) som i eksemplet", {
  r <- solve_disc("binomial", list(n = 28, p = 0.14), "ge", x = 7)
  code <- unlist(strsplit(r$code, "\n", fixed = TRUE))
  expect_true("n <- 28; p <- 0.14" %in% code || all(c("n <- 28", "p <- 0.14") %in% code))
  expect_true(any(grepl("^1 - pbinom\\(6, size = n, prob = p\\) +# P\\(X >= 7\\)$", code)))
  expect_true(any(grepl("# or: pbinom(6, size = n, prob = p, lower.tail = FALSE)", code, fixed = TRUE)))
  expect_true(any(grepl("^n \\* p +# E\\[X\\] = np = 3\\.92$", code)))
  expect_true(any(grepl("^n \\* p \\* \\(1 - p\\) +# Var\\(X\\) = np\\(1 - p\\) = 3\\.3712$", code)))
  expect_false(any(grepl("lower.tail = FALSE\"?$", code) & grepl("with", code)))
})

test_that("[IPSR]'s parametre: Geometric og Pascal tæller forsøg, N bruger variansen, rate λ", {
  g <- solve_disc("geometric", list(p = 0.25), "eq", x = 2)$code
  expect_true(any(grepl("^1 / p +# E\\[X\\] = 1/p = 4$", g)))
  pc <- solve_disc("pascal", list(m = 3, p = 0.4), "eq", x = 4)$code
  expect_true(any(grepl("^m / p +# E\\[X\\] = m/p = 7.5$", pc)))
  nm <- solve_cont("normal", list(mu = 1, sigma2 = 4), "le", x = 2)$code
  expect_true(any(grepl("sigma2 <- 4", nm, fixed = TRUE)))
  expect_true(any(grepl("sd = sqrt(sigma2)", nm, fixed = TRUE)))
  ex <- solve_cont("exponential", list(lambda = 3), "le", x = 1)$code
  expect_true(any(grepl("rate = lambda", ex, fixed = TRUE)))
  # ingen variabel må hedde pi, c eller T
  for (cs in c(disc_cases, cont_cases)) {
    f <- if (cs[[1]] %in% names(DISC_DISTS)) solve_disc else solve_cont
    code <- f(cs[[1]], cs[[2]], "le", x = 2)$code
    expect_false(any(grepl("^(pi|c|T) <-|; (pi|c|T) <-", code)), info = cs[[1]])
  }
})

test_that("kontinuert: 'or:' viser den rigtige linje med lower.tail = FALSE", {
  r <- solve_cont("exponential", list(lambda = 3), "gt", x = 1)
  expect_true(any(grepl("# or: pexp(1, rate = lambda, lower.tail = FALSE)", r$code, fixed = TRUE)))
})

test_that("svarene øverst viser formlen og har samme talværdi", {
  r <- solve_disc("binomial", list(n = 28, p = 0.14), "ge", x = 7)
  expect_equal(ans(r, "E[X] = np"), 3.92)
  expect_equal(ans(r, "\\operatorname{Var}(X) = np(1-p)"), 28 * 0.14 * 0.86)
  expect_equal(v(r, 1), 1 - pbinom(6, 28, 0.14))
  r <- solve_cont("exponential", list(lambda = 3), "gt", x = 1)
  expect_equal(ans(r, "E[X] = \\frac{1}{\\lambda}"), 1 / 3)
  expect_equal(ans(r, "\\operatorname{Var}(X) = \\frac{1}{\\lambda^2}"), 1 / 9)
})

test_that("trinnene har en overskrift foran E[X] og Var(X), og variansen er mærket", {
  for (r in list(solve_disc("poisson", list(lambda = 2), "le", x = 3),
                 solve_cont("gamma", list(alpha = 3, lambda = 0.5), "le", x = 3))) {
    h <- vapply(r$steps, function(s) s[["heading"]] %||% "", "")
    i <- which(nzchar(h))
    expect_length(i, 1)
    expect_match(h[i], "Expected value and variance")
    expect_match(r$steps[[i]]$tex, "^E\\[X\\]")
    expect_match(r$steps[[i + 1]]$text, "only if the problem asks for it", fixed = TRUE)
  }
})

test_that("fraktilen (kap. 3) står efter parameterlinjen, så koden kan køres", {
  r <- solve_disc("geometric", list(p = 1 / 6), "quantile", q = 0.9)
  expect_equal(r$code[1], "p <- 1/6")
  run <- run_lines(r$code)
  expect_equal(line_val(run, "smallest x"), 13)
})
