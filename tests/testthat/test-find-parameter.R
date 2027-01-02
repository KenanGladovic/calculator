# Boksen "Find λ / p from the problem text" på siderne for standardfordelinger (2.1.2027)

# Punktum-navne, så w = "2.5" ikke matcher et argument delvist
fp <- function(.dist, .way, ..., known = list(), unit = "") find_from_raw(.dist, .way, list(...), known, unit)
lines_of <- function(r) paste(r$lines, collapse = "\n")

test_that("Poisson", {
  expect_equal(fp("poisson", "events", A = "500", span = "1", per = "1")$value, 500)
  r <- fp("poisson", "events", A = "500", span = "1", per = "1/12", unit = "years")
  expect_equal(r$value, 500 / 12)
  expect_match(lines_of(r), "500 \\cdot \\frac{1}{12}", fixed = TRUE)
  expect_match(lines_of(r), "1/12 year", fixed = TRUE)
  expect_equal(fp("poisson", "gap", w = "2,5", per = "10")$value, 4)
  r <- fp("poisson", "binom", n = "1000", p = "3%")
  expect_equal(r$value, 30)
  expect_match(lines_of(r), "approximation", fixed = TRUE)
})

test_that("Exponential", {
  r <- fp("exponential", "mean", w = "2.5", unit = "years")
  expect_equal(r$value, 0.4)
  expect_identical(r$text, "1/2.5")
  expect_match(lines_of(r), "per year", fixed = TRUE)
  expect_match(lines_of(r), "\\frac{1}{0.4} = 2.5\\) years, as in the problem", fixed = TRUE)
  expect_match(r$note, "rate, not the average", fixed = TRUE)
  r <- fp("exponential", "mean", w = "100")
  expect_equal(r$value, 0.01); expect_identical(r$text, "1/100")
  r <- fp("exponential", "tail", t = "2", q = "0.3")
  expect_equal(r$value, 0.60199, tolerance = 1e-5)
  expect_match(lines_of(r), "e^{-\\lambda \\cdot 2} = 0.3", fixed = TRUE)
  expect_equal(fp("exponential", "median", med = "3")$value, log(2) / 3)
  expect_equal(fp("exponential", "events", A = "6", span = "2")$value, 3)
})

test_that("Gamma bruger α fra siden", {
  expect_equal(fp("gamma", "mean", w = "10", known = list(alpha = "4"))$value, 0.4)
  expect_equal(fp("gamma", "gap", w = "2.5", known = list(alpha = "4"))$value, 0.4)
})

test_that("Geometric og Pascal: forsøg og fiaskoer", {
  r <- fp("geometric", "mean", w = "4", fail = FALSE)
  expect_identical(r$text, "1/4")
  expect_equal(1 - DISC_DISTS$geometric$p(7, list(p = r$value)), (3 / 4)^7)
  r <- fp("geometric", "mean", w = "3", fail = TRUE)
  expect_identical(r$text, "1/4")
  expect_match(lines_of(r), "3 + 1 = 4", fixed = TRUE)
  r <- fp("pascal", "mean", w = "20", fail = FALSE, known = list(m = "4"))
  expect_identical(r$text, "1/5")
  expect_identical(fp("pascal", "mean", w = "16", fail = TRUE, known = list(m = "4"))$text, "1/5")
  expect_identical(fp("pascal", "oneof", k = "5", known = list(m = "4"))$text, "1/5")
  expect_equal(fp("geometric", "tail", k = "3", q = "27/64")$value, 1 / 4)
})

test_that("Binomial og procent", {
  r <- fp("binomial", "mean", w = "3.92", known = list(n = "28"))
  expect_equal(r$value, 0.14); expect_identical(r$text, "0.14")
  expect_equal(fp("binomial", "atleast", q = "0.5", known = list(n = "10"))$value, 0.0670, tolerance = 1e-3)
  for (x in c("3", "3%", "3 %")) expect_identical(fp("bernoulli", "percent", pct = x)$text, "0.03")
})

test_that("for alle valg giver parameteren den oplysning, man startede med", {
  ex <- list(A = "7", span = "2", per = "1/3", w = "12.5", n = "200", p = "0.02", t = "2", q = "0.3", med = "3", pct = "12.5", k = "6", fail = FALSE)
  known <- list(n = "28", m = "4", alpha = "3")
  n_way <- 0
  for (d in names(FIND_PARAMETER)) for (w in names(FIND_PARAMETER[[d]]$ways)) {
    K <- known[intersect(names(known), names(find_dist(d)$params))]
    r <- find_from_raw(d, w, ex, K)
    expect_equal(r$got, r$want, tolerance = 1e-9, info = paste(d, w))
    expect_lte(length(r$lines), 4)
    # Teksten til feltet giver samme tal som boksen
    expect_equal(parse_num(r$text), r$value, tolerance = 1e-9, info = paste(d, w))
    n_way <- n_way + 1
  }
  expect_equal(n_way, 22)
})

test_that("tomme felter giver ingenting, og ugyldige giver en fejl ved feltet", {
  expect_null(fp("exponential", "mean", w = ""))
  expect_null(fp("poisson", "events", A = "500", span = "1", per = NULL))
  bad <- function(field, msg, ...) {
    e <- tryCatch(fp(...), find_error = identity)
    expect_s3_class(e, "find_error"); expect_identical(e$field, field); expect_match(conditionMessage(e), msg, fixed = TRUE)
  }
  bad("w", "greater than 0", "exponential", "mean", w = "0")
  bad("w", "greater than 0", "exponential", "mean", w = "-2")
  bad("w", "Unknown name", "exponential", "mean", w = "abc")
  bad("A", "greater than 0", "poisson", "events", A = "-1", span = "", per = "")
  bad("w", "The average must be at least 1, because X counts trials", "geometric", "mean", w = "0.5", fail = FALSE)
  bad("w", "The average must be at least 4 (m), because X counts trials", "pascal", "mean", w = "3", fail = FALSE, known = list(m = "4"))
  bad("w", "n = 28", "binomial", "mean", w = "30", known = list(n = "28"))
  bad("q", "between 0 and 1", "exponential", "tail", t = "2", q = "1")
  bad("pct", "100", "bernoulli", "percent", pct = "130")
  bad("k", "at least 1", "bernoulli", "oneof", k = "0.5")
  bad("", "field m above", "pascal", "mean", w = "20", fail = FALSE, known = list(m = "x"))
})

test_that("enheden kan ikke bryde ud af teksten", {
  r <- fp("exponential", "mean", w = "2", unit = "<b>x</b>\\(y\\)")
  h <- as.character(find_lines_tag(r))
  expect_false(grepl("<b>", h, fixed = TRUE))
  expect_false(grepl("\\(y", h, fixed = TRUE))
})

test_that("boksen vises kun for de syv fordelinger, med de valg der passer", {
  expect_setequal(names(FIND_PARAMETER), c("poisson", "exponential", "gamma", "geometric", "pascal", "binomial", "bernoulli"))
  ns <- NS("fp")
  expect_null(find_param_box(ns, "normal")); expect_null(find_param_box(ns, "uniform"))
  h <- as.character(find_param_box(ns, "geometric"))
  expect_match(h, "Find p from the problem text", fixed = TRUE)
  expect_match(h, "counts failures before the success", fixed = TRUE)
  expect_false(grepl("the median", h, fixed = TRUE))
  expect_false(grepl("<details[^>]* open", h))
})

test_that("modulet: feltet ændres kun ved tryk på knappen", {
  skip_if_not_installed("shiny")
  calls <- list()
  dist <- shiny::reactiveVal("geometric"); raw <- shiny::reactiveVal(list(p = "0.3"))
  shiny::testServer(find_param_server, args = list(dist = dist, raw = raw, set = function(par, text) calls[[length(calls) + 1]] <<- c(par, text)), {
    session$setInputs(way_geometric = "mean", geometric_mean_w = "4", geometric_mean_fail = FALSE)
    expect_equal(found()$value, 1 / 4)
    expect_length(calls, 0)
    expect_match(output$status$html, "Not used yet", fixed = TRUE)
    session$setInputs(use_geometric = 1)
    expect_identical(calls, list(c("p", "1/4")))
    raw(list(p = "1/4")); session$flushReact()
    expect_match(output$status$html, "The field p has this value", fixed = TRUE)
    session$setInputs(geometric_mean_w = "5")
    expect_length(calls, 1)
    expect_match(output$status$html, "Not used yet", fixed = TRUE)
    # Fejl i boksen: intet resultat, og knappen gør ingenting
    session$setInputs(geometric_mean_w = "0.5", use_geometric = 2)
    expect_s3_class(found(), "find_error")
    expect_length(calls, 1)
    # En anden fordeling: de gamle felter bruges ikke
    dist("normal"); session$flushReact()
    expect_null(found())
  })
})

test_that("λ-feltet med gennemsnittet i giver en advarsel", {
  shiny::testServer(find_param_server, args = list(dist = function() "exponential", raw = function() list(lambda = "2.5"), set = function(...) NULL), {
    session$setInputs(way_exponential = "mean", exponential_mean_w = "2.5")
    expect_match(output$status$html, "the average, not the rate", fixed = TRUE)
  })
})
