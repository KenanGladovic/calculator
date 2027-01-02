# Multiple choice-tjek: blokke for CDF, PDF og stykkevise variable (30.12.2026)

blk <- function(txt) mc_scenario_blocks(norm_math(txt))
dom <- function(r) r$table$Dom

test_that("CDF-skabelonen bliver til cdf(formel, lo, hi)", {
  b <- blk("X cdf:\n  0, x <= 0\n  x^3/8, 0 < x < 2\n  1, x >= 2")
  expect_identical(b$text, "X ~ cdf(x^3/8, 0, 2)")
  expect_identical(b$info, "X: CDF → X ~ cdf(x^3/8, 0, 2)")
  # ≤ og ≥ virker også
  expect_identical(blk("X cdf:\n  0, x ≤ 0\n  x^3/8, 0 < x < 2\n  1, x ≥ 2")$text, "X ~ cdf(x^3/8, 0, 2)")
})

test_that("PDF-skabelonen, otherwise/ellers og en øvre grænse, der mangler", {
  expect_identical(blk("X pdf:\n  3*x^2, 0 < x < 1\n  0, otherwise")$text, "X ~ pdf(3*x^2, 0, 1)")
  expect_identical(blk("X pdf:\n  3*x^2, 0 < x < 1\n  0, ellers")$text, "X ~ pdf(3*x^2, 0, 1)")
  expect_identical(blk("X pdf:\n  exp(-x), x > 0\n  0, otherwise")$text, "X ~ pdf(exp(-x), 0, Inf)")
  r <- solve_mc("X pdf:\n  exp(-x), x > 0\n  0, otherwise", "1: E(X) == 1\n2: P(X > 1) == exp(-1)")
  expect_identical(dom(r), c("certainly true", "certainly true"))
})

test_that("flere midterstykker bliver til indlejrede ifelse", {
  b <- blk("X pdf:\n  x, 0 < x <= 1\n  2 - x, 1 < x < 2\n  0, otherwise")
  expect_identical(b$text, "X ~ pdf(ifelse(x <= 1, x, 2 - x), 0, 2)")
  expect_identical(dom(solve_mc(b$text, "1: E(X) == 1")), "certainly true")
})

test_that("stykkevis variabel: Y = { ... } bliver til ifelse", {
  b <- blk("X cdf:\n  0, x <= 0\n  x^3/8, 0 < x < 2\n  1, x >= 2\nY = {\n  1, X <= 1\n  0, X > 1\n}\nZ = X^3")
  expect_identical(b$text, "X ~ cdf(x^3/8, 0, 2)\nY = ifelse(X <= 1, 1, 0)\nZ = X^3")
  expect_identical(b$info[2], "Y: piecewise → Y = ifelse(X <= 1, 1, 0)")
  # Samme domme som den gamle syntaks (S26 reeksamen Opg 5)
  cl <- "6: Y ~ Bernoulli(1/2)\n7: P(Y == Y^2) == 1/32\n3: E(X) == 3/2"
  expect_identical(dom(solve_mc(b$text, cl)), dom(solve_mc("X ~ cdf(x^3/8, 0, 2)\nY = ifelse(X <= 1, 1, 0)\nZ = X^3", cl)))
  expect_identical(blk("Y = {\n  1, X <= 1\n  2, X <= 2\n  0, otherwise\n}")$text, "Y = ifelse(X <= 1, 1, ifelse(X <= 2, 2, 0))")
})

test_that("en CDF med kun konstante stykker bliver til en PMF", {
  b <- blk("X cdf:\n  0, x < 0\n  0.3, 0 <= x < 1\n  1, x >= 1")
  expect_identical(b$text, "X ~ pmf(c(0, 1), c(0.3, 0.7))")
  expect_match(b$info, "discrete", fixed = TRUE)
})

test_that("klare fejl for en CDF og en PDF, der ikke er gyldige", {
  err <- function(txt) tryCatch({ blk(txt); "" }, error = function(e) conditionMessage(e))
  expect_match(err("X cdf:\n  0, x <= 0\n  x/4, 0 < x < 2\n  1, x >= 2"), "jumps at x = 2", fixed = TRUE)
  expect_match(err("X cdf:\n  0.1, x <= 0\n  x, 0 < x < 1\n  1, x >= 1"), "0 at the bottom", fixed = TRUE)
  expect_match(err("X cdf:\n  0, x <= 0\n  x^2/2, 0 < x < 1\n  1/2, x >= 1"), "1 at the top", fixed = TRUE)
  expect_match(err("X cdf:\n  0, x <= 0\n  x*(3 - 2*x), 0 < x < 1\n  1, x >= 1"), "must be increasing", fixed = TRUE)
  expect_match(err("X pdf:\n  x - 1/2, 0 < x < 2\n  0, otherwise"), "negative", fixed = TRUE)
  expect_match(err("X pdf:\n  x^3/8, 0 < x < 2\n  0, otherwise"), "Did you mean cdf?", fixed = TRUE)
  expect_match(err("X pdf:\n  x, 0 < x < 1\n  0, otherwise"), "the area under the PDF is 0.5, not 1", fixed = TRUE)
  expect_match(err("X cdf:\n  0, x <= 0\n  x, 0 << x < 1\n  1, x >= 1"), "cannot read the condition", fixed = TRUE)
})

test_that("skabelonerne får ledige navne og kan læses", {
  expect_identical(mc_fill_template(MC_TEMPLATES$cdf$text, ""), sub("{A}", "X", MC_TEMPLATES$cdf$text, fixed = TRUE))
  t <- mc_fill_template(MC_TEMPLATES$cdf$text, MC_EXAMPLE_SCEN)
  expect_true(startsWith(t, "W cdf:"))
  expect_true(startsWith(mc_fill_template(MC_TEMPLATES$table$text, "X ~ N(0, 1)"), "(Y, Z) table:"))
  # Hver skabelon kan læses alene
  for (k in setdiff(names(MC_TEMPLATES), "piecewise")) {
    t <- mc_fill_template(MC_TEMPLATES[[k]]$text, "")
    # hændelser og Markovkæder læses af deres egne motorer (solve_mc_events, solve_mc_markov)
    if (mc_is_events(t) || mc_is_markov(t)) next
    expect_silent(mc_parse_scenario(t))
  }
  expect_true(all(vapply(c("events", "markov", "markov_arrows", "markov_any"), function(k)
    mc_is_events(MC_TEMPLATES[[k]]$text) || mc_is_markov(MC_TEMPLATES[[k]]$text), TRUE)))
  expect_silent(mc_parse_scenario(paste("X ~ N(0, 1)", mc_fill_template(MC_TEMPLATES$piecewise$text, "X ~ N(0, 1)"), sep = "\n")))
})
