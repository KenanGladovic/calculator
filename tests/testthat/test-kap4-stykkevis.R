# Stykkevis PDF skrevet som "udtryk if betingelse" på Egen tæthed (ccont) og Transformation (trans)

alle_tex_pw <- function(r) paste(vapply(flat_steps(r$steps), function(s) s$tex %||% "", ""), collapse = "\n")
pw_fejl <- function(txt) tryCatch({ parse_piecewise(txt); "" }, error = conditionMessage)

S25_NY <- "x + 1 if -1 < x <= 0\nx if 0 < x < 1"
S25_GAMMEL <- "(x <= 0)*(x + 1) + (x > 0)*x"

test_that("oversættelsen til den nuværende form", {
  pw <- parse_piecewise(S25_NY)
  expect_identical(pw$expr, "(-1 < x & x <= 0)*(x + 1) + (0 < x & x < 1)*(x)")
  expect_equal(c(pw$lo, pw$hi), c(-1, 1))
  expect_equal(pw$breaks, c(-1, 0, 1))
  # ; som skilletegn, hvis, og "0 otherwise"/"0 ellers" ignoreres
  expect_identical(parse_piecewise("x + 1 hvis -1 < x <= 0; x if 0 < x < 1; 0 otherwise")$expr, pw$expr)
  expect_identical(parse_piecewise("x + 1 if -1 < x <= 0\nx if 0 < x < 1\n0 ellers")$expr, pw$expr)
  # Ikke stykkevis: NULL, så det gamle input bruges uændret
  expect_null(parse_piecewise("3*x^2"))
  expect_null(parse_piecewise(S25_GAMMEL))
  expect_null(parse_piecewise("ifelse(x <= 0, x + 1, x)"))
})

test_that("Sommer 2025 Opg 11: E[X] = 1/6, og nyt og gammelt input giver samme svar", {
  ny <- solve_custom_cont(S25_NY, 0, 1, questions = list(list(type = "prob", a = "x <= 0"), list(type = "eg", a = "x*abs(x)")))
  gl <- solve_custom_cont(S25_GAMMEL, -1, 1, questions = list(list(type = "prob", a = "x <= 0"), list(type = "eg", a = "x*abs(x)")))
  expect_equal(v(ny, 1), 1 / 6, tolerance = 1e-9)
  vals <- function(r) unlist(Filter(is.numeric, lapply(r$answers, `[[`, "value")))
  expect_equal(vals(ny), vals(gl), tolerance = 1e-8)
  tx <- alle_tex_pw(ny)
  expect_match(tx, "f_X(x) = \\begin{cases} x + 1 & -1 < x \\le 0 \\\\ x & 0 < x < 1 \\\\ 0 & \\text{otherwise} \\end{cases}",
               fixed = TRUE)
  expect_match(tx, "E[X] = \\int_{-1}^{1} x \\cdot f_X(x)\\,dx = \\int_{-1}^{0} x \\cdot (x + 1)\\,dx + \\int_{0}^{1} x \\cdot x\\,dx", fixed = TRUE)
})

test_that("Sommer 2025 Opg 11: Y = |X| er Uniform(0, 1), nyt og gammelt input", {
  ny <- solve_transform(S25_NY, 0, 1, "abs(x)")
  gl <- solve_transform(S25_GAMMEL, -1, 1, "abs(x)")
  expect_match(alle_tex_pw(ny), "Uniform", fixed = TRUE)
  vals <- function(r) unlist(Filter(is.numeric, lapply(r$answers, `[[`, "value")))
  expect_equal(vals(ny), vals(gl), tolerance = 1e-8)
  expect_identical(vapply(ny$answers, `[[`, "", "label"), vapply(gl$answers, `[[`, "", "label"))
})

test_that("hul mellem stykkerne: f = 0 dér", {
  r <- solve_custom_cont("1/2 if 0 < x < 1; 1/2 if 2 < x < 3", 0, 1,
                         questions = list(list(type = "interval", a = "1", b = "2"), list(type = "point", a = "2.5")))
  expect_equal(v(r, 1), 1.5, tolerance = 1e-9)
  expect_equal(ans(r, "P(1 < X < 2)"), 0, tolerance = 1e-12)
  expect_equal(ans(r, "F_X(2.5)"), 0.75, tolerance = 1e-9)
  expect_match(alle_tex_pw(r), "\\int_{0}^{1} x \\cdot \\frac{1}{2}\\,dx + \\int_{2}^{3} x \\cdot \\frac{1}{2}\\,dx", fixed = TRUE)
})

test_that("uendelig grænse: 2*exp(-2*x) if x > 0", {
  pw <- parse_piecewise("2*exp(-2*x) if x > 0")
  expect_equal(c(pw$lo, pw$hi), c(0, Inf))
  r <- solve_custom_cont("2*exp(-2*x) if x > 0", -5, 5)
  expect_equal(v(r, 1), 0.5, tolerance = 1e-9)
  expect_equal(v(r, 2), 0.25, tolerance = 1e-9)
  expect_match(alle_tex_pw(r), "0 & \\text{otherwise}", fixed = TRUE)
  r2 <- solve_custom_cont("exp(x) if -Inf < x < 0", 0, 1)
  expect_equal(v(r2, 1), -1, tolerance = 1e-9)
})

test_that("almindeligt input virker uændret: 3*x^2 fra 0 til 1", {
  r <- solve_custom_cont("3*x^2", 0, 1)
  expect_equal(v(r, 1), 3 / 4)
  expect_false(grepl("otherwise", alle_tex_pw(r), fixed = TRUE))
})

test_that("klare fejl", {
  expect_match(pw_fejl("x if 0 < x < 1\n1 if 0.5 < x < 2"), "overlap", fixed = TRUE)
  expect_match(pw_fejl("x if 0 < x < 1\n2*x if"), "condition", fixed = TRUE)
  expect_match(pw_fejl("x if 0 < y < 1"), "Cannot read the condition", fixed = TRUE)
  expect_match(pw_fejl("x if 0 < x < 1\n2*x"), "if", fixed = TRUE)
  areal <- tryCatch(solve_custom_cont("x if 0 < x < 1", 0, 1), error = conditionMessage)
  expect_match(areal, "integrates to 0.5", fixed = TRUE)
  neg <- tryCatch(solve_custom_cont("x if -1 < x < 1", 0, 1), error = conditionMessage)
  expect_match(neg, "negative", fixed = TRUE)
})
