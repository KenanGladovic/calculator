# Egen tæthed: CDF'en i syv trin (definition, tilfælde, ét tilfælde pr. stykke, gaffelforskrift, kontrol)

# Trinnet med stamfunktionen i tilfælde k (første stykke som standard)
cdf_trin <- function(r, k = 1) {
  i <- which(vapply(r$steps, function(s) grepl("part of the area", s$text %||% ""), TRUE))
  if (length(i) >= k) r$steps[[i[k]]]$tex else NA_character_
}
alle_tex <- function(r) paste(vapply(flat_steps(r$steps), function(s) s$tex %||% "", ""), collapse = "\n")
alle_tekst <- function(r) paste(vapply(flat_steps(r$steps), function(s) s$text %||% "", ""), collapse = "\n")
trin_nr <- function(r, pat) which(vapply(r$steps, function(s) grepl(pat, s$text %||% "", fixed = TRUE), TRUE))[1]
# De syv trin som rækkefølgen af deres første ord
cdf_orden <- function(r) {
  keys <- c(def = "Definition", why = "so there", c1 = "no area yet", c2 = "part of the area", c3 = "all of the area",
            all = "All cases together", check = "Check, not needed in the answer")
  vapply(keys, function(k) trin_nr(r, k), 0L)
}
S25 <- "x + 1 if -1 < x <= 0\nx if 0 < x < 1"

test_that("3x^2 på (0, 1): de syv trin i rækkefølge, og F er uændret", {
  r <- solve_custom_cont("3*x^2", 0, 1)
  o <- cdf_orden(r)
  expect_false(any(is.na(o)))
  expect_true(all(diff(o) == 1))
  expect_identical(r$steps[[o[["def"]]]]$tex, "F_X(x) = P(X \\le x) = \\int_{-\\infty}^{x} f_X(t)\\,dt")
  expect_match(r$steps[[o[["def"]]]]$text, "the area under the PDF to the left of \\(x\\)", fixed = TRUE)
  expect_match(r$steps[[o[["def"]]]]$text, "integration variable is called \\(t\\)", fixed = TRUE)
  expect_match(r$steps[[o[["why"]]]]$text, "\\(f_X\\) is 0 outside \\((0, 1)\\), so there are three cases, depending on where \\(x\\) lies.", fixed = TRUE)
  expect_identical(r$steps[[o[["c1"]]]]$tex, "F_X(x) = \\int_{-\\infty}^{x} 0\\,dt = 0")
  tx <- cdf_trin(r)
  expect_match(tx, "F_X(x) = \\int_{-\\infty}^{0} 0\\,dt + \\int_{0}^{x} 3{t}^{2}\\,dt = \\left[{t}^{3}\\right]_{0}^{x}", fixed = TRUE)
  expect_true(endsWith(tx, "= {x}^{3}"))
  expect_identical(r$steps[[o[["c3"]]]]$tex, "F_X(x) = \\int_{0}^{1} f_X(t)\\,dt + \\int_{1}^{x} 0\\,dt = 1 + 0 = 1")
  expect_identical(r$steps[[o[["all"]]]]$tex, "F_X(x) = \\begin{cases} 0 & x \\le 0 \\\\ {x}^{3} & 0 < x < 1 \\\\ 1 & x \\ge 1 \\end{cases}")
  expect_match(r$steps[[o[["check"]]]]$tex, "\\frac{d}{dx}\\Big({x}^{3}\\Big) = 3{x}^{2}, \\qquad F_X(0) = 0, \\quad F_X(1) = 1", fixed = TRUE)
  # Figuren ved definitionen: SVG med skraveret areal, og ingen netværkskald
  fig <- r$steps[[o[["def"]]]]$figure
  expect_match(fig, "^<svg")
  expect_match(fig, "url(#cdf-hatch)", fixed = TRUE)
  expect_false(grepl("http", sub('xmlns="[^"]*"', "", fig), fixed = TRUE))
  # Genkendelsen og integrationsreglerne er foldet ind under case 2
  sub <- r$steps[[o[["c2"]]]]$sub
  expect_false(is.null(sub))
  expect_true(any(grepl("Recognize the distribution", vapply(sub$steps, function(s) s$text %||% "", ""), fixed = TRUE)))
  expect_false(any(grepl("Recognize the distribution", vapply(r$steps, function(s) s$text %||% "", ""), fixed = TRUE)))
  # E[X], E[X²] og Var(X) står i deres egen foldede gruppe efter CDF'en
  i_m <- which(vapply(r$steps, function(s) grepl("Expected value, second moment", s$sub$summary %||% ""), TRUE))
  expect_length(i_m, 1)
  expect_gt(i_m, o[["check"]])
  expect_false(any(grepl("^E\\[X\\] =", vapply(r$steps, function(s) s$tex %||% "", ""))))
  expect_equal(v(r, 1), 3 / 4)
})

test_that("2e^{-2x} på (0, ∞): case 3 falder væk, F = 1 - e^{-2x}", {
  r <- solve_custom_cont("2*exp(-2*x)", 0, Inf)
  o <- cdf_orden(r)
  expect_true(is.na(o[["c3"]]))
  expect_match(r$steps[[o[["why"]]]]$text, "so there are two cases", fixed = TRUE)
  expect_match(cdf_trin(r), "\\left[-e^{-2t}\\right]_{0}^{x} = -e^{-2x} - (-1) = 1 - e^{-2x}", fixed = TRUE)
  expect_identical(r$steps[[o[["all"]]]]$tex, "F_X(x) = \\begin{cases} 0 & x \\le 0 \\\\ 1 - e^{-2x} & x > 0 \\end{cases}")
  expect_match(alle_tex(r), "\\lim_{x \\to \\infty} F_X(x) = 1", fixed = TRUE)
  expect_false(grepl("x \\ge \\infty", alle_tex(r), fixed = TRUE))
  # Svaret F_X(x) er det samme som før (genkendt Exponential)
  expect_match(ans(r, "F_X(x)"), "e^{-2x}", fixed = TRUE)
})

test_that("Sommer 2025 Opg 11: ét tilfælde pr. stykke, arealet fra det forrige stykke lægges til", {
  r <- solve_custom_cont(S25, 0, 1)
  o <- cdf_orden(r)
  expect_match(r$steps[[o[["why"]]]]$text, "so there are four cases", fixed = TRUE)
  expect_match(cdf_trin(r, 1), "\\int_{-1}^{x} (t + 1)\\,dt = \\left[\\frac{1}{2}{t}^{2} + t\\right]_{-1}^{x}", fixed = TRUE)
  expect_true(endsWith(cdf_trin(r, 1), "= \\frac{1}{2}{x}^{2} + x + \\frac{1}{2}"))
  i2 <- which(vapply(r$steps, function(s) grepl("part of the area", s$text %||% ""), TRUE))[2]
  expect_match(r$steps[[i2]]$text, "the pieces to the left give \\(F_X(0) = \\frac{1}{2}\\)", fixed = TRUE)
  expect_match(cdf_trin(r, 2), "\\int_{-\\infty}^{0} f_X(t)\\,dt + \\int_{0}^{x} t\\,dt = \\frac{1}{2} + \\left[\\frac{1}{2}{t}^{2}\\right]_{0}^{x}", fixed = TRUE)
  expect_true(endsWith(cdf_trin(r, 2), "= \\frac{1}{2}{x}^{2} + \\frac{1}{2}"))
  expect_identical(r$steps[[o[["all"]]]]$tex,
    "F_X(x) = \\begin{cases} 0 & x \\le -1 \\\\ \\frac{1}{2}{x}^{2} + x + \\frac{1}{2} & -1 < x \\le 0 \\\\ \\frac{1}{2}{x}^{2} + \\frac{1}{2} & 0 < x < 1 \\\\ 1 & x \\ge 1 \\end{cases}")
  expect_match(r$steps[[o[["c3"]]]]$tex, "\\int_{-1}^{1} f_X(t)\\,dt + \\int_{1}^{x} 0\\,dt = 1", fixed = TRUE)
  # Formlerne passer med den numeriske CDF (det spørgsmål, der svarer til F(x))
  r2 <- solve_custom_cont(S25, 0, 1, questions = list(list(type = "point", a = "-0.5"), list(type = "point", a = "0.5")))
  expect_equal(ans(r2, "F_X(-0.5)"), 0.125, tolerance = 1e-9)
})

test_that("hul mellem stykkerne: et konstant tilfælde", {
  r <- solve_custom_cont("1/2 if 0 < x < 1; 1/2 if 2 < x < 3", 0, 1)
  expect_match(alle_tekst(r), "no new area, because the PDF is 0 here", fixed = TRUE)
  expect_match(alle_tex(r), "\\frac{1}{2} & 1 < x < 2", fixed = TRUE)
})

test_that("x - x^3/4 på (0, 2) og 2x/3 på (1, 2): stamfunktion med G(a) ≠ 0", {
  tx <- cdf_trin(solve_custom_cont("x - x^3/4", 0, 2))
  expect_match(tx, "\\left[\\frac{1}{2}{t}^{2} - \\frac{1}{16}{t}^{4}\\right]_{0}^{x}", fixed = TRUE)
  expect_true(endsWith(tx, "= \\frac{1}{2}{x}^{2} - \\frac{1}{16}{x}^{4}"))
  r <- solve_custom_cont("2*x/3", 1, 2)
  expect_match(cdf_trin(r), "\\left[\\frac{1}{3}{t}^{2}\\right]_{1}^{x}", fixed = TRUE)
  expect_true(endsWith(cdf_trin(r), "= \\frac{1}{3}{x}^{2} - \\frac{1}{3}"))
  expect_match(alle_tex(r), "F_X(1) = 0, \\quad F_X(2) = 1", fixed = TRUE)
})

test_that("a = -Inf: case 1 falder væk, og grænseværdien i stedet for G(a)", {
  r <- solve_custom_cont("exp(x)", -Inf, 0)
  expect_true(is.na(cdf_orden(r)[["c1"]]))
  tx <- cdf_trin(r)
  expect_match(tx, "F_X(x) = \\int_{-\\infty}^{x} e^{t}\\,dt", fixed = TRUE)
  expect_match(tx, "\\lim_{t \\to -\\infty} e^{t}", fixed = TRUE)
  expect_true(endsWith(tx, "= e^{x}"))
})

test_that("ingen pæn stamfunktion: kun det opstillede integral og ingen kontrol", {
  r <- solve_custom_cont("exp(-x^2)/sqrt(pi)", -Inf, Inf)
  tx <- cdf_trin(r)
  expect_match(tx, "F_X(x) = \\int_{-\\infty}^{x}", fixed = TRUE)
  expect_false(grepl("\\left[", tx, fixed = TRUE))
  expect_match(alle_tekst(r), "no antiderivative", fixed = TRUE)
  expect_match(alle_tekst(r), "only one case", fixed = TRUE)
  expect_true(is.na(cdf_orden(r)[["check"]]))
})

test_that("c findes først og sættes ind i stamfunktionen", {
  r <- solve_custom_cont("c*x^2", 0, 1)
  expect_match(cdf_trin(r), "\\left[{t}^{3}\\right]_{0}^{x}", fixed = TRUE)
  expect_lt(trin_nr(r, "A PDF must integrate to 1"), trin_nr(r, "Definition"))
})

# Spørgsmålstypen "eg": E[(g(X))^2] som eget trin og tallene i variansen
eg_res <- function(f, g) solve_custom_cont(f, 0, 1, questions = list(list(type = "eg", a = g)))

test_that("eg: 3x^2 på (0, 1) med g(x) = 3x^3 giver 1.5, 3 og 0.75", {
  r <- eg_res("3*x^2", "3*x^3")
  expect_equal(c(ans(r, "E[3{X}^{3}]"), ans(r, "{Var}(3{X}^{3})")), c(1.5, 0.75))
  tx <- alle_tex(r)
  expect_match(tx, "E[(3{X}^{3})^2] = \\int_{0}^{1} (3{x}^{3})^2 \\cdot f_X(x)\\,dx = 3", fixed = TRUE)
  expect_match(tx, "= E[(3{X}^{3})^2] - (E[3{X}^{3}])^2 = 3 - 1.5^2 = 0.75", fixed = TRUE)
  expect_true(all(c("Eg  <- integrate(function(x) (3*x^3) * f(x), lo, hi)$value",
                    "Eg2 <- integrate(function(x) (3*x^3)^2 * f(x), lo, hi)$value",
                    "Eg2 - Eg^2   # Var(g(X))") %in% r$code))
})

test_that("eg: 2x på (0, 1) med g(x) = 1/x giver E = 2 og uendelig varians", {
  r <- eg_res("2*x", "1/x")
  expect_equal(c(ans(r, "E[\\frac{1}{X}]"), ans(r, "{Var}(\\frac{1}{X})")), c(2, Inf))
  expect_match(alle_tekst(r), "diverges", fixed = TRUE)
  expect_match(alle_tex(r), "\\;\\Rightarrow\\; \\operatorname{Var}(\\frac{1}{X}) = \\infty", fixed = TRUE)
  expect_false(any(grepl("Eg2 <- integrate", r$code, fixed = TRUE)))
  expect_true(any(grepl("^# E\\[\\(g\\(X\\)\\)\\^2\\] = Inf", r$code)))
})
