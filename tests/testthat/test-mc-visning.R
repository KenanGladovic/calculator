# Multiple choice: "Read as" under felterne, hjælpens eksempler og noten "From the text to a claim"

mcv_errors <- function(rows) Filter(function(r) !is.null(r$error), rows)
mcv_verdicts <- function(r) setNames(vapply(r$mc, `[[`, "", "verdict"), vapply(r$mc, `[[`, "", "txt"))

MCV_CLAIM_SCEN <- paste("X ~ Poisson(1)", "Y ~ Poisson(3)", "Z ~ N(0, 1)", "W ~ Poisson(2)", "V ~ Exponential(theta)",
                        "independent: X, Y, Z, W, V", "parameter theta > 0", "parameter n large", sep = "\n")
# Et udtryk uden sammenligning (fx P(X <= 3) fra noten) prøves som en påstand ">= 0"
mcv_as_claim <- function(t) {
  e <- mc_claim_lang(t)
  f <- if (is.call(e)) as.character(e[[1]]) else ""
  if (f %in% c("==", "!=", "<", "<=", ">", ">=", "~", "uafh", "samme", "kontinuert", "diskret")) t else paste(t, ">= 0")
}

test_that("The example on the page is read as shown", {
  rows <- mc_view_scenario(MC_EXAMPLE_SCEN)
  expect_length(mcv_errors(rows), 0)
  expect_match(rows[[1]]$tex, "X \\sim N(2, 9)", fixed = TRUE)
  expect_match(rows[[1]]$note, "variance \\(9\\), sd \\(3\\)", fixed = TRUE)
  expect_match(rows[[4]]$note, "independent", fixed = TRUE)
  cl <- mc_view_claims(MC_EXAMPLE_CLAIMS, MC_EXAMPLE_SCEN)
  expect_length(cl, 10)
  expect_length(mcv_errors(cl), 0)
  expect_equal(cl[[3]]$nr, "3")
  expect_match(cl[[3]]$tex, "\\text{quantile}(Z, 0.5) = 0", fixed = TRUE)
})

test_that("Joint table, piecewise CDF, derived variable and parameter", {
  rows <- mc_view_scenario(paste("(X, Y) table:", "    -1    0", "0   0.2   0.3", "1   0.1   0.4", "Z = X * |Y|",
                                 "W cdf:", "  0, x <= 0", "  x^3/8, 0 < x < 2", "  1, x >= 2", "parameter s > 0",
                                 "T ~ Exponential(s)", sep = "\n"))
  expect_length(mcv_errors(rows), 0)
  expect_false(is.null(rows[[1]]$table))
  expect_equal(rows[[1]]$table[3, 4], "1")               # summen i hjørnet
  expect_match(rows[[3]]$tex, "F_{W}(x) = \\begin{cases}", fixed = TRUE)
  expect_match(rows[[3]]$tex, "0 < x < 2", fixed = TRUE)
  expect_match(rows[[4]]$note, "several values are tried", fixed = TRUE)
  expect_match(rows[[5]]$note, "mean \\(\\frac{1}{s}\\)", fixed = TRUE)
  # Ikke erklæret uafhængige, men derived variables giver ingen falsk advarsel
  last <- rows[[length(rows)]]$note
  expect_match(last, "Not declared independent", fixed = TRUE)
  expect_false(grepl("Z and", last, fixed = TRUE))
})

test_that("One bad line among good lines: only that line is marked", {
  rows <- mc_view_scenario("X ~ N(0, 1)\nY ~ Foo(2)\nZ ~ Poisson(1)\nindependent: X, Z")
  err <- mcv_errors(rows)
  expect_length(err, 1)
  expect_equal(err[[1]]$raw, "Y ~ Foo(2)")
  cl <- mc_view_claims("1: E(X) == 0\n2: Corr(X, Z) == 0\n3: Covv(X, Z) < 0\n4: P(Q > 0) == 1\n5: P(1 <= X <= 2) > 0", "X ~ N(0, 1)\nZ ~ Poisson(1)")
  expect_length(mcv_errors(cl), 2)
  expect_match(cl[[3]]$error, "Did you mean Cov?", fixed = TRUE)
  expect_equal(cl[[4]]$unknown, "Q")
  expect_null(cl[[2]]$error)
  expect_match(cl[[2]]$note, "uncorrelated", fixed = TRUE)
  # En fejl i scenariet skjuler ikke påstandene
  expect_length(mc_view_claims("1: E(X) == 0", "X ~ N(0, "), 1)
})

test_that("User text is escaped in the HTML", {
  html <- as.character(mc_view_ui(mc_view_claims("1: <script>alert(1)</script>\n2: <b>x</b> == 1", ""), "Read as"))
  expect_false(grepl("<script>", html, fixed = TRUE))
  expect_false(grepl("<b>x", html, fixed = TRUE))
  expect_match(html, "&lt;script&gt;", fixed = TRUE)
})

test_that("Events are shown with the events parser", {
  rows <- mc_view_scenario("events: A, B\nP(A) = 0.5\nP(A and B) = 0.2")
  expect_match(rows[[3]]$tex, "P(A \\cap B) = 0.2", fixed = TRUE)
  cl <- mc_view_claims("1: P(A or B) <= 0.7\n2: D subset A", "events: A, B")
  expect_equal(cl[[2]]$unknown, "D")
})

test_that("Every example in the help can be read", {
  mkv_s24 <- "markov:\n0 1 0 0 0 0\n0 0 0.3 0 0.7 0\n0.5 0 0 0.5 0 0\n0 0 0 0.1 0.9 0\n0 0 0 0.6 0.4 0\n0.15 0 0 0 0.8 0.05"
  base <- "X ~ N(0, 1)\nY ~ Poisson(1)\nZ ~ N(0, 1)"
  for (g in MC_HELP_SCEN) for (it in g$items) {
    ex <- it[2]
    scen <- if (g$title == "Derived variables") paste("X ~ N(0, 1)\nY ~ Poisson(1)", ex, sep = "\n")
            else if (g$title == "Independence") paste(base, ex, sep = "\n")
            else if (g$title == "Events" && !startsWith(ex, "events")) paste("events: A, B, C\nP(A) = 0.2\nP(B) = 0.6", ex, sep = "\n")
            else if (g$title == "Markov chains" && !startsWith(ex, "markov")) {
              if (grepl(":", ex)) paste("markov:\n0.5 0.5\n1 0", ex, sep = "\n") else paste("markov: any finite chain", ex, sep = "\n")
            } else ex
    expect_length(mcv_errors(mc_view_scenario(scen)), 0)
    if (g$title == "Events") expect_error(mce_scenario(scen), NA)
    else if (g$title == "Markov chains") expect_error(mkc_scenario(scen), NA) else expect_error(mc_parse_scenario(scen), NA)
  }
  for (g in MC_HELP_CLAIMS) for (it in g$items) {
    scen <- if (g$title == "Events") "events: A, B, C\nP(A) = 0.6\nP(B) = 0.2\nP(C) = 0.25"
            else if (g$title == "Markov chains" && grepl("\\bi\\b|irreducible then", it[2])) "markov: any finite chain"
            else if (g$title == "Markov chains") mkv_s24 else MCV_CLAIM_SCEN
    expect_length(mcv_errors(mc_view_claims(it[2], scen)), 0)
    r <- solve_mc(scen, it[2], N = 1e4)
    expect_false(r$mc[[1]]$verdict == "fejl", info = it[2])
  }
})

test_that("Every claim in the note 'From the text to a claim' can be read", {
  md <- readLines(file.path("..", "..", "notes", "10-multiple-choice.md"), encoding = "UTF-8")
  a <- grep("{#mc-oversaet}", md, fixed = TRUE); b <- grep("{#mc-regler}", md, fixed = TRUE)
  rows <- grep("^\\| ", md[a:b], value = TRUE)
  rows <- rows[!grepl("^\\| Text in the problem", rows)]
  write <- vapply(rows, function(r) strsplit(gsub("\\\\\\|", "\u00a6", r), "|", fixed = TRUE)[[1]][3], "", USE.NAMES = FALSE)
  codes <- gsub("\u00a6", "|", unlist(regmatches(write, gregexpr("`[^`]+`", write))))
  codes <- gsub("`", "", codes)
  claims <- codes[!startsWith(codes, "parameter")]
  expect_gt(length(claims), 20)
  r <- solve_mc(MCV_CLAIM_SCEN, paste(vapply(claims, mcv_as_claim, ""), collapse = "\n"), N = 1e4)
  v <- mcv_verdicts(r)
  expect_false(any(v == "fejl"), info = paste(names(v)[v == "fejl"], collapse = "; "))
  scen_lines <- codes[startsWith(codes, "parameter")]
  for (s in scen_lines) expect_length(mcv_errors(mc_view_scenario(paste(MCV_CLAIM_SCEN, s, sep = "\n"))), 0)
})

test_that("mc_tex writes the English names", {
  expect_match(mc_tex(mc_claim_lang("independent(X, Y)")), "\\text{independent}", fixed = TRUE)
  expect_match(mc_tex(mc_claim_lang("same(X, Y)")), "\\text{same distribution}", fixed = TRUE)
  expect_match(mc_tex(mc_claim_lang("continuous(X)")), "\\text{continuous}", fixed = TRUE)
  expect_match(mc_tex(mc_claim_lang("E(X | Y == 0) == 1")), "E[X \\mid Y = 0]", fixed = TRUE)
})
