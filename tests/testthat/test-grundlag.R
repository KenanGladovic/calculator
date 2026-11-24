# Grundlaget: indlæsning af input, formatering og noter

test_that("input accepterer brøker, komma og lister", {
  expect_equal(parse_num("1/3"), 1 / 3)
  expect_equal(parse_num("0,25"), 0.25)
  expect_equal(parse_vec("1:3, 5"), c(1, 2, 3, 5))
  expect_equal(parse_vec("0,5; 0,25; 0,25"), c(0.5, 0.25, 0.25))
  expect_error(parse_num("system('ls')"), "not allowed")
  expect_error(make_fun("2x"), "\\*")
})

test_that("to_tex og brøker", {
  expect_equal(to_tex("c*x^2"), "c \\cdot {x}^{2}")
  expect_equal(frac_tex(0.375), "\\frac{3}{8}")
  expect_null(frac_tex(pi))
})

test_that("parametre forveksles ikke (P$m vs P$mu)", {
  P <- parse_params(CONT_DISTS$normal, list(mu = "0", sigma2 = "1"))
  expect_equal(P$mu, 0)
})

test_that("noterne indlæses, og matematik overlever markdown", {
  expect_gt(length(NOTES), 20)
  expect_true(all(c("bayes", "normal", "diskrete-fordelinger") %in% names(NOTES)))
  expect_match(NOTES$bayes$html, "\\\\frac", fixed = FALSE)
  expect_false(grepl("MATHTOKEN|CODETOKEN", paste(sapply(NOTES, `[[`, "html"), collapse = "")))
  expect_match(NOTES[["r-kontinuert"]]$html, "\\$value", fixed = FALSE)
})

test_that("ugesedlernes sætninger: noter uden [IPSR]-linje og navngivet i mellemregningerne", {
  for (id in c("distributiv", "saetning-a", "saetning-a2", "uafh-generelt", "saetning-b", "saetning-c", "median", "gamma-funktion", "analyse",
              "saetning-d", "saetning-e", "saetning-f")) {
    expect_false(is.null(NOTES[[id]]), info = id)
    expect_match(NOTES[[id]]$html, "Ugeseddel", fixed = TRUE, info = id)
  }
  txt <- function(r) paste(vapply(r$steps, function(s) s$text %||% "", ""), collapse = " ")
  r <- solve_transform("3*x^2", 0, 1, "-1/2*log(x)")
  expect_match(txt(r), "Ugeseddel 6, Theorem 4.1′", fixed = TRUE)
  r <- solve_joint_pdf("y", "0 <= x <= 2, 0 <= y <= 1")
  expect_match(txt(r), "Independence in general", fixed = TRUE)
  d <- function(dist, ...) list(kind = "dist", dist = dist, P = list(...))
  r <- solve_cov("x - y^2", "x + y^2", "fordelinger", dists = list(x = d("exponential", lambda = 1), y = d("exponential", lambda = 2)))
  expect_match(txt(r), "Sætning A′", fixed = TRUE)
  expect_match(txt(r), "The Γ function", fixed = TRUE)
})

test_that("felter: tegn kopieret fra PDF (−, ×, ≤, ², ∼) oversættes", {
  expect_identical(norm_math("Var(2*X − Y) == 3"), "Var(2*X - Y) == 3")
  expect_identical(norm_math("X² ≤ 2·Y – 1 ≠ 0"), "X^2 <= 2*Y - 1 != 0")
  expect_identical(norm_math("X ∼ N(0, 1)"), "X ~ N(0, 1)")
  expect_equal(parse_num("2 × 3 − 1"), 5)
  r <- solve_mc("X ∼ N(0, 1)\nY ~ N(0, 1)\nuafhængige: X, Y", "1: Var(2*X − Y) == 5\n2: Var(2*X − Y) == 3", N = 1e4)
  expect_match(ans(r, "Certainly true"), "(1)", fixed = TRUE)
  expect_match(ans(r, "Certainly false"), "(2)", fixed = TRUE)
})

test_that("felter: χ²- og t-fraktiler må bruges (stats::qt, ikke registrets qt)", {
  expect_equal(parse_num("35*12.5/qchisq(0.975, 35)"), 35 * 12.5 / stats::qchisq(0.975, 35))
  expect_equal(parse_num("qt(0.975, 35)"), stats::qt(0.975, 35))
  expect_equal(parse_num("1 - pchisq(40, 35)"), 1 - stats::pchisq(40, 35))
  expect_equal(parse_num("pt(2, 10)"), stats::pt(2, 10))
})

test_that("alle statistikfunktioner på listen kan bruges i felterne (pbinom gav en rå R-fejl)", {
  expect_equal(parse_num("1 - pbinom(2, 41, 0.02)"), 1 - pbinom(2, 41, 0.02))
  expect_equal(parse_num("pnorm(1.96)"), pnorm(1.96))
  expect_equal(parse_num("dpois(2, 3)"), dpois(2, 3))
  expect_equal(parse_num("qt(0.975, 10)"), stats::qt(0.975, 10))
  # Alle funktioner på listen, der findes i stats, er bundet
  expect_true(all(vapply(intersect(SAFE_FUNS, getNamespaceExports("stats")), exists, logical(1), envir = SAFE_ENV, inherits = FALSE)))
})

test_that("R-koden vises med én sætning pr. linje (tidy_code)", {
  expect_equal(tidy_code("n <- length(x); xbar <- mean(x); s <- sd(x)"),
               c("n <- length(x)", "xbar <- mean(x)", "s <- sd(x)"))
  # En kommentar til hele linjen kommer på sin egen linje over sætningerne
  expect_equal(tidy_code("px <- rowSums(joint); py <- colSums(joint)   # marginaler"),
               c("# marginaler", "px <- rowSums(joint)", "py <- colSums(joint)"))
  # Semikolon i en kommentar eller i tekst deles ikke, og en linje med én sætning er uændret
  expect_equal(tidy_code("S <- matrix(c(1, 0, 0, 1), 2)   # Var(X), Cov; Cov, Var(Y)"),
               "S <- matrix(c(1, 0, 0, 1), 2)   # Var(X), Cov; Cov, Var(Y)")
  expect_equal(tidy_code("cat(\"a; b\")"), "cat(\"a; b\")")
  # En krop { a; b } på én linje skrives ud med indrykning, også inde i en funktion med indrykning
  expect_equal(tidy_code("  ell <- function(t) { s <- sum(x); s * log(t) }"),
               c("  ell <- function(t) {", "    s <- sum(x)", "    s * log(t)", "  }"))
  # Flere elementer og linjeskift i et element
  expect_equal(tidy_code(c("a <- 1; b <- 2", "c <- 3\nd <- 4; e <- 5")),
               c("a <- 1", "b <- 2", "c <- 3", "d <- 4", "e <- 5"))
})
