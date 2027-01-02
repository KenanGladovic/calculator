# Joint PMF (table or formula), 2.1.2027: svarene i spørgsmålenes rækkefølge, standardfordeling med begrundelse,
# en oplyst PMF ("Given in the problem"), betinget PMF for alle x og uafhængighed.

lbls <- function(r) vapply(r$answers, `[[`, "", "label")
alltxt <- function(r) paste(vapply(flat_steps(r$steps), function(s) paste(s$heading %||% "", s$text %||% "", s$tex %||% ""), ""),
                            collapse = "\n")
V2324 <- "(2*x^2 + y^2 + 2*x^2*y + 1)/21"
Q2324 <- list(q5("prob", "x == -1 & y == 0"), q5("prob", "abs(x) == y"), q5("sdist", "Y"), q5("condyall", ""), q5("indepxy", ""))

test_that("Vinter 2023/24 opg. 2 med oplyst P_X: svarene i spørgsmålenes rækkefølge", {
  r <- solve_joint_pmf(c(-1, 0, 1), 0:1, p_expr = V2324, px = "(2*x^2 + 1)/7", questions = Q2324)
  expect_equal(v(r, 1), 1 / 7)
  expect_equal(v(r, 2), 13 / 21)
  expect_identical(r$answers[[3]]$label, "Y")
  expect_identical(r$answers[[3]]$rel, "\\sim")
  expect_identical(v(r, 3), "\\text{Bernoulli}(\\frac{2}{3})")
  expect_match(v(r, 4), "\\begin{cases} \\frac{1}{3} & y = 0 \\\\ \\frac{2}{3} & y = 1 \\end{cases}", fixed = TRUE)
  expect_match(v(r, 4), "\\text{ for all } x", fixed = TRUE)
  expect_identical(v(r, 5), "\\text{yes}")
  t <- alltxt(r)
  # P(A) med cellerne og deres værdier, brøk og decimaltal
  expect_match(t, "p(0, 0) + p(-1, 1) + p(1, 1) = \\frac{1}{21} + \\frac{6}{21} + \\frac{6}{21} = \\frac{13}{21} \\approx 0.619", fixed = TRUE)
  expect_match(t, "\\frac{1}{7} \\approx 0.1429", fixed = TRUE)
  # standardfordelingen i fire trin
  expect_match(t, "R_Y = \\{0, 1\\}", fixed = TRUE)
  expect_match(t, "only takes the values 0 and 1, so \\(Y\\) is a Bernoulli variable", fixed = TRUE)
  expect_match(t, "P_Y(0) &= \\frac{1}{3} = \\left(\\frac{2}{3}\\right)^{0}", fixed = TRUE)
  expect_match(t, "p = P(Y = 1) = \\frac{2}{3}", fixed = TRUE)
  # oplyst marginal bruges direkte
  expect_match(t, "Given in the problem", fixed = TRUE)
  # betinget PMF for alle x: én tabel, rækkerne summer til 1, og formlen
  st <- Filter(function(s) !is.null(s$table) && grepl("P_{Y|X}(y \\mid x)", s$text %||% "", fixed = TRUE), flat_steps(r$steps))
  expect_length(st, 1)
  tab <- st[[1]]$table
  expect_identical(nrow(tab), 3L)
  expect_true(all(tab[["Sum"]] == "1"))
  expect_true(any(grepl("(3/21)/(3/7) = 1/3", unlist(tab), fixed = TRUE)))
  expect_match(t, "= \\frac{2{x}^{2} + {y}^{2} + 2{x}^{2} \\cdot y + 1}{3\\left(2{x}^{2} + 1\\right)}", fixed = TRUE)
  # uafhængighed begrundet med den betingede PMF
  expect_match(t, "P_{Y|X}(y \\mid x) = P_Y(y)\\) for all \\(x\\) and \\(y\\), so \\(X\\) and \\(Y\\) are independent", fixed = TRUE)
  # overskrift pr. spørgsmål, resten foldet som "Also computed"
  h <- unlist(lapply(r$steps, `[[`, "heading"))
  expect_true(all(sprintf("Question %d", 1:5) %in% sub(":.*", "", h)))
  also <- Filter(function(s) !is.null(s$sub) && identical(s$sub$summary, "Also computed"), r$steps)
  expect_length(also, 1)
  expect_true(any(grepl("Cov}(X, Y)", lbls(r), fixed = TRUE)))
  # "Write this on paper" samler besvarelsen pr. spørgsmål
  pap <- Filter(function(s) !is.null(s$paper), r$steps)
  expect_length(pap, 1)
  expect_length(pap[[1]]$paper$lines, 5)
})

test_that("Vinter 2023/24 opg. 2 uden oplyst P_X giver de samme svar, og en forkert P_X giver en fejl", {
  r <- solve_joint_pmf(c(-1, 0, 1), 0:1, p_expr = V2324, questions = Q2324)
  expect_equal(v(r, 1), 1 / 7); expect_equal(v(r, 2), 13 / 21)
  expect_identical(v(r, 3), "\\text{Bernoulli}(\\frac{2}{3})")
  expect_identical(v(r, 5), "\\text{yes}")
  expect_false(grepl("Given in the problem", alltxt(r), fixed = TRUE))
  expect_error(solve_joint_pmf(c(-1, 0, 1), 0:1, p_expr = V2324, px = "(2*x^2 + 2)/7", questions = Q2324),
               "does not agree with the joint PMF at x = -1")
  # P_X som tal virker også
  r <- solve_joint_pmf(c(-1, 0, 1), 0:1, p_expr = V2324, px = "3/7, 1/7, 3/7", questions = Q2324)
  expect_equal(v(r, 2), 13 / 21)
})

test_that("hændelser må skrives med |x|, = og og/eller", {
  r <- solve_joint_pmf(c(-1, 0, 1), 0:1, p_expr = V2324,
                       questions = list(q5("prob", "|x| = y"), q5("prob", "x = -1 og y = 0"), q5("prob", "x = 1 or y = 1")))
  expect_equal(v(r, 1), 13 / 21); expect_equal(v(r, 2), 1 / 7)
  expect_equal(v(r, 3), 17 / 21, tolerance = 1e-12)
})

test_that("Vinter 2022/23 opg. 2: P(Y = y | |X| = 1) = P(Y = y), men Y og |X| er ikke uafhængige", {
  M <- parse_joint_table("0 0.02 0.05\n0.20 0.07 0.10\n0.09 0.03 0.06\n0.07 0.08 0.23", 4, 3)
  r <- solve_joint_pmf(c(-1, 0, 1, 2), c(1, 3, 7), M,
                       questions = list(q5("cond", "y == 1", "abs(x) == 1"), q5("cond", "y == 3", "abs(x) == 1"),
                                        q5("cond", "y == 7", "abs(x) == 1"), q5("indepxy", "abs(x)", "y")))
  expect_equal(c(v(r, 1), v(r, 2), v(r, 3)), c(0.36, 0.20, 0.44), tolerance = 1e-12)
  expect_identical(v(r, 4), "\\text{no}")
  t <- alltxt(r)
  expect_match(t, "is not enough", fixed = TRUE)
  expect_false(grepl("Cov}(X, Y) = 0\\) shows", t, fixed = TRUE))
})

test_that("nej til uafhængighed viser én celle, gerne et 0 i tabellen", {
  M <- parse_joint_table("0 0.02 0.05\n0.20 0.07 0.10\n0.09 0.03 0.06\n0.07 0.08 0.23", 4, 3)
  r <- solve_joint_pmf(c(-1, 0, 1, 2), c(1, 3, 7), M, questions = list(q5("indepxy", "")))
  expect_identical(v(r, 1), "\\text{no}")
  expect_match(alltxt(r), "p_{X,Y}(-1, 1) = 0 \\ne", fixed = TRUE)
})

test_that("Sommer 2025 opg. 5: X ~ Binomial(2, 0.2), med alle sandsynligheder tjekket", {
  M <- parse_joint_table("0.5 0 0.14\n0.04 0.2 0.08\n0.03 0.01 0", 3, 3)
  r <- solve_joint_pmf(0:2, c(-1, 0, 2), M, questions = list(q5("sdist", "X")))
  expect_identical(v(r, 1), "\\text{Binomial}(2, 0.2)")
  t <- alltxt(r)
  expect_match(t, "The range alone is not enough", fixed = TRUE)
  expect_match(t, "p = E[X]/n", fixed = TRUE)
})

test_that("Vinter 2025/26 opg. 2 med s = 0.38: X ~ Bernoulli(0.25) og Y ~ Binomial(2, 0.6)", {
  cells <- t(parse_joint_cells("0.48-s 0.06\ns 0.1\n0.27 0.09", 3, 2, "y"))
  r <- solve_joint_pmf_param(0:1, 0:2, cells, range = "0 < s < 0.48", value = "0.38",
                             questions = list(q5("sdist", "X"), q5("sdist", "Y")))
  expect_identical(v(r, 1), "\\text{Bernoulli}(0.25)")
  expect_identical(v(r, 2), "\\text{Binomial}(2, 0.6)")
})

test_that("Sommer 2026 opg. 2 med manglende celler: Y ~ Binomial(2, 2/3) og X ~ Bernoulli(1/2) i svarene", {
  M <- parse_joint_table("1/18 ? ?; ? ? 1/6", 2, 3)
  r <- solve_joint_pmf(0:1, 0:2, M, px = c(1/2, 1/2), py = c(1/9, 4/9, 4/9))
  a <- setNames(lapply(r$answers, `[[`, "value"), lbls(r))
  expect_identical(a[["X"]], "\\text{Bernoulli}(0.5)")
  expect_identical(a[["Y"]], "\\text{Binomial}(2, \\frac{2}{3})")
  expect_equal(r$table[["1"]][1:2], c("1/6", "5/18"))
  # P_Y som formel: choose(2, y)*(2/3)^y*(1/3)^(2-y)
  r2 <- solve_joint_pmf(0:1, 0:2, M, px = "1/2, 1/2", py = "choose(2, y)*(2/3)^y*(1/3)^(2 - y)")
  expect_equal(r2$table[["1"]][1:2], c("1/6", "5/18"))
})

test_that("ingen standardfordeling: P_Y = 0.3, 0.4, 0.3 er ikke Binomial, og grunden står der", {
  rec <- recognize_marginal(0:2, c(0.3, 0.4, 0.3), "Y")
  expect_false(rec$found)
  expect_match(rec$reason, "P(Y = 0) = 0.3", fixed = TRUE)
  expect_match(rec$reason, "0.25", fixed = TRUE)
  M <- matrix(c(0.1, 0.2, 0.1, 0.2, 0.2, 0.2), 2, byrow = TRUE)
  r <- solve_joint_pmf(0:1, 0:2, M, questions = list(q5("sdist", "Y")))
  expect_identical(v(r, 1), "\\text{no special distribution}")
  expect_match(alltxt(r), "No special distribution", fixed = TRUE)
  # afrundede tal: "consistent with"
  rec <- recognize_marginal(0:2, c(0.33, 0.49, 0.18), "Y")
  expect_true(rec$found)
  expect_match(rec$dist, "Binomial", fixed = TRUE)
  expect_match(paste(vapply(rec$steps, function(s) s$text %||% "", ""), collapse = " "), "consistent with", fixed = TRUE)
})

test_that("betinget PMF for alle y, og P_X(x) = 0 er ikke defineret", {
  M <- parse_joint_table("0.05 0.10 0.15\n0.20 0.05 0.15\n0.05 0.15 0.10", 3, 3)
  r <- solve_joint_pmf(0:2, 0:2, M, questions = list(q5("condxall", "")))
  st <- Filter(function(s) !is.null(s$table) && grepl("P_{X|Y}(x \\mid y)", s$text %||% "", fixed = TRUE), flat_steps(r$steps))
  expect_length(st, 1)
  expect_true(all(st[[1]]$table[["Sum"]] == "1"))
  M0 <- matrix(c(0.5, 0.5, 0, 0), 2, byrow = TRUE)
  r <- solve_joint_pmf(0:1, 0:1, M0, questions = list(q5("condyall", "")))
  expect_match(alltxt(r), "not defined for \\(x = 1\\)", fixed = TRUE)
})

test_that("uden spørgsmål vises alt som før, og talværdierne er uændrede", {
  M <- parse_joint_table("0.05 0.10 0.15\n0.20 0.05 0.15\n0.05 0.15 0.10", 3, 3)
  r <- solve_joint_pmf(0:2, 0:2, M)
  expect_equal(ans(r, "E[X]"), 1, tolerance = 1e-12)
  expect_equal(ans(r, "Cov}(X, Y)"), -0.05, tolerance = 1e-12)
  expect_length(Filter(function(s) !is.null(s$sub) && identical(s$sub$summary, "Also computed"), r$steps), 0)
})

test_that("ét led gentages ikke, og begrundelsen står synligt på papiret", {
  r <- solve_joint_pmf(c(-1, 0, 1), 0:1, p_expr = V2324, px = "(2*x^2 + 1)/7", questions = Q2324)
  expect_false(grepl("\\frac{3}{21} = \\frac{3}{21}", alltxt(r), fixed = TRUE))
  pap <- Filter(function(s) !is.null(s$paper), r$steps)[[1]]$paper
  expect_match(pap$lines[[3]]$text, "only takes the values 0 and 1", fixed = TRUE)
  expect_match(pap$lines[[5]]$text, "for all", fixed = TRUE)
  expect_match(pap$lines[[2]]$tex, "p(0, 0) + p(-1, 1) + p(1, 1)", fixed = TRUE)
})

test_that("consistent with: tolerancen følger antallet af decimaler, og svaret siger det", {
  expect_false(recognize_marginal(0:2, c(0.254, 0.496, 0.25), "X")$found)
  r <- solve_joint_pmf(0:1, 0:2, rbind(c(0.33, 0.49, 0.18) / 2, c(0.33, 0.49, 0.18) / 2), questions = list(q5("sdist", "Y")))
  expect_match(v(r, 1), "consistent with", fixed = TRUE)
})

test_that("uafhængighed efter den betingede PMF, når en søjle har sandsynlighed 0", {
  M <- cbind(c(0.2, 0.3), c(0, 0), c(0.2, 0.3))
  r <- solve_joint_pmf(0:1, 0:2, M, questions = list(q5("condyall", ""), q5("indepxy", "")))
  expect_identical(v(r, 2), "\\text{yes}")
  r <- solve_joint_pmf(0:1, 0:2, M, questions = list(q5("condxall", ""), q5("indepxy", "")))
  expect_identical(v(r, 2), "\\text{yes}")
})

test_that("parameter: s ved fordelingen, E/Var/Cov foldet og papirboks", {
  cells <- t(parse_joint_cells("0.48-s 0.06\ns 0.1\n0.27 0.09", 3, 2, "y"))
  r <- solve_joint_pmf_param(0:1, 0:2, cells, range = "0 < s < 0.48", value = "0.38",
                             questions = list(q5("sdist", "X"), q5("sdist", "Y"), q5("cov0", ""), q5("condyall", "")))
  expect_identical(lbls(r)[1:2], c("X", "Y \\ (s = 0.38)"))
  expect_length(Filter(function(s) identical(s$sub$summary, "Also computed"), r$steps), 1)
  expect_length(Filter(function(s) !is.null(s$paper), r$steps)[[1]]$paper$lines, 4)
  expect_true(any(grepl("rowSums(joint)   # P(Y = y | X = x)", r$code, fixed = TRUE)))
})

test_that("eksakte decimaltal får ikke et ≈", {
  expect_identical(frac_dec_tex(0.25), "0.25")
  expect_identical(den_total_tex(0.31, NA), "0.31")
  expect_identical(den_total_tex(1 / 7, 21), "\\frac{3}{21} = \\frac{1}{7} \\approx 0.1429")
  expect_identical(den_total_tex(1 / 4, 12), "\\frac{3}{12} = \\frac{1}{4} = 0.25")
})
