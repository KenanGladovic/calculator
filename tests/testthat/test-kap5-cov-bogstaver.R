# Kovarians med bogstaver som parametre: X og Y uafhængige med kendte fordelinger (2.1.2027)

# En fordeling, som feltet læses på siden (bogstaver tilladt)
bd <- function(dist, ...) read_dist(dist, list(...), letters = TRUE)
bc <- function(U, V, x, y = bd("exponential", lambda = "λ"), ...) solve_cov(U, V, "fordelinger", dists = list(x = x, y = y), ...)
ex <- function(l) bd("exponential", lambda = l)
# Formlens værdi for givne parametre og svaret som TeX
bv <- function(r, ..., what = "cov") lp_eval(r$formula[[what]], list(...)[r$formula$letters])
bt <- function(r, pat = "Cov") ans(r, pat)
b_txt <- function(r) paste(unlist(lapply(flat_steps(r$steps), function(s) c(s$text, s$tex, lapply(s$paper$lines, function(l) c(l[["text"]], l[["tex"]]))))), collapse = "\n")

test_that("Vinter 2023/24 Opg 10: Cov(2X - Y, (X - Y)^2) = 2/λ^3", {
  r <- bc("2*x - y", "(x - y)^2", ex("λ"), ex("lambda"))
  expect_identical(bt(r), "\\frac{2}{\\lambda^{3}}")
  expect_equal(c(bv(r, lambda = 1), bv(r, lambda = 2), bv(r, lambda = 0.5)), c(2, 0.25, 16))
  tx <- b_txt(r)
  for (s in c("2\\operatorname{Cov}(X,\\ W) - \\operatorname{Cov}(Y,\\ W)", "because \\(X\\) and \\(Y\\) are independent",
              "E[X] = \\frac{1}{\\lambda}", "E[X^{2}] = \\frac{2}{\\lambda^{2}}", "E[X^{3}] = \\frac{6}{\\lambda^{3}}",
              "E[X^{3}] - E[X]\\,E[X^{2}]", "= \\frac{4}{\\lambda^{3}}", "does not change when \\(X\\) and \\(Y\\) are swapped",
              "Check, not needed in the answer")) expect_match(tx, s, fixed = TRUE)
  # Besvarelsen er trin 1-5, og betingelsen står ved svarene
  p <- Filter(function(s) !is.null(s$paper), r$steps)
  expect_length(p, 1)
  expect_identical(substr(unlist(lapply(p[[1]]$paper$lines, `[[`, "text")), 1, 2)[1:5], paste0(1:5, "."))
  expect_identical(ans(r, "Holds for"), "\\lambda > 0")
})

test_that("forskellige bogstaver er forskellige parametre", {
  r <- bc("2*x - y", "(x - y)^2", ex("λ"), ex("θ"))
  f <- function(l, t) 8 / l^3 - 4 / (l^2 * t) - 4 / t^3 + 2 / (l * t^2)
  for (v in list(c(1, 2), c(0.7, 1.9), c(3, 0.4))) expect_equal(bv(r, lambda = v[1], theta = v[2]), f(v[1], v[2]))
  expect_match(bt(r), "\\frac{4}{\\lambda^{2}\\theta}", fixed = TRUE)
  expect_false(grepl("swapped", b_txt(r), fixed = TRUE))
  expect_identical(ans(r, "Holds for"), "\\lambda > 0,\\ \\theta > 0")
})

test_that("Cov(X, X^2) for de andre fordelinger", {
  k <- function(x) bc("x", "x^2", x)   # Y bruges ikke, så dens λ giver hverken betingelse eller parameter
  r <- k(bd("normal", mu = "μ", sigma2 = "σ²")); expect_identical(bt(r), "2\\mu\\sigma^{2}"); expect_equal(bv(r, mu = 3, sigma2 = 5), 30)
  r <- k(bd("poisson", lambda = "lambda")); expect_identical(bt(r), "\\lambda + 2\\lambda^{2}")
  r <- k(bd("uniform", a = "0", b = "b")); expect_identical(bt(r), "\\frac{b^{3}}{12}")
  r <- k(bd("bernoulli", p = "p")); expect_identical(bt(r), "p(1 - p)")
  r <- k(bd("uniform", a = "a", b = "b")); expect_equal(bv(r, a = 1, b = 3), 4 * 4 / 12)
  expect_identical(bt(r), "\\frac{(b - a)^{2}(a + b)}{12}"); expect_identical(ans(r, "Holds for"), "a < b")
  expect_identical(ans(r, "E[X]"), "\\frac{a + b}{2}")
  expect_identical(ans(k(bd("uniform", a = "-θ", b = "θ")), "Holds for"), "\\theta > 0")
  expect_equal(v(solve_cov("x", "x^2", "fordelinger", dists = list(x = bd("exponential", lambda = "1"), y = ex("λ"))), 1), 4)
})

test_that("momenterne er de samme som den numeriske middelværdi, til og med grad 6", {
  P <- list(bernoulli = c(p = 0.3), binomial = c(n = 7, p = 0.3), geometric = c(p = 0.4), pascal = c(m = 3, p = 0.6), poisson = c(lambda = 1.7),
            uniform = c(a = -1, b = 2.5), exponential = c(lambda = 1.3), normal = c(mu = 0.8, sigma2 = 2), gamma = c(alpha = 2.5, lambda = 1.4))
  expect_setequal(names(P), names(DIST_MOMENTS))
  for (d in names(P)) {
    L <- names(P[[d]]); PL <- setNames(lapply(L, function(l) mp_of(as.name(l), L, laurent = TRUE)), L)
    for (k in 1:6) expect_equal(lp_eval(dist_moment(d, PL, k), as.list(P[[d]])), exact_expect(d, as.list(P[[d]]), function(t) t^k), tolerance = 1e-6, info = paste(d, k))
  }
})

test_that("symmetri, varians, korrelation og blandede fordelinger", {
  for (d in list(ex("λ"), bd("poisson", lambda = "λ"), bd("uniform", a = "a", b = "b"), bd("geometric", p = "p"))) expect_identical(bt(bc("x + y", "x - y", d, d)), "0")
  r <- bc("2*x - y", "x", ex("λ"))
  expect_identical(ans(r, "\\operatorname{Var}(2X - Y)"), "\\frac{5}{\\lambda^{2}}")
  expect_equal(ans(r, "\\rho"), 2 / sqrt(5))
  r <- bc("x + y", "x^2*y^2 + x", ex("λ"), bd("normal", mu = "0", sigma2 = "1"))
  expect_equal(bv(r, lambda = 2), 4 / 8 + 1 / 4)   # Cov(X, X²Y²) = Cov(X, X²)E[Y²], Cov(Y, X²Y²) = E[X²]E[Y³] = 0
  # Udtryk i felterne: rate 2λ og 1/θ
  r <- bc("x", "x", ex("2*λ")); expect_identical(bt(r), "\\frac{1}{4\\lambda^{2}}")
  r <- bc("x", "x", ex("1/θ")); expect_identical(bt(r), "\\theta^{2}")
  r <- bc("x", "x^2", bd("bernoulli", p = "1 - p")); expect_equal(bv(r, p = 0.3), 0.21)
})

test_that("en værdi af parameteren", {
  r <- bc("2*x - y", "(x - y)^2", ex("λ"), ex("λ"), value = "λ = 2")
  expect_equal(ans(r, "\\lambda = 2"), 0.25)
  expect_equal(ans(bc("2*x - y", "(x - y)^2", ex("λ"), ex("λ"), value = "0.5"), "\\lambda = "), 16)
  expect_error(bc("x", "x", ex("λ"), ex("λ"), value = "-1"), "λ > 0")
  expect_error(bc("x", "y", ex("λ"), ex("θ"), value = "λ = 1"), "θ")
  # R-koden giver det samme som formlen
  expect_true("cov_uv <- function(lambda) 2/lambda^3" %in% r$code)
  env <- new.env(); co <- tidy_code(r$code); eval(parse(text = sub("1e6", "1e5", co)), env)
  expect_equal(env$cov_uv(2), 0.25); expect_equal(cov(env$U, env$V), 0.25, tolerance = 0.1)
})

test_that("ikke et polynomium: besked, og numerisk med en værdi", {
  expect_error(bc("x", "exp(x)", ex("λ")), "not a polynomial")
  expect_error(bc("x", "x/y", ex("λ")), "not a polynomial")
  r <- bc("x", "exp(x)", ex("λ"), value = "λ = 3")   # E[Xe^X] - E[X]E[e^X] = 3/4 - 1/3 · 3/2
  expect_equal(r$answers[[1]]$value, 1 / 4, tolerance = 1e-6)
  expect_error(bc("x", "exp(x)", ex("λ"), value = "λ = 1"), "does not exist")
})

test_that("ugyldige bogstaver og kode afvises uden at blive kørt", {
  expect_error(ex("foo"), "foo"); expect_error(ex("x"), "x"); expect_error(ex("2λ"), "Remember")
  f <- tempfile(); expect_error(ex(sprintf("file.create('%s')", f))); expect_false(file.exists(f))
  expect_error(ex("system(\"ls\")"), "system"); expect_error(ex("lambda + system(\"ls\")"), "system")
  expect_error(ex("sqrt(λ)"), "2*lambda", fixed = TRUE); expect_error(bc("x", "x", ex("-λ^2")), "valid")
  expect_error(bd("bernoulli", p = "3"), "between 0 and 1")
  # Uden letters er bogstaver ikke tilladt (alle andre sider)
  expect_error(read_dist("exponential", list(lambda = "lambda")), "lambda")
})

test_that("en forkert formel vises aldrig", {
  org <- DIST_MOMENTS$exponential; on.exit(assign("DIST_MOMENTS", `[[<-`(DIST_MOMENTS, "exponential", org), envir = environment(solve_cov)))
  assign("DIST_MOMENTS", `[[<-`(DIST_MOMENTS, "exponential", function(P, k) lp_scale(org(P, k), k)), envir = environment(solve_cov))
  expect_error(bc("x", "x^2", ex("λ")), "does not match")
})

test_that("med tal er svar og trin uændrede", {
  n <- list(kind = "dist", dist = "exponential", P = list(lambda = 1))
  expect_identical(bd("exponential", lambda = "1"), n)
  r <- solve_cov("2*x - y", "(x - y)^2", "fordelinger", dists = list(x = n, y = n))
  expect_equal(v(r, 1), 2); expect_null(r$formula); expect_length(r$steps, 9)
})
