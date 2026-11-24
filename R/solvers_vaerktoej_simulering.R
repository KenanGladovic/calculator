# Simulering (Monte Carlo) ------------------------------------------------------------
#
# Store tals lov: gennemsnittet af N uafhængige kopier af g(X) nærmer sig E[g(X)].
# Integraler: ∫_a^b g(x) dx = (b - a) · E[g(U)] med U ~ Uniform(a, b).
# set.seed() gør resultatet reproducerbart, så appen er deterministisk.

cont_support <- function(dist, P) {
  switch(dist, uniform = c(P$a, P$b), exponential = c(0, Inf), gamma = c(0, Inf), normal = c(-Inf, Inf))
}

# Den eksakte værdi af E[h(X)] til sammenligning (sum eller integral)
exact_expect <- function(dist, P, h) {
  spec <- dist_spec(dist)
  if (spec$kind == "disc") {
    # Hele halen tages med (op til 5000 værdier), fordi h(x) kan vokse hurtigt, fx e^x
    sup <- spec$support(P)
    xs <- seq(sup[1], if (is.finite(sup[2])) sup[2] else sup[1] + 5000)
    p <- spec$d(xs, P)
    v <- suppressWarnings(h(xs))
    ok <- p > 0 & is.finite(v)
    return(sum(v[ok] * p[ok]))
  }
  s <- cont_support(dist, P)
  integ_or_inf(function(x) h(x) * spec$d(x, P), s[1], s[2])
}

mc_summary_steps <- function(est, se, N) {
  list(
    step("The law of large numbers: the mean of many independent simulations approaches the expected value. The uncertainty (the standard error) decreases as \\(1/\\sqrt{N}\\):",
         tpl("\\text{SE} = \\frac{s}{\\sqrt{N}} = `se`", se = se)),
    step("An approximate 95 % interval for the true value:",
         tpl("`e` \\pm 1.96 \\cdot `se` = [`l`, `u`]", e = est, se = se, l = est - 1.96 * se, u = est + 1.96 * se))
  )
}

running_mean_plot <- function(vals, exact, ylab) {
  function() {
    n <- length(vals)
    idx <- unique(round(exp(seq(log(10), log(n), length.out = 300))))
    rm <- cumsum(vals)[idx] / idx
    plot(idx, rm, type = "l", log = "x", lwd = 2, col = COL_INK, xlab = "number of simulations (logarithmic axis)",
         ylab = ylab, bty = "l", las = 1, ylim = range(c(rm[-(1:5)], exact), finite = TRUE))
    if (is.finite(exact)) abline(h = exact, col = COL_MARK, lty = 2, lwd = 2)
  }
}

solve_mc_expect <- function(dist, P, g_expr = "x", N = 1000000, seed = 1) {
  if (N < 10 || N > 1e7) stop("N must lie between 10 and 10,000,000.", call. = FALSE)
  spec <- dist_spec(dist)
  g <- make_fun(g_expr, "x")
  set.seed(seed)
  x <- DIST_SAMPLERS[[dist]]$r(N, P)
  gx <- g(x)
  if (any(!is.finite(gx))) stop("g(x) gives infinite or invalid values for some of the simulated x.",
                                call. = FALSE)
  est <- mean(gx); s <- sd(gx); se <- s / sqrt(N)
  ex <- exact_expect(dist, P, g)
  ex2 <- exact_expect(dist, P, function(t) g(t)^2)
  exV <- if (is.finite(ex) && is.finite(ex2)) ex2 - ex^2 else NA
  gtex <- to_tex(str2lang(g_expr))
  name <- dist_name_tex(dist, P)

  steps <- c(list(
    step(sprintf("Simulate \\(N = %s\\) independent values of \\(X\\), and compute \\(g(x)\\) for each:",
                 format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)),
         sprintf("X_1, \\ldots, X_N \\sim %s, \\quad g(x) = %s", name, gtex)),
    step("The estimate is the mean:", tpl("\\hat{E}[g(X)] = \\frac{1}{N} \\sum_{i=1}^{N} g(X_i) = `e`", e = est)),
    step("The variance of \\(g(X)\\) is estimated by the sample variance:",
         tpl("\\widehat{\\operatorname{Var}}(g(X)) = s^2 = `v`", v = s^2)),
    lln_step(N, est, se, list(var = sprintf("g(X) = %s", to_tex(str2lang(gsub("\\bx\\b", "X", g_expr, perl = TRUE)))), target = "E[g(X)]"))
  ), mc_summary_steps(est, se, N))
  if (is.finite(ex)) {
    steps <- c(steps, list(step(
      if (spec$kind == "disc") "Exact value for comparison (sum over the possible values):" else "Exact value for comparison (numerical integral):",
      tpl("E[g(X)] = `e`, \\quad \\text{difference} = `d` \\approx `k` \\cdot \\text{SE}", e = ex, d = est - ex,
          k = round((est - ex) / se, 2)))))
  }

  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- %s", DIST_SAMPLERS[[dist]]$code(P)),
            sprintf("Y <- %s   # Y = g(X)", gsub("\\bx\\b", "X", g_expr)),
            "mean(Y)             # estimate of E[g(X)]",
            "var(Y)              # estimate of Var(g(X))",
            "sd(Y) / sqrt(N)     # standard error")
  answers <- list(answer("\\hat{E}[g(X)]", est, exact = FALSE),
                  answer("\\widehat{\\operatorname{Var}}(g(X))", s^2, exact = FALSE),
                  answer("\\text{SE}", se, exact = FALSE))
  if (is.finite(ex)) answers <- c(answers, list(answer("E[g(X)]\\ (\\text{exact})", ex, exact = FALSE)))
  if (is.finite(exV)) answers <- c(answers,
                                   list(answer("\\operatorname{Var}(g(X))\\ (\\text{exact})", exV, exact = FALSE)))

  res <- new_result(answers, steps, code = code,
    notes = list("The same seed gives the same numbers every time. Change the seed to see how much the estimate varies."),
    plot_caption = c("<b>Running mean.</b> The curve shows the mean of the first \\(n\\) simulations. The dashed black line is the exact value. As \\(n\\) grows, the curve settles around it: that is the law of large numbers."),
    plot = running_mean_plot(gx, ex, "mean of g(X)"))
  res$code_first <- TRUE   # opgaven beder om R-koden, så den står lige under svaret
  res
}

solve_mc_integral <- function(g_expr, a, b, N = 1000000, seed = 1) {
  if (!is.finite(a) || !is.finite(b)) stop("The limits must be finite. For infinite limits: write the integral as E[g(X)] for a suitable distribution.", call. = FALSE)
  if (a >= b) stop("a must be less than b.", call. = FALSE)
  if (N < 10 || N > 1e7) stop("N must lie between 10 and 10,000,000.", call. = FALSE)
  g <- make_fun(g_expr, "x")
  set.seed(seed)
  u <- runif(N, a, b)
  gu <- g(u)
  if (any(!is.finite(gu))) stop("g(x) gives infinite or invalid values in the interval.", call. = FALSE)
  w <- b - a
  est <- w * mean(gu); se <- w * sd(gu) / sqrt(N)
  ex <- integ_or_inf(g, a, b)
  gtex <- to_tex(str2lang(g_expr))

  steps <- c(list(
    step("Write the integral as an expected value. If \\(U \\sim \\text{Uniform}(a, b)\\), the PDF is \\(1/(b - a)\\), so:",
         tpl("\\int_{`a`}^{`b`} `g` \\,dx = (b - a) \\cdot E[g(U)] = `w` \\cdot E[g(U)]", a = a, b = b,
             g = gtex, w = w)),
    step(sprintf("Simulate \\(N = %s\\) uniform values, and take the mean:",
                 format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)),
         tpl("\\int \\approx `w` \\cdot \\frac{1}{N}\\sum_{i=1}^{N} g(U_i) = `w` \\cdot `m` = `e`", w = w,
             m = mean(gu), e = est)),
    lln_step(N, mean(gu), sd(gu) / sqrt(N),
             list(var = "g(U)\\text{ with }U \\sim \\text{Uniform}(a, b)", target = "E[g(U)]"))
  ), mc_summary_steps(est, se, N))
  if (is.finite(ex)) steps <- c(steps, list(step("Exact value with integrate() for comparison:", tpl("\\int_{`a`}^{`b`} `g`\\,dx = `e`", a = a, b = b, g = gtex, e = ex))))

  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- runif(N, min = %s, max = %s)", rnum(a), rnum(b)),
            sprintf("Y <- %s", gsub("\\bx\\b", "X", g_expr)),
            if (a == 0 && b == 1) "mean(Y)                  # Monte Carlo estimate"
            else sprintf("(%s - %s) * mean(Y)          # Monte Carlo estimate", rnum(b), rnum(a)),
            if (a == 0 && b == 1) "sd(Y) / sqrt(N)          # standard error"
            else sprintf("(%s - %s) * sd(Y) / sqrt(N)  # standard error", rnum(b), rnum(a)),
            sprintf("integrate(function(x) %s, %s, %s)$value   # exact for comparison", g_expr, rnum(a), rnum(b)))
  answers <- list(answer("\\text{MC estimate}", est, exact = FALSE), answer("\\text{SE}", se, exact = FALSE))
  if (is.finite(ex)) answers <- c(answers, list(answer(tpl("\\int_{`a`}^{`b`} `g`\\,dx", a = a, b = b, g = gtex), ex)))

  res <- new_result(answers, steps, code = code,
    notes = list("The same seed gives the same numbers every time. Change the seed to see how much the estimate varies."),
    plot_caption = "<b>Running estimate</b> of the integral after \\(n\\) simulations. The dashed black line is the exact value.",
    plot = running_mean_plot(w * gu, ex, "estimate of the integral"))
  res$code_first <- TRUE
  res
}

# Sætning om store tals lov, som kan skrives af (eksamen spørger "hvad siger store tals lov,
# og hvordan bruges den her?")
lln_step <- function(N, est, se, what) {
  step(sprintf("For the answer: by the law of large numbers, the mean of \\(N\\) independent copies of \\(%s\\) tends to \\(%s\\) as \\(N \\to \\infty\\). Therefore the mean of the \\(N = %s\\) simulated values is an estimate of \\(%s\\). Here the estimate is \\(%s\\) with standard error \\(%s\\).",
               what$var, what$target, format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE), what$target,
               fmt_txt(est), fmt_txt(se)))
}

solve_mc_two_stage <- function(distX, PX, distY, y_exprs, N = 1000000, seed = 1) {
  if (N < 10 || N > 1e7) stop("N must lie between 10 and 10,000,000.", call. = FALSE)
  specY <- dist_spec(distY)
  pars <- names(Y_GIVEN_X[[distY]]$params)
  missing <- pars[!nzchar(trimws(unlist(y_exprs[pars])))]
  if (length(missing)) stop(sprintf("Write the parameter %s of Y as an expression in x, e.g. x.", paste(missing, collapse = ", ")), call. = FALSE)
  pfun <- lapply(setNames(pars, pars), function(nm) make_fun(y_exprs[[nm]], "x"))
  Pof <- function(x) lapply(pfun, function(f) f(x))
  set.seed(seed)
  x <- DIST_SAMPLERS[[distX]]$r(N, PX)
  Py <- Pof(x)
  y <- suppressWarnings(DIST_SAMPLERS[[distY]]$r(N, Py))
  if (any(!is.finite(y))) stop("Y's parameters give invalid values for some x, e.g. a negative variance or rate.",
                               call. = FALSE)
  est <- mean(y); s <- sd(y); se <- s / sqrt(N)

  cm <- function(t) specY$mean(Pof(t)); cv <- function(t) specY$var(Pof(t))
  EY <- exact_expect(distX, PX, cm)
  VY <- exact_expect(distX, PX, cv) + exact_expect(distX, PX, function(t) cm(t)^2) - EY^2
  ytex <- sprintf("\\text{%s}", sub("\\(.*", "", Y_GIVEN_X[[distY]]$label))
  if (distY == "normal") ytex <- "N"
  ypar <- paste(vapply(pars, function(nm) to_tex(str2lang(y_exprs[[nm]])), ""), collapse = ",\\ ")
  Nf <- format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)
  steps <- list(
    step(sprintf("Simulate in two stages. First \\(N = %s\\) values of \\(X\\), then for each \\(x\\) one value of \\(Y\\) with the parameters \\(x\\) gives:", Nf),
         sprintf("X_i \\sim %s, \\qquad Y_i \\mid X_i = x \\sim %s(%s)", dist_name_tex(distX, PX), ytex, ypar)),
    step("The estimate of \\(E[Y]\\) is the mean of the simulated \\(Y\\) values:",
         tpl("\\bar{Y} = \\frac{1}{N}\\sum_{i=1}^N Y_i = `e`", e = est)),
    lln_step(N, est, se, list(var = "Y", target = "E[Y]")),
    step("Exact value for comparison, with the law of total expectation and total variance:",
         tpl("E[Y] = E\\big[E[Y \\mid X]\\big] = `e`, \\qquad \\operatorname{Var}(Y) = E[\\operatorname{Var}(Y \\mid X)] + \\operatorname{Var}(E[Y \\mid X]) = `v`", e = EY, v = VY)))
  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- %s", DIST_SAMPLERS[[distX]]$code(PX)),
            sprintf("Y <- %s   # one Y for each X", Y_GIVEN_X[[distY]]$code(lapply(y_exprs, function(e) gsub("\\bx\\b", "X", e)))),
            "mean(Y)              # estimate of E[Y]",
            "var(Y)               # estimate of Var(Y)")
  answers <- list(answer("\\bar{Y}", est, exact = FALSE),
                  answer("\\widehat{\\operatorname{Var}}(Y)", s^2, exact = FALSE),
                  answer("\\text{SE}", se, exact = FALSE), answer("E[Y]\\ (\\text{exact})", EY),
                  answer("\\operatorname{Var}(Y)\\ (\\text{exact})", VY))
  res <- new_result(answers, steps, code = code,
    notes = list("The same seed gives the same numbers every time. Change the seed to see how much the estimate varies."),
    plot_caption = "<b>Running mean</b> of \\(Y\\) after \\(n\\) simulations. The dashed black line is the exact \\(E[Y]\\).",
    plot = running_mean_plot(y, EY, "mean of Y"))
  res$code_first <- TRUE
  res
}
