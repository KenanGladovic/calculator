# Kapitel 8: konfidensintervaller og test for middelværdien, en andel og variansen ---------------
#
# solve_mean_test(): de tre tilfælde fra [IPSR] 8.3.3 og Table 8.2–8.4 (8.4.3):
#   "t":     Xᵢ ~ N(μ, σ²) med ukendt σ²     W = (X̄ − μ₀)/(S/√n),  t-fordeling med n − 1 frihedsgrader
#   "z":     Xᵢ ~ N(μ, σ²) med kendt σ²      W = (X̄ − μ₀)/(σ/√n),  N(0, 1)
#   "large": stor stikprøve, vilkårlig fordeling, W = (X̄ − μ₀)/(S/√n) ≈ N(0, 1) (CLT)
#   "prop":  andel p (Bernoulli), p̂ = k/n.  CI med √(p̂(1 − p̂)/n), test med √(p₀(1 − p₀)/n)
# Data som liste, eller som opsummering (x̄, s² eller s, n).
# solve_var_ci(): konfidensinterval for σ² og σ med χ²-fordelingen.

TEST_CASES <- list(
  t = list(label = "Normal, unknown variance (t-test)",
           model = "X_1, \\dots, X_n \\text{ independent } N(\\mu, \\sigma^2), \\text{ unknown } \\sigma^2"),
  z = list(label = "Normal, known variance σ² (z-test)",
           model = "X_1, \\dots, X_n \\text{ independent } N(\\mu, \\sigma^2), \\text{ known } \\sigma^2"),
  large = list(label = "Large sample (n > 50), any distribution (z, CLT)",
               model = "X_1, \\dots, X_n \\text{ independent and identically distributed}, \\ n \\text{ large}"),
  prop = list(label = "Proportion p (Bernoulli, z, CLT)", model = "X_1, \\dots, X_n \\text{ independent Bernoulli}(p)"),
  var = list(label = "Variance σ² of a normal distribution (χ²)", model = "X_1, \\dots, X_n \\text{ independent } N(\\mu, \\sigma^2), \\ \\mu \\text{ and } \\sigma^2 \\text{ unknown}")
)

solve_mean_test <- function(case = "t", x = NULL, xbar = NA, s2 = NA, n = NA, k = NA, sigma2 = NA,
                            mu0 = NA, alt = c("ne", "gt", "lt"), alpha = 0.05, conf = 0.95) {
  alt <- match.arg(alt)
  if (!case %in% names(TEST_CASES)) stop("Unknown model.", call. = FALSE)
  if (case == "var") return(solve_var_ci(x = x, s2 = s2, n = n, conf = conf))
  steps <- list(step(sprintf("Statistical model %s:", book_ref("stikprove")), TEST_CASES[[case]]$model))
  answers <- list(); code <- character()
  par <- if (case == "prop") "p" else "\\mu"
  if (!is.null(x)) {
    n <- length(x)
    if (n < 2) stop("There must be at least two observations.", call. = FALSE)
    if (case == "prop" && any(!x %in% c(0, 1))) stop("For a proportion the data must be 0 and 1.", call. = FALSE)
    xbar <- mean(x); s2 <- var(x)
    if (case == "prop") k <- sum(x)
    steps <- c(steps, list(step(sprintf("Estimates %s: the sample mean and the sample variance (with \\(n - 1\\) in the denominator), \\(n = %d\\):", book_ref("estimator_mv"), n),
      tpl("\\bar x = \\frac{1}{n}\\sum x_i = `m`, \\qquad s^2 = \\frac{1}{n - 1}\\sum (x_i - \\bar x)^2 = `v`, \\qquad s = `s`", m = xbar, v = s2, s = sqrt(s2)))))
    code <- c(code, sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
              "n <- length(x); xbar <- mean(x); s <- sd(x)")
  } else {
    if (case == "prop") {
      if (is.na(n)) stop("Write the number of trials n.", call. = FALSE)
      if (!is.na(k)) xbar <- k / n else if (!is.na(xbar)) k <- xbar * n else stop("Write the number of successes k or the proportion p̂.", call. = FALSE)
    }
    if (is.na(n) || n < 2) stop("Write n (at least 2).", call. = FALSE)
    if (is.na(xbar)) stop("Write the sample mean x̄.", call. = FALSE)
    if (case %in% c("t", "large") && is.na(s2)) stop("Write the sample variance s² (or s).", call. = FALSE)
    steps <- c(steps, list(step("The given estimates:",
      if (case == "prop") tpl("\\hat p = \\frac{k}{n} = \\frac{`k`}{`n`} = `m`", k = k, n = n, m = xbar)
      else tpl("n = `n`, \\qquad \\bar x = `m``s`", n = n, m = xbar,
               s = if (!is.na(s2)) tpl(", \\qquad s^2 = `v`, \\quad s = `s`", v = s2, s = sqrt(s2)) else ""))))
    code <- c(code, sprintf("n <- %s; xbar <- %s%s", rnum(n), rnum(xbar), if (!is.na(s2)) sprintf("; s <- sqrt(%s)", rnum(s2)) else ""))
  }
  if (case == "z") {
    if (is.na(sigma2) || sigma2 <= 0) stop("Write the known variance σ².", call. = FALSE)
    se <- sqrt(sigma2 / n); se_tex <- sprintf("\\frac{\\sigma}{\\sqrt{n}} = \\frac{\\sqrt{%s}}{\\sqrt{%s}}", fmt(sigma2), fmt(n))
  } else if (case == "prop") {
    if (xbar <= 0 || xbar >= 1) stop("p̂ must lie strictly between 0 and 1.", call. = FALSE)
    se <- sqrt(xbar * (1 - xbar) / n); se_tex <- sprintf("\\sqrt{\\frac{\\hat p(1 - \\hat p)}{n}} = \\sqrt{\\frac{%s \\cdot %s}{%s}}", fmt(xbar), fmt(1 - xbar), fmt(n))
  } else {
    se <- sqrt(s2 / n); se_tex <- sprintf("\\frac{s}{\\sqrt{n}} = \\frac{%s}{\\sqrt{%s}}", fmt(sqrt(s2)), fmt(n))
  }
  use_t <- case == "t"
  df <- n - 1
  qf <- function(p) if (use_t) stats::qt(p, df) else qnorm(p)
  pf <- function(w) if (use_t) stats::pt(w, df) else pnorm(w)
  qname <- function(a) if (use_t) sprintf("t_{%s,\\, %s}", fmt(a), fmt(df)) else sprintf("z_{%s}", fmt(a))
  qcode <- function(p) if (use_t) sprintf("qt(%s, df = %s)", rnum(p), rnum(df)) else sprintf("qnorm(%s)", rnum(p))
  answers <- c(answers, list(answer(if (case == "prop") "\\hat p" else "\\bar x", xbar)))
  if (!is.null(x) && case != "prop") answers <- c(answers, list(answer("s^2", s2), answer("s", sqrt(s2), exact = FALSE)))

  # Konfidensinterval
  ca <- 1 - conf
  q <- qf(1 - ca / 2)
  lo <- xbar - q * se; hi <- xbar + q * se
  ci_ref <- if (use_t) book_ref("ci_normal") else book_ref("ci")
  steps <- c(steps, list(
    step(sprintf("%s %% confidence interval for \\(%s\\) %s%s:", fmt(100 * conf), par, ci_ref,
                 if (use_t) ", with the \\(t\\) quantile, because \\(\\sigma^2\\) is unknown and estimated by \\(s^2\\)" else if (case == "z") "" else ", with the normal quantile (CLT, large \\(n\\))"),
         sprintf("\\left[\\bar x - %s \\cdot \\text{SE},\\ \\bar x + %s \\cdot \\text{SE}\\right], \\qquad \\text{SE} = %s = %s, \\quad %s = %s",
                 qname(ca / 2), qname(ca / 2), se_tex, fmt(se), qname(ca / 2), fmt(round(q, 4)))),
    step("Insert:", tpl("\\left[`m` - `q` \\cdot `se`,\\ `m` + `q` \\cdot `se`\\right] = [`lo`,\\ `hi`]", m = xbar, q = round(q, 4), se = se, lo = lo, hi = hi)),
    step(sprintf("Interpretation: if the experiment is repeated many times, about %s %% of the intervals made this way will contain the true \\(%s\\). The interval is random, \\(%s\\) is fixed.", fmt(100 * conf), par, par))))
  answers <- c(answers,
               list(answer(sprintf("\\text{CI}_{%s\\%%}", fmt(100 * conf)), sprintf("[%s,\\ %s]", fmt(lo), fmt(hi)))))
  code <- c(code, sprintf("se <- %s", if (case == "z") sprintf("sqrt(%s / n)", rnum(sigma2)) else if (case == "prop") "sqrt(xbar * (1 - xbar) / n)" else "s / sqrt(n)"),
            sprintf("xbar + c(-1, 1) * %s * se   # %s %% confidence interval", qcode(1 - ca / 2), fmt_txt(100 * conf)))

  # Test
  if (!is.na(mu0)) {
    se0 <- if (case == "prop") sqrt(mu0 * (1 - mu0) / n) else se
    W <- (xbar - mu0) / se0
    h1 <- c(ne = "\\ne", gt = ">", lt = "<")[[alt]]
    h0 <- c(ne = "=", gt = "\\le", lt = "\\ge")[[alt]]
    steps <- c(steps, list(
      step(sprintf("The hypotheses %s:", book_ref("hyp")),
           sprintf("H_0: %s %s %s \\qquad H_1: %s %s %s", par, h0, fmt(mu0), par, h1, fmt(mu0))),
      step(sprintf("The test statistic %s%s:", book_ref("test_mean"),
                   if (case == "prop") ", with the standard error under \\(H_0\\)" else ""),
           if (case == "prop") tpl("W = \\frac{\\hat p - p_0}{\\sqrt{p_0(1 - p_0)/n}} = \\frac{`m` - `p`}{\\sqrt{`p` \\cdot `q`/`n`}} = `w`", m = xbar, p = mu0, q = 1 - mu0, n = n, w = W)
           else tpl("W = \\frac{\\bar X - \\mu_0}{\\text{SE}} = \\frac{`m` - `p`}{`se`} = `w`", m = xbar, p = mu0,
                    se = se, w = W)),
      step(if (use_t) sprintf("Under \\(H_0\\), \\(W \\sim t(%s)\\) (\\(n - 1\\) degrees of freedom).",
                              fmt(df)) else "Under \\(H_0\\), \\(W\\) is (approximately) \\(N(0, 1)\\).")))
    crit <- if (alt == "ne") qf(1 - alpha / 2) else qf(1 - alpha)
    acc_tex <- switch(alt, ne = sprintf("|W| \\le %s = %s", qname(alpha / 2), fmt(round(crit, 4))),
                      gt = sprintf("W \\le %s = %s", qname(alpha), fmt(round(crit, 4))),
                      lt = sprintf("W \\ge -%s = %s", qname(alpha), fmt(round(-crit, 4))))
    accept <- switch(alt, ne = abs(W) <= crit, gt = W <= crit, lt = W >= -crit)
    pv <- switch(alt, ne = 2 * (1 - pf(abs(W))), gt = 1 - pf(W), lt = pf(W))
    steps <- c(steps, list(
      step(sprintf("The acceptance region at significance level \\(\\alpha = %s\\):", fmt(alpha)), acc_tex),
      step(sprintf("Conclusion: \\(W = %s\\) lies %s the acceptance region, so \\(H_0\\) %s at level %s.", fmt(round(W, 4)),
                   if (accept) "in" else "outside",
                   if (accept) "is accepted (cannot be rejected)" else "is rejected", fmt(alpha))),
      step(sprintf("The p-value %s is the probability under \\(H_0\\) of a test statistic at least as extreme as the observed one. It is not the probability that \\(H_0\\) is true:", book_ref("pvalue")),
           switch(alt, ne = tpl("p = 2P(|W| \\ge `w`) = `p`", w = round(abs(W), 4), p = pv),
                  gt = tpl("p = P(W \\ge `w`) = `p`", w = round(W, 4), p = pv),
                  lt = tpl("p = P(W \\le `w`) = `p`", w = round(W, 4), p = pv))),
      step(sprintf("The significance level \\(\\alpha\\) is the probability of rejecting \\(H_0\\) when \\(H_0\\) is true (type I error). \\(H_0\\) is rejected exactly when \\(p < \\alpha\\): here \\(p = %s\\) %s \\(%s\\).",
                   fmt(pv), if (pv < alpha) "<" else "\\ge", fmt(alpha)))))
    if (alt == "ne" && abs(conf - (1 - alpha)) < 1e-12) {
      steps <- c(steps, list(step(sprintf("Relation to the confidence interval: \\(H_0: %s = %s\\) is accepted at level \\(%s\\) exactly when \\(%s\\) lies in the %s %% interval (here: %s).",
                                          par, fmt(mu0), fmt(alpha), fmt(mu0), fmt(100 * conf),
                                          if (mu0 >= lo && mu0 <= hi) "yes" else "no"))))
    }
    answers <- c(answers, list(answer("W", W, exact = FALSE), answer("p\\text{-value}", pv, exact = FALSE),
                               answer("H_0", if (accept) "\\text{accepted}" else "\\text{rejected}", rel = ":")))
    altR <- c(ne = "two.sided", gt = "greater", lt = "less")[[alt]]
    code <- c(code, sprintf("W <- (xbar - %s) / %s", rnum(mu0), if (case == "prop") sprintf("sqrt(%s * (1 - %s) / n)", rnum(mu0), rnum(mu0)) else "se"),
              switch(alt,
                     ne = sprintf("2 * (1 - %s)   # p-value", if (use_t) "pt(abs(W), df = n - 1)" else "pnorm(abs(W))"),
                     gt = sprintf("1 - %s   # p-value", if (use_t) "pt(W, df = n - 1)" else "pnorm(W)"),
                     lt = sprintf("%s   # p-value", if (use_t) "pt(W, df = n - 1)" else "pnorm(W)")),
              if (!is.null(x) && use_t) sprintf("t.test(x, mu = %s, alternative = \"%s\", conf.level = %s)   # everything at once", rnum(mu0), altR, rnum(conf)))
  }
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}

# Konfidensinterval for σ² ved normalfordelte data ([IPSR] 8.3.3, Theorem 8.3):
#   Q = (n − 1)S²/σ² ~ χ²(n − 1), og [(n − 1)S²/χ²_{α/2, n−1}, (n − 1)S²/χ²_{1−α/2, n−1}].
#   χ²_{p, n−1} er bogens notation: arealet p ligger til HØJRE, så i R er det qchisq(1 − p, n − 1).
solve_var_ci <- function(x = NULL, s2 = NA, n = NA, conf = 0.95) {
  steps <- list(step(sprintf("Statistical model %s:", book_ref("stikprove")), TEST_CASES$var$model))
  code <- character()
  if (!is.null(x)) {
    n <- length(x)
    if (n < 2) stop("There must be at least two observations.", call. = FALSE)
    s2 <- var(x)
    steps <- c(steps, list(step(sprintf("Estimate %s: the sample variance (with \\(n - 1\\) in the denominator), \\(n = %d\\):", book_ref("estimator_mv"), n),
      tpl("s^2 = \\frac{1}{n - 1}\\sum (x_i - \\bar x)^2 = `v`", v = s2))))
    code <- c(code, sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")), "n <- length(x); s2 <- var(x)")
  } else {
    if (is.na(n) || n < 2) stop("Write n (at least 2).", call. = FALSE)
    if (is.na(s2)) stop("Write the sample variance s² (or s as e.g. 3.5^2).", call. = FALSE)
    steps <- c(steps, list(step("The given estimates:", tpl("n = `n`, \\qquad s^2 = `v`", n = n, v = s2))))
    code <- c(code, sprintf("n <- %s; s2 <- %s", rnum(n), rnum(s2)))
  }
  if (s2 <= 0) stop("s² must be positive.", call. = FALSE)
  df <- n - 1; a <- 1 - conf; ss <- df * s2
  q_hi <- stats::qchisq(1 - a / 2, df)   # χ²_{α/2, n−1}, den store
  q_lo <- stats::qchisq(a / 2, df)       # χ²_{1−α/2, n−1}, den lille
  lo <- ss / q_hi; hi <- ss / q_lo
  chi <- function(p) sprintf("\\chi^2_{%s,\\, %s}", fmt(p), fmt(df))
  steps <- c(steps, list(
    step(sprintf("Pivotal quantity %s: when the data are normal,", book_ref("ci_normal")),
         tpl("Q = \\frac{(n - 1)S^2}{\\sigma^2} \\sim \\chi^2(n - 1) = \\chi^2(`df`)", df = df)),
    step(sprintf("%s %% confidence interval for \\(\\sigma^2\\). \\(\\chi^2_{p,\\, n-1}\\) is the value with the area \\(p\\) to the right, so the large quantile is in the left limit:", fmt(100 * conf)),
         sprintf("\\left[\\frac{(n - 1)s^2}{%s},\\ \\frac{(n - 1)s^2}{%s}\\right], \\qquad %s = %s, \\quad %s = %s",
                 chi(a / 2), chi(1 - a / 2), chi(a / 2), fmt(round(q_hi, 4)), chi(1 - a / 2), fmt(round(q_lo, 4)))),
    step("Insert:", tpl("\\left[\\frac{`df` \\cdot `s`}{`qh`},\\ \\frac{`df` \\cdot `s`}{`ql`}\\right] = \\left[\\frac{`ss`}{`qh`},\\ \\frac{`ss`}{`ql`}\\right] = [`lo`,\\ `hi`]",
                         df = df, s = s2, ss = ss, qh = round(q_hi, 4), ql = round(q_lo, 4), lo = lo, hi = hi)),
    step("Interval for \\(\\sigma\\): take the square root of both limits (the square root is increasing):",
         tpl("\\left[\\sqrt{`lo`},\\ \\sqrt{`hi`}\\right] = [`a`,\\ `b`]", lo = lo, hi = hi, a = sqrt(lo),
             b = sqrt(hi))),
    step(sprintf("The interval is not symmetric about \\(s^2 = %s\\), because the \\(\\chi^2\\) distribution is skewed. Interpretation: if the experiment is repeated many times, about %s %% of the intervals will contain the true \\(\\sigma^2\\).",
                 fmt(s2), fmt(100 * conf)))))
  answers <- list(answer("s^2", s2),
                  answer(sprintf("\\text{CI}_{%s\\%%}(\\sigma^2)", fmt(100 * conf)),
                         sprintf("[%s,\\ %s]", fmt(lo), fmt(hi))),
                  answer(sprintf("\\text{CI}_{%s\\%%}(\\sigma)", fmt(100 * conf)),
                         sprintf("[%s,\\ %s]", fmt(sqrt(lo)), fmt(sqrt(hi)))))
  code <- c(code, sprintf("a <- %s", rnum(a)),
            "(n - 1) * s2 / qchisq(c(1 - a/2, a/2), df = n - 1)   # confidence interval for sigma^2")
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}
