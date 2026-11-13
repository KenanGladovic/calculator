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
  t = list(label = "Normalfordelt, ukendt varians (t-test)",
           model = "X_1, \\dots, X_n \\text{ uafhængige } N(\\mu, \\sigma^2), \\text{ ukendt } \\sigma^2"),
  z = list(label = "Normalfordelt, kendt varians σ² (z-test)",
           model = "X_1, \\dots, X_n \\text{ uafhængige } N(\\mu, \\sigma^2), \\text{ kendt } \\sigma^2"),
  large = list(label = "Stor stikprøve, vilkårlig fordeling (z, CLT)",
               model = "X_1, \\dots, X_n \\text{ uafhængige og ens fordelte}, \\ n \\text{ stor}"),
  prop = list(label = "Andel p (Bernoulli, z, CLT)", model = "X_1, \\dots, X_n \\text{ uafhængige Bernoulli}(p)"),
  var = list(label = "Varians σ² for normalfordelt (χ²)", model = "X_1, \\dots, X_n \\text{ uafhængige } N(\\mu, \\sigma^2), \\ \\mu \\text{ og } \\sigma^2 \\text{ ukendte}")
)

solve_mean_test <- function(case = "t", x = NULL, xbar = NA, s2 = NA, n = NA, k = NA, sigma2 = NA,
                            mu0 = NA, alt = c("ne", "gt", "lt"), alpha = 0.05, conf = 0.95) {
  alt <- match.arg(alt)
  if (!case %in% names(TEST_CASES)) stop("Ukendt model.", call. = FALSE)
  if (case == "var") return(solve_var_ci(x = x, s2 = s2, n = n, conf = conf))
  steps <- list(step(sprintf("Statistisk model %s:", book_ref("stikprove")), TEST_CASES[[case]]$model))
  answers <- list(); code <- character()
  par <- if (case == "prop") "p" else "\\mu"
  if (!is.null(x)) {
    n <- length(x)
    if (n < 2) stop("Der skal være mindst to observationer.", call. = FALSE)
    if (case == "prop" && any(!x %in% c(0, 1))) stop("Ved en andel skal data være 0 og 1.", call. = FALSE)
    xbar <- mean(x); s2 <- var(x)
    if (case == "prop") k <- sum(x)
    steps <- c(steps, list(step(sprintf("Estimater %s: stikprøvegennemsnittet og stikprøvevariansen (med \\(n - 1\\) i nævneren), \\(n = %d\\):", book_ref("estimator_mv"), n),
      tpl("\\bar x = \\frac{1}{n}\\sum x_i = `m`, \\qquad s^2 = \\frac{1}{n - 1}\\sum (x_i - \\bar x)^2 = `v`, \\qquad s = `s`", m = xbar, v = s2, s = sqrt(s2)))))
    code <- c(code, sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
              "n <- length(x); xbar <- mean(x); s <- sd(x)")
  } else {
    if (case == "prop") {
      if (is.na(n)) stop("Skriv antal forsøg n.", call. = FALSE)
      if (!is.na(k)) xbar <- k / n else if (!is.na(xbar)) k <- xbar * n else stop("Skriv antal succeser k eller andelen p̂.", call. = FALSE)
    }
    if (is.na(n) || n < 2) stop("Skriv n (mindst 2).", call. = FALSE)
    if (is.na(xbar)) stop("Skriv stikprøvegennemsnittet x̄.", call. = FALSE)
    if (case %in% c("t", "large") && is.na(s2)) stop("Skriv stikprøvevariansen s² (eller s).", call. = FALSE)
    steps <- c(steps, list(step("De givne estimater:",
      if (case == "prop") tpl("\\hat p = \\frac{k}{n} = \\frac{`k`}{`n`} = `m`", k = k, n = n, m = xbar)
      else tpl("n = `n`, \\qquad \\bar x = `m``s`", n = n, m = xbar,
               s = if (!is.na(s2)) tpl(", \\qquad s^2 = `v`, \\quad s = `s`", v = s2, s = sqrt(s2)) else ""))))
    code <- c(code, sprintf("n <- %s; xbar <- %s%s", rnum(n), rnum(xbar), if (!is.na(s2)) sprintf("; s <- sqrt(%s)", rnum(s2)) else ""))
  }
  if (case == "z") {
    if (is.na(sigma2) || sigma2 <= 0) stop("Skriv den kendte varians σ².", call. = FALSE)
    se <- sqrt(sigma2 / n); se_tex <- sprintf("\\frac{\\sigma}{\\sqrt{n}} = \\frac{\\sqrt{%s}}{\\sqrt{%s}}", fmt(sigma2), fmt(n))
  } else if (case == "prop") {
    if (xbar <= 0 || xbar >= 1) stop("p̂ skal ligge strengt mellem 0 og 1.", call. = FALSE)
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
    step(sprintf("%s %%-konfidensinterval for \\(%s\\) %s%s:", fmt(100 * conf), par, ci_ref,
                 if (use_t) ", med \\(t\\)-fraktilen, fordi \\(\\sigma^2\\) er ukendt og estimeres med \\(s^2\\)" else if (case == "z") "" else ", med normalfraktilen (CLT, stort \\(n\\))"),
         sprintf("\\left[\\bar x - %s \\cdot \\text{SE},\\ \\bar x + %s \\cdot \\text{SE}\\right], \\qquad \\text{SE} = %s = %s, \\quad %s = %s",
                 qname(ca / 2), qname(ca / 2), se_tex, fmt(se), qname(ca / 2), fmt(round(q, 4)))),
    step("Sæt ind:", tpl("\\left[`m` - `q` \\cdot `se`,\\ `m` + `q` \\cdot `se`\\right] = [`lo`,\\ `hi`]", m = xbar, q = round(q, 4), se = se, lo = lo, hi = hi)),
    step(sprintf("Fortolkning: gentages forsøget mange gange, vil ca. %s %% af intervallerne, der laves på denne måde, indeholde den sande \\(%s\\). Intervallet er tilfældigt, \\(%s\\) er fast.", fmt(100 * conf), par, par))))
  answers <- c(answers,
               list(answer(sprintf("\\text{KI}_{%s\\%%}", fmt(100 * conf)), sprintf("[%s,\\ %s]", fmt(lo), fmt(hi)))))
  code <- c(code, sprintf("se <- %s", if (case == "z") sprintf("sqrt(%s / n)", rnum(sigma2)) else if (case == "prop") "sqrt(xbar * (1 - xbar) / n)" else "s / sqrt(n)"),
            sprintf("xbar + c(-1, 1) * %s * se   # %s %% konfidensinterval", qcode(1 - ca / 2), fmt_txt(100 * conf)))

  # Test
  if (!is.na(mu0)) {
    se0 <- if (case == "prop") sqrt(mu0 * (1 - mu0) / n) else se
    W <- (xbar - mu0) / se0
    h1 <- c(ne = "\\ne", gt = ">", lt = "<")[[alt]]
    h0 <- c(ne = "=", gt = "\\le", lt = "\\ge")[[alt]]
    steps <- c(steps, list(
      step(sprintf("Hypoteserne %s:", book_ref("hyp")),
           sprintf("H_0: %s %s %s \\qquad H_1: %s %s %s", par, h0, fmt(mu0), par, h1, fmt(mu0))),
      step(sprintf("Teststørrelsen %s%s:", book_ref("test_mean"),
                   if (case == "prop") ", med standardfejlen under \\(H_0\\)" else ""),
           if (case == "prop") tpl("W = \\frac{\\hat p - p_0}{\\sqrt{p_0(1 - p_0)/n}} = \\frac{`m` - `p`}{\\sqrt{`p` \\cdot `q`/`n`}} = `w`", m = xbar, p = mu0, q = 1 - mu0, n = n, w = W)
           else tpl("W = \\frac{\\bar X - \\mu_0}{\\text{SE}} = \\frac{`m` - `p`}{`se`} = `w`", m = xbar, p = mu0,
                    se = se, w = W)),
      step(if (use_t) sprintf("Under \\(H_0\\) er \\(W \\sim t(%s)\\) (\\(n - 1\\) frihedsgrader).",
                              fmt(df)) else "Under \\(H_0\\) er \\(W\\) (tilnærmelsesvis) \\(N(0, 1)\\).")))
    crit <- if (alt == "ne") qf(1 - alpha / 2) else qf(1 - alpha)
    acc_tex <- switch(alt, ne = sprintf("|W| \\le %s = %s", qname(alpha / 2), fmt(round(crit, 4))),
                      gt = sprintf("W \\le %s = %s", qname(alpha), fmt(round(crit, 4))),
                      lt = sprintf("W \\ge -%s = %s", qname(alpha), fmt(round(-crit, 4))))
    accept <- switch(alt, ne = abs(W) <= crit, gt = W <= crit, lt = W >= -crit)
    pv <- switch(alt, ne = 2 * (1 - pf(abs(W))), gt = 1 - pf(W), lt = pf(W))
    steps <- c(steps, list(
      step(sprintf("Acceptområdet ved signifikansniveau \\(\\alpha = %s\\):", fmt(alpha)), acc_tex),
      step(sprintf("Konklusion: \\(W = %s\\) ligger %s acceptområdet, så \\(H_0\\) %s på niveau %s.", fmt(round(W, 4)),
                   if (accept) "i" else "uden for",
                   if (accept) "accepteres (kan ikke forkastes)" else "forkastes", fmt(alpha))),
      step(sprintf("p-værdien %s er sandsynligheden under \\(H_0\\) for en teststørrelse mindst lige så ekstrem som den observerede. Den er ikke sandsynligheden for, at \\(H_0\\) er sand:", book_ref("pvalue")),
           switch(alt, ne = tpl("p = 2P(|W| \\ge `w`) = `p`", w = round(abs(W), 4), p = pv),
                  gt = tpl("p = P(W \\ge `w`) = `p`", w = round(W, 4), p = pv),
                  lt = tpl("p = P(W \\le `w`) = `p`", w = round(W, 4), p = pv))),
      step(sprintf("Signifikansniveauet \\(\\alpha\\) er sandsynligheden for at forkaste \\(H_0\\), når \\(H_0\\) er sand (type I-fejl). \\(H_0\\) forkastes præcis når \\(p < \\alpha\\): her er \\(p = %s\\) %s \\(%s\\).",
                   fmt(pv), if (pv < alpha) "<" else "\\ge", fmt(alpha)))))
    if (alt == "ne" && abs(conf - (1 - alpha)) < 1e-12) {
      steps <- c(steps, list(step(sprintf("Sammenhæng med konfidensintervallet: \\(H_0: %s = %s\\) accepteres på niveau \\(%s\\) præcis når \\(%s\\) ligger i %s %%-intervallet (her: %s).",
                                          par, fmt(mu0), fmt(alpha), fmt(mu0), fmt(100 * conf),
                                          if (mu0 >= lo && mu0 <= hi) "ja" else "nej"))))
    }
    answers <- c(answers, list(answer("W", W, exact = FALSE), answer("p\\text{-værdi}", pv, exact = FALSE),
                               answer("H_0", if (accept) "\\text{accepteres}" else "\\text{forkastes}", rel = ":")))
    altR <- c(ne = "two.sided", gt = "greater", lt = "less")[[alt]]
    code <- c(code, sprintf("W <- (xbar - %s) / %s", rnum(mu0), if (case == "prop") sprintf("sqrt(%s * (1 - %s) / n)", rnum(mu0), rnum(mu0)) else "se"),
              switch(alt,
                     ne = sprintf("2 * (1 - %s)   # p-værdi", if (use_t) "pt(abs(W), df = n - 1)" else "pnorm(abs(W))"),
                     gt = sprintf("1 - %s   # p-værdi", if (use_t) "pt(W, df = n - 1)" else "pnorm(W)"),
                     lt = sprintf("%s   # p-værdi", if (use_t) "pt(W, df = n - 1)" else "pnorm(W)")),
              if (!is.null(x) && use_t) sprintf("t.test(x, mu = %s, alternative = \"%s\", conf.level = %s)   # det hele på én gang", rnum(mu0), altR, rnum(conf)))
  }
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}

# Konfidensinterval for σ² ved normalfordelte data ([IPSR] 8.3.3, Theorem 8.3):
#   Q = (n − 1)S²/σ² ~ χ²(n − 1), og [(n − 1)S²/χ²_{α/2, n−1}, (n − 1)S²/χ²_{1−α/2, n−1}].
#   χ²_{p, n−1} er bogens notation: arealet p ligger til HØJRE, så i R er det qchisq(1 − p, n − 1).
solve_var_ci <- function(x = NULL, s2 = NA, n = NA, conf = 0.95) {
  steps <- list(step(sprintf("Statistisk model %s:", book_ref("stikprove")), TEST_CASES$var$model))
  code <- character()
  if (!is.null(x)) {
    n <- length(x)
    if (n < 2) stop("Der skal være mindst to observationer.", call. = FALSE)
    s2 <- var(x)
    steps <- c(steps, list(step(sprintf("Estimat %s: stikprøvevariansen (med \\(n - 1\\) i nævneren), \\(n = %d\\):", book_ref("estimator_mv"), n),
      tpl("s^2 = \\frac{1}{n - 1}\\sum (x_i - \\bar x)^2 = `v`", v = s2))))
    code <- c(code, sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")), "n <- length(x); s2 <- var(x)")
  } else {
    if (is.na(n) || n < 2) stop("Skriv n (mindst 2).", call. = FALSE)
    if (is.na(s2)) stop("Skriv stikprøvevariansen s² (eller s som fx 3.5^2).", call. = FALSE)
    steps <- c(steps, list(step("De givne estimater:", tpl("n = `n`, \\qquad s^2 = `v`", n = n, v = s2))))
    code <- c(code, sprintf("n <- %s; s2 <- %s", rnum(n), rnum(s2)))
  }
  if (s2 <= 0) stop("s² skal være positiv.", call. = FALSE)
  df <- n - 1; a <- 1 - conf; ss <- df * s2
  q_hi <- stats::qchisq(1 - a / 2, df)   # χ²_{α/2, n−1}, den store
  q_lo <- stats::qchisq(a / 2, df)       # χ²_{1−α/2, n−1}, den lille
  lo <- ss / q_hi; hi <- ss / q_lo
  chi <- function(p) sprintf("\\chi^2_{%s,\\, %s}", fmt(p), fmt(df))
  steps <- c(steps, list(
    step(sprintf("Pivotal størrelse %s: når data er normalfordelte, er", book_ref("ci_normal")),
         tpl("Q = \\frac{(n - 1)S^2}{\\sigma^2} \\sim \\chi^2(n - 1) = \\chi^2(`df`)", df = df)),
    step(sprintf("%s %%-konfidensinterval for \\(\\sigma^2\\). \\(\\chi^2_{p,\\, n-1}\\) er værdien med arealet \\(p\\) til højre, så den store fraktil står i venstre grænse:", fmt(100 * conf)),
         sprintf("\\left[\\frac{(n - 1)s^2}{%s},\\ \\frac{(n - 1)s^2}{%s}\\right], \\qquad %s = %s, \\quad %s = %s",
                 chi(a / 2), chi(1 - a / 2), chi(a / 2), fmt(round(q_hi, 4)), chi(1 - a / 2), fmt(round(q_lo, 4)))),
    step("Sæt ind:", tpl("\\left[\\frac{`df` \\cdot `s`}{`qh`},\\ \\frac{`df` \\cdot `s`}{`ql`}\\right] = \\left[\\frac{`ss`}{`qh`},\\ \\frac{`ss`}{`ql`}\\right] = [`lo`,\\ `hi`]",
                         df = df, s = s2, ss = ss, qh = round(q_hi, 4), ql = round(q_lo, 4), lo = lo, hi = hi)),
    step("Interval for \\(\\sigma\\): tag kvadratroden af begge grænser (kvadratroden er voksende):",
         tpl("\\left[\\sqrt{`lo`},\\ \\sqrt{`hi`}\\right] = [`a`,\\ `b`]", lo = lo, hi = hi, a = sqrt(lo),
             b = sqrt(hi))),
    step(sprintf("Intervallet er ikke symmetrisk om \\(s^2 = %s\\), fordi \\(\\chi^2\\)-fordelingen er skæv. Fortolkning: gentages forsøget mange gange, vil ca. %s %% af intervallerne indeholde den sande \\(\\sigma^2\\).",
                 fmt(s2), fmt(100 * conf)))))
  answers <- list(answer("s^2", s2),
                  answer(sprintf("\\text{KI}_{%s\\%%}(\\sigma^2)", fmt(100 * conf)),
                         sprintf("[%s,\\ %s]", fmt(lo), fmt(hi))),
                  answer(sprintf("\\text{KI}_{%s\\%%}(\\sigma)", fmt(100 * conf)),
                         sprintf("[%s,\\ %s]", fmt(sqrt(lo)), fmt(sqrt(hi)))))
  code <- c(code, sprintf("a <- %s", rnum(a)),
            "(n - 1) * s2 / qchisq(c(1 - a/2, a/2), df = n - 1)   # konfidensinterval for sigma^2")
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}
