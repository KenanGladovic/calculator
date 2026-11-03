# Kapitel 8: konfidensintervaller, test for middelværdien, estimatorer og MLE ------------------
#
# solve_mean_test(): de tre tilfælde fra [IPSR] 8.3.3 og Table 8.2–8.4 (8.4.3):
#   "t":     Xᵢ ~ N(μ, σ²) med ukendt σ²     W = (X̄ − μ₀)/(S/√n),  t-fordeling med n − 1 frihedsgrader
#   "z":     Xᵢ ~ N(μ, σ²) med kendt σ²      W = (X̄ − μ₀)/(σ/√n),  N(0, 1)
#   "large": stor stikprøve, vilkårlig fordeling, W = (X̄ − μ₀)/(S/√n) ≈ N(0, 1) (CLT)
#   "prop":  andel p (Bernoulli), p̂ = k/n.  CI med √(p̂(1 − p̂)/n), test med √(p₀(1 − p₀)/n)
# Data som liste, eller som opsummering (x̄, s² eller s, n).
# solve_estimator(): bias, varians og MSE for lineære estimatorer Σ aᵢXᵢ (+ c), symbolsk i parameteren.
# solve_mle(): MLE for standardfordelinger (lukkede formler) eller en egen tæthed/PMF med parameteren theta.

TEST_CASES <- list(
  t = list(label = "Normalfordelt, ukendt varians (t-test)", model = "X_1, \\dots, X_n \\text{ uafhængige } N(\\mu, \\sigma^2), \\text{ ukendt } \\sigma^2"),
  z = list(label = "Normalfordelt, kendt varians σ² (z-test)", model = "X_1, \\dots, X_n \\text{ uafhængige } N(\\mu, \\sigma^2), \\text{ kendt } \\sigma^2"),
  large = list(label = "Stor stikprøve, vilkårlig fordeling (z, CLT)", model = "X_1, \\dots, X_n \\text{ uafhængige og ens fordelte}, \\ n \\text{ stor}"),
  prop = list(label = "Andel p (Bernoulli, z, CLT)", model = "X_1, \\dots, X_n \\text{ uafhængige Bernoulli}(p)")
)

solve_mean_test <- function(case = "t", x = NULL, xbar = NA, s2 = NA, n = NA, k = NA, sigma2 = NA,
                            mu0 = NA, alt = c("ne", "gt", "lt"), alpha = 0.05, conf = 0.95) {
  alt <- match.arg(alt)
  if (!case %in% names(TEST_CASES)) stop("Ukendt model.", call. = FALSE)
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
    code <- c(code, sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")), "n <- length(x); xbar <- mean(x); s <- sd(x)")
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
      else tpl("n = `n`, \\qquad \\bar x = `m``s`", n = n, m = xbar, s = if (!is.na(s2)) tpl(", \\qquad s^2 = `v`, \\quad s = `s`", v = s2, s = sqrt(s2)) else ""))))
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
  if (!is.null(x) && case != "prop") answers <- c(answers, list(answer("s^2", s2)))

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
  answers <- c(answers, list(answer(sprintf("\\text{KI}_{%s\\%%}", fmt(100 * conf)), sprintf("[%s,\\ %s]", fmt(lo), fmt(hi)))))
  code <- c(code, sprintf("se <- %s", if (case == "z") sprintf("sqrt(%s / n)", rnum(sigma2)) else if (case == "prop") "sqrt(xbar * (1 - xbar) / n)" else "s / sqrt(n)"),
            sprintf("xbar + c(-1, 1) * %s * se   # %s %% konfidensinterval", qcode(1 - ca / 2), fmt_txt(100 * conf)))

  # Test
  if (!is.na(mu0)) {
    se0 <- if (case == "prop") sqrt(mu0 * (1 - mu0) / n) else se
    W <- (xbar - mu0) / se0
    h1 <- c(ne = "\\ne", gt = ">", lt = "<")[[alt]]
    h0 <- c(ne = "=", gt = "\\le", lt = "\\ge")[[alt]]
    steps <- c(steps, list(
      step(sprintf("Hypoteserne %s:", book_ref("hyp")), sprintf("H_0: %s %s %s \\qquad H_1: %s %s %s", par, h0, fmt(mu0), par, h1, fmt(mu0))),
      step(sprintf("Teststørrelsen %s%s:", book_ref("test_mean"),
                   if (case == "prop") ", med standardfejlen under \\(H_0\\)" else ""),
           if (case == "prop") tpl("W = \\frac{\\hat p - p_0}{\\sqrt{p_0(1 - p_0)/n}} = \\frac{`m` - `p`}{\\sqrt{`p` \\cdot `q`/`n`}} = `w`", m = xbar, p = mu0, q = 1 - mu0, n = n, w = W)
           else tpl("W = \\frac{\\bar X - \\mu_0}{\\text{SE}} = \\frac{`m` - `p`}{`se`} = `w`", m = xbar, p = mu0, se = se, w = W)),
      step(if (use_t) sprintf("Under \\(H_0\\) er \\(W \\sim t(%s)\\) (\\(n - 1\\) frihedsgrader).", fmt(df)) else "Under \\(H_0\\) er \\(W\\) (tilnærmelsesvis) \\(N(0, 1)\\).")))
    crit <- if (alt == "ne") qf(1 - alpha / 2) else qf(1 - alpha)
    acc_tex <- switch(alt, ne = sprintf("|W| \\le %s = %s", qname(alpha / 2), fmt(round(crit, 4))),
                      gt = sprintf("W \\le %s = %s", qname(alpha), fmt(round(crit, 4))),
                      lt = sprintf("W \\ge -%s = %s", qname(alpha), fmt(round(-crit, 4))))
    accept <- switch(alt, ne = abs(W) <= crit, gt = W <= crit, lt = W >= -crit)
    pv <- switch(alt, ne = 2 * (1 - pf(abs(W))), gt = 1 - pf(W), lt = pf(W))
    steps <- c(steps, list(
      step(sprintf("Acceptområdet ved signifikansniveau \\(\\alpha = %s\\):", fmt(alpha)), acc_tex),
      step(sprintf("Konklusion: \\(W = %s\\) ligger %s acceptområdet, så \\(H_0\\) %s på niveau %s.", fmt(round(W, 4)), if (accept) "i" else "uden for",
                   if (accept) "accepteres (kan ikke forkastes)" else "forkastes", fmt(alpha))),
      step(sprintf("p-værdien %s er sandsynligheden under \\(H_0\\) for en teststørrelse mindst lige så ekstrem som den observerede. Den er ikke sandsynligheden for, at \\(H_0\\) er sand:", book_ref("pvalue")),
           switch(alt, ne = tpl("p = 2P(|W| \\ge `w`) = `p`", w = round(abs(W), 4), p = pv), gt = tpl("p = P(W \\ge `w`) = `p`", w = round(W, 4), p = pv),
                  lt = tpl("p = P(W \\le `w`) = `p`", w = round(W, 4), p = pv))),
      step(sprintf("Signifikansniveauet \\(\\alpha\\) er sandsynligheden for at forkaste \\(H_0\\), når \\(H_0\\) er sand (type I-fejl). \\(H_0\\) forkastes præcis når \\(p < \\alpha\\): her er \\(p = %s\\) %s \\(%s\\).",
                   fmt(pv), if (pv < alpha) "<" else "\\ge", fmt(alpha)))))
    if (alt == "ne" && abs(conf - (1 - alpha)) < 1e-12) {
      steps <- c(steps, list(step(sprintf("Sammenhæng med konfidensintervallet: \\(H_0: %s = %s\\) accepteres på niveau \\(%s\\) præcis når \\(%s\\) ligger i %s %%-intervallet (her: %s).",
                                          par, fmt(mu0), fmt(alpha), fmt(mu0), fmt(100 * conf), if (mu0 >= lo && mu0 <= hi) "ja" else "nej"))))
    }
    answers <- c(answers, list(answer("W", W, exact = FALSE), answer("p\\text{-værdi}", pv, exact = FALSE),
                               answer("H_0", if (accept) "\\text{accepteres}" else "\\text{forkastes}", rel = ":")))
    altR <- c(ne = "two.sided", gt = "greater", lt = "less")[[alt]]
    code <- c(code, sprintf("W <- (xbar - %s) / %s", rnum(mu0), if (case == "prop") sprintf("sqrt(%s * (1 - %s) / n)", rnum(mu0), rnum(mu0)) else "se"),
              switch(alt, ne = sprintf("2 * (1 - %s)   # p-værdi", if (use_t) "pt(abs(W), df = n - 1)" else "pnorm(abs(W))"),
                     gt = sprintf("1 - %s   # p-værdi", if (use_t) "pt(W, df = n - 1)" else "pnorm(W)"),
                     lt = sprintf("%s   # p-værdi", if (use_t) "pt(W, df = n - 1)" else "pnorm(W)")),
              if (!is.null(x) && use_t) sprintf("t.test(x, mu = %s, alternative = \"%s\", conf.level = %s)   # det hele på én gang", rnum(mu0), altR, rnum(conf)))
  }
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}

# Estimatorer ----------------------------------------------------------------------------------
# E[X] = k·θ og Var(X) som TeX og som funktion af θ (θ er parameteren, der skal estimeres)
ESTIM_DISTS <- list(
  poisson = list(label = "Poisson(λ)", th = "\\lambda", k = 1, var_tex = "\\lambda", var = function(t) t),
  bernoulli = list(label = "Bernoulli(p)", th = "p", k = 1, var_tex = "p(1 - p)", var = function(t) t * (1 - t)),
  binomial = list(label = "Binomial(m, p), m kendt", th = "p", k = "m", var_tex = "m p(1 - p)", var = function(t, m) m * t * (1 - t)),
  normal = list(label = "Normal N(μ, σ²)", th = "\\mu", k = 1, var_tex = "\\sigma^2", var = NULL),
  exp_mean = list(label = "Exponential(λ), middelværdien θ = 1/λ", th = "\\theta", k = 1, var_tex = "\\theta^2", var = function(t) t^2),
  uniform = list(label = "Uniform(0, θ)", th = "\\theta", k = 1 / 2, var_tex = "\\frac{\\theta^2}{12}", var = function(t) t^2 / 12)
)

# Estimatoren som udtryk i x1, …, xn, S = x1 + … + xn og xbar = S/n. Giver koefficienterne aᵢ og konstanten c
estimator_coefs <- function(txt, n) {
  vars <- c(paste0("x", seq_len(n)), "S", "xbar")
  e <- tryCatch(parse_safe(txt, vars), error = function(err) stop(sprintf("Estimatoren: %s Brug x1, …, x%d, S (summen) eller xbar.", conditionMessage(err), n), call. = FALSE))
  m <- mp_of(e, vars)
  lin <- mp_linear(m, length(vars))
  if (is.null(lin)) stop("Estimatoren skal være lineær i observationerne, fx (x1 + x2)/2 eller S/1800.", call. = FALSE)
  a <- lin[2:(n + 1)] + lin[n + 2] + lin[n + 3] / n
  list(a = a, c = lin[1])
}

# Koefficient gange et TeX-udtryk, fx "\frac{3}{10}\lambda"
coef_tex <- function(k, t) {
  if (abs(k) < 1e-15) return("0")
  if (abs(k - 1) < 1e-12) return(t)
  if (abs(k + 1) < 1e-12) return(paste0("-", t))
  sep <- if (grepl("^\\\\frac|^[0-9]", t) || top_pm(t)) " \\cdot " else " "
  paste0(val_tex(k), sep, if (top_pm(t)) sprintf("\\left(%s\\right)", t) else t)
}

solve_estimator <- function(dist, n, est1, est2 = "", m = NA) {
  D <- ESTIM_DISTS[[dist]]
  if (is.null(D)) stop("Ukendt fordeling.", call. = FALSE)
  if (n < 1 || abs(n - round(n)) > 1e-9) stop("n skal være et helt tal ≥ 1.", call. = FALSE)
  k <- if (identical(D$k, "m")) { if (is.na(m)) stop("Skriv m (antal forsøg i hver Binomial).", call. = FALSE); m } else D$k
  th <- D$th
  vt <- if (dist == "binomial") sprintf("%s p(1 - p)", fmt(m)) else D$var_tex
  Ex_tex <- coef_tex(k, th)
  steps <- list(step(sprintf("Stikprøven %s: \\(X_1, \\dots, X_{%s}\\) uafhængige og %s. Middelværdi og varians af én observation:", book_ref("stikprove"), fmt(n), sub("Exponential\\(λ\\), middelværdien θ = 1/λ", "Exponential med middelværdi \\\\(\\\\theta\\\\)", D$label)),
                     sprintf("E[X_i] = %s, \\qquad \\operatorname{Var}(X_i) = %s", Ex_tex, vt)))
  answers <- list(); out <- list()
  ests <- list(est1, est2); ests <- ests[nzchar(trimws(unlist(ests)))]
  for (j in seq_along(ests)) {
    cf <- estimator_coefs(ests[[j]], n)
    sa <- sum(cf$a); sa2 <- sum(cf$a^2)
    lab <- if (length(ests) > 1) sprintf("\\hat{%s}_%d", th, j) else sprintf("\\hat{%s}", th)
    btheta <- k * sa - 1
    bias_tex <- paste0(coef_tex(btheta, th), if (abs(cf$c) > 1e-15) paste0(if (cf$c > 0) " + " else " - ", val_tex(abs(cf$c))) else "")
    if (abs(btheta) < 1e-12 && abs(cf$c) > 1e-15) bias_tex <- val_tex(cf$c)
    unb <- abs(btheta) < 1e-12 && abs(cf$c) < 1e-15
    # Binomial: m p(1 - p) samles med koefficienten, så svaret er fx \frac{1}{1800} p(1 - p)
    var_tex <- if (dist == "binomial") coef_tex(sa2 * m, "p(1 - p)") else coef_tex(sa2, vt)
    mse_tex <- if (unb) var_tex else sprintf("%s + \\left(%s\\right)^2", var_tex, bias_tex)
    show_a <- if (n <= 8) paste(vapply(seq_len(n), function(i) sprintf("%s X_{%d}", if (abs(cf$a[i] - 1) < 1e-12) "" else val_tex(cf$a[i]), i), ""), collapse = " + ")
              else if (length(unique(round(cf$a, 12))) == 1) sprintf("%s \\sum_{i=1}^{%s} X_i", val_tex(cf$a[1]), fmt(n)) else "\\sum a_i X_i"
    steps <- c(steps, list(
      step(sprintf("\\(%s = %s\\). Middelværdien er lineær %s:", lab, gsub("+ -", "- ", show_a, fixed = TRUE), book_ref("linearitet")),
           sprintf("E[%s] = \\Big(\\sum a_i\\Big) E[X_1]%s = %s \\cdot %s%s = %s", lab, if (abs(cf$c) > 1e-15) " + c" else "", val_tex(sa), paren(Ex_tex),
                   if (abs(cf$c) > 1e-15) paste0(" + ", val_tex(cf$c)) else "", paste0(coef_tex(k * sa, th), if (abs(cf$c) > 1e-15) paste0(" + ", val_tex(cf$c)) else ""))),
      step(sprintf("Bias %s: \\(B(%s) = E[%s] - %s\\). %s", book_ref("estimator"), lab, lab, th, if (unb) "Den er 0, så estimatoren er unbiased (central)." else "Den er ikke 0, så estimatoren er biased."),
           sprintf("B(%s) = %s", lab, if (unb) "0" else bias_tex)),
      step("Variansen: observationerne er uafhængige, så \\(\\operatorname{Var}(\\sum a_i X_i) = \\sum a_i^2 \\operatorname{Var}(X_i)\\):",
           sprintf("\\operatorname{Var}(%s) = %s \\cdot %s = %s", lab, val_tex(sa2), paren(vt), var_tex)),
      step("MSE er varians plus bias i anden:", sprintf("\\operatorname{MSE}(%s) = \\operatorname{Var}(%s) + B(%s)^2 = %s", lab, lab, lab, mse_tex))))
    answers <- c(answers, list(answer(sprintf("B(%s)", lab), if (unb) "0" else bias_tex), answer(sprintf("\\operatorname{MSE}(%s)", lab), mse_tex)))
    out[[j]] <- list(unb = unb, sa2 = sa2, lab = lab)
  }
  if (length(out) == 2) {
    if (out[[1]]$unb && out[[2]]$unb) {
      best <- if (out[[1]]$sa2 <= out[[2]]$sa2) 1 else 2
      steps <- c(steps, list(step(sprintf("Sammenligning: begge er unbiased, så den med mindst varians (og dermed mindst MSE) er bedst. \\(%s\\) har \\(\\sum a_i^2 = %s\\) mod \\(%s\\), så \\(%s\\) er bedst for alle værdier af \\(%s\\).",
                                          out[[best]]$lab, val_tex(out[[best]]$sa2), val_tex(out[[3 - best]]$sa2), out[[best]]$lab, th))))
      answers <- c(answers, list(answer("\\text{bedst}", out[[best]]$lab, rel = ":")))
    } else {
      steps <- c(steps, list(step("Sammenligning: mindst MSE er bedst. Mindst én er biased, så MSE afhænger af parameteren; sammenlign udtrykkene ovenfor for de relevante værdier.")))
    }
  }
  res <- new_result(answers, steps)
  res$main <- 0
  res
}

# MLE ------------------------------------------------------------------------------------------
MLE_CLOSED <- list(
  bernoulli = list(label = "Bernoulli(p)", par = "p", est = function(x) mean(x), tex = "\\hat p = \\bar x", l = "\\ell(p) = \\sum x_i \\ln p + \\left(n - \\sum x_i\\right)\\ln(1 - p)"),
  binomial = list(label = "Binomial(m, p), m kendt", par = "p", est = function(x, m) mean(x) / m, tex = "\\hat p = \\frac{\\bar x}{m}", l = "\\ell(p) = \\text{konst} + \\sum x_i \\ln p + \\left(nm - \\sum x_i\\right)\\ln(1 - p)"),
  poisson = list(label = "Poisson(λ)", par = "\\lambda", est = function(x) mean(x), tex = "\\hat\\lambda = \\bar x", l = "\\ell(\\lambda) = -n\\lambda + \\sum x_i \\ln\\lambda - \\sum \\ln(x_i!)"),
  geometric = list(label = "Geometric(p)", par = "p", est = function(x) 1 / mean(x), tex = "\\hat p = \\frac{1}{\\bar x}", l = "\\ell(p) = n\\ln p + \\left(\\sum x_i - n\\right)\\ln(1 - p)"),
  exponential = list(label = "Exponential(λ)", par = "\\lambda", est = function(x) 1 / mean(x), tex = "\\hat\\lambda = \\frac{1}{\\bar x}", l = "\\ell(\\lambda) = n\\ln\\lambda - \\lambda\\sum x_i"),
  normal = list(label = "Normal N(μ, σ²)", par = "\\mu, \\sigma^2", est = NULL, tex = "\\hat\\mu = \\bar x, \\quad \\hat\\sigma^2 = \\frac{1}{n}\\sum (x_i - \\bar x)^2",
                l = "\\ell(\\mu, \\sigma^2) = -\\frac{n}{2}\\ln(2\\pi\\sigma^2) - \\frac{1}{2\\sigma^2}\\sum (x_i - \\mu)^2"),
  uniform = list(label = "Uniform(0, θ)", par = "\\theta", est = function(x) max(x), tex = "\\hat\\theta = \\max\\{x_1, \\dots, x_n\\}", l = "L(\\theta) = \\theta^{-n} \\text{ for } \\theta \\ge \\max x_i, \\text{ ellers } 0")
)

# ln f skrevet ud med logaritmereglerne, som i hånden: ln(ab) = ln a + ln b, ln(a/b) = ln a − ln b,
# ln(a^b) = b ln a og ln(e^u) = u. Så bliver ℓ'(θ) pæn, fx 1/(θ + 1) + ln x
log_expand <- function(e) {
  e <- strip_paren(e)
  if (is_fn(e, "*")) return(call("+", log_expand(e[[2]]), log_expand(e[[3]])))
  if (is_fn(e, "/")) return(call("-", log_expand(e[[2]]), log_expand(e[[3]])))
  if (is_fn(e, "^")) return(call("*", e[[3]], log_expand(e[[2]])))
  if (is_fn(e, "exp")) return(e[[2]])
  if (is_fn(e, "sqrt")) return(call("*", 0.5, log_expand(e[[2]])))
  call("log", e)
}

# Fjern led som 0 og faktorer 1 efter D(), fx 0 + 1/(theta + 1) + log(x) * 1
simplify_d <- function(e) {
  if (!is.call(e)) return(e)
  e[-1] <- lapply(as.list(e)[-1], simplify_d)
  isn <- function(z, v) is.numeric(z) && length(z) == 1 && z == v
  if (is_fn(e, "+") && length(e) == 3) { if (isn(e[[2]], 0)) return(e[[3]]); if (isn(e[[3]], 0)) return(e[[2]]) }
  if (is_fn(e, "-") && length(e) == 3 && isn(e[[3]], 0)) return(e[[2]])
  if (is_fn(e, "-") && length(e) == 3 && isn(e[[2]], 0)) return(call("-", e[[3]]))
  # 1/(-a) = -1/a
  if (is_fn(e, "/") && is_fn(strip_paren(e[[3]]), "-") && length(strip_paren(e[[3]])) == 2) return(call("-", call("/", e[[2]], strip_paren(e[[3]])[[2]])))
  if (is_fn(e, "*")) { if (isn(e[[2]], 1)) return(e[[3]]); if (isn(e[[3]], 1)) return(e[[2]]); if (isn(e[[2]], 0) || isn(e[[3]], 0)) return(0) }
  if (is_fn(e, "(") && !is.call(e[[2]])) return(e[[2]])
  e
}

solve_mle <- function(model, x = NULL, n = NA, xbar = NA, m = NA, f_expr = "", th_lo = NA, th_hi = NA) {
  steps <- list(); answers <- list(); code <- character()
  if (model != "custom") {
    M <- MLE_CLOSED[[model]]
    if (is.null(x)) {
      if (!model %in% c("bernoulli", "binomial", "poisson", "geometric", "exponential") || is.na(n) || is.na(xbar)) {
        stop("Skriv data, eller n og x̄ (virker for Bernoulli, Binomial, Poisson, Geometric og Exponential).", call. = FALSE)
      }
      x <- NULL
    } else { n <- length(x); xbar <- mean(x) }
    steps <- c(steps, list(
      step(sprintf("Model: \\(X_1, \\dots, X_n\\) uafhængige \\(%s\\). Log-likelihood %s:", sub("θ", "\\\\theta", sub("λ", "\\\\lambda", M$label)), book_ref("mle")), M$l),
      step("Differentiér, sæt lig 0, og løs. Resultatet er den kendte formel:", M$tex)))
    if (model == "normal") {
      s2ml <- mean((x - xbar)^2)
      steps <- c(steps, list(step("Sæt data ind:", tpl("\\hat\\mu = `m`, \\qquad \\hat\\sigma^2 = \\frac{1}{`n`}\\sum (x_i - `m`)^2 = `v`", m = xbar, n = n, v = s2ml)),
                             step("\\(\\hat\\mu\\) er unbiased. \\(\\hat\\sigma^2\\) er biased, fordi \\(E[\\hat\\sigma^2] = \\frac{n-1}{n}\\sigma^2\\). Stikprøvevariansen \\(S^2 = \\frac{1}{n-1}\\sum (X_i - \\bar X)^2\\) er unbiased.")))
      answers <- list(answer("\\hat\\mu_{ML}", xbar), answer("\\hat\\sigma^2_{ML}", s2ml), answer("s^2", var(x)))
      code <- c(sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")), "mean(x)                  # mu-hat", "mean((x - mean(x))^2)    # sigma^2-hat (ML)", "var(x)                   # s^2 (unbiased)")
    } else {
      th <- if (model == "binomial") { if (is.na(m)) stop("Skriv m.", call. = FALSE); xbar / m } else if (model == "uniform") max(x) else M$est(if (is.null(x)) xbar else x)
      steps <- c(steps, list(step("Sæt data ind:", sprintf("%s = %s", sub(" = .*", "", M$tex), fmt(th)))))
      answers <- list(answer(sprintf("\\hat{%s}_{ML}", M$par), th))
      code <- c(if (!is.null(x)) sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
                switch(model, bernoulli = , poisson = "mean(x)", binomial = sprintf("mean(x) / %s", rnum(m)), geometric = , exponential = "1 / mean(x)", uniform = "max(x)"))
    }
    res <- new_result(answers, steps, code = code)
    res$main <- 0
    return(res)
  }
  # Egen tæthed eller PMF med parameteren theta
  if (is.null(x) || !length(x)) stop("Skriv observationerne.", call. = FALSE)
  fl <- tryCatch(parse_safe(f_expr, c("x", "theta")), error = function(e) stop(sprintf("f(x; θ): %s", conditionMessage(e)), call. = FALSE))
  if (!"theta" %in% all.vars(fl)) stop("Tætheden skal indeholde parameteren theta.", call. = FALSE)
  lf <- log_expand(fl)
  dl <- tryCatch(D(lf, "theta"), error = function(e) NULL)
  if (!is.null(dl)) dl <- tryCatch(simplify_d(dl), error = function(e) dl)
  ell <- function(t) vapply(t, function(t1) sum(log(vapply(x, function(xi) as.numeric(eval(fl, list2env(list(x = xi, theta = t1), parent = baseenv()))), 0))), 0)
  if (is.na(th_lo)) th_lo <- -10; if (is.na(th_hi)) th_hi <- 10
  g <- seq(th_lo, th_hi, length.out = 2001)
  lv <- suppressWarnings(ell(g)); lv[!is.finite(lv)] <- NA
  if (all(is.na(lv))) stop("Log-likelihood er ikke endelig for nogen θ i søgeintervallet. Ret intervallet for θ.", call. = FALSE)
  i <- which.max(lv)
  o <- optimize(function(t) { v <- suppressWarnings(ell(t)); if (is.finite(v)) v else -1e300 }, c(g[max(1, i - 2)], g[min(length(g), i + 2)]), maximum = TRUE, tol = 1e-12)
  th <- o$maximum
  if (i == 1 || i == length(g)) stop(sprintf("Maksimum ligger ved kanten af søgeintervallet [%s, %s]. Udvid intervallet for θ.", fmt_txt(th_lo), fmt_txt(th_hi)), call. = FALSE)
  ftex <- to_tex(fl); n <- length(x)
  steps <- list(
    step(sprintf("Likelihood og log-likelihood %s for observationerne \\(x_1, \\dots, x_{%d}\\):", book_ref("mle"), n),
         sprintf("L(\\theta) = \\prod_{i=1}^{%d} f(x_i; \\theta), \\quad \\ell(\\theta) = \\sum_{i=1}^{%d} \\ln f(x_i; \\theta), \\quad f(x; \\theta) = %s", n, n, ftex)),
    if (!is.null(dl)) step("Differentiér \\(\\ln f\\) med hensyn til \\(\\theta\\), og sæt summen lig 0:",
                           sprintf("\\ell'(\\theta) = \\sum_{i=1}^{%d} %s = 0", n, {
                             # x_i inde i summen, og parentes om en sum af led
                             t <- to_tex(do.call(substitute, list(dl, list(x = as.symbol("x_i")))))
                             if (is_fn(dl, "+") || is_fn(dl, "-")) sprintf("\\left(%s\\right)", t) else t
                           })),
    step("Løs numerisk (maksimum af \\(\\ell\\), se plottet):", tpl("\\hat\\theta_{ML} = `t`", t = th)))
  steps <- Filter(Negate(is.null), steps)
  rc <- recognize_constant(th)
  answers <- list(answer("\\hat\\theta_{ML}", th, exact = FALSE, exact_tex = rc))
  if (n == 1 && !is.null(dl)) {
    cands <- tryCatch(sym_inverse(dl, "theta", start = 0), error = function(e) list())
    for (cd in cands) {
      e2 <- do.call(substitute, list(cd$h, list(x = x[1])))
      v <- tryCatch(eval(e2, baseenv()), error = function(e) NA)
      if (is.finite(v) && abs(v - th) < 1e-6) {
        h <- simplify_d(cd$h)
        steps <- c(steps, list(step("Med én observation kan \\(\\theta\\) isoleres:",
                                    sprintf("\\hat\\theta = %s = %s = %s", to_tex(h), to_tex(simplify_d(do.call(substitute, list(h, list(x = x[1]))))), fmt(v)))))
        break
      }
    }
  }
  code <- c(sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
            sprintf("ell <- function(theta) sum(log(%s))", deparse1(fl)),
            sprintf("optimize(ell, c(%s, %s), maximum = TRUE)$maximum", rnum(th_lo), rnum(th_hi)))
  res <- new_result(answers, steps, code = code,
    plot = function() {
      plot(g, lv, type = "l", lwd = 2, col = COL_INK, xlab = expression(theta), ylab = "log-likelihood", bty = "l", las = 1)
      abline(v = th, lty = 2, lwd = 2, col = COL_MARK)
    }, plot_caption = "<b>Log-likelihood \\(\\ell(\\theta)\\).</b> Den stiplede linje er maksimum, \\(\\hat\\theta_{ML}\\).")
  res$main <- 0
  res
}
