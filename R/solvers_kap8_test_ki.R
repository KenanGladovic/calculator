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
         tpl("\\left[\\sqrt{`lo`},\\ \\sqrt{`hi`}\\right] = [`a`,\\ `b`]", lo = lo, hi = hi, a = sqrt(lo), b = sqrt(hi))),
    step(sprintf("Intervallet er ikke symmetrisk om \\(s^2 = %s\\), fordi \\(\\chi^2\\)-fordelingen er skæv. Fortolkning: gentages forsøget mange gange, vil ca. %s %% af intervallerne indeholde den sande \\(\\sigma^2\\).",
                 fmt(s2), fmt(100 * conf)))))
  answers <- list(answer("s^2", s2),
                  answer(sprintf("\\text{KI}_{%s\\%%}(\\sigma^2)", fmt(100 * conf)), sprintf("[%s,\\ %s]", fmt(lo), fmt(hi))),
                  answer(sprintf("\\text{KI}_{%s\\%%}(\\sigma)", fmt(100 * conf)), sprintf("[%s,\\ %s]", fmt(sqrt(lo)), fmt(sqrt(hi)))))
  code <- c(code, sprintf("a <- %s", rnum(a)),
            "(n - 1) * s2 / qchisq(c(1 - a/2, a/2), df = n - 1)   # konfidensinterval for sigma^2")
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

# Middelværdi og varians af én observation som R-udtryk i parametrene (til den symbolske estimator)
ESTIM_SYM <- list(
  poisson = list(M = quote(lambda), V = quote(lambda), par = "lambda"),
  bernoulli = list(M = quote(p), V = quote(p * (1 - p)), par = "p"),
  binomial = list(M = quote(m * p), V = quote(m * p * (1 - p)), par = "p"),
  normal = list(M = quote(mu), V = quote(sigma^2), par = c("mu", "sigma")),
  exp_mean = list(M = quote(theta), V = quote(theta^2), par = "theta"),
  uniform = list(M = quote(theta / 2), V = quote(theta^2 / 12), par = "theta")
)

est_tex <- function(e, var) {
  t <- tryCatch(with_var(var, ms_tex(ms_of(e, function(z) NA))), error = function(err) to_tex(e))
  t <- gsub("([A-Za-z0-9}]+) \\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{\\1}{\\2}", t, perl = TRUE)
  t <- gsub("\\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{1}{\\1}", t, perl = TRUE)
  # \frac{1}{n} \sigma^{2} skrives \frac{\sigma^{2}}{n}, som i hånden
  gsub("\\\\frac\\{1\\}\\{([^{}]+)\\} (\\\\?[A-Za-z]+(\\^\\{[^{}]+\\})?)(?=$| [+-])", "\\\\frac{\\2}{\\1}", t, perl = TRUE)
}
# Estimatoren som TeX med \bar X og S^2
est_show <- function(txt) {
  # S (summen) vises som Σ X_i, så den ikke forveksles med S² (stikprøvevariansen)
  e <- do.call(substitute, list(str2lang(txt), list(S = as.symbol("SUMXI"))))
  t <- to_tex(e)
  t <- gsub("SUMXI", "\\sum X_i", t, fixed = TRUE)
  t <- gsub("xbar", "\\bar X", t, fixed = TRUE)
  gsub("s2", "S^2", t, fixed = TRUE)
}

# Estimator i xbar, S (= n·xbar) og s2 (stikprøvevariansen), med n som tal eller bogstav.
# Koefficienterne til 1, xbar, xbar² og s2 findes med D(), så de må indeholde n (fx s2/n)
solve_estimator_sym <- function(dist, n_txt, est1, est2 = "", m = NA, target = "") {
  D0 <- ESTIM_DISTS[[dist]]; Sy <- ESTIM_SYM[[dist]]
  if (is.null(Sy)) stop("Ukendt fordeling.", call. = FALSE)
  pv <- Sy$par[1]
  n_sym <- grepl("^[A-Za-z]", trimws(n_txt))
  nv <- if (n_sym) as.symbol("n") else parse_int(n_txt, "n", 1)
  M <- Sy$M; V <- Sy$V
  if (dist == "binomial") { if (is.na(m)) stop("Skriv m.", call. = FALSE); M <- do.call(substitute, list(M, list(m = m))); V <- do.call(substitute, list(V, list(m = m))) }
  tgt <- if (nzchar(trimws(target %||% ""))) tryCatch(parse_safe(target, c(Sy$par, "n")), error = function(e) stop(sprintf("Parameteren: %s", conditionMessage(e)), call. = FALSE)) else as.symbol(pv)
  th_tex <- to_tex(tgt)
  sub_n <- function(e) if (n_sym) e else do.call(substitute, list(e, list(n = nv)))
  ex_tex <- est_tex(M, pv); vx_tex <- est_tex(V, pv)
  steps <- list(
    step(sprintf("Stikprøven %s: \\(X_1, \\dots, X_n\\) uafhængige og %s med \\(E[X_i] = %s\\) og \\(\\operatorname{Var}(X_i) = %s\\). For \\(\\bar X\\) og \\(S^2\\) gælder %s:",
                 book_ref("stikprove"), D0$label, ex_tex, vx_tex, book_ref("estimator_mv")),
         sprintf("E[\\bar X] = %s, \\quad \\operatorname{Var}(\\bar X) = %s, \\quad E[\\bar X^2] = \\operatorname{Var}(\\bar X) + (E[\\bar X])^2, \\quad E[S^2] = %s",
                 ex_tex, est_tex(call("/", V, if (n_sym) quote(n) else nv), pv), vx_tex)))
  answers <- list(); out <- list()
  ests <- Filter(function(t) nzchar(trimws(t)), list(est1, est2))
  for (j in seq_along(ests)) {
    g <- tryCatch(parse_safe(ests[[j]], c("xbar", "S", "s2", "n")), error = function(e) stop(sprintf("Estimatoren: %s Brug xbar, S og s2 (og n).", conditionMessage(e)), call. = FALSE))
    g <- sub_n(do.call(substitute, list(g, list(S = call("*", quote(n), quote(xbar))))))
    if (!n_sym) g <- do.call(substitute, list(g, list(n = nv)))
    # Koefficienter: g = c0 + c1·xbar + c2·xbar² + c3·s2
    z <- list(xbar = 0, s2 = 0)
    at0 <- function(e) do.call(substitute, list(e, z))
    c3 <- tryCatch(at0(D(g, "s2")), error = function(e) NULL); d1 <- tryCatch(D(g, "xbar"), error = function(e) NULL)
    if (is.null(c3) || is.null(d1)) stop("Estimatoren skal være et polynomium i xbar (højst grad 2) og s2.", call. = FALSE)
    c1 <- at0(d1); c2 <- call("/", at0(D(d1, "xbar")), 2); c0 <- at0(g)
    # Tjek, at g faktisk har den form (fx ingen xbar·s2 eller xbar³)
    chk <- function(xb, s, nn) { env <- list2env(list(xbar = xb, s2 = s, n = nn), parent = baseenv())
      abs(eval(g, env) - (eval(c0, env) + eval(c1, env) * xb + eval(c2, env) * xb^2 + eval(c3, env) * s)) }
    if (max(chk(1.3, 0.7, 7), chk(-2.1, 3.3, 11), chk(0.4, 1.9, 4)) > 1e-8) stop("Estimatoren skal være et polynomium i xbar (højst grad 2) plus et led med s2.", call. = FALSE)
    Vn <- call("/", V, if (n_sym) quote(n) else nv)
    E <- call("+", call("+", c0, call("*", c1, call("(", M))), call("+", call("*", c2, call("(", call("+", Vn, call("^", call("(", M), 2)))), call("*", c3, call("(", V))))
    B <- call("-", E, call("(", tgt))
    lab <- if (length(ests) > 1) sprintf("\\hat\\theta_%d", j) else "\\hat\\theta"
    # Unbiased: bias 0 for alle afprøvede værdier af parametrene og n
    pars <- setdiff(all.vars(B), "n")
    zero <- all(vapply(list(c(0.3, 5), c(1.7, 12), c(0.45, 3)), function(pp) {
      env <- c(setNames(as.list(rep(pp[1], length(pars))), pars), list(n = pp[2]))
      abs(eval(B, list2env(env, parent = baseenv()))) < 1e-10
    }, logical(1)))
    Et <- est_tex(E, pv); Bt <- if (zero) "0" else est_tex(B, pv)
    linear <- isTRUE(all.equal(eval(c2, list2env(list(n = 5), parent = baseenv())), 0)) && isTRUE(all.equal(eval(c3, list2env(list(n = 5), parent = baseenv())), 0))
    steps <- c(steps, list(
      step(sprintf("\\(%s = %s\\). Tag middelværdien led for led %s:", lab, est_show(ests[[j]]), book_ref("linearitet")), sprintf("E[%s] = %s", lab, Et)),
      step(sprintf("Bias %s for parameteren \\(%s\\): %s", book_ref("estimator"), th_tex, if (zero) "den er 0 for alle værdier, så estimatoren er unbiased." else "den er ikke 0, så estimatoren er biased."),
           sprintf("B(%s) = E[%s] - %s = %s", lab, lab, th_tex, Bt))))
    answers <- c(answers, list(answer(sprintf("E[%s]", lab), Et), answer(sprintf("B(%s)", lab), Bt)))
    if (linear) {
      Var <- call("*", call("^", call("(", c1), 2), call("(", Vn))
      MSE <- if (zero) Var else call("+", Var, call("^", call("(", B), 2))
      mt <- est_tex(MSE, pv)
      steps <- c(steps, list(step("Variansen og MSE, \\(\\operatorname{Var}(a\\bar X + c) = a^2\\operatorname{Var}(\\bar X)\\) og \\(\\operatorname{MSE} = \\operatorname{Var} + B^2\\):",
                                  sprintf("\\operatorname{MSE}(%s) = %s", lab, mt))))
      answers <- c(answers, list(answer(sprintf("\\operatorname{MSE}(%s)", lab), mt)))
      if (n_sym) {
        big <- tryCatch(eval(MSE, list2env(c(setNames(as.list(rep(0.7, length(setdiff(all.vars(MSE), "n")))), setdiff(all.vars(MSE), "n")), list(n = 1e8)), parent = baseenv())), error = function(e) NA)
        if (is.finite(big)) steps <- c(steps, list(step(if (abs(big) < 1e-6) sprintf("MSE går mod 0, når \\(n \\to \\infty\\), så \\(%s\\) er konsistent (Ugeseddel 10).", lab)
                                                        else sprintf("MSE går ikke mod 0, når \\(n \\to \\infty\\), så det kan ikke konkluderes, at \\(%s\\) er konsistent.", lab))))
      }
    } else {
      steps <- c(steps, list(step("Estimatoren er ikke lineær i observationerne, så variansen kræver fjerde momenter. Siden giver kun middelværdi og bias.")))
    }
    out[[j]] <- list(zero = zero, lab = lab)
  }
  res <- new_result(answers, steps)
  res$main <- 0
  res
}

solve_estimator <- function(dist, n, est1, est2 = "", m = NA, target = "") {
  # Bogstavet n, \bar X^2, S^2 eller en anden parameter end standard: den symbolske vej
  sym_needed <- is.character(n) || any(grepl("xbar\\s*\\^|s2", c(est1, est2))) || nzchar(trimws(target %||% ""))
  if (sym_needed) return(solve_estimator_sym(dist, as.character(n), est1, est2, m, target))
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
  # Uden theta skrives logaritmen ikke ud (ln √(2π) og ln(x!) bliver stående)
  if (!"theta" %in% all.vars(e)) return(call("log", e))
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

# ℓ(θ) = Σᵢ ln f(xᵢ; θ) samlet over observationerne, som i hånden: et led uden x bliver n · leddet,
# og et led "noget i θ · noget i x" bliver "noget i θ · Σ noget i xᵢ". Summerne får symbolerne
# SUM1, SUM2, … med deres TeX og værdi. Giver NULL, hvis θ og x ikke kan skilles ad i et led.
mle_aggregate <- function(lf, x) {
  terms <- list()
  add_terms <- function(e, s) {
    e <- strip_paren(e)
    if (is_fn(e, "+") && length(e) == 3) { add_terms(e[[2]], s); add_terms(e[[3]], s); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 3) { add_terms(e[[2]], s); add_terms(e[[3]], -s); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 2) { add_terms(e[[2]], -s); return(invisible()) }
    terms[[length(terms) + 1]] <<- list(s = s, e = e)
  }
  add_terms(lf, 1)
  flat <- function(e) {
    e <- strip_paren(e)
    if (is_fn(e, "*")) return(c(flat(e[[2]]), flat(e[[3]])))
    if (is_fn(e, "/")) return(c(flat(e[[2]]), list(call("/", 1, call("(", e[[3]])))))
    list(e)
  }
  prodl <- function(fs) if (!length(fs)) 1 else Reduce(function(a, b) call("*", a, b), fs)
  sums <- list(); out <- list()
  for (t in terms) {
    fs <- flat(t$e)
    # Fortegn inde i en faktor (fx -x^2) flyttes ud foran leddet
    for (k in seq_along(fs)) {
      while (is_fn(fs[[k]], "-") && length(fs[[k]]) == 2) { t$s <- -t$s; fs[[k]] <- strip_paren(fs[[k]][[2]]) }
    }
    hx <- vapply(fs, function(f) "x" %in% all.vars(f), logical(1))
    xp <- fs[hx]; tp <- fs[!hx]
    if (length(xp) && any(vapply(xp, function(f) "theta" %in% all.vars(f), logical(1)))) return(NULL)
    if (!length(xp)) { coef <- quote(n); ctex <- "n" } else {
      xe <- prodl(xp); key <- deparse1(xe)
      if (is.null(sums[[key]])) {
        sym <- sprintf("SUM%d", length(sums) + 1)
        xt <- to_tex(do.call(substitute, list(xe, list(x = as.symbol("x_i")))))
        xt <- sub("^\\\\ln\\\\left\\(x_i\\\\right\\)$", "\\\\ln x_i", xt)
        if (top_pm(xt)) xt <- sprintf("\\left(%s\\right)", xt)   # Σ(x_i − 1), ikke Σ x_i − 1
        val <- sum(vapply(x, function(xi) as.numeric(eval(xe, list2env(list(x = xi), parent = baseenv()))), 0))
        sums[[key]] <- list(sym = sym, tex = sprintf("\\sum_{i=1}^{n} %s", xt), val = val, e = xe)
      }
      coef <- as.symbol(sums[[key]]$sym); ctex <- sums[[key]]$tex
    }
    out[[length(out) + 1]] <- list(s = t$s, coef = coef, ctex = ctex, tp = if (length(tp)) prodl(tp) else NULL)
  }
  # ℓ som R-udtryk (i theta, n og SUMk) og som TeX
  expr <- NULL; tex <- ""
  for (o in out) {
    term <- if (is.null(o$tp)) o$coef else call("*", o$coef, call("(", o$tp))
    expr <- if (is.null(expr)) (if (o$s > 0) term else call("-", term)) else call(if (o$s > 0) "+" else "-", expr, term)
    tt <- mle_term_tex(o)
    tex <-if (!nzchar(tex)) paste0(if (o$s < 0) "-" else "", tt) else paste(tex, if (o$s > 0) "+" else "-", tt)
  }
  list(expr = expr, tex = tex, sums = sums, terms = out)
}

# Ét led i ℓ som TeX uden fortegn: n står foran (n ln θ); en sum står bagved
# (θ Σ ln x_i, (θ − 1) Σ ln x_i, \frac{1}{2θ²} Σ x_i²)
mle_term_tex <- function(o) {
  if (is.null(o$tp)) return(o$ctex)
  tpt <- to_tex(o$tp)
  tpt <- gsub("\\\\ln\\\\left\\(\\\\theta\\\\right\\)", "\\\\ln\\\\theta", tpt)
  tpt <- gsub("\\\\frac\\{1\\}\\{\\\\left\\(([^()]*)\\\\right\\)\\}", "\\\\frac{1}{\\1}", tpt, perl = TRUE)
  if (is_fn(strip_paren(o$tp), "+") || is_fn(strip_paren(o$tp), "-")) sprintf("\\left(%s\\right) %s", tpt, o$ctex)
  else if (o$ctex == "n") sprintf("n\\,%s", tpt) else sprintf("%s %s", tpt, o$ctex)
}

# L(θ) for et generelt n, samlet som i hånden. Hvert led i ℓ bliver en faktor i L:
# ln θ · Σ xᵢ → θ^{Σ xᵢ}, n ln θ → θⁿ, (θ − 1) Σ ln xᵢ → ∏ xᵢ^{θ − 1}, −Σ ln(xᵢ!) → 1/∏ xᵢ!,
# og resten (fx −nθ) samles i eksponenten af e
mle_L_general_tex <- function(agg) {
  num <- character(); den <- character(); expo <- character()
  xi <- function(e) to_tex(do.call(substitute, list(e, list(x = as.symbol("x_i")))))
  wrap <- function(t, e) if (is.symbol(e) || is.numeric(e) || is_fn(e, "factorial")) t else sprintf("\\left(%s\\right)", t)
  for (o in agg$terms) {
    sm <- if (identical(o$coef, quote(n))) NULL else agg$sums[[which(vapply(agg$sums, `[[`, "", "sym") == as.character(o$coef))]]
    tp <- if (is.null(o$tp)) NULL else strip_paren(o$tp)
    h <- if (!is.null(sm)) strip_paren(sm$e) else NULL
    put <- function(t) if (o$s > 0) num <<- c(num, t) else den <<- c(den, t)
    if (is.null(tp)) {
      # ± Σ h(xᵢ): med h = ln u er det ln ∏ u(xᵢ)
      if (is_fn(h, "log")) put(sprintf("\\prod_{i=1}^{n} %s", wrap(xi(h[[2]]), h[[2]])))
      else expo <- c(expo, paste0(if (o$s < 0) "-" else if (length(expo)) "+" else "", o$ctex))
    } else if (is_fn(tp, "log")) {
      # ln g · (n eller Σ h) = ln g^{n eller Σ h}
      g <- tp[[2]]
      put(sprintf("%s^{%s}", wrap(to_tex(g), g), o$ctex))
    } else if (!is.null(h) && is_fn(h, "log") && "theta" %in% all.vars(tp)) {
      # (udtryk i θ) · Σ ln u(xᵢ) = ln ∏ u(xᵢ)^{udtryk i θ}
      ex <- to_tex(tp)
      if (o$s < 0) ex <- if (is_fn(tp, "+") || is_fn(tp, "-")) sprintf("-\\left(%s\\right)", ex) else paste0("-", ex)
      num <- c(num, sprintf("\\prod_{i=1}^{n} %s^{%s}", wrap(xi(h[[2]]), h[[2]]), ex))
    } else {
      expo <- c(expo, paste0(if (o$s < 0) "-" else if (length(expo)) "+" else "", mle_term_tex(o)))
    }
  }
  top <- c(num, if (length(expo)) sprintf("e^{%s}", paste(expo, collapse = " ")))
  tt <- if (length(top)) paste(top, collapse = " \\cdot ") else "1"
  if (length(den)) sprintf("\\frac{%s}{%s}", tt, paste(den, collapse = " \\cdot ")) else tt
}

# Erstat SUMk med deres TeX (efter ms_tex eller to_tex)
mle_sum_tex <- function(t, sums) {
  # Summen binder stærkere end gange, så den skal ikke i parentes. En overflødig parentes om
  # SUMk fra ms_tex (fx \frac{\left(SUM1\right)}{n}) fjernes først
  for (s in sums) t <- gsub(sprintf("\\left(%s\\right)", s$sym), s$sym, t, fixed = TRUE)
  for (s in rev(sums)) t <- gsub(s$sym, s$tex, t, fixed = TRUE)
  t
}
# Udtryk i theta som TeX. (A)^{-1} skrives som brøk
mle_ms_tex <- function(e) {
  t <- tryCatch(with_var("theta", ms_tex(ms_of(e, function(z) NA))), error = function(err) to_tex(e))
  t <- gsub("([A-Za-z0-9}]+) \\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{\\1}{\\2}", t, perl = TRUE)
  t <- gsub("\\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{1}{\\1}", t, perl = TRUE)
  t <- gsub("-\\\\theta \\+ 1", "1 - \\\\theta", t)
  t
}

# ℓ'(θ) = a θ^p + b θ^q = 0 (to led med hver sin potens af θ) giver θ^(p − q) = −b/a.
# Fx n/θ − Σx²/θ³ = 0 ⇒ θ = √(Σx²/n). Giver et udtryk for θ eller NULL
mle_two_power <- function(dg) {
  ms <- tryCatch(with_var("theta", ms_of(dg, function(z) NA)), error = function(e) NULL)
  if (is.null(ms) || length(ms) != 2) return(NULL)
  split <- lapply(ms, function(m) {
    p <- 0; rest <- m$f
    for (nm in names(m$f)) {
      fc <- m$f[[nm]]
      if (!is.null(fc$base) && identical(fc$base, as.symbol("theta")) && slin_is_const(fc[["e"]])) { p <- slin_c(fc[["e"]]); rest[[nm]] <- NULL }
      else if (is.null(fc$base) || "theta" %in% all.vars(fc$base)) return(NULL)
    }
    list(p = p, rest = with_var("theta", mono_expr(mono(m$k, rest))))
  })
  if (any(vapply(split, is.null, logical(1)))) return(NULL)
  if (split[[1]]$p < split[[2]]$p) split <- rev(split)   # så p − q > 0 og θ = (−b/a)^(1/(p − q))
  d <- split[[1]]$p - split[[2]]$p
  if (abs(d) < 1e-12) return(NULL)
  ratio <- call("/", call("-", split[[2]]$rest), call("(", split[[1]]$rest))
  ratio <- tryCatch(with_var("theta", ms_expr(ms_of(ratio, function(z) NA))), error = function(e) ratio)
  if (abs(d - 1) < 1e-12) return(ratio)
  pretty_bound(call("^", call("(", ratio), 1 / d))
}

# L(θ) for de konkrete data: c·ln g(θ) bliver g(θ)^c, resten står i eksponenten af e
mle_L_tex <- function(agg, n) {
  vals <- lapply(agg$terms, function(o) o$s * (if (identical(o$coef, quote(n))) n else agg$sums[[which(vapply(agg$sums, `[[`, "", "sym") == as.character(o$coef))]]$val))
  pows <- character(); expo <- NULL; const <- 0
  for (k in seq_along(agg$terms)) {
    tp <- agg$terms[[k]]$tp; c <- vals[[k]]
    if (is.null(tp)) { const <- const + c; next }
    tp <- strip_paren(tp)
    if (is_fn(tp, "log") && "theta" %in% all.vars(tp)) {
      g <- tp[[2]]; gt <- to_tex(g)
      base <- if (is.symbol(g)) gt else sprintf("\\left(%s\\right)", gt)
      pows <- c(pows, if (abs(c - 1) < 1e-12) base else sprintf("%s^{%s}", base, val_tex(c)))
    } else if (!"theta" %in% all.vars(tp)) {
      const <- const + c * eval(tp, baseenv())
    } else {
      term <- call("*", c, call("(", tp))
      expo <- if (is.null(expo)) term else call("+", expo, term)
    }
  }
  parts <- c(if (abs(const) > 1e-12) (recognize_constant(exp(const)) %||% fmt(exp(const))), pows, if (!is.null(expo)) sprintf("e^{%s}", mle_ms_tex(expo)))
  if (!length(parts)) "1" else paste(parts, collapse = " \\cdot ")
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
  # Egen tæthed eller PMF med parameteren theta. Data er valgfrie: uden data vises
  # fremgangsmåden for et generelt n, og formlen tjekkes på eksempeldata
  fl <- tryCatch(parse_safe(f_expr, c("x", "theta")), error = function(e) stop(sprintf("f(x; θ): %s", conditionMessage(e)), call. = FALSE))
  if (!"theta" %in% all.vars(fl)) stop("Tætheden skal indeholde parameteren theta.", call. = FALSE)
  if (is.na(th_lo)) th_lo <- -10; if (is.na(th_hi)) th_hi <- 10
  lf <- log_expand(fl)
  has_data <- !is.null(x) && length(x) > 0
  if (has_data) {
    core <- mle_custom_core(fl, lf, x, th_lo, th_hi)
    if (core$err == "na") stop("Log-likelihood er ikke endelig for nogen θ i søgeintervallet. Ret intervallet for θ.", call. = FALSE)
    if (core$err == "edge") stop(sprintf("Maksimum ligger ved kanten af søgeintervallet [%s, %s]. Udvid intervallet for θ.", fmt_txt(th_lo), fmt_txt(th_hi)), call. = FALSE)
  } else {
    # Eksempeldata, kun til at tjekke formlen for θ̂ og fortegnet af ℓ''
    core <- NULL
    for (xs in list(c(1, 2, 4), c(0.2, 0.4, 0.7), c(0.5, 1.5, 3), c(-1, 0.5, 2))) {
      cc <- tryCatch(mle_custom_core(fl, lf, xs, th_lo, th_hi), error = function(e) NULL)
      if (!is.null(cc) && cc$err == "" && !is.null(cc$ht)) { core <- cc; break }
    }
    if (is.null(core)) {
      agg0 <- tryCatch(mle_aggregate(lf, c(1, 2, 4)), error = function(e) NULL)
      if (is.null(agg0)) stop("θ og x kan ikke skilles ad i \\(\\ln f\\), så MLE kan kun findes numerisk. Skriv observationerne.", call. = FALSE)
      core <- list(agg = agg0, ht = NULL, dg = tryCatch(simplify_d(D(agg0$expr, "theta")), error = function(e) NULL), x = c(1, 2, 4))
    }
  }
  agg <- core$agg; n <- if (has_data) length(x) else NA
  ftex <- to_tex(fl)
  fxi <- to_tex(do.call(substitute, list(fl, list(x = as.symbol("x_i")))))
  steps <- list()
  recipe <- sprintf("Fremgangsmåde for MLE %s: (1) likelihood \\(L(\\theta) = \\prod_{i=1}^{n} f(x_i; \\theta)\\), (2) log-likelihood \\(\\ell(\\theta) = \\ln L(\\theta)\\) skrevet ud med logaritmereglerne, (3) likelihoodligningen \\(\\ell'(\\theta) = 0\\), (4) isolér \\(\\theta\\), (5) tjek at \\(\\ell''(\\hat\\theta) < 0\\), så det er et maksimum.", book_ref("mle"))
  answers <- list()
  if (has_data) answers <- list(answer("\\hat\\theta_{ML}", core$th, exact = FALSE, exact_tex = recognize_constant(core$th)))

  if (is.null(agg)) {
    # θ og x kan ikke skilles ad: kun numerisk (kræver data)
    steps <- c(steps, list(step(sprintf("Likelihood: produktet af tætheden (eller PMF'en) i observationerne \\(x_1, \\dots, x_{%d}\\):", n),
                                sprintf("L(\\theta) = \\prod_{i=1}^{%d} f(x_i; \\theta), \\quad f(x; \\theta) = %s", n, ftex))))
    dl <- tryCatch(simplify_d(D(lf, "theta")), error = function(e) NULL)
    if (!is.null(dl)) steps <- c(steps, list(step("Differentiér \\(\\ln f\\) med hensyn til \\(\\theta\\), og sæt summen lig 0:",
      sprintf("\\ell'(\\theta) = \\sum_{i=1}^{%d} %s = 0", n, { t <- to_tex(do.call(substitute, list(dl, list(x = as.symbol("x_i"))))); if (is_fn(dl, "+") || is_fn(dl, "-")) sprintf("\\left(%s\\right)", t) else t }))))
    steps <- c(steps, list(step("Løs numerisk (maksimum af \\(\\ell\\), se plottet):", tpl("\\hat\\theta_{ML} = `t`", t = core$th))))
  } else {
    data_sub <- function(e) do.call(substitute, list(e, c(list(n = n), setNames(lapply(agg$sums, `[[`, "val"), vapply(agg$sums, `[[`, "", "sym")))))
    # (1) L(θ)
    steps <- c(steps, list(step(sprintf("Likelihood %s: produktet af tætheden (eller PMF'en) i \\(x_1, \\dots, x_n\\). Saml faktorerne med potensreglerne (\\(a^{x_1} \\cdots a^{x_n} = a^{\\sum x_i}\\)):", book_ref("mle")),
                                sprintf("L(\\theta) = \\prod_{i=1}^{n} f(x_i; \\theta) = \\prod_{i=1}^{n} %s = %s",
                                        if (top_pm(fxi)) sprintf("\\left(%s\\right)", fxi) else fxi, mle_L_general_tex(agg)))))
    if (has_data) steps <- c(steps, list(step(sprintf("Med data (\\(n = %d\\)):", n), sprintf("L(\\theta) = %s", mle_L_tex(agg, n)))))
    # (2) ℓ(θ)
    steps <- c(steps, list(step("Log-likelihood: tag \\(\\ln\\), og brug \\(\\ln(ab) = \\ln a + \\ln b\\), \\(\\ln(a^b) = b \\ln a\\) og \\(\\ln e^u = u\\):",
                                sprintf("\\ell(\\theta) = \\ln L(\\theta) = %s", mle_sum_tex(agg$tex, agg$sums)))))
    if (has_data) steps <- c(steps, list(step(sprintf("Med data (\\(n = %d\\)%s):", n, paste0(vapply(agg$sums, function(s) sprintf(", \\(%s = %s\\)", s$tex, fmt(s$val)), ""), collapse = "")),
                                              sprintf("\\ell(\\theta) = %s", mle_ms_tex(data_sub(agg$expr))))))
    dg <- core$dg
    if (!is.null(dg)) {
      steps <- c(steps, list(step("Likelihoodligningen: differentiér \\(\\ell\\) med hensyn til \\(\\theta\\), og sæt lig 0:",
                                  sprintf("\\ell'(\\theta) = %s = 0", mle_sum_tex(mle_ms_tex(dg), agg$sums)))))
      if (!is.null(core$ht)) {
        ht <- core$ht
        steps <- c(steps, list(step(if (has_data) "Isolér \\(\\theta\\). Det giver MLE for et generelt \\(n\\), og med data:" else "Isolér \\(\\theta\\). Det giver MLE for et generelt \\(n\\):",
                                    if (has_data) sprintf("\\hat\\theta_{ML} = %s = %s", ht, fmt(core$v)) else sprintf("\\hat\\theta_{ML} = %s", ht))))
        answers <- c(answers, list(answer("\\hat\\theta_{ML}\\ (\\text{formel})", ht)))
      } else if (has_data) {
        steps <- c(steps, list(step("\\(\\theta\\) kan ikke isoleres med reglerne her. Løs ligningen numerisk (maksimum af \\(\\ell\\), se plottet):", tpl("\\hat\\theta_{ML} = `t`", t = core$th))))
      } else {
        steps <- c(steps, list(step("\\(\\theta\\) kan ikke isoleres med reglerne her. Skriv observationerne, så findes \\(\\hat\\theta\\) numerisk.")))
      }
      # (5) ℓ''(θ)
      d2 <- tryCatch(simplify_d(D(dg, "theta")), error = function(e) NULL)
      if (!is.null(d2)) {
        th_chk <- if (has_data) core$th else core$v
        v2 <- if (is.null(th_chk) || !is.finite(th_chk)) NA else
          tryCatch(as.numeric(eval(do.call(substitute, list(d2, c(list(n = length(core$x), theta = th_chk), setNames(lapply(core$agg$sums, `[[`, "val"), vapply(core$agg$sums, `[[`, "", "sym"))))), baseenv())), error = function(e) NA)
        d2tex <- mle_sum_tex(mle_ms_tex(d2), agg$sums)
        txt <- if (!is.finite(v2)) "Andenordenstjek: differentiér igen, og sæt \\(\\hat\\theta\\) ind. Er \\(\\ell''(\\hat\\theta) < 0\\), er det et maksimum:"
          else if (v2 < 0 && has_data) sprintf("Andenordenstjek: differentiér igen. Med data er \\(\\ell''(\\hat\\theta) = %s < 0\\), så \\(\\hat\\theta\\) er et maksimum:", fmt(v2))
          else if (v2 < 0) sprintf("Andenordenstjek: differentiér igen, og sæt \\(\\hat\\theta\\) ind. Fortegnet er negativt (tjekket med eksempeldata \\(x = %s\\): \\(\\ell''(\\hat\\theta) = %s\\)), så \\(\\hat\\theta\\) er et maksimum. Forklar fortegnet i hånden ud fra udtrykket:", paste(rnum(core$x), collapse = ", "), fmt(v2))
          else sprintf("Andenordenstjek: \\(\\ell''(\\hat\\theta) = %s\\) er ikke negativ, så \\(\\hat\\theta\\) er ikke et maksimum. Tjek tætheden og intervallet for θ.", fmt(v2))
        steps <- c(steps, list(step(txt, sprintf("\\ell''(\\theta) = %s", d2tex))))
      }
    }
    if (has_data) steps <- c(steps, list(step("Kontrol: maksimum af \\(\\ell\\) fundet numerisk (se plottet):", tpl("\\hat\\theta_{ML} = `t`", t = core$th))))
  }
  if (!has_data) {
    res <- new_result(answers, steps, code = c("# Skriv observationerne for at få tallet:", "x <- c(...)",
                                               sprintf("ell <- function(theta) sum(log(%s))", deparse1(fl)),
                                               sprintf("optimize(ell, c(%s, %s), maximum = TRUE)$maximum", rnum(th_lo), rnum(th_hi))),
                      notes = list(recipe))
    res$main <- 0
    return(res)
  }
  g <- core$g; lv <- core$lv; th <- core$th
  code <- c(sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
            sprintf("ell <- function(theta) sum(log(%s))", deparse1(fl)),
            sprintf("optimize(ell, c(%s, %s), maximum = TRUE)$maximum", rnum(th_lo), rnum(th_hi)))
  res <- new_result(answers, steps, code = code,
    plot = function() {
      plot(g, lv, type = "l", lwd = 2, col = COL_INK, xlab = expression(theta), ylab = "log-likelihood", bty = "l", las = 1)
      abline(v = th, lty = 2, lwd = 2, col = COL_MARK)
    }, plot_caption = "<b>Log-likelihood \\(\\ell(\\theta)\\).</b> Den stiplede linje er maksimum, \\(\\hat\\theta_{ML}\\).",
    notes = list(recipe))
  res$main <- 0
  res
}

# Numerisk maksimum, ℓ samlet over observationerne og θ isoleret, for data x.
# err: "" (ok), "na" (ℓ er ikke endelig nogen steder) eller "edge" (maksimum ved kanten)
mle_custom_core <- function(fl, lf, x, th_lo, th_hi) {
  ell <- function(t) vapply(t, function(t1) sum(log(vapply(x, function(xi) as.numeric(eval(fl, list2env(list(x = xi, theta = t1), parent = baseenv()))), 0))), 0)
  g <- seq(th_lo, th_hi, length.out = 2001)
  lv <- suppressWarnings(ell(g)); lv[!is.finite(lv)] <- NA
  out <- list(x = x, g = g, lv = lv, err = "", agg = NULL, dg = NULL, ht = NULL, v = NULL, th = NA)
  if (all(is.na(lv))) { out$err <- "na"; return(out) }
  i <- which.max(lv)
  o <- optimize(function(t) { v <- suppressWarnings(ell(t)); if (is.finite(v)) v else -1e300 }, c(g[max(1, i - 2)], g[min(length(g), i + 2)]), maximum = TRUE, tol = 1e-12)
  out$th <- th <- o$maximum
  if (i == 1 || i == length(g)) out$err <- "edge"
  agg <- tryCatch(mle_aggregate(lf, x), error = function(e) NULL)
  out$agg <- agg
  if (is.null(agg)) return(out)
  n <- length(x)
  data_sub <- function(e) do.call(substitute, list(e, c(list(n = n), setNames(lapply(agg$sums, `[[`, "val"), vapply(agg$sums, `[[`, "", "sym")))))
  dg <- tryCatch(simplify_d(D(agg$expr, "theta")), error = function(e) NULL)
  out$dg <- dg
  if (is.null(dg) || out$err != "") return(out)
  cands <- tryCatch(sym_inverse(dg, "theta", start = 0), error = function(e) list())
  tp <- tryCatch(mle_two_power(dg), error = function(e) NULL)
  if (!is.null(tp)) cands <- c(cands, list(list(h = tp)))
  od <- tryCatch(mle_odds(dg), error = function(e) NULL)
  if (!is.null(od)) cands <- c(cands, list(list(h = od)))
  for (cd in cands) {
    v <- tryCatch(as.numeric(eval(data_sub(cd$h), baseenv())), error = function(e) NA)
    if (is.finite(v) && abs(v - th) < 1e-6 * max(1, abs(th))) {
      ht <- if (is_fn(cd$h, "sqrt")) sprintf("\\sqrt{%s}", mle_sum_tex(mle_ms_tex(cd$h[[2]]), agg$sums)) else mle_sum_tex(mle_ms_tex(cd$h), agg$sums)
      # Kendte former skrives også med stikprøvegennemsnittet
      ht <- switch(ht, "\\frac{\\sum_{i=1}^{n} x_i}{n}" = paste(ht, "= \\bar x"),
                   "\\frac{n}{\\sum_{i=1}^{n} x_i}" = paste(ht, "= \\frac{1}{\\bar x}"),
                   "\\frac{n}{n + \\sum_{i=1}^{n} \\left(x_i - 1\\right)}" = paste(ht, "= \\frac{n}{\\sum_{i=1}^{n} x_i} = \\frac{1}{\\bar x}"), ht)
      out$ht <- ht
      out$v <- v
      break
    }
  }
  out
}

# ℓ'(θ) = a/θ + c/(1 − θ) = 0 (fx Geometric og Bernoulli) ⇒ a(1 − θ) = −cθ ⇒ θ = a/(a − c).
# Giver et udtryk for θ eller NULL
mle_odds <- function(dg) {
  terms <- list()
  add <- function(e, s) {
    e <- strip_paren(e)
    if (is_fn(e, "+") && length(e) == 3) { add(e[[2]], s); add(e[[3]], s); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 3) { add(e[[2]], s); add(e[[3]], -s); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 2) { add(e[[2]], -s); return(invisible()) }
    terms[[length(terms) + 1]] <<- list(s = s, e = e)
  }
  add(dg, 1)
  if (length(terms) != 2) return(NULL)
  a <- NULL; c <- NULL
  for (t in terms) {
    e <- t$e
    # n * (1/theta) som n/theta
    if (is_fn(e, "*") && is_fn(strip_paren(e[[3]]), "/") && identical(strip_paren(e[[3]])[[2]], 1)) e <- call("/", e[[2]], strip_paren(e[[3]])[[3]])
    if (!is_fn(e, "/")) return(NULL)
    num <- e[[2]]; den <- strip_paren(e[[3]])
    if ("theta" %in% all.vars(num)) return(NULL)
    sg <- function(z) if (t$s > 0) z else call("-", z)
    if (identical(den, quote(theta))) a <- sg(num)
    else if (identical(den, quote(1 - theta))) c <- sg(num)
    else return(NULL)
  }
  if (is.null(a) || is.null(c)) return(NULL)
  call("/", a, call("(", call("-", a, call("(", c))))
}
