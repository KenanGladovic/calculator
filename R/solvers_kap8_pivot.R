# Kapitel 8: konfidensinterval for θ med pivotmetoden ([IPSR] 8.3.2) -----------------------------
#
# solve_pivot(): tre modeller, hvor θ står i fordelingen af hver Xᵢ:
#   "norm_scale": Xᵢ ~ N(aθ, bθ²)          Q = (X̄ − aθ)/(θ√(b/n)) = c X̄/θ − k ~ N(0, 1),  c = √(n/b), k = a c
#   "norm_loc":   Xᵢ ~ N(aθ, σ²), kendt σ² Q = (X̄ − aθ)/(σ/√n) ~ N(0, 1)
#   "exp":        Xᵢ ~ Exponential(θ)      Q = θ(X₁ + … + Xₙ) ~ Gamma(n, 1)  ([IPSR] 8.3, eksemplet med γ_{p,n})
# Fremgangsmåden følger bogen: 1. find en pivot Q, 2. find et interval for Q, 3. isolér θ.
# Vinter 2024/25 Opg 5 er test (N(4θ, θ²), n = 9: Q = 3X̄/θ − 12, KI = [3/(12 + z) X̄, 3/(12 − z) X̄]).

PIVOT_MODELS <- list(
  norm_scale = list(label = "N(aθ, bθ²)"),
  norm_loc = list(label = "N(aθ, σ²), known σ²"),
  exp = list(label = "Exponential(θ)")
)

# Tal som TeX, når det er en pæn brøk; ellers NULL
pv_nice <- function(v) {
  if (is.finite(v) && abs(v - round(v)) < 1e-10) return(fmt(round(v)))
  f <- as_fraction(v)
  if (is.null(f) || f[2] > 100 || abs(f[1] / f[2] - v) > 1e-12) NULL else val_tex(v)
}
# √x som TeX: et tal, når roden er pæn, ellers \sqrt{x}
pv_sqrt_tex <- function(x) pv_nice(sqrt(x)) %||% sprintf("\\sqrt{%s}", val_tex(x))
# aθ og bθ² som TeX
pv_coef <- function(a, s) if (a == 1) s else if (a == -1) paste0("-", s) else paste0(val_tex(a), s)

solve_pivot <- function(model = "norm_scale", a = 1, b = 1, sigma2 = NA, n = NA, x = NULL, xbar = NA,
                        conf = 0.95, theta0 = NA) {
  if (!model %in% names(PIVOT_MODELS)) stop("Ukendt model.", call. = FALSE)
  if (conf <= 0 || conf >= 1) stop("Konfidensniveauet skal ligge strengt mellem 0 og 1, fx 0.95.", call. = FALSE)
  al <- 1 - conf; p <- al / 2
  steps <- list(); code <- character()
  model_tex <- switch(model,
    norm_scale = sprintf("X_i \\sim N\\left(%s,\\ %s\\right)", pv_coef(a, "\\theta"), pv_coef(b, "\\theta^2")),
    norm_loc = sprintf("X_i \\sim N\\left(%s,\\ %s\\right)", pv_coef(a, "\\theta"), val_tex(sigma2)),
    exp = "X_i \\sim \\text{Exponential}(\\theta)")
  if (model != "exp" && (!is.finite(a) || a == 0)) stop("a må ikke være 0: så står θ ikke i middelværdien.", call. = FALSE)
  if (model == "norm_scale" && (!is.finite(b) || b <= 0)) stop("b skal være positiv (variansen er bθ²).", call. = FALSE)
  if (model == "norm_scale" && a < 0) stop("Brug a > 0. Er a negativ, så skift fortegn på data: −Xᵢ ~ N(−aθ, bθ²).", call. = FALSE)
  if (model == "norm_loc" && (!is.finite(sigma2) || sigma2 <= 0)) stop("Skriv den kendte varians σ² (positiv).", call. = FALSE)

  # Data
  if (!is.null(x)) {
    n <- length(x)
    if (n < 1) stop("Skriv mindst én observation.", call. = FALSE)
    if (model == "exp" && any(x < 0)) stop("Exponential-data skal være ikke-negative.", call. = FALSE)
    xbar <- mean(x)
    code <- c(code, sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")), "n <- length(x); xbar <- mean(x)")
  } else {
    if (is.na(n) || n < 1 || n != round(n)) stop("Skriv stikprøvestørrelsen n (et helt tal).", call. = FALSE)
    if (!is.na(xbar)) code <- c(code, sprintf("n <- %s; xbar <- %s", rnum(n), rnum(xbar)))
  }
  has_x <- !is.na(xbar)
  steps <- c(steps, list(step(sprintf("Statistisk model %s: \\(X_1, \\dots, X_{%s}\\) er uafhængige med", book_ref("stikprove"), fmt(n)),
                              sprintf("%s, \\qquad i = 1, \\dots, %s, \\qquad \\theta \\text{ ukendt}",
                                      model_tex, fmt(n)))))
  if (has_x) steps <- c(steps,
                        list(step(if (!is.null(x)) "Stikprøvegennemsnittet af data:" else "Det givne gennemsnit:",
                                         tpl("\\bar x = `m`", m = xbar))))
  pivot_txt <- sprintf("\\(Q\\) er en pivot %s: den er en funktion af data \\(X_1, \\dots, X_n\\) og \\(\\theta\\) (og ingen andre ukendte parametre), og dens fordeling afhænger ikke af \\(\\theta\\).", book_ref("ci"))
  answers <- list()

  if (model %in% c("norm_scale", "norm_loc")) {
    z <- qnorm(1 - p)
    zt <- sprintf("z_{%s}", fmt(p))
    steps <- c(steps,
               list(step("Gennemsnittet af uafhængige normalfordelte er normalfordelt (en lineær kombination), med",
      sprintf("E[\\bar X] = %s, \\qquad \\operatorname{Var}(\\bar X) = \\frac{1}{n^2} \\cdot n \\cdot %s = \\frac{%s}{%s}, \\qquad \\bar X \\sim N\\left(%s,\\ \\frac{%s}{%s}\\right)",
              pv_coef(a, "\\theta"), if (model == "norm_scale") pv_coef(b, "\\theta^2") else val_tex(sigma2),
              if (model == "norm_scale") pv_coef(b, "\\theta^2") else val_tex(sigma2), fmt(n),
              pv_coef(a, "\\theta"), if (model == "norm_scale") pv_coef(b, "\\theta^2") else val_tex(sigma2), fmt(n)))))
  }

  if (model == "norm_scale") {
    cc <- sqrt(n / b); k <- a * cc
    c_tex <- pv_sqrt_tex(n / b)
    k_tex <- pv_nice(k) %||% (if (a == 1) c_tex else paste0(val_tex(a), c_tex))
    num_tex <- if (abs(cc - 1) < 1e-12) "" else c_tex
    Q_tex <- sprintf("\\frac{%s\\bar X}{\\theta} - %s", num_tex, k_tex)
    steps <- c(steps, list(
      step("Standardisér \\(\\bar X\\). Standardafvigelsen er \\(\\sqrt{\\operatorname{Var}(\\bar X)}\\), og \\(\\theta\\) går ud, fordi både middelværdi og standardafvigelse er proportionale med \\(\\theta\\):",
           sprintf("Q = \\frac{\\bar X - %s}{\\sqrt{%s/%s}} = \\frac{\\bar X - %s}{\\theta/%s} = %s \\sim N(0, 1)",
                   pv_coef(a, "\\theta"), pv_coef(b, "\\theta^2"), fmt(n), pv_coef(a, "\\theta"), c_tex, Q_tex)),
      step(pivot_txt),
      step(sprintf("Interval for \\(Q\\): \\(%s = \\Phi^{-1}(1 - %s)\\) har arealet %s til højre, så", zt,
                   fmt(p), fmt(p)),
           tpl("P(-`zt` \\le Q \\le `zt`) = `cf`, \\qquad `zt` = `z`", zt = zt, cf = conf, z = round(z, 4))),
      step("Isolér \\(\\theta\\). Læg \\(%s\\) til i alle tre led:" |> sprintf(k_tex),
           sprintf("%s - %s \\le \\frac{%s\\bar X}{\\theta} \\le %s + %s", k_tex, zt, num_tex, k_tex, zt))))
    lo_f <- cc / (k + z); hi_f <- if (k - z > 0) cc / (k - z) else Inf
    ci_tex <- if (is.finite(hi_f))
      sprintf("\\left[\\frac{%s}{%s + %s}\\bar X,\\ \\frac{%s}{%s - %s}\\bar X\\right]",
              if (nzchar(num_tex)) c_tex else "1", k_tex, zt, if (nzchar(num_tex)) c_tex else "1", k_tex, zt)
    else sprintf("\\left[\\frac{%s}{%s + %s}\\bar X,\\ \\infty\\right)", if (nzchar(num_tex)) c_tex else "1", k_tex, zt)
    if (is.finite(hi_f)) {
      steps <- c(steps, list(
        step(sprintf("Alle led er positive (\\(\\bar X > 0\\) og \\(%s - %s = %s > 0\\)), så man kan tage det reciprokke. Så vender ulighederne, og til sidst ganges med \\(%s\\bar X\\):",
                     k_tex, zt, fmt(round(k - z, 4)), if (nzchar(num_tex)) c_tex else ""),
             sprintf("\\frac{1}{%s + %s} \\le \\frac{\\theta}{%s\\bar X} \\le \\frac{1}{%s - %s} \\iff \\frac{%s}{%s + %s}\\bar X \\le \\theta \\le \\frac{%s}{%s - %s}\\bar X",
                     k_tex, zt, num_tex, k_tex, zt, if (nzchar(num_tex)) c_tex else "1", k_tex, zt,
                     if (nzchar(num_tex)) c_tex else "1", k_tex, zt))))
    } else {
      steps <- c(steps, list(step(sprintf("Her er \\(%s - %s = %s \\le 0\\), så den venstre ulighed gælder altid. Kun den højre giver en grænse, og intervallet er ubegrænset opad:", k_tex, zt, fmt(round(k - z, 4))),
                                  sprintf("\\theta \\ge \\frac{%s}{%s + %s}\\bar X",
                                          if (nzchar(num_tex)) c_tex else "1", k_tex, zt))))
    }
    steps <- c(steps, list(step(sprintf("Altså er %s %%-konfidensintervallet for \\(\\theta\\), med \\(%s = %s\\) sat ind:", fmt(100 * conf), zt, fmt(round(z, 4))),
      if (is.finite(hi_f)) tpl("`ci` = \\left[`l` \\bar X,\\ `h` \\bar X\\right]", ci = ci_tex, l = lo_f, h = hi_f)
      else tpl("`ci` = \\left[`l` \\bar X,\\ \\infty\\right)", ci = ci_tex, l = lo_f))))
    lo <- lo_f * xbar; hi <- hi_f * xbar
    code <- c(code, sprintf("a <- %s; b <- %s; z <- qnorm(%s)", rnum(a), rnum(b), rnum(1 - p)),
              "cc <- sqrt(n / b); k <- a * cc",
              if (has_x) "cc * xbar / (k + c(1, -1) * z)   # konfidensinterval for theta")
    Q_ans <- sprintf("%s \\sim N(0, 1)", Q_tex)
  } else if (model == "norm_loc") {
    z <- qnorm(1 - p); zt <- sprintf("z_{%s}", fmt(p))
    se <- sqrt(sigma2 / n)
    se_tex <- pv_nice(se) %||% sprintf("\\frac{%s}{%s}", pv_sqrt_tex(sigma2), pv_sqrt_tex(n))
    Q_tex <- sprintf("\\frac{\\bar X - %s}{%s}", pv_coef(a, "\\theta"), se_tex)
    steps <- c(steps, list(
      step("Standardisér \\(\\bar X\\) med den kendte standardafvigelse \\(\\sigma/\\sqrt n\\):",
           sprintf("Q = %s \\sim N(0, 1)", Q_tex)),
      step(pivot_txt),
      step(sprintf("Interval for \\(Q\\): \\(%s = \\Phi^{-1}(1 - %s)\\), så", zt, fmt(p)),
           tpl("P(-`zt` \\le Q \\le `zt`) = `cf`, \\qquad `zt` = `z`", zt = zt, cf = conf, z = round(z, 4))),
      step(sprintf("Isolér \\(\\theta\\): gang alle led med \\(%s > 0\\), og flyt \\(\\bar X\\) og \\(%s\\) over på hver sin side. Til sidst deles med \\(%s\\)%s:",
                   se_tex, pv_coef(a, "\\theta"), val_tex(a),
                   if (a < 0) ", som er negativ, så ulighederne vender" else ""),
           sprintf("\\bar X - %s \\cdot %s \\le %s \\le \\bar X + %s \\cdot %s", zt, se_tex, pv_coef(a, "\\theta"),
                   zt, se_tex))))
    ends <- sort(c((xbar - z * se) / a, (xbar + z * se) / a))
    ci_tex <- if (a > 0) sprintf("\\left[\\frac{\\bar X - %s \\cdot %s}{%s},\\ \\frac{\\bar X + %s \\cdot %s}{%s}\\right]", zt, se_tex, val_tex(a), zt, se_tex, val_tex(a))
              else sprintf("\\left[\\frac{\\bar X + %s \\cdot %s}{%s},\\ \\frac{\\bar X - %s \\cdot %s}{%s}\\right]",
                           zt, se_tex, val_tex(a), zt, se_tex, val_tex(a))
    if (a == 1) ci_tex <- gsub("\\\\frac\\{(\\\\bar X [+-] [^}]*\\})\\}\\{1\\}", "\\1", ci_tex)
    steps <- c(steps, list(step(sprintf("Altså er %s %%-konfidensintervallet for \\(\\theta\\), med \\(%s \\cdot \\sigma/\\sqrt n = %s \\cdot %s = %s\\):",
                                        fmt(100 * conf), zt, fmt(round(z, 4)), fmt(se), fmt(z * se)), ci_tex)))
    lo <- ends[1]; hi <- ends[2]
    code <- c(code, sprintf("a <- %s; sigma <- sqrt(%s); z <- qnorm(%s)", rnum(a), rnum(sigma2), rnum(1 - p)),
              if (has_x) "sort((xbar + c(-1, 1) * z * sigma / sqrt(n)) / a)   # konfidensinterval for theta")
    Q_ans <- sprintf("%s \\sim N(0, 1)", Q_tex)
  } else {
    g_hi <- qgamma(1 - p, n); g_lo <- qgamma(p, n)   # γ_{α/2, n} (den store) og γ_{1−α/2, n}
    gt <- function(q) sprintf("\\gamma_{%s,\\, %s}", fmt(q), fmt(n))
    steps <- c(steps, list(
      step(sprintf("Summen af \\(n\\) uafhængige Exponential(\\(\\theta\\)) er Gamma(\\(n, \\theta\\)) %s %s, og \\(bX \\sim \\text{Gamma}(\\alpha, \\lambda/b)\\) med \\(b = \\theta\\) giver", book_ref("summer"), sheet_ref("saetning_b")),
           sprintf("X_1 + \\dots + X_n \\sim \\text{Gamma}(%s, \\theta), \\qquad Q = \\theta(X_1 + \\dots + X_n) \\sim \\text{Gamma}(%s, 1)", fmt(n), fmt(n))),
      step(pivot_txt),
      step(sprintf("Interval for \\(Q\\): \\(\\gamma_{p,\\, n}\\) har arealet \\(p\\) til højre i Gamma(\\(n\\), 1), i R \\(\\texttt{qgamma(1 - p, n)}\\). Så er"),
           sprintf("P(%s \\le Q \\le %s) = %s, \\qquad %s = %s, \\quad %s = %s", gt(1 - p), gt(p), fmt(conf), gt(1 - p),
                   fmt(round(g_lo, 4)), gt(p), fmt(round(g_hi, 4)))),
      step("Isolér \\(\\theta\\): del med \\(X_1 + \\dots + X_n > 0\\) (ulighederne vender ikke):",
           sprintf("\\frac{%s}{X_1 + \\dots + X_n} \\le \\theta \\le \\frac{%s}{X_1 + \\dots + X_n}",
                   gt(1 - p), gt(p))),
      step("Det samme med \\(\\chi^2\\): \\(2Q = 2\\theta(X_1 + \\dots + X_n) \\sim \\chi^2(2n)\\), så \\(\\gamma_{p,\\, n} = \\chi^2_{p,\\, 2n}/2\\).")))
    ci_tex <- sprintf("\\left[\\frac{%s}{X_1 + \\dots + X_n},\\ \\frac{%s}{X_1 + \\dots + X_n}\\right]",
                      gt(1 - p), gt(p))
    S <- n * xbar
    if (has_x && S <= 0) stop("Summen af observationerne skal være positiv.", call. = FALSE)
    lo <- g_lo / S; hi <- g_hi / S
    if (has_x) steps <- c(steps, list(step("Summen af observationerne:", tpl("x_1 + \\dots + x_n = n\\bar x = `n` \\cdot `m` = `s`", n = n, m = xbar, s = S))))
    code <- c(code, sprintf("al <- %s", rnum(al)),
              if (has_x) "qgamma(c(al/2, 1 - al/2), n) / (n * xbar)   # konfidensinterval for theta")
    Q_ans <- sprintf("\\theta(X_1 + \\dots + X_n) \\sim \\text{Gamma}(%s, 1)", fmt(n))
  }

  answers <- c(answers, list(answer("Q", Q_ans)))
  if (has_x) {
    steps <- c(steps, list(step("Sæt data ind:",
      if (is.finite(hi)) tpl("\\left[`lo`,\\ `hi`\\right]", lo = lo, hi = hi) else tpl("\\left[`lo`,\\ \\infty\\right)", lo = lo))))
    answers <- c(answers, list(answer(sprintf("\\text{KI}_{%s\\%%}", fmt(100 * conf)),
                                      if (is.finite(hi)) sprintf("[%s,\\ %s]", fmt(lo), fmt(hi)) else sprintf("[%s,\\ \\infty)", fmt(lo)))))
  }
  answers <- c(answers, list(answer(sprintf("\\text{KI}_{%s\\%%}(\\theta)", fmt(100 * conf)), ci_tex)))
  steps <- c(steps, list(step(sprintf("Fortolkning: gentages forsøget mange gange, vil ca. %s %% af intervallerne, der laves på denne måde, indeholde den sande \\(\\theta\\).", fmt(100 * conf)))))

  # Test af H₀: θ = θ₀ ved hjælp af intervallet
  if (!is.na(theta0)) {
    if (!has_x) stop("Testet kræver data eller x̄.", call. = FALSE)
    inside <- theta0 >= lo && theta0 <= hi
    steps <- c(steps, list(step(sprintf("Test af \\(H_0: \\theta = %s\\) mod \\(H_1: \\theta \\ne %s\\) på niveau \\(\\alpha = %s\\) %s: \\(H_0\\) accepteres præcis når \\(%s\\) ligger i %s %%-intervallet. Her ligger \\(%s\\) %s \\([%s,\\ %s]\\), så \\(H_0\\) %s.",
      fmt(theta0), fmt(theta0), fmt(al), book_ref("hyp"), fmt(theta0), fmt(100 * conf), fmt(theta0),
      if (inside) "i" else "uden for",
      fmt(lo), if (is.finite(hi)) fmt(hi) else "\\infty",
      if (inside) "accepteres (kan ikke forkastes)" else "forkastes"))))
    answers <- c(answers, list(answer("H_0", if (inside) "\\text{accepteres}" else "\\text{forkastes}", rel = ":")))
  }
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}
