# Kapitel 8.5: simpel lineær regression ------------------------------------------------------------
#
# Modellen Yᵢ = β₀ + β₁xᵢ + εᵢ med εᵢ uafhængige N(0, σ²) ([IPSR] 8.5.1).
# solve_regression() giver altid β̂₀, β̂₁ og regressionslinjen ([IPSR] 8.5.2):
#   β̂₁ = s_xy/s_xx,   β̂₀ = ȳ − β̂₁x̄,   s_xx = Σ(xᵢ − x̄)²,   s_xy = Σ(xᵢ − x̄)(yᵢ − ȳ)
# Resten er spørgsmål, der tilføjes som rækker:
#   pred   forudsigelsen ŷ = β̂₀ + β̂₁x for et givet x
#   mse1   bias og MSE for β̂₁:  E[β̂₁] = β₁ og Var(β̂₁) = σ²/s_xx            ([IPSR] kap. 8 Problem 23)
#   mse0   bias og MSE for β̂₀:  E[β̂₀] = β₀ og Var(β̂₀) = σ²Σxᵢ²/(n s_xx)    ([IPSR] kap. 8 Problem 24)
#   r2     coefficient of determination r² = s_xy²/(s_xx s_yy)
#   resid  fittede værdier ŷᵢ og residualer eᵢ = yᵢ − ŷᵢ

REGR_QUESTIONS <- list(
  pred  = list(label = "Prediction ŷ for a given x", a = c("x =", "e.g. 2")),
  mse1  = list(label = "Bias and MSE of the slope β̂₁", a = c("σ² =", "empty: answer with σ²")),
  mse0  = list(label = "Bias and MSE of the intercept β̂₀", a = c("σ² =", "empty: answer with σ²")),
  r2    = list(label = "Coefficient of determination r²"),
  resid = list(label = "Fitted values and residuals")
)

# Data skrevet som par, fx "(1.1, 4.5) (0.0, -0.1)", som i eksamensopgaverne. Giver list(x, y).
# Med ; mellem tallene må komma være decimaltegn: "(1,1; 4,5)"
parse_pairs <- function(text) {
  text <- norm_math(text %||% "")
  found <- regmatches(text, gregexpr("\\([^()]*\\)", text))[[1]]
  if (!length(found)) stop("Skriv data som par i parenteser, fx (1, 3) (2, 4) (3, 8).", call. = FALSE)
  xy <- lapply(found, function(p) {
    inner <- substr(p, 2, nchar(p) - 1)
    parts <- trimws(strsplit(inner, if (grepl(";", inner, fixed = TRUE)) ";" else ",", fixed = TRUE)[[1]])
    if (length(parts) != 2) stop(sprintf("Hvert par skal have to tal, fx (1, 3). Kan ikke læse %s.", p), call. = FALSE)
    c(parse_num(parts[1], "x"), parse_num(parts[2], "y"))
  })
  list(x = vapply(xy, `[`, 0, 1), y = vapply(xy, `[`, 0, 2))
}

# "a + b x" med fortegnet på b skrevet som plus eller minus
regr_line_tex <- function(b0, b1, x = "x") {
  sprintf("%s %s %s\\,%s", fmt(b0), if (b1 < 0) "-" else "+", fmt(abs(b1)), x)
}

solve_regression <- function(x, y, questions = list()) {
  n <- length(x)
  if (length(y) != n) {
    stop(sprintf("Der skal være lige mange x- og y-værdier (der er %d og %d).", n, length(y)), call. = FALSE)
  }
  if (n < 3) stop("Der skal være mindst tre datapunkter ([IPSR] 8.5.1).", call. = FALSE)
  xbar <- mean(x); ybar <- mean(y)
  dx <- x - xbar; dy <- y - ybar
  sxx <- sum(dx^2); sxy <- sum(dx * dy); syy <- sum(dy^2)
  if (sxx <= 1e-12 * max(1, xbar^2)) {
    stop("Alle x-værdier er ens, så hældningen kan ikke bestemmes.", call. = FALSE)
  }
  b1 <- sxy / sxx
  b0 <- ybar - b1 * xbar
  # Tal til tabellerne uden regnestøj (fx −8.9e-16 i stedet for 0)
  sn <- function(v) vapply(v, snap, 0)
  # En linje R-kode med kommentaren i samme søjle som de andre
  rc <- function(line, comment) sprintf("%-46s# %s", line, comment)

  # Summerne skrevet ud, så opstillingen kan skrives af: alle led når der er få, ellers de to første og det sidste
  few <- function(terms) if (n <= 4) paste(terms, collapse = " + ") else paste(c(terms[1:2], "\\cdots", terms[n]), collapse = " + ")
  sq_terms <- few(sprintf("(%s - %s)^2", fmt(x), fmtp(xbar)))
  xy_terms <- few(sprintf("(%s - %s)(%s - %s)", fmt(x), fmtp(xbar), fmt(y), fmtp(ybar)))
  steps <- list(
    step(sprintf("Statistisk model %s: \\(y_1, \\dots, y_n\\) er udfald af", book_ref("regression")),
         sprintf("Y_i = \\beta_0 + \\beta_1 x_i + \\varepsilon_i, \\quad i = 1, \\dots, %d, \\qquad \\varepsilon_1, \\dots, \\varepsilon_{%d} \\text{ uafhængige } N(0, \\sigma^2)",
                 n, n)),
    step(sprintf("Maksimum likelihood ([IPSR] 8.5.5 Problem 5): \\(Y_i \\sim N(\\beta_0 + \\beta_1 x_i, \\sigma^2)\\) er uafhængige, så log-likelihooden er størst, når kvadratsummen er mindst. Maksimum likelihood-estimaterne er derfor de samme som mindste kvadraters estimater %s:",
                 book_ref("mindste_kvadr")),
         "\\ell(\\beta_0, \\beta_1) = -\\frac{n}{2}\\ln(2\\pi\\sigma^2) - \\frac{1}{2\\sigma^2}\\sum_{i=1}^{n} (y_i - \\beta_0 - \\beta_1 x_i)^2"),
    step("Gennemsnittene:",
         tpl("\\bar x = \\frac{1}{n}\\sum_{i=1}^{n} x_i = \\frac{`sx`}{`n`} = `xb`, \\qquad \\bar y = \\frac{1}{n}\\sum_{i=1}^{n} y_i = \\frac{`sy`}{`n`} = `yb`",
             sx = sum(x), sy = sum(y), n = n, xb = xbar, yb = ybar)),
    step(sprintf("Kvadratsummerne %s. Hvert led står i tabellen under mellemregningerne:", book_ref("regr_est")),
         sprintf("\\begin{aligned} s_{xx} &= \\sum_{i=1}^{n} (x_i - \\bar x)^2 = %s = %s \\\\ s_{xy} &= \\sum_{i=1}^{n} (x_i - \\bar x)(y_i - \\bar y) \\\\ &= %s = %s \\end{aligned}",
                 sq_terms, fmt(sxx), xy_terms, fmt(sxy))),
    step("Hældningen (når \\(x\\) vokser med 1, vokser \\(\\hat y\\) med \\(\\hat\\beta_1\\)):", tpl("\\hat\\beta_1 = \\frac{s_{xy}}{s_{xx}} = \\frac{`sxy`}{`sxx`} = `b1`", sxy = sxy, sxx = sxx, b1 = b1)),
    step("Afskæringen:",
         sprintf("\\hat\\beta_0 = \\bar y - \\hat\\beta_1 \\bar x = %s - %s \\cdot %s = %s", fmt(ybar), fmtp(b1), fmtp(xbar), fmt(b0))),
    step("Den estimerede regressionslinje:", sprintf("\\hat y = \\hat\\beta_0 + \\hat\\beta_1 x = %s", regr_line_tex(b0, b1))))
  # Estimaterne står som decimaltal (exact = FALSE): brøker som −815789/45 siger ikke noget
  answers <- list(answer("\\hat\\beta_0", b0, exact = FALSE), answer("\\hat\\beta_1", b1, exact = FALSE),
                  answer("\\hat y", regr_line_tex(b0, b1)))
  code <- c(sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
            sprintf("y <- c(%s)", paste(rnum(y), collapse = ", ")),
            rc("sxx <- sum((x - mean(x))^2)", "s_xx"),
            rc("sxy <- sum((x - mean(x)) * (y - mean(y)))", "s_xy"),
            rc("b1 <- sxy / sxx", "hældningen"),
            rc("b0 <- mean(y) - b1 * mean(x)", "afskæringen"),
            "c(b0, b1)",
            rc("coef(lm(y ~ x))", "kontrol: lm() giver de samme estimater"))

  # Var(estimator) med σ² som tal eller som bogstav: giver list(value, tex)
  with_sigma2 <- function(txt, factor, factor_tex) {
    if (!nzchar(trimws(txt %||% ""))) {
      return(list(value = sprintf("%s\\,\\sigma^2", fmt(factor)), tex = sprintf("%s = %s\\,\\sigma^2", factor_tex("\\sigma^2"), fmt(factor)),
                  code = NULL))
    }
    s2 <- parse_num(txt, "σ²")
    if (s2 <= 0) stop("Variansen σ² skal være positiv.", call. = FALSE)
    list(value = s2 * factor, tex = sprintf("%s = %s", factor_tex(fmt(s2)), fmt(s2 * factor)), code = rnum(s2))
  }
  extra <- list(); pred_x <- numeric()
  for (q in questions) {
    type <- q$type
    if (!type %in% names(REGR_QUESTIONS)) stop("Ukendt spørgsmål.", call. = FALSE)
    if (type == "pred") {
      if (!nzchar(trimws(q$a %||% ""))) stop("Skriv den x-værdi, forudsigelsen skal gælde for.", call. = FALSE)
      x0 <- parse_num(q$a, "x")
      yhat <- b0 + b1 * x0
      pred_x <- c(pred_x, x0)
      # Med store x (fx årstal) er β̂₀ stor, og de afrundede tal giver et forkert resultat.
      # Så vises udregningen i den centrerede form ŷ = ȳ + β̂₁(x − x̄), som er den samme linje.
      rounded <- signif(b0, DIGITS) + signif(b1, DIGITS) * x0
      if (abs(rounded - yhat) > 1e-5 * max(abs(yhat), 1e-12)) {
        steps <- c(steps, list(step(sprintf("Forudsigelsen for \\(x = %s\\) %s. Fordi \\(\\hat\\beta_0\\) er et stort tal, giver de afrundede tal ikke det rigtige resultat. Indsæt \\(\\hat\\beta_0 = \\bar y - \\hat\\beta_1 \\bar x\\), så linjen står i den centrerede form (i R regnes med alle decimaler):",
                                            fmt(x0), book_ref("regr_est")),
          sprintf("\\hat y(%s) = \\hat\\beta_0 + \\hat\\beta_1 \\cdot %s = \\bar y + \\hat\\beta_1 (%s - \\bar x) = %s + %s \\cdot (%s - %s) = %s",
                  fmt(x0), fmt(x0), fmt(x0), fmt(ybar), fmtp(b1), fmt(x0), fmtp(xbar), fmt(yhat)))))
      } else {
        steps <- c(steps, list(step(sprintf("Forudsigelsen for \\(x = %s\\) %s: indsæt i regressionslinjen.", fmt(x0), book_ref("regr_est")),
          sprintf("\\hat y(%s) = \\hat\\beta_0 + \\hat\\beta_1 \\cdot %s = %s + %s \\cdot %s = %s",
                  fmt(x0), fmt(x0), fmt(b0), fmtp(b1), fmtp(x0), fmt(yhat)))))
      }
      answers <- c(answers, list(answer(sprintf("\\hat y(%s)", fmt(x0)), yhat, exact = FALSE)))
      code <- c(code, rc(sprintf("b0 + b1 * %s", rnum(x0)), sprintf("forudsigelsen for x = %s", rnum(x0))))
    } else if (type == "mse1") {
      V <- with_sigma2(q$a, 1 / sxx, function(s) sprintf("\\frac{%s}{%s}", s, fmt(sxx)))
      steps <- c(steps, list(
        step("Hældningen som estimator ([IPSR] kapitel 8, Problem 23): fordi \\(\\sum (x_i - \\bar x) = 0\\), er \\(s_{xy} = \\sum (x_i - \\bar x) Y_i\\). Så er \\(\\hat\\beta_1\\) en linearkombination af de uafhængige normalfordelte \\(Y_i\\):",
             "\\hat\\beta_1 = \\frac{s_{xy}}{s_{xx}} = \\frac{1}{s_{xx}} \\sum_{i=1}^{n} (x_i - \\bar x)\\, Y_i"),
        step(sprintf("Middelværdien %s: \\(E[Y_i] = \\beta_0 + \\beta_1 x_i\\), og \\(\\sum (x_i - \\bar x) = 0\\) og \\(\\sum (x_i - \\bar x) x_i = s_{xx}\\):", book_ref("linearitet")),
             "E[\\hat\\beta_1] = \\frac{1}{s_{xx}} \\sum_{i=1}^{n} (x_i - \\bar x)(\\beta_0 + \\beta_1 x_i) = \\frac{\\beta_1 s_{xx}}{s_{xx}} = \\beta_1"),
        step(sprintf("Bias %s: den er 0, så \\(\\hat\\beta_1\\) er unbiased (central).", book_ref("estimator")),
             "B(\\hat\\beta_1) = E[\\hat\\beta_1] - \\beta_1 = 0"),
        step(sprintf("Variansen %s: \\(Y_i\\) er uafhængige med \\(\\text{Var}(Y_i) = \\sigma^2\\), så konstanterne sættes uden for i anden potens:", book_ref("varians_sum")),
             "\\text{Var}(\\hat\\beta_1) = \\frac{1}{s_{xx}^2} \\sum_{i=1}^{n} (x_i - \\bar x)^2 \\sigma^2 = \\frac{\\sigma^2 s_{xx}}{s_{xx}^2} = \\frac{\\sigma^2}{s_{xx}}"),
        step(sprintf("Mean squared error %s er varians plus bias i anden. Desuden er \\(\\hat\\beta_1 \\sim N(\\beta_1, \\sigma^2/s_{xx})\\).", book_ref("estimator")),
             sprintf("\\operatorname{MSE}(\\hat\\beta_1) = \\text{Var}(\\hat\\beta_1) + B(\\hat\\beta_1)^2 = \\frac{\\sigma^2}{s_{xx}} = %s", V$tex))))
      answers <- c(answers, list(answer("B(\\hat\\beta_1)", 0), answer("\\operatorname{MSE}(\\hat\\beta_1)", V$value)))
      if (!is.null(V$code)) code <- c(code, rc(sprintf("%s / sxx", V$code), "MSE for hældningen: sigma^2 / s_xx"))
    } else if (type == "mse0") {
      f0 <- sum(x^2) / (n * sxx)
      V <- with_sigma2(q$a, f0, function(s) sprintf("%s \\left(\\frac{1}{%d} + \\frac{%s^2}{%s}\\right)", s, n, fmtp(xbar), fmt(sxx)))
      steps <- c(steps, list(
        step("Afskæringen som estimator ([IPSR] kapitel 8, Problem 24): \\(\\hat\\beta_0 = \\bar Y - \\hat\\beta_1 \\bar x\\), hvor \\(E[\\bar Y] = \\beta_0 + \\beta_1 \\bar x\\) og \\(E[\\hat\\beta_1] = \\beta_1\\). Bias er 0, så \\(\\hat\\beta_0\\) er unbiased:",
             "E[\\hat\\beta_0] = E[\\bar Y] - \\bar x\\, E[\\hat\\beta_1] = \\beta_0 + \\beta_1 \\bar x - \\beta_1 \\bar x = \\beta_0, \\qquad B(\\hat\\beta_0) = 0"),
        step(sprintf("Variansen %s: \\(\\text{Var}(\\bar Y) = \\sigma^2/n\\), \\(\\text{Var}(\\hat\\beta_1) = \\sigma^2/s_{xx}\\) og \\(\\text{Cov}(\\bar Y, \\hat\\beta_1) = \\frac{\\sigma^2}{n\\, s_{xx}} \\sum (x_i - \\bar x) = 0\\):", book_ref("varians_sum")),
             "\\text{Var}(\\hat\\beta_0) = \\text{Var}(\\bar Y) + \\bar x^2\\, \\text{Var}(\\hat\\beta_1) - 2 \\bar x\\, \\text{Cov}(\\bar Y, \\hat\\beta_1) = \\sigma^2 \\left(\\frac{1}{n} + \\frac{\\bar x^2}{s_{xx}}\\right)"),
        step(sprintf("Mean squared error %s er varians plus bias i anden:", book_ref("estimator")),
             sprintf("\\operatorname{MSE}(\\hat\\beta_0) = \\text{Var}(\\hat\\beta_0) + B(\\hat\\beta_0)^2 = %s", V$tex))))
      answers <- c(answers, list(answer("B(\\hat\\beta_0)", 0), answer("\\operatorname{MSE}(\\hat\\beta_0)", V$value)))
      if (!is.null(V$code)) {
        code <- c(code, rc(sprintf("%s * (1 / length(x) + mean(x)^2 / sxx)", V$code), "MSE for afskæringen"))
      }
    } else if (type == "r2") {
      r2 <- sxy^2 / (sxx * syy)
      steps <- c(steps, list(
        step(sprintf("Coefficient of determination %s. Først kvadratsummen for \\(y\\):", book_ref("r2")),
             sprintf("s_{yy} = \\sum_{i=1}^{n} (y_i - \\bar y)^2 = %s = %s", few(sprintf("(%s - %s)^2", fmt(y), fmtp(ybar))), fmt(syy))),
        step(sprintf("Fortolkning: \\(r^2\\) ligger mellem 0 og 1 og er den andel af variationen i \\(y\\), som den lineære sammenhæng med \\(x\\) forklarer. Her forklarer linjen ca. %s %% af variationen%s",
                     fmt_txt(round(100 * r2, 1)),
                     if (r2 >= 0.8) ", så den lineære model passer godt til data." else if (r2 >= 0.5) ", så modellen passer nogenlunde, men en del variation er uforklaret." else ", så modellen passer dårligt til data."),
             sprintf("r^2 = \\frac{s_{xy}^2}{s_{xx}\\, s_{yy}} = \\frac{%s^2}{%s \\cdot %s} = %s", fmtp(sxy), fmt(sxx), fmt(syy), fmt(r2)))))
      answers <- c(answers, list(answer("r^2", r2)))
      code <- c(code, rc("syy <- sum((y - mean(y))^2)", "s_yy"),
                rc("sxy^2 / (sxx * syy)", "r^2, samme som summary(lm(y ~ x))$r.squared"))
    } else {
      fit <- b0 + b1 * x
      e <- y - fit
      steps <- c(steps, list(step(sprintf("Fittede værdier og residualer %s står i tabellen. Residualerne summerer altid til 0:", book_ref("regr_est")),
        sprintf("\\hat y_i = %s, \\qquad e_i = y_i - \\hat y_i, \\qquad \\sum_{i=1}^{n} e_i = %s", regr_line_tex(b0, b1, "x_i"), fmt(snap(sum(e)))))))
      extra <- c(extra, list(list(title = "Fitted values and residuals",
                                  df = data.frame(i = seq_len(n), `xᵢ` = x, `yᵢ` = y, `ŷᵢ` = sn(fit), `eᵢ = yᵢ − ŷᵢ` = sn(e), check.names = FALSE))))
      code <- c(code, rc("fit <- b0 + b1 * x", "fittede værdier"), rc("y - fit", "residualer, samme som resid(lm(y ~ x))"))
    }
  }

  res <- new_result(
    answers = answers, steps = steps, code = code,
    table = data.frame(i = seq_len(n), `xᵢ` = x, `yᵢ` = y, `xᵢ − x̄` = sn(dx), `yᵢ − ȳ` = sn(dy), `(xᵢ − x̄)²` = sn(dx^2),
                       `(xᵢ − x̄)(yᵢ − ȳ)` = sn(dx * dy), check.names = FALSE),
    plot = function() {
      xr <- range(c(x, pred_x)); yr <- range(c(y, b0 + b1 * xr))
      plot(x, y, pch = 19, col = COL_INK, xlim = xr + c(-1, 1) * 0.04 * diff(xr), ylim = yr + c(-1, 1) * 0.06 * diff(yr),
           xlab = "x", ylab = "y", bty = "l", las = 1)
      abline(b0, b1, col = COL_INK, lwd = 2)
      for (x0 in pred_x) {
        segments(x0, par("usr")[3], x0, b0 + b1 * x0, lty = 2, col = COL_MARK)
        segments(par("usr")[1], b0 + b1 * x0, x0, b0 + b1 * x0, lty = 2, col = COL_MARK)
        points(x0, b0 + b1 * x0, pch = 4, cex = 1.6, lwd = 3, col = COL_MARK)
      }
    },
    plot_caption = c(sprintf("<strong>Data og regressionslinjen</strong> \\(\\hat y = %s\\).%s", regr_line_tex(b0, b1),
                             if (length(pred_x)) " Krydset er forudsigelsen, aflæst på linjen." else "")))
  res$main <- 0
  res$table_caption <- sprintf("Leddene i kvadratsummerne. Summen af de to sidste søjler er s_xx = %s og s_xy = %s.", fmt_txt(sxx), fmt_txt(sxy))
  res$extra <- extra
  res
}
