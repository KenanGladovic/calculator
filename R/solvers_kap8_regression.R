# Kapitel 8.5: simpel lineær regression ------------------------------------------------------------
#
# Modellen Yᵢ = β₀ + β₁xᵢ + εᵢ med εᵢ uafhængige N(0, σ²) ([IPSR] 8.5.1).
# solve_regression() giver altid β̂₀, β̂₁ og regressionslinjen ([IPSR] 8.5.2):
#   β̂₁ = s_xy/s_xx,   β̂₀ = ȳ − β̂₁x̄,   s_xx = Σ(xᵢ − x̄)²,   s_xy = Σ(xᵢ − x̄)(yᵢ − ȳ)
# Resten er spørgsmål, der tilføjes som rækker:
#   pred   forudsigelsen ŷ = β̂₀ + β̂₁x for et givet x
#   mse1   fordelingen af β̂₁: β̂₁ ~ N(β₁, σ²/s_xx), Var, sd, bias 0 og MSE = Var ([IPSR] kap. 8 Problem 23)
#   mse0   bias og MSE for β̂₀:  E[β̂₀] = β₀ og Var(β̂₀) = σ²Σxᵢ²/(n s_xx)    ([IPSR] kap. 8 Problem 24)
#   over, under, within   P(β̂₁ − β₁ > d), P(β̂₁ − β₁ < −d) og P(|β̂₁ − β₁| < d) ved standardisering (d = 0: 1/2)
# σ² står i feltet sigma2 under Data. Et tal i spørgsmålets eget felt (q$a, gamle vejledninger) bruges først
#   r2     coefficient of determination r² = s_xy²/(s_xx s_yy)
#   resid  fittede værdier ŷᵢ og residualer eᵢ = yᵢ − ŷᵢ

REGR_QUESTIONS <- list(
  pred  = list(label = "Prediction ŷ for a given x", a = c("x =", "e.g. 2")),
  mse1  = list(label = "Distribution of the slope: variance, bias, MSE"),
  mse0  = list(label = "Bias and MSE of the intercept β̂₀"),
  # "Probability that the slope estimate misses by d" i tre udgaver (korte navne, så valget kan ses i menuen)
  over  = list(label = "P(β̂₁ overestimates by more than d)", a = c("d =", "0")),
  under = list(label = "P(β̂₁ underestimates by more than d)", a = c("d =", "0")),
  within = list(label = "P(β̂₁ is within d of the true slope)", a = c("d =", "e.g. 100")),
  r2    = list(label = "Coefficient of determination r²"),
  resid = list(label = "Fitted values and residuals")
)

# Data skrevet som par, fx "(1.1, 4.5) (0.0, -0.1)", som i eksamensopgaverne. Giver list(x, y).
# Med ; mellem tallene må komma være decimaltegn: "(1,1; 4,5)"
parse_pairs <- function(text) {
  text <- norm_math(text %||% "")
  found <- regmatches(text, gregexpr("\\([^()]*\\)", text))[[1]]
  if (!length(found)) stop("Write the data as pairs in brackets, e.g. (1, 3) (2, 4) (3, 8).", call. = FALSE)
  xy <- lapply(found, function(p) {
    inner <- substr(p, 2, nchar(p) - 1)
    parts <- trimws(strsplit(inner, if (grepl(";", inner, fixed = TRUE)) ";" else ",", fixed = TRUE)[[1]])
    if (length(parts) != 2) stop(sprintf("Each pair must have two numbers, e.g. (1, 3). Cannot read %s.", p), call. = FALSE)
    c(parse_num(parts[1], "x"), parse_num(parts[2], "y"))
  })
  list(x = vapply(xy, `[`, 0, 1), y = vapply(xy, `[`, 0, 2))
}

# "a + b x" med fortegnet på b skrevet som plus eller minus
regr_line_tex <- function(b0, b1, x = "x") {
  sprintf("%s %s %s\\,%s", fmt(b0), if (b1 < 0) "-" else "+", fmt(abs(b1)), x)
}

solve_regression <- function(x, y, questions = list(), sigma2 = "") {
  n <- length(x)
  if (length(y) != n) {
    stop(sprintf("There must be as many x values as y values (there are %d and %d).", n, length(y)), call. = FALSE)
  }
  if (n < 3) stop("There must be at least three data points ([IPSR] 8.5.1).", call. = FALSE)
  xbar <- mean(x); ybar <- mean(y)
  dx <- x - xbar; dy <- y - ybar
  sxx <- sum(dx^2); sxy <- sum(dx * dy); syy <- sum(dy^2)
  if (sxx <= 1e-12 * max(1, xbar^2)) {
    stop("All x values are equal, so the slope cannot be determined.", call. = FALSE)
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
    step(sprintf("Statistical model %s: \\(y_1, \\dots, y_n\\) are outcomes of", book_ref("regression")),
         sprintf("Y_i = \\beta_0 + \\beta_1 x_i + \\varepsilon_i, \\quad i = 1, \\dots, %d, \\qquad \\varepsilon_1, \\dots, \\varepsilon_{%d} \\text{ independent } N(0, \\sigma^2)",
                 n, n)),
    step(sprintf("Maximum likelihood ([IPSR] 8.5.5 Problem 5): \\(Y_i \\sim N(\\beta_0 + \\beta_1 x_i, \\sigma^2)\\) are independent, so the log-likelihood is largest when the sum of squares is smallest. The maximum likelihood estimates are therefore the same as the least squares estimates %s:",
                 book_ref("mindste_kvadr")),
         "\\ell(\\beta_0, \\beta_1) = -\\frac{n}{2}\\ln(2\\pi\\sigma^2) - \\frac{1}{2\\sigma^2}\\sum_{i=1}^{n} (y_i - \\beta_0 - \\beta_1 x_i)^2"),
    step("The means:",
         tpl("\\bar x = \\frac{1}{n}\\sum_{i=1}^{n} x_i = \\frac{`sx`}{`n`} = `xb`, \\qquad \\bar y = \\frac{1}{n}\\sum_{i=1}^{n} y_i = \\frac{`sy`}{`n`} = `yb`",
             sx = sum(x), sy = sum(y), n = n, xb = xbar, yb = ybar)),
    step(sprintf("The sums of squares %s. Each term is in the table below the steps:", book_ref("regr_est")),
         sprintf("\\begin{aligned} s_{xx} &= \\sum_{i=1}^{n} (x_i - \\bar x)^2 = %s = %s \\\\ s_{xy} &= \\sum_{i=1}^{n} (x_i - \\bar x)(y_i - \\bar y) \\\\ &= %s = %s \\end{aligned}",
                 sq_terms, fmt(sxx), xy_terms, fmt(sxy))),
    step("The slope (when \\(x\\) increases by 1, \\(\\hat y\\) increases by \\(\\hat\\beta_1\\)). Dividing both sums by \\(n - 1\\) gives the sample covariance over the sample variance, which is how it is computed in R:",
         tpl("\\hat\\beta_1 = \\frac{s_{xy}}{s_{xx}} = \\frac{`sxy`}{`sxx`} = \\frac{\\text{cov}(x, y)}{\\text{var}(x)} = \\frac{`cxy`}{`vx`} = `b1`",
             sxy = sxy, sxx = sxx, cxy = sxy / (n - 1), vx = sxx / (n - 1), b1 = b1)),
    step("The intercept:",
         sprintf("\\hat\\beta_0 = \\bar y - \\hat\\beta_1 \\bar x = %s - %s \\cdot %s = %s", fmt(ybar), fmtp(b1), fmtp(xbar), fmt(b0))),
    step("The estimated regression line:", sprintf("\\hat y = \\hat\\beta_0 + \\hat\\beta_1 x = %s", regr_line_tex(b0, b1))))
  # Estimaterne står som decimaltal (exact = FALSE): brøker som −815789/45 siger ikke noget
  answers <- list(answer("\\hat\\beta_0", b0, exact = FALSE), answer("\\hat\\beta_1", b1, exact = FALSE),
                  answer("\\hat y", regr_line_tex(b0, b1)))
  code <- c(sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
            sprintf("y <- c(%s)", paste(rnum(y), collapse = ", ")),
            rc("h_beta1 <- cov(x, y) / var(x)", "the slope"),
            rc("h_beta0 <- mean(y) - h_beta1 * mean(x)", "the intercept"),
            "c(h_beta0, h_beta1)",
            rc("coef(lm(y ~ x))", "check: lm() gives the same estimates"))

  # Var(estimator) med σ² som tal eller som bogstav: giver list(value, tex)
  with_sigma2 <- function(txt, factor, factor_tex) {
    if (!nzchar(trimws(txt %||% ""))) {
      return(list(value = sprintf("%s\\,\\sigma^2", fmt(factor)), tex = sprintf("%s = %s\\,\\sigma^2", factor_tex("\\sigma^2"), fmt(factor)),
                  code = NULL))
    }
    s2 <- parse_num(txt, "σ²")
    if (s2 <= 0) stop("The variance σ² must be positive.", call. = FALSE)
    list(value = s2 * factor, tex = sprintf("%s = %s", factor_tex(fmt(s2)), fmt(s2 * factor)), code = rnum(s2))
  }
  # σ² fra spørgsmålets eget felt (gamle input) eller fra feltet under Data
  s2_of <- function(q) if (nzchar(trimws(q$a %||% ""))) q$a else sigma2 %||% ""
  extra <- list(); pred_x <- numeric(); sd_code <- FALSE; miss_intro <- FALSE; std_done <- FALSE
  for (q in questions) {
    type <- q$type
    if (!type %in% names(REGR_QUESTIONS)) stop("Unknown question.", call. = FALSE)
    if (type == "pred") {
      if (!nzchar(trimws(q$a %||% ""))) stop("Write the x value the prediction is for.", call. = FALSE)
      x0 <- parse_num(q$a, "x")
      yhat <- b0 + b1 * x0
      pred_x <- c(pred_x, x0)
      # Med store x (fx årstal) er β̂₀ stor, og de afrundede tal giver et forkert resultat.
      # Så vises udregningen i den centrerede form ŷ = ȳ + β̂₁(x − x̄), som er den samme linje.
      rounded <- signif(b0, DIGITS) + signif(b1, DIGITS) * x0
      if (abs(rounded - yhat) > 1e-5 * max(abs(yhat), 1e-12)) {
        steps <- c(steps, list(step(sprintf("The prediction for \\(x = %s\\) %s. Because \\(\\hat\\beta_0\\) is a large number, the rounded numbers do not give the right result. Insert \\(\\hat\\beta_0 = \\bar y - \\hat\\beta_1 \\bar x\\), so the line is in the centred form (R computes with all decimals):",
                                            fmt(x0), book_ref("regr_est")),
          sprintf("\\hat y(%s) = \\hat\\beta_0 + \\hat\\beta_1 \\cdot %s = \\bar y + \\hat\\beta_1 (%s - \\bar x) = %s + %s \\cdot (%s - %s) = %s",
                  fmt(x0), fmt(x0), fmt(x0), fmt(ybar), fmtp(b1), fmt(x0), fmtp(xbar), fmt(yhat)))))
      } else {
        steps <- c(steps, list(step(sprintf("The prediction for \\(x = %s\\) %s: insert in the regression line.", fmt(x0), book_ref("regr_est")),
          sprintf("\\hat y(%s) = \\hat\\beta_0 + \\hat\\beta_1 \\cdot %s = %s + %s \\cdot %s = %s",
                  fmt(x0), fmt(x0), fmt(b0), fmtp(b1), fmtp(x0), fmt(yhat)))))
      }
      answers <- c(answers, list(answer(sprintf("\\hat y(%s)", fmt(x0)), yhat, exact = FALSE)))
      code <- c(code, rc(sprintf("h_beta0 + h_beta1 * %s", rnum(x0)), sprintf("the prediction at x = %s", rnum(x0))))
    } else if (type == "mse1") {
      V <- with_sigma2(s2_of(q), 1 / sxx, function(s) sprintf("\\frac{%s}{%s}", s, fmt(sxx)))
      sd_v <- if (is.numeric(V$value)) sqrt(V$value) else sprintf("%s\\,\\sigma", fmt(sqrt(1 / sxx)))
      v_tex <- if (is.numeric(V$value)) fmt(V$value) else V$value
      steps <- c(steps, list(
        step(sprintf("The slope as an estimator ([IPSR] chapter 8, Problem 23, summed up in %s): because \\(\\sum (x_i - \\bar x) = 0\\), \\(s_{xy} = \\sum (x_i - \\bar x) Y_i\\). So \\(\\hat\\beta_1\\) is a linear combination of the independent normal \\(Y_i\\):", sheet_ref("saetning_d")),
             "\\hat\\beta_1 = \\frac{s_{xy}}{s_{xx}} = \\frac{1}{s_{xx}} \\sum_{i=1}^{n} (x_i - \\bar x)\\, Y_i"),
        step(sprintf("The expected value %s: \\(E[Y_i] = \\beta_0 + \\beta_1 x_i\\), and \\(\\sum (x_i - \\bar x) = 0\\) and \\(\\sum (x_i - \\bar x) x_i = s_{xx}\\):", book_ref("linearitet")),
             "E[\\hat\\beta_1] = \\frac{1}{s_{xx}} \\sum_{i=1}^{n} (x_i - \\bar x)(\\beta_0 + \\beta_1 x_i) = \\frac{\\beta_1 s_{xx}}{s_{xx}} = \\beta_1"),
        step(sprintf("Bias %s: it is 0, so \\(\\hat\\beta_1\\) is unbiased.", book_ref("estimator")),
             "B(\\hat\\beta_1) = E[\\hat\\beta_1] - \\beta_1 = 0"),
        step(sprintf("The variance %s: \\(Y_i\\) are independent with \\(\\text{Var}(Y_i) = \\sigma^2\\), so the constants are taken outside squared:", book_ref("varians_sum")),
             "\\text{Var}(\\hat\\beta_1) = \\frac{1}{s_{xx}^2} \\sum_{i=1}^{n} (x_i - \\bar x)^2 \\sigma^2 = \\frac{\\sigma^2 s_{xx}}{s_{xx}^2} = \\frac{\\sigma^2}{s_{xx}}"),
        step(sprintf("The distribution (%s): \\(\\hat\\beta_1\\) is a linear combination of independent normal variables, so it is normal. The standard deviation is the square root of the variance:", sheet_ref("saetning_d")),
             sprintf("\\hat\\beta_1 \\sim N\\left(\\beta_1, \\frac{\\sigma^2}{s_{xx}}\\right) = N(\\beta_1, %s), \\qquad \\operatorname{sd}(\\hat\\beta_1) = \\sqrt{%s} = %s",
                     v_tex, v_tex, if (is.numeric(sd_v)) fmt(sd_v) else sd_v)),
        step(sprintf("The mean squared error %s: MSE = Var + bias\\(^2\\) = Var, because the estimator is unbiased:", book_ref("estimator")),
             sprintf("\\operatorname{MSE}(\\hat\\beta_1) = \\text{Var}(\\hat\\beta_1) + B(\\hat\\beta_1)^2 = \\text{Var}(\\hat\\beta_1) = \\frac{\\sigma^2}{s_{xx}} = %s", V$tex))))
      answers <- c(answers, list(answer("B(\\hat\\beta_1)", 0), answer("\\operatorname{MSE}(\\hat\\beta_1)", V$value),
                                 answer("\\operatorname{Var}(\\hat\\beta_1)", V$value), answer("\\operatorname{sd}(\\hat\\beta_1)", sd_v, exact = FALSE),
                                 answer("\\hat\\beta_1 \\sim", sprintf("N(\\beta_1, %s)", v_tex), rel = "")))
      if (!is.null(V$code)) {
        code <- c(code, rc(sprintf("%s / sum((x - mean(x))^2)", V$code), "MSE of the slope (Sætning D)"))
      }
    } else if (type == "mse0") {
      f0 <- sum(x^2) / (n * sxx)
      V <- with_sigma2(s2_of(q), f0, function(s) sprintf("%s \\left(\\frac{1}{%d} + \\frac{%s^2}{%s}\\right)", s, n, fmtp(xbar), fmt(sxx)))
      steps <- c(steps, list(
        step(sprintf("The intercept as an estimator ([IPSR] chapter 8, Problem 24, summed up in %s): \\(\\hat\\beta_0 = \\bar Y - \\hat\\beta_1 \\bar x\\), where \\(E[\\bar Y] = \\beta_0 + \\beta_1 \\bar x\\) and \\(E[\\hat\\beta_1] = \\beta_1\\). The bias is 0, so \\(\\hat\\beta_0\\) is unbiased:", sheet_ref("saetning_d")),
             "E[\\hat\\beta_0] = E[\\bar Y] - \\bar x\\, E[\\hat\\beta_1] = \\beta_0 + \\beta_1 \\bar x - \\beta_1 \\bar x = \\beta_0, \\qquad B(\\hat\\beta_0) = 0"),
        step(sprintf("The variance %s: \\(\\text{Var}(\\bar Y) = \\sigma^2/n\\), \\(\\text{Var}(\\hat\\beta_1) = \\sigma^2/s_{xx}\\) and \\(\\text{Cov}(\\bar Y, \\hat\\beta_1) = \\frac{\\sigma^2}{n\\, s_{xx}} \\sum (x_i - \\bar x) = 0\\):", book_ref("varians_sum")),
             "\\text{Var}(\\hat\\beta_0) = \\text{Var}(\\bar Y) + \\bar x^2\\, \\text{Var}(\\hat\\beta_1) - 2 \\bar x\\, \\text{Cov}(\\bar Y, \\hat\\beta_1) = \\sigma^2 \\left(\\frac{1}{n} + \\frac{\\bar x^2}{s_{xx}}\\right)"),
        step(sprintf("The mean squared error %s is the variance plus the bias squared:", book_ref("estimator")),
             sprintf("\\operatorname{MSE}(\\hat\\beta_0) = \\text{Var}(\\hat\\beta_0) + B(\\hat\\beta_0)^2 = %s", V$tex))))
      answers <- c(answers, list(answer("B(\\hat\\beta_0)", 0), answer("\\operatorname{MSE}(\\hat\\beta_0)", V$value)))
      if (!is.null(V$code)) {
        code <- c(code, rc(sprintf("%s * sum(x^2) / (length(x) * sum((x - mean(x))^2))", V$code), "MSE of the intercept (Sætning D)"))
      }
    } else if (type %in% c("over", "under", "within")) {
      d <- if (nzchar(trimws(q$a %||% ""))) parse_num(q$a, "d") else 0
      if (d < 0) stop("d must be 0 or more.", call. = FALSE)
      if (type == "within" && d == 0) stop("\"Within d of the true slope\" needs d > 0, e.g. d = 100.", call. = FALSE)
      lab <- if (d == 0) sprintf("P(\\hat\\beta_1 %s \\beta_1)", if (type == "over") ">" else "<")
             else switch(type, over = sprintf("P(\\hat\\beta_1 - \\beta_1 > %s)", fmt(d)), under = sprintf("P(\\hat\\beta_1 - \\beta_1 < -%s)", fmt(d)),
                         within = sprintf("P(|\\hat\\beta_1 - \\beta_1| < %s)", fmt(d)))
      if (!miss_intro) steps <- c(steps, list(step(sprintf("The true \\(\\beta_1\\) is unknown, so the estimate \\(\\hat\\beta_1 = %s\\) must not be inserted for \\(\\beta_1\\). The question is about the error \\(\\hat\\beta_1 - \\beta_1\\), which is normal with mean 0 %s:",
                                                       fmt(b1), sheet_ref("saetning_d")),
                                               "\\hat\\beta_1 - \\beta_1 \\sim N\\left(0, \\frac{\\sigma^2}{s_{xx}}\\right)")))
      miss_intro <- TRUE
      if (d == 0) {
        p <- 1 / 2
        steps <- c(steps, list(step(sprintf("The normal distribution %s is symmetric around its mean, so the estimate is too large or too small with probability \\(\\tfrac{1}{2}\\) each. \\(\\sigma^2\\) is not needed:", book_ref("normal")),
                                    sprintf("%s = P(\\hat\\beta_1 - \\beta_1 %s 0) = \\frac{1}{2}", lab, if (type == "over") ">" else "<"))))
        code <- c(code, rc("1 - pnorm(0)", "= 1/2 by symmetry, sigma^2 is not needed"))
      } else {
        s2t <- sigma2 %||% ""
        if (!nzchar(trimws(s2t))) stop("Write the error variance σ² under Data. It is needed when d > 0.", call. = FALSE)
        s2 <- parse_num(s2t, "σ²")
        if (s2 <= 0) stop("The variance σ² must be positive.", call. = FALSE)
        sdb <- sqrt(s2 / sxx); z <- d / sdb
        p <- switch(type, over = 1 - pnorm(z), under = pnorm(-z), within = 2 * pnorm(z) - 1)
        if (!std_done) steps <- c(steps, list(step(sprintf("Standardise %s:", book_ref("normal")),
          sprintf("Z = \\frac{\\hat\\beta_1 - \\beta_1}{\\sqrt{\\sigma^2/s_{xx}}} \\sim N(0, 1), \\qquad \\sqrt{\\frac{\\sigma^2}{s_{xx}}} = \\sqrt{\\frac{%s}{%s}} = %s", fmt(s2), fmt(sxx), fmt(sdb)))))
        std_done <- TRUE
        steps <- c(steps, list(
          step(switch(type, over = "The estimate is too large by more than \\(d\\):", under = "The estimate is too small by more than \\(d\\):",
                      within = "The estimate is within \\(d\\) of the true slope, and \\(\\Phi(-z) = 1 - \\Phi(z)\\):"),
               switch(type,
                      over = sprintf("%s = P\\left(Z > \\frac{%s}{%s}\\right) = 1 - \\Phi(%s) = %s", lab, fmt(d), fmt(sdb), fmt(z), fmt(p)),
                      under = sprintf("%s = P\\left(Z < -\\frac{%s}{%s}\\right) = \\Phi(-%s) = %s", lab, fmt(d), fmt(sdb), fmt(z), fmt(p)),
                      within = sprintf("%s = P(-%s < Z < %s) = 2\\Phi(%s) - 1 = %s", lab, fmt(z), fmt(z), fmt(z), fmt(p))))))
        if (!sd_code) code <- c(code, rc(sprintf("sd_b1 <- sqrt(%s / sum((x - mean(x))^2))", rnum(s2)), "sd of the slope (Sætning D)"))
        sd_code <- TRUE
        code <- c(code, rc(switch(type, over = sprintf("1 - pnorm(%s / sd_b1)", rnum(d)), under = sprintf("pnorm(-%s / sd_b1)", rnum(d)),
                                  within = sprintf("2 * pnorm(%s / sd_b1) - 1", rnum(d))), sprintf("P, d = %s", rnum(d))))
      }
      answers <- c(answers, list(answer(lab, p, exact = FALSE)))
    } else if (type == "r2") {
      r2 <- sxy^2 / (sxx * syy)
      steps <- c(steps, list(
        step(sprintf("Coefficient of determination %s. First the sum of squares for \\(y\\):", book_ref("r2")),
             sprintf("s_{yy} = \\sum_{i=1}^{n} (y_i - \\bar y)^2 = %s = %s", few(sprintf("(%s - %s)^2", fmt(y), fmtp(ybar))), fmt(syy))),
        step(sprintf("Interpretation: \\(r^2\\) lies between 0 and 1 and is the proportion of the variation in \\(y\\) that the linear relationship with \\(x\\) explains. Here the line explains about %s %% of the variation%s",
                     fmt_txt(round(100 * r2, 1)),
                     if (r2 >= 0.8) ", so the linear model fits the data well." else if (r2 >= 0.5) ", so the model fits reasonably, but some variation is unexplained." else ", so the model fits the data poorly."),
             sprintf("r^2 = \\frac{s_{xy}^2}{s_{xx}\\, s_{yy}} = \\frac{%s^2}{%s \\cdot %s} = %s", fmtp(sxy), fmt(sxx), fmt(syy), fmt(r2)))))
      steps <- c(steps, list(step("The same number is the sample correlation \\(r\\) squared (in R: cor(x, y)^2):",
                                  sprintf("r = \\frac{s_{xy}}{\\sqrt{s_{xx}\\, s_{yy}}} = %s, \\qquad r^2 = %s",
                                          fmt(sxy / sqrt(sxx * syy)), fmt(r2)))))
      answers <- c(answers, list(answer("r^2", r2)))
      code <- c(code, rc("cor(x, y)^2", "r^2: the sample correlation squared"))
    } else {
      fit <- b0 + b1 * x
      e <- y - fit
      steps <- c(steps, list(step(sprintf("The fitted values and residuals %s are in the table. The residuals always sum to 0:", book_ref("regr_est")),
        sprintf("\\hat y_i = %s, \\qquad e_i = y_i - \\hat y_i, \\qquad \\sum_{i=1}^{n} e_i = %s", regr_line_tex(b0, b1, "x_i"), fmt(snap(sum(e)))))))
      extra <- c(extra, list(list(title = "Fitted values and residuals",
                                  df = data.frame(i = seq_len(n), `xᵢ` = x, `yᵢ` = y, `ŷᵢ` = sn(fit), `eᵢ = yᵢ − ŷᵢ` = sn(e), check.names = FALSE))))
      code <- c(code, rc("fit <- h_beta0 + h_beta1 * x", "fitted values"), rc("y - fit", "residuals, same as resid(lm(y ~ x))"))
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
    plot_caption = c(sprintf("<strong>The data and the regression line</strong> \\(\\hat y = %s\\).%s", regr_line_tex(b0, b1),
                             if (length(pred_x)) " The cross is the prediction, read off the line." else "")))
  res$main <- 0
  res$table_caption <- sprintf("The terms of the sums of squares. The sums of the last two columns are s_xx = %s and s_xy = %s.", fmt_txt(sxx), fmt_txt(sxy))
  res$extra <- extra
  res
}
