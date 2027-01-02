# Kapitel 4: Kontinuerte standardfordelinger -------------------------------------
#
# Bogen skriver N(μ, σ²) med VARIANSEN som parameter, mens R's pnorm() tager
# SPREDNINGEN sd = σ. Exponential(λ) og Gamma(α, λ) bruger rate λ ligesom R.

CONT_DISTS <- list(
  uniform = list(
    label = "Uniform(a, b)",
    about = "All values between a and b are equally likely, so the PDF is flat. E.g. a random time in an interval.",
    params = list(a = list(label = "a (lower limit)", default = "0", type = "num"),
                  b = list(label = "b (upper limit)", default = "10", type = "num")),
    check = function(P) if (P$a >= P$b) stop("a must be less than b.", call. = FALSE),
    range = function(P) c(P$a, P$b),
    d = function(x, P) dunif(x, P$a, P$b), p = function(x, P) punif(x, P$a, P$b),
    q = function(u, P) qunif(u, P$a, P$b),
    mean = function(P) (P$a + P$b) / 2, var = function(P) (P$b - P$a)^2 / 12,
    pdf_tex = "f_X(x) = \\frac{1}{b-a}, \\quad a < x < b",
    cdf_step = function(x, P) {
      if (x <= P$a) return(tpl("F_X(`x`) = 0 \\quad (x \\le a)", x = x))
      if (x >= P$b) return(tpl("F_X(`x`) = 1 \\quad (x \\ge b)", x = x))
      tpl("F_X(`x`) = \\frac{x-a}{b-a} = \\frac{`x` - `a`}{`b` - `a`} = `v`", x = x, a = fmtp(P$a), b = P$b,
          v = punif(x, P$a, P$b))
    },
    q_step = function(u, P) tpl("\\frac{x-a}{b-a} = `u` \\;\\Rightarrow\\; x = a + `u`(b-a) = `a` + `u` \\cdot `d` = `v`",
                                u = u, a = P$a, d = P$b - P$a, v = qunif(u, P$a, P$b)),
    mean_tex = function(P) tpl("E[X] = \\frac{a+b}{2} = \\frac{`a` + `b`}{2} = `m`", a = P$a, b = fmtp(P$b),
                               m = (P$a + P$b) / 2),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{(b-a)^2}{12} = \\frac{`d`^2}{12} = `v`", d = P$b - P$a,
                              v = (P$b - P$a)^2 / 12),
    mean_r = c(code = "(a + b) / 2", form = "(a + b)/2"), var_r = c(code = "(b - a)^2 / 12", form = "(b - a)^2/12"),
    r_p = function(x, P) sprintf("punif(%s, min = %s, max = %s)", rnum(x), rnum(P$a), rnum(P$b)),
    r_q = function(u, P) sprintf("qunif(%s, min = %s, max = %s)", rnum(u), rnum(P$a), rnum(P$b))
  ),
  exponential = list(
    label = "Exponential(λ)",
    about = "The waiting time until the first event, when events arrive at rate λ per unit of time (on average 1/λ). It is memoryless.",
    params = list(lambda = list(label = "λ (rate; E[X] = 1/λ)", default = "0.5", type = "pos")),
    check = function(P) NULL,
    range = function(P) c(0, qexp(0.999, P$lambda)),
    d = function(x, P) dexp(x, P$lambda), p = function(x, P) pexp(x, P$lambda),
    q = function(u, P) qexp(u, P$lambda),
    mean = function(P) 1 / P$lambda, var = function(P) 1 / P$lambda^2,
    pdf_tex = "f_X(x) = \\lambda e^{-\\lambda x}, \\quad x > 0",
    cdf_tex = "F_X(x) = 1 - e^{-\\lambda x}, \\quad x > 0",
    cdf_step = function(x, P) {
      if (x <= 0) return(tpl("F_X(`x`) = 0", x = x))
      tpl("F_X(`x`) = 1 - e^{-\\lambda x} = 1 - e^{-`l` \\cdot `x`} = `v`", x = x, l = P$lambda, v = pexp(x, P$lambda))
    },
    q_step = function(u, P) tpl("1 - e^{-\\lambda x} = `u` \\;\\Rightarrow\\; x = -\\frac{\\ln(1 - `u`)}{\\lambda} = -\\frac{\\ln(`w`)}{`l`} = `v`",
                                u = u, w = 1 - u, l = P$lambda, v = qexp(u, P$lambda)),
    mean_tex = function(P) tpl("E[X] = \\frac{1}{\\lambda} = \\frac{1}{`l`} = `m`", l = P$lambda, m = 1 / P$lambda),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{1}{\\lambda^2} = \\frac{1}{`l`^2} = `v`", l = P$lambda,
                              v = 1 / P$lambda^2),
    mean_r = c(code = "1 / lambda", form = "1/lambda"), var_r = c(code = "1 / lambda^2", form = "1/lambda^2"),
    r_p = function(x, P) sprintf("pexp(%s, rate = %s)", rnum(x), rnum(P$lambda)),
    r_q = function(u, P) sprintf("qexp(%s, rate = %s)", rnum(u), rnum(P$lambda))
  ),
  normal = list(
    label = "Normal N(μ, σ²)",
    about = "Bell-shaped and symmetric about μ. The second parameter is the variance σ², not the standard deviation σ. Used for measurement errors, heights and sums of many variables (CLT).",
    params = list(mu = list(label = "μ (mean)", default = "0", type = "num"),
                  sigma2 = list(label = "σ² = Var(X) (the variance, not σ)", default = "1", type = "pos")),
    check = function(P) NULL,
    range = function(P) P$mu + c(-4, 4) * sqrt(P$sigma2),
    d = function(x, P) dnorm(x, P$mu, sqrt(P$sigma2)), p = function(x, P) pnorm(x, P$mu, sqrt(P$sigma2)),
    q = function(u, P) qnorm(u, P$mu, sqrt(P$sigma2)),
    mean = function(P) P$mu, var = function(P) P$sigma2,
    pdf_tex = "f_X(x) = \\frac{1}{\\sigma\\sqrt{2\\pi}} e^{-\\frac{(x-\\mu)^2}{2\\sigma^2}}",
    cdf_step = function(x, P) {
      s <- sqrt(P$sigma2); z <- (x - P$mu) / s
      # Spredningen σ = √σ² skrives ud, så det er tydeligt, at der divideres med σ og ikke σ²
      tpl("\\sigma = \\sqrt{`s2`} = `s`, \\quad F_X(`x`) = \\Phi\\left(\\frac{x-\\mu}{\\sigma}\\right) = \\Phi\\left(\\frac{`x` - `m`}{`s`}\\right) = \\Phi(`z`) = `v`",
          s2 = P$sigma2, x = x, m = fmtp(P$mu), s = s, z = round(z, 4), v = pnorm(z))
    },
    q_step = function(u, P) {
      s <- sqrt(P$sigma2); z <- qnorm(u)
      tpl("\\Phi(z) = `u` \\Rightarrow z = \\Phi^{-1}(`u`) = `z`, \\quad x = \\mu + \\sigma z = `m` + `s` \\cdot `zp` = `v`",
          u = u, z = round(z, 4), zp = fmtp(round(z, 4)), m = P$mu, s = s, v = P$mu + s * z)
    },
    mean_tex = function(P) tpl("E[X] = \\mu = `m`", m = P$mu),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\sigma^2 = `v`", v = P$sigma2),
    mean_r = c(code = "mu", form = "mu"), var_r = c(code = "sigma2", form = "sigma^2"),
    r_p = function(x, P) sprintf("pnorm(%s, mean = %s, sd = sqrt(%s))", rnum(x), rnum(P$mu), rnum(P$sigma2)),
    r_q = function(u, P) sprintf("qnorm(%s, mean = %s, sd = sqrt(%s))", rnum(u), rnum(P$mu), rnum(P$sigma2)),
    r_note = "R's pnorm() takes the standard deviation sd = σ, not the variance σ². Hence sd = sqrt(σ²) in the code."
  ),
  gamma = list(
    label = "Gamma(α, λ)",
    about = "The waiting time until the α-th event at rate λ, i.e. the sum of α independent Exponential(λ). With α = 1 it is Exponential(λ).",
    params = list(alpha = list(label = "α (shape)", default = "3", type = "pos"),
                  lambda = list(label = "λ (rate)", default = "0.5", type = "pos")),
    check = function(P) NULL,
    range = function(P) c(0, qgamma(0.999, P$alpha, P$lambda)),
    d = function(x, P) dgamma(x, P$alpha, P$lambda), p = function(x, P) pgamma(x, P$alpha, P$lambda),
    q = function(u, P) qgamma(u, P$alpha, P$lambda),
    mean = function(P) P$alpha / P$lambda, var = function(P) P$alpha / P$lambda^2,
    pdf_tex = "f_X(x) = \\frac{\\lambda^\\alpha x^{\\alpha-1} e^{-\\lambda x}}{\\Gamma(\\alpha)}, \\quad x > 0",
    cdf_step = function(x, P) {
      v <- pgamma(x, P$alpha, P$lambda)
      if (x <= 0) return(tpl("F_X(`x`) = 0", x = x))
      a <- P$alpha
      if (abs(a - round(a)) < 1e-9 && a <= 8) {
        lx <- P$lambda * x
        terms <- sprintf("\\frac{%s^{%d}}{%d!}", fmt(lx), 0:(round(a) - 1), 0:(round(a) - 1))
        return(tpl("\\text{Integer } \\alpha \\text{ (Erlang)}: \\; F_X(x) = 1 - \\sum_{k=0}^{\\alpha-1} e^{-\\lambda x}\\frac{(\\lambda x)^k}{k!} = 1 - e^{-`lx`}\\left(`t`\\right) = `v`",
                   lx = lx, t = paste(terms, collapse = " + "), v = v))
      }
      tpl("F_X(`x`) = \\int_0^{`x`} f_X(t)\\,dt = `v` \\quad \\text{(numerical, pgamma)}", x = x, v = v)
    },
    q_step = function(u, P) tpl("F_X(x) = `u` \\Rightarrow x = `v` \\quad \\text{(numerical, qgamma)}", u = u,
                                v = qgamma(u, P$alpha, P$lambda)),
    mean_tex = function(P) tpl("E[X] = \\frac{\\alpha}{\\lambda} = \\frac{`a`}{`l`} = `m`", a = P$alpha, l = P$lambda,
                               m = P$alpha / P$lambda),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{\\alpha}{\\lambda^2} = \\frac{`a`}{`l`^2} = `v`",
                              a = P$alpha, l = P$lambda, v = P$alpha / P$lambda^2),
    mean_r = c(code = "alpha / lambda", form = "alpha/lambda"), var_r = c(code = "alpha / lambda^2", form = "alpha/lambda^2"),
    r_p = function(x, P) sprintf("pgamma(%s, shape = %s, rate = %s)", rnum(x), rnum(P$alpha), rnum(P$lambda)),
    r_q = function(u, P) sprintf("qgamma(%s, shape = %s, rate = %s)", rnum(u), rnum(P$alpha), rnum(P$lambda))
  )
)

CONT_QUERIES <- c(
  "P(X ≤ x)" = "le", "P(X > x)" = "gt", "Interval, e.g. P(a < X < b)" = "between",
  "Quantile: find x with P(X ≤ x) = q" = "quantile",
  "Conditional: P(X > s + t | X > s)" = "cond"
)

# Kort begrundelse for hver model, til "argumentér for, hvilken fordeling du vælger"
CONT_MODEL_WHY <- list(
  uniform = "Model: \\(X\\) is equally likely everywhere in the interval \\([a, b]\\) and cannot lie outside it. Hence Uniform.",
  exponential = "Model: \\(X\\) is a waiting time until the first event, when events occur independently at a constant rate \\(\\lambda\\). The waiting time is memoryless. Hence Exponential.",
  normal = "Model: \\(X\\) is symmetric and bell-shaped about \\(\\mu\\), e.g. a measurement error or a sum of many independent contributions (CLT). Hence Normal.",
  gamma = "Model: \\(X\\) is the waiting time until the \\(\\alpha\\)-th event at rate \\(\\lambda\\), i.e. the sum of \\(\\alpha\\) independent \\(\\text{Exponential}(\\lambda)\\). Hence Gamma."
)

# Tætheden for en standardfordeling som udtryk i x med støtte, fx til Transformation
# En parameter må være et navn (tekst), fx "lambda". Så står den som symbol i f(x),
# og consts giver dens testværdi, hvor der skal bruges et tal (grænserne for Uniform).
cont_density_expr <- function(dist, P, consts = list()) {
  pv <- function(v) if (is.character(v)) v else rnum(v)
  nv <- function(v) if (is.character(v)) consts[[v]] else v
  switch(dist,
    uniform = list(f = if (is.character(P$a) || is.character(P$b)) sprintf("1/(%s - %s)", pv(P$b), pv(P$a)) else sprintf("1/(%s)", rnum(P$b - P$a)),
                   lo = nv(P$a), hi = nv(P$b)),
    exponential = list(f = sprintf("%s*exp(-%s*x)", pv(P$lambda), pv(P$lambda)), lo = 0, hi = Inf),
    normal = list(f = sprintf("exp(-(x - %s)^2/(2*%s))/sqrt(2*pi*%s)", pv(P$mu), pv(P$sigma2), pv(P$sigma2)),
                  lo = -Inf, hi = Inf),
    gamma = list(f = sprintf("%s^%s*x^(%s - 1)*exp(-%s*x)/gamma(%s)", pv(P$lambda), pv(P$alpha), pv(P$alpha),
                             pv(P$lambda), pv(P$alpha)),
                 lo = 0, hi = Inf),
    stop("Unknown distribution.", call. = FALSE))
}

solve_cont <- function(dist, P, query, x = NA, a = NA, b = NA, q = NA, s = NA, t = NA,
                       a_strict = TRUE, b_strict = TRUE) {
  D <- CONT_DISTS[[dist]]
  D$check(P)
  PS <- std_sym(D)   # parametrene som navne i R-koden (lambda, mu, sigma2), se std_code()
  # Exponential: E[X] = 1/λ og λ = 1/E[X] med tal i modeltrinnet. Ved spørgsmål, der bruger F,
  # står CDF'en i trin 2 i stedet for PDF'en
  is_exp <- dist == "exponential"
  use_cdf <- is_exp && query %in% c("le", "gt", "between", "cond")
  lam_tex <- if (is_exp) {
    lam_num <- is.numeric(P$lambda)
    paste0(", \\quad E[X] = \\frac{1}{\\lambda}", if (lam_num) paste0(" = ", val_tex(1 / P$lambda)),
           ", \\quad \\lambda = \\frac{1}{E[X]}", if (lam_num) paste0(" = ", val_tex(P$lambda)))
  }
  steps <- list(
    step(paste(CONT_MODEL_WHY[[dist]], book_ref(dist)), paste0(sprintf("X \\sim %s", dist_name_tex(dist, P)), lam_tex)),
    if (use_cdf) step(paste("Cumulative distribution function (CDF)", book_ref("cdf")) |> paste0(":"), D$cdf_tex)
    else step(paste("Probability density function (PDF)", book_ref("pdf")) |> paste0(":"), D$pdf_tex))
  notes <- if (!is.null(D$r_note)) list(D$r_note) else NULL
  shade <- NULL

  res <- switch(query,
    le = {
      v <- D$p(x, P)
      steps <- c(steps, list(step("For a continuous variable \\(P(X = x) = 0\\), so \\(P(X \\le x) = P(X < x) = F(x)\\):", D$cdf_step(x, P))))
      shade <- c(-Inf, x)
      list(lab = tpl("P(X \\le `x`)", x = x), v = v, code = D$r_p(x, PS), mark = list(list(x = x, y0 = 0, y1 = v)),
           cap = sprintf("Thick black line: from 0 up to \\(F(%s)\\). The height of the curve at %s equals the shaded area on the left.",
                         fmt_txt(x), fmt_txt(x)))
    },
    gt = {
      v <- 1 - D$p(x, P)
      steps <- c(steps, list(step("Complement:", tpl("P(X > `x`) = 1 - F_X(`x`)", x = x)),
                             step(NULL, D$cdf_step(x, P)),
                             step(NULL, tpl("P(X > `x`) = 1 - `f` = `v`", x = x, f = D$p(x, P), v = v))))
      shade <- c(x, Inf)
      list(lab = tpl("P(X > `x`)", x = x), v = v,
           code = c(sprintf("1 - %s", D$r_p(x, PS)), sprintf("# or: %s", sub("\\)$", ", lower.tail = FALSE)", D$r_p(x, PS)))),
           mark = list(list(x = x, y0 = 1 - v, y1 = 1)),
           cap = sprintf("Thick black line: from \\(F(%s)\\) up to 1. The length is \\(1 - F(%s) = P(X > %s)\\), the shaded area on the right.",
                         fmt_txt(x), fmt_txt(x), fmt_txt(x)))
    },
    between = {
      if (a > b) stop("a must be less than b.", call. = FALSE)
      v <- D$p(b, P) - D$p(a, P)
      ev <- tpl("`a` `ra` X `rb` `b`", a = a, b = b, ra = if (a_strict) "<" else "\\le",
                rb = if (b_strict) "<" else "\\le")
      steps <- c(steps, list(step("Difference of CDFs. For a continuous variable \\(P(X = a) = 0\\), so it does not matter whether the limits are \\(<\\) or \\(\\le\\):",
                                  tpl("P(`ev`) = F_X(`b`) - F_X(`a`)", ev = ev, a = a, b = b)),
                             step(NULL, D$cdf_step(b, P)), step(NULL, D$cdf_step(a, P)),
                             step(NULL,
                                  tpl("P(`ev`) = `fb` - `fa` = `v`", ev = ev, fb = D$p(b, P), fa = D$p(a, P), v = v))))
      shade <- c(a, b)
      list(lab = sprintf("P(%s)", ev), v = v,
           code = sprintf("%s - %s", D$r_p(b, PS), D$r_p(a, PS)),
           mark = list(list(x = a, y0 = 0, y1 = D$p(a, P), col = COL_FILL),
                       list(x = b, y0 = D$p(a, P), y1 = D$p(b, P))),
           cap = sprintf("Light line: \\(F(%s)\\). Thick black line: from \\(F(%s)\\) up to \\(F(%s)\\). The length is \\(F(%s) - F(%s)\\), the shaded area between a and b.",
                         fmt_txt(a), fmt_txt(a), fmt_txt(b), fmt_txt(b), fmt_txt(a)))
    },
    quantile = {
      if (q <= 0 || q >= 1) stop("q must lie strictly between 0 and 1.", call. = FALSE)
      v <- D$q(q, P)
      steps <- c(steps, list(step("Solve \\(F_X(x) = q\\) for \\(x\\) (the inverse CDF, in R: the q function):", D$q_step(q, P))))
      shade <- c(-Inf, v)
      # Aflæs baglæns: vandret ud fra q til kurven, derefter lodret ned til x
      list(lab = tpl("x_{`q`}", q = q), v = v, code = D$r_q(q, PS), exact = FALSE,
           mark = list(list(x = v, y0 = 0, y1 = q)),
           cap = sprintf("Read backwards: go horizontally from the height %s (dashed) to the curve and then vertically down (thick black line). Where the line hits the x axis is the quantile. In the plot on the left the area up to the quantile is exactly %s.",
                         fmt_txt(q), fmt_txt(q)))
    },
    cond = {
      if (s < 0 || t < 0) stop("s and t must be non-negative.", call. = FALSE)
      num <- 1 - D$p(s + t, P); den <- 1 - D$p(s, P)
      if (den <= 0) stop("P(X > s) = 0, so the condition is impossible.", call. = FALSE)
      v <- num / den
      if (is_exp) {
        # Tæller og nævner fra CDF'en før brøken, og A, B og A ∩ B = A i brøktrinnet
        tail_step <- function(z) tpl("P(X > `z`) = e^{-\\lambda \\cdot `z`} = e^{-`e`} = `v`", z = z, e = P$lambda * z,
                                     v = exp(-P$lambda * z))
        steps <- c(steps, list(
          step("The tail probabilities from the CDF (numerator and denominator):", "P(X > x) = 1 - F_X(x) = e^{-\\lambda x}"),
          step(NULL, tail_step(s + t)), step(NULL, tail_step(s)),
          step(tpl("Definition of conditional probability with \\(A = \\{X > `st`\\}\\) and \\(B = \\{X > `s`\\}\\). \\(A \\cap B = A\\), because \\(A\\) lies inside \\(B\\) (if \\(X > `st`\\), then \\(X > `s`\\)):",
                   st = s + t, s = s),
               tpl("P(X > `st` \\mid X > `s`) = \\frac{P(A \\cap B)}{P(B)} = \\frac{P(A)}{P(B)} = \\frac{P(X > `st`)}{P(X > `s`)} = \\frac{`n`}{`d`} = `v`",
                   st = s + t, s = s, n = num, d = den, v = v))))
      } else {
        steps <- c(steps, list(
          step("Definition of conditional probability. The event \\(\\{X > s + t\\}\\) lies inside \\(\\{X > s\\}\\), so the intersection is \\(\\{X > s + t\\}\\):",
               tpl("P(X > `st` \\mid X > `s`) = \\frac{P(X > `st`)}{P(X > `s`)} = \\frac{`n`}{`d`} = `v`",
                   st = s + t, s = s, n = num, d = den, v = v))
        ))
      }
      if (is_exp) {
        steps <- c(steps, list(step("Memoryless property: for the exponential distribution the answer is always \\(P(X > t)\\).",
                                    tpl("P(X > `t`) = e^{-`l` \\cdot `t`} = `v`", t = t, l = P$lambda,
                                        v = exp(-P$lambda * t)))))
      }
      shade <- c(s + t, Inf)
      list(lab = tpl("P(X > `st` \\mid X > `s`)", st = s + t, s = s), v = v,
           code = sprintf("(1 - %s) / (1 - %s)", D$r_p(s + t, PS), D$r_p(s, PS)),
           # nævneren P(X > s) lyst, tælleren P(X > s + t) rødt
           mark = list(list(x = s, y0 = 1 - den, y1 = 1, col = COL_FILL),
                       list(x = s + t, y0 = 1 - num, y1 = 1)),
           cap = sprintf("Light line: \\(P(X > %s) = 1 - F(%s)\\), the denominator. Thick black line: \\(P(X > %s) = 1 - F(%s)\\), the numerator. The answer is the ratio of the two lengths.",
                         fmt_txt(s), fmt_txt(s), fmt_txt(s + t), fmt_txt(s + t)))
    }
  )

  m <- D$mean(P); vv <- D$var(P)
  steps <- c(steps, list(step(paste("Expected value", book_ref("kont_forv")) |> paste0(":"), D$mean_tex(P),
                              heading = "Expected value and variance"),
                         step("Variance and standard deviation, only if the problem asks for it:",
                              paste0(D$var_tex(P), tpl(", \\quad \\sigma = `s`", s = sqrt(vv))))))

  # Tætheden i punktet x (som bogens lommeregner viser)
  f_ans <- NULL
  if (query %in% c("le", "gt") && is.finite(x)) {
    fx <- D$d(x, P)
    steps <- c(steps, list(step("The PDF at the point. It is not a probability (it can be larger than 1), but the height of the curve:",
                                tpl("f_X(`x`) = `v`", x = x, v = fx))))
    f_ans <- answer(tpl("f_X(`x`)", x = x), fx, exact = FALSE)
  }

  rg <- D$range(P)
  if (!is.null(shade)) rg <- range(c(rg, shade[is.finite(shade)]))
  pad <- if (dist == "uniform") 0.15 * diff(rg) else 0
  xs <- seq(rg[1] - pad, rg[2] + pad, length.out = 400)

  new_result(
    answers = c(list(answer(res$lab, res$v, exact = is.null(res$exact)), answer(std_form_label(D$mean_tex(P)), m),
                     answer(std_form_label(D$var_tex(P)), vv), answer("\\sigma_X", sqrt(vv), exact = FALSE)),
                if (!is.null(f_ans)) list(f_ans)),
    steps = steps, notes = notes,
    plot_caption = c(
      "<b>Left: the probability density function (PDF)</b> \\(f(x)\\). The height is not a probability, the area under the curve is. The shaded area is the answer.",
      "<b>Right: the cumulative distribution function (CDF)</b> \\(F(x) = P(X \\le x)\\). The height of the curve at x is the whole area to the left of x in the plot on the left. It increases from 0 to 1 without jumps, because \\(P(X = x) = 0\\).",
      res$cap),
    code = std_code(D, P, res$code, res$lab),
    plot = function() {
      par(mfrow = c(1, 2))
      y <- D$d(xs, P)
      plot(xs, y, type = "l", lwd = 2, col = COL_INK, xlab = "x", ylab = "f(x)", bty = "l", las = 1,
           ylim = c(0, max(y[is.finite(y)]) * 1.08))
      if (!is.null(shade)) {
        lo <- max(shade[1], min(xs)); hi <- min(shade[2], max(xs))
        if (hi > lo) {
          xx <- seq(lo, hi, length.out = 200)
          polygon(c(lo, xx, hi), c(0, D$d(xx, P), 0), col = COL_FILL, border = NA)
          lines(xs, y, lwd = 2, col = COL_INK)
        }
      }
      abline(h = 0, col = COL_GRID)

      plot(xs, D$p(xs, P), type = "n", ylim = c(0, 1), xlab = "x", ylab = "F(x) = P(X ≤ x)", bty = "l", las = 1)
      abline(h = c(0, 1), col = COL_GRID)
      lines(xs, D$p(xs, P), lwd = 2, col = COL_INK)
      draw_cdf_marks(res$mark)
    }
  )
}
