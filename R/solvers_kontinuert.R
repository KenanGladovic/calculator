# Kapitel 4: Kontinuerte standardfordelinger -------------------------------------
#
# Bogen skriver N(μ, σ²) med VARIANSEN som parameter, mens R's pnorm() tager
# SPREDNINGEN sd = σ. Exponential(λ) og Gamma(α, λ) bruger rate λ ligesom R.

CONT_DISTS <- list(
  uniform = list(
    label = "Uniform(a, b)",
    params = list(a = list(label = "a (nedre grænse)", default = "0", type = "num"),
                  b = list(label = "b (øvre grænse)", default = "10", type = "num")),
    check = function(P) if (P$a >= P$b) stop("a skal være mindre end b.", call. = FALSE),
    range = function(P) c(P$a, P$b),
    d = function(x, P) dunif(x, P$a, P$b), p = function(x, P) punif(x, P$a, P$b),
    q = function(u, P) qunif(u, P$a, P$b),
    mean = function(P) (P$a + P$b) / 2, var = function(P) (P$b - P$a)^2 / 12,
    pdf_tex = "f_X(x) = \\frac{1}{b-a}, \\quad a < x < b",
    cdf_step = function(x, P) {
      if (x <= P$a) return(tpl("F_X(`x`) = 0 \\quad (x \\le a)", x = x))
      if (x >= P$b) return(tpl("F_X(`x`) = 1 \\quad (x \\ge b)", x = x))
      tpl("F_X(`x`) = \\frac{x-a}{b-a} = \\frac{`x` - `a`}{`b` - `a`} = `v`", x = x, a = fmtp(P$a), b = P$b, v = punif(x, P$a, P$b))
    },
    q_step = function(u, P) tpl("\\frac{x-a}{b-a} = `u` \\;\\Rightarrow\\; x = a + `u`(b-a) = `a` + `u` \\cdot `d` = `v`",
                                u = u, a = P$a, d = P$b - P$a, v = qunif(u, P$a, P$b)),
    mean_tex = function(P) tpl("E[X] = \\frac{a+b}{2} = \\frac{`a` + `b`}{2} = `m`", a = P$a, b = fmtp(P$b), m = (P$a + P$b) / 2),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{(b-a)^2}{12} = \\frac{`d`^2}{12} = `v`", d = P$b - P$a, v = (P$b - P$a)^2 / 12),
    r_p = function(x, P) sprintf("punif(%s, min = %s, max = %s)", rnum(x), rnum(P$a), rnum(P$b)),
    r_q = function(u, P) sprintf("qunif(%s, min = %s, max = %s)", rnum(u), rnum(P$a), rnum(P$b))
  ),
  exponential = list(
    label = "Exponential(λ)",
    params = list(lambda = list(label = "λ (rate; E[X] = 1/λ)", default = "0.5", type = "pos")),
    check = function(P) NULL,
    range = function(P) c(0, qexp(0.999, P$lambda)),
    d = function(x, P) dexp(x, P$lambda), p = function(x, P) pexp(x, P$lambda),
    q = function(u, P) qexp(u, P$lambda),
    mean = function(P) 1 / P$lambda, var = function(P) 1 / P$lambda^2,
    pdf_tex = "f_X(x) = \\lambda e^{-\\lambda x}, \\quad x > 0",
    cdf_step = function(x, P) {
      if (x <= 0) return(tpl("F_X(`x`) = 0", x = x))
      tpl("F_X(`x`) = 1 - e^{-\\lambda x} = 1 - e^{-`l` \\cdot `x`} = `v`", x = x, l = P$lambda, v = pexp(x, P$lambda))
    },
    q_step = function(u, P) tpl("1 - e^{-\\lambda x} = `u` \\;\\Rightarrow\\; x = -\\frac{\\ln(1 - `u`)}{\\lambda} = -\\frac{\\ln(`w`)}{`l`} = `v`",
                                u = u, w = 1 - u, l = P$lambda, v = qexp(u, P$lambda)),
    mean_tex = function(P) tpl("E[X] = \\frac{1}{\\lambda} = \\frac{1}{`l`} = `m`", l = P$lambda, m = 1 / P$lambda),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{1}{\\lambda^2} = \\frac{1}{`l`^2} = `v`", l = P$lambda, v = 1 / P$lambda^2),
    r_p = function(x, P) sprintf("pexp(%s, rate = %s)", rnum(x), rnum(P$lambda)),
    r_q = function(u, P) sprintf("qexp(%s, rate = %s)", rnum(u), rnum(P$lambda))
  ),
  normal = list(
    label = "Normal N(μ, σ²)",
    params = list(mu = list(label = "μ (middelværdi)", default = "0", type = "num"),
                  sigma2 = list(label = "σ² (VARIANS – ikke spredning)", default = "1", type = "pos")),
    check = function(P) NULL,
    range = function(P) P$mu + c(-4, 4) * sqrt(P$sigma2),
    d = function(x, P) dnorm(x, P$mu, sqrt(P$sigma2)), p = function(x, P) pnorm(x, P$mu, sqrt(P$sigma2)),
    q = function(u, P) qnorm(u, P$mu, sqrt(P$sigma2)),
    mean = function(P) P$mu, var = function(P) P$sigma2,
    pdf_tex = "f_X(x) = \\frac{1}{\\sigma\\sqrt{2\\pi}} e^{-\\frac{(x-\\mu)^2}{2\\sigma^2}}",
    cdf_step = function(x, P) {
      s <- sqrt(P$sigma2); z <- (x - P$mu) / s
      tpl("F_X(`x`) = \\Phi\\left(\\frac{x-\\mu}{\\sigma}\\right) = \\Phi\\left(\\frac{`x` - `m`}{`s`}\\right) = \\Phi(`z`) = `v`",
          x = x, m = fmtp(P$mu), s = s, z = round(z, 4), v = pnorm(z))
    },
    q_step = function(u, P) {
      s <- sqrt(P$sigma2); z <- qnorm(u)
      tpl("\\Phi(z) = `u` \\Rightarrow z = \\Phi^{-1}(`u`) = `z`, \\quad x = \\mu + \\sigma z = `m` + `s` \\cdot `zp` = `v`",
          u = u, z = round(z, 4), zp = fmtp(round(z, 4)), m = P$mu, s = s, v = P$mu + s * z)
    },
    mean_tex = function(P) tpl("E[X] = \\mu = `m`", m = P$mu),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\sigma^2 = `v`", v = P$sigma2),
    r_p = function(x, P) sprintf("pnorm(%s, mean = %s, sd = sqrt(%s))", rnum(x), rnum(P$mu), rnum(P$sigma2)),
    r_q = function(u, P) sprintf("qnorm(%s, mean = %s, sd = sqrt(%s))", rnum(u), rnum(P$mu), rnum(P$sigma2)),
    r_note = "R's pnorm() tager spredningen sd = σ, ikke variansen σ². Derfor sd = sqrt(σ²) i koden."
  ),
  gamma = list(
    label = "Gamma(α, λ)",
    params = list(alpha = list(label = "α (form)", default = "3", type = "pos"),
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
        return(tpl("\\text{Heltallig } \\alpha \\text{ (Erlang)}: \\; F_X(x) = 1 - \\sum_{k=0}^{\\alpha-1} e^{-\\lambda x}\\frac{(\\lambda x)^k}{k!} = 1 - e^{-`lx`}\\left(`t`\\right) = `v`",
                   lx = lx, t = paste(terms, collapse = " + "), v = v))
      }
      tpl("F_X(`x`) = \\int_0^{`x`} f_X(t)\\,dt = `v` \\quad \\text{(numerisk, pgamma)}", x = x, v = v)
    },
    q_step = function(u, P) tpl("F_X(x) = `u` \\Rightarrow x = `v` \\quad \\text{(numerisk, qgamma)}", u = u, v = qgamma(u, P$alpha, P$lambda)),
    mean_tex = function(P) tpl("E[X] = \\frac{\\alpha}{\\lambda} = \\frac{`a`}{`l`} = `m`", a = P$alpha, l = P$lambda, m = P$alpha / P$lambda),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{\\alpha}{\\lambda^2} = \\frac{`a`}{`l`^2} = `v`", a = P$alpha, l = P$lambda, v = P$alpha / P$lambda^2),
    r_p = function(x, P) sprintf("pgamma(%s, shape = %s, rate = %s)", rnum(x), rnum(P$alpha), rnum(P$lambda)),
    r_q = function(u, P) sprintf("qgamma(%s, shape = %s, rate = %s)", rnum(u), rnum(P$alpha), rnum(P$lambda))
  )
)

CONT_QUERIES <- c(
  "P(X ≤ x)" = "le", "P(X > x)" = "gt", "P(a < X < b)" = "between",
  "Fraktil: find x med P(X ≤ x) = q" = "quantile",
  "Betinget: P(X > s + t | X > s)" = "cond"
)

solve_cont <- function(dist, P, query, x = NA, a = NA, b = NA, q = NA, s = NA, t = NA) {
  D <- CONT_DISTS[[dist]]
  D$check(P)
  steps <- list(step("Tæthedsfunktion (PDF):", D$pdf_tex))
  notes <- if (!is.null(D$r_note)) list(D$r_note) else NULL
  shade <- NULL

  res <- switch(query,
    le = {
      v <- D$p(x, P)
      steps <- c(steps, list(step("For en kontinuert variabel er P(X = x) = 0, så P(X ≤ x) = P(X < x) = F(x):", D$cdf_step(x, P))))
      shade <- c(-Inf, x)
      list(lab = tpl("P(X \\le `x`)", x = x), v = v, code = D$r_p(x, P))
    },
    gt = {
      v <- 1 - D$p(x, P)
      steps <- c(steps, list(step("Komplement:", tpl("P(X > `x`) = 1 - F_X(`x`)", x = x)),
                             step(NULL, D$cdf_step(x, P)),
                             step(NULL, tpl("P(X > `x`) = 1 - `f` = `v`", x = x, f = D$p(x, P), v = v))))
      shade <- c(x, Inf)
      list(lab = tpl("P(X > `x`)", x = x), v = v,
           code = c(sprintf("1 - %s", D$r_p(x, P)), "# eller med lower.tail = FALSE"))
    },
    between = {
      if (a > b) stop("a skal være mindre end b.", call. = FALSE)
      v <- D$p(b, P) - D$p(a, P)
      steps <- c(steps, list(step("Forskel af fordelingsfunktioner (grænserne er ligegyldige, da P(X = a) = 0):",
                                  tpl("P(`a` < X < `b`) = F_X(`b`) - F_X(`a`)", a = a, b = b)),
                             step(NULL, D$cdf_step(b, P)), step(NULL, D$cdf_step(a, P)),
                             step(NULL, tpl("P(`a` < X < `b`) = `fb` - `fa` = `v`", a = a, b = b, fb = D$p(b, P), fa = D$p(a, P), v = v))))
      shade <- c(a, b)
      list(lab = tpl("P(`a` < X < `b`)", a = a, b = b), v = v,
           code = sprintf("%s - %s", D$r_p(b, P), D$r_p(a, P)))
    },
    quantile = {
      if (q <= 0 || q >= 1) stop("q skal ligge strengt mellem 0 og 1.", call. = FALSE)
      v <- D$q(q, P)
      steps <- c(steps, list(step("Løs F_X(x) = q for x (den inverse fordelingsfunktion, i R: q-funktionen):", D$q_step(q, P))))
      shade <- c(-Inf, v)
      list(lab = tpl("x_{`q`}", q = q), v = v, code = D$r_q(q, P), exact = FALSE)
    },
    cond = {
      if (s < 0 || t < 0) stop("s og t skal være ikke-negative.", call. = FALSE)
      num <- 1 - D$p(s + t, P); den <- 1 - D$p(s, P)
      if (den <= 0) stop("P(X > s) = 0, så betingelsen er umulig.", call. = FALSE)
      v <- num / den
      steps <- c(steps, list(
        step("Definition af betinget sandsynlighed. Hændelsen {X > s + t} ligger inde i {X > s}, så fællesmængden er {X > s + t}:",
             tpl("P(X > `st` \\mid X > `s`) = \\frac{P(X > `st`)}{P(X > `s`)} = \\frac{`n`}{`d`} = `v`",
                 st = s + t, s = s, n = num, d = den, v = v))
      ))
      if (dist == "exponential") {
        steps <- c(steps, list(step("Hukommelsesløshed: for eksponentialfordelingen er svaret altid P(X > t).",
                                    tpl("P(X > `t`) = e^{-`l` \\cdot `t`} = `v`", t = t, l = P$lambda, v = exp(-P$lambda * t)))))
      }
      shade <- c(s + t, Inf)
      list(lab = tpl("P(X > `st` \\mid X > `s`)", st = s + t, s = s), v = v,
           code = sprintf("(1 - %s) / (1 - %s)", D$r_p(s + t, P), D$r_p(s, P)))
    }
  )

  m <- D$mean(P); vv <- D$var(P)
  steps <- c(steps, list(step("Middelværdi:", D$mean_tex(P)),
                         step("Varians og spredning:", paste0(D$var_tex(P), tpl(", \\quad \\sigma = `s`", s = sqrt(vv))))))

  rg <- D$range(P)
  if (!is.null(shade)) rg <- range(c(rg, shade[is.finite(shade)]))
  pad <- if (dist == "uniform") 0.15 * diff(rg) else 0
  xs <- seq(rg[1] - pad, rg[2] + pad, length.out = 400)

  new_result(
    answers = list(answer(res$lab, res$v, exact = is.null(res$exact)), answer("E[X]", m),
                   answer("\\operatorname{Var}(X)", vv), answer("\\sigma_X", sqrt(vv), exact = FALSE)),
    steps = steps, notes = notes,
    code = c(res$code, sprintf("# E[X] = %s, Var(X) = %s", rnum(signif(m, 8)), rnum(signif(vv, 8)))),
    plot = function() {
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
    }
  )
}
