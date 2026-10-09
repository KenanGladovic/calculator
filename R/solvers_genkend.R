# Genkend en tæthed som en standardfordeling eller en pæn lukket form -----------------
#
# Ren numerik, ingen AI og ingen symbolsk algebra:
#   1. Støtten afgør kandidaterne: [a, b] -> uniform eller polynomium,
#      [0, ∞) -> eksponential eller gamma, (-∞, ∞) -> normal.
#   2. Parametrene findes ud fra E[X] og Var(X), fx λ = 1/E[X] for eksponential.
#   3. Tætheden sammenlignes med kandidatens tæthed (dexp, dnorm, ...) i 25 punkter.
#      Er afvigelsen under 1e-6 (relativt), er fordelingen genkendt.
# Kendes fordelingen, er CDF'en og intervalsandsynligheder kendte formler.
# Polynomier integreres eksakt ved at integrere koefficienterne.
#
# fit_closed_form() finder formler som C·y^k, C·(y − s)^k, C·e^{−λy} og C·y^k·e^{−λy}
# ved at tilpasse log f(y) lineært og tjekke resultatet i mange punkter. Det bruges til
# at skrive f_Y(y) pænt efter en transformation.
#
# Alle funktioner tager variabelnavnet v ("x" eller "y").

# Tal som brøk hvis muligt, ellers decimaltal
ntex <- function(v) {
  fr <- frac_tex(v)
  if (is.null(fr)) fmt(v) else fr
}

# k·v som TeX: "x", "4x", "\frac{1}{3}x"
lin_x <- function(k, v = "x") if (isTRUE(all.equal(k, 1))) v else paste0(ntex(k), v)

# Konstant som TeX: brøk, eller brøk delt med √(2π) eller √π, ellers decimaltal
ctex <- function(C) {
  if (!is.null(frac_tex(C)) || abs(C - round(C)) < 1e-12) return(ntex(C))
  for (r in list(list(v = sqrt(2 * pi), tex = "\\sqrt{2\\pi}"), list(v = sqrt(pi), tex = "\\sqrt{\\pi}"))) {
    k <- snap(C * r$v, 1e-9)
    if (abs(k - C * r$v) < 1e-9 && (abs(k - round(k)) < 1e-12 || !is.null(frac_tex(k)))) {
      return(sprintf("\\frac{%s}{%s}", ntex(k), r$tex))
    }
  }
  fmt(C)
}

# v - m som TeX: "x", "x - 2", "x + 1"
x_minus <- function(m, v = "x") {
  if (m == 0) v else if (m < 0) sprintf("%s + %s", v, fmt(-m)) else sprintf("%s - %s", v, fmt(m))
}

cases_tex <- function(rows) {
  sprintf("\\begin{cases} %s \\end{cases}",
          paste(vapply(rows, function(r) paste(r[1], "&", r[2]), ""), collapse = " \\\\ "))
}

# Støtten som betingelser til en cases-formel: "0 ellers" eller "0" og "1" udenfor
support_rows <- function(body, lo, hi, v = "x", outside_low = "0", outside_high = NULL) {
  cond <- if (is.finite(lo) && is.finite(hi)) sprintf("%s < %s < %s", fmt(lo), v, fmt(hi))
          else if (is.finite(lo)) sprintf("%s > %s", v, fmt(lo))
          else if (is.finite(hi)) sprintf("%s < %s", v, fmt(hi)) else sprintf("%s \\in \\mathbb{R}", v)
  rows <- list(c(body, cond))
  if (is.null(outside_high)) {
    if (is.finite(lo) || is.finite(hi)) rows <- c(rows, list(c(outside_low, "\\text{ellers}")))
  } else {
    if (is.finite(lo)) rows <- c(list(c(outside_low, sprintf("%s \\le %s", v, fmt(lo)))), rows)
    if (is.finite(hi)) rows <- c(rows, list(c(outside_high, sprintf("%s \\ge %s", v, fmt(hi)))))
  }
  if (length(rows) == 1) body else cases_tex(rows)
}

# Tæthed skrevet med "0 ellers" og CDF med 0 under og 1 over støtten
pdf_cases <- function(body, lo, hi, v = "x") support_rows(body, lo, hi, v)
cdf_cases <- function(body, lo, hi, v = "x") support_rows(body, lo, hi, v, "0", "1")

# Polynomium som TeX. p[k + 1] er koefficienten til v^k
poly_tex <- function(p, v = "x") {
  out <- ""
  for (k in rev(seq_along(p) - 1)) {
    cf <- p[k + 1]
    if (abs(cf) < 1e-12) next
    mag <- if (k > 0 && isTRUE(all.equal(abs(cf), 1))) "" else ntex(abs(cf))
    xp <- if (k == 0) "" else if (k == 1) v else sprintf("%s^{%d}", v, k)
    term <- paste0(mag, xp)
    out <- if (!nzchar(out)) paste0(if (cf < 0) "-" else "", term) else paste(out, if (cf < 0) "-" else "+", term)
  }
  if (nzchar(out)) out else "0"
}

# a + b·term som TeX, fx "1 - y^{-3/2}" eller "3y^{2}"
affine_tex <- function(a, b, term) {
  bt <- if (isTRUE(all.equal(abs(b), 1))) term else paste0(ntex(abs(b)), term)
  if (abs(a) < 1e-12) return(paste0(if (b < 0) "-" else "", bt))
  if (a < 0 && b > 0) return(paste(bt, "-", ntex(-a)))      # 2Φ(y) - 1 i stedet for -1 + 2Φ(y)
  paste(ntex(a), if (b < 0) "-" else "+", bt)
}

# v^k som TeX med brøk i eksponenten
pow_tex <- function(base, k) {
  if (isTRUE(all.equal(k, 1))) return(base)
  b <- if (grepl("[ +-]", base)) sprintf("(%s)", base) else base
  sprintf("%s^{%s}", b, ntex(k))
}

# Snap et tal til en pæn brøk, hvis det næsten er én
snap <- function(v, tol = 1e-7) {
  if (!is.finite(v)) return(v)
  if (abs(v) < tol) return(0)
  if (abs(v - round(v)) < tol * max(1, abs(v))) return(round(v))
  fr <- as_fraction(v, max_den = 1000, tol = tol)
  if (!is.null(fr)) fr[1] / fr[2] else v
}

dens_match <- function(f, g, pts, tol = 1e-6) {
  fv <- f(pts); gv <- g(pts)
  ok <- is.finite(fv) & is.finite(gv)
  if (sum(ok) < 10) return(FALSE)
  max(abs(fv[ok] - gv[ok])) <= tol * max(abs(gv[ok]))
}

# Testpunkter inde i støtten (undgår endepunkterne)
support_points <- function(lo, hi, EX = NA, s = NA, n = 25) {
  if (is.finite(lo) && is.finite(hi)) return(seq(lo, hi, length.out = n + 2)[2:(n + 1)])
  if (is.finite(lo)) {
    top <- if (is.finite(EX) && is.finite(s) && s > 0) EX + 6 * s else lo + 10
    return(seq(lo, max(top, lo + 1), length.out = n + 2)[2:(n + 1)])
  }
  if (is.finite(hi)) {
    bot <- if (is.finite(EX) && is.finite(s) && s > 0) EX - 6 * s else hi - 10
    return(seq(min(bot, hi - 1), hi, length.out = n + 2)[2:(n + 1)])
  }
  mid <- if (is.finite(EX)) EX else 0; sd <- if (is.finite(s) && s > 0) s else 1
  mid + sd * seq(-3, 3, length.out = n)
}

# Forsøg at skrive f som et polynomium af grad 1-6 på [lo, hi]
fit_poly <- function(f, lo, hi) {
  check <- seq(lo, hi, length.out = 27)[2:26]
  for (d in 1:6) {
    n <- d + 1
    t <- (lo + hi) / 2 + (hi - lo) / 2 * cos((2 * seq_len(n) - 1) * pi / (2 * n))
    cf <- tryCatch(solve(outer(t, 0:d, `^`), f(t)), error = function(e) NULL)
    if (is.null(cf)) next
    pf <- function(x, cf) as.vector(outer(x, seq_along(cf) - 1, `^`) %*% cf)
    if (!dens_match(f, function(x) pf(x, cf), check)) next
    snapped <- vapply(cf, snap, numeric(1))
    if (dens_match(f, function(x) pf(x, snapped), check)) cf <- snapped
    return(cf)
  }
  NULL
}

# Stamfunktion af polynomium med F(lo) = 0. Returnerer koefficienter
poly_cdf_coefs <- function(cf, lo) {
  P <- c(0, cf / seq_along(cf))
  P[1] <- -sum(P[-1] * lo^(seq_along(P[-1])))
  P
}

# Lukket form for en (tætheds)funktion ------------------------------------------------
# Returnerer list(tex, F_tex) eller NULL. F_tex er med F(lo) = 0.
fit_closed_form <- function(f, lo, hi, v = "y") {
  pts <- support_points(lo, hi)
  fv <- f(pts)
  keep <- is.finite(fv) & fv > 0            # punkter uden for det beregnede område droppes
  if (sum(keep) < 12) return(NULL)
  pts <- pts[keep]; fv <- fv[keep]
  lf <- log(fv)

  # Log-lineær tilpasning: log f = a + Σ b_j · basis_j(v)
  loglin <- function(basis) {
    X <- cbind(1, basis(pts))
    cf <- tryCatch(qr.solve(X, lf), error = function(e) NULL)
    if (is.null(cf)) return(NULL)
    cf
  }
  check <- function(g) dens_match(f, g, pts, 1e-7)

  # Konstant (kun endelig støtte)
  if (is.finite(lo) && is.finite(hi) && diff(range(fv)) < 1e-9 * max(fv)) {
    C <- snap(fv[1])
    return(list(tex = ntex(C), F_tex = cdf_cases(affine_tex(-C * lo, C, v), lo, hi, v)))
  }
  # Polynomium (endelig støtte)
  if (is.finite(lo) && is.finite(hi)) {
    cf <- fit_poly(f, lo, hi)
    if (!is.null(cf)) return(list(tex = poly_tex(cf, v), F_tex = cdf_cases(poly_tex(poly_cdf_coefs(cf, lo), v), lo, hi, v)))
  }
  # C·e^{-λv}
  cf <- loglin(function(t) t)
  if (!is.null(cf)) {
    C <- snap(exp(cf[1])); lam <- snap(-cf[2])
    if (lam != 0 && check(function(t) C * exp(-lam * t))) {
      ex <- sprintf("e^{%s%s}", if (lam > 0) "-" else "", lin_x(abs(lam), v))
      Ftex <- if (is.finite(lo)) {
        # F(t) = C/λ (e^{-λ lo} - e^{-λ t})
        A <- snap(C / lam * exp(-lam * lo))
        cdf_cases(affine_tex(A, -C / lam, ex), lo, hi, v)
      }
      return(list(tex = if (isTRUE(all.equal(C, 1))) ex else paste0(ntex(C), ex), F_tex = Ftex))
    }
  }
  # Potens C·(v - s)^k, med s = 0 først, derefter et ukendt skift under/over støtten
  pow_fit <- function(s, sign = 1) {
    u <- sign * (pts - s)
    if (any(u <= 0)) return(NULL)
    X <- cbind(1, log(u))
    cf <- tryCatch(qr.solve(X, lf), error = function(e) NULL)
    if (is.null(cf)) return(NULL)
    list(C = exp(cf[1]), k = cf[2], res = sum((X %*% cf - lf)^2))
  }
  try_power <- function(s, sign) {
    pf <- pow_fit(s, sign)
    if (is.null(pf)) return(NULL)
    C <- snap(pf$C); k <- snap(pf$k); s2 <- snap(s, 1e-6)
    if (!check(function(t) C * (sign * (t - s2))^k)) return(NULL)
    base <- if (sign > 0) x_minus(s2, v) else sprintf("%s - %s", fmt(s2), v)
    tex <- if (isTRUE(all.equal(C, 1))) pow_tex(base, k) else paste(ntex(C), pow_tex(base, k))
    # Stamfunktion: C/(k+1) · u^{k+1}, u = sign·(t - s); F(lo) = 0
    Ftex <- NULL
    if (abs(k + 1) > 1e-9 && is.finite(lo)) {
      A <- sign * C / (k + 1)
      u_lo <- sign * (lo - s2)
      if (u_lo > 0 || k + 1 > 0) {
        const <- snap(-A * u_lo^(k + 1))
        Ftex <- cdf_cases(affine_tex(const, snap(A), pow_tex(base, snap(k + 1))), lo, hi, v)
      }
    }
    list(tex = tex, F_tex = Ftex)
  }
  if (all(pts > 0)) { r <- try_power(0, 1); if (!is.null(r)) return(r) }
  if (all(pts < 0)) { r <- try_power(0, -1); if (!is.null(r)) return(r) }
  if (is.finite(lo)) {
    w <- 50 * (1 + abs(lo))
    o <- optimize(function(s) { pf <- pow_fit(s, 1); if (is.null(pf)) 1e10 else pf$res }, c(lo - w, lo - 1e-9), tol = 1e-12)
    r <- try_power(o$minimum, 1); if (!is.null(r)) return(r)
  }
  if (is.finite(hi)) {
    w <- 50 * (1 + abs(hi))
    o <- optimize(function(s) { pf <- pow_fit(s, -1); if (is.null(pf)) 1e10 else pf$res }, c(hi + 1e-9, hi + w), tol = 1e-12)
    r <- try_power(o$minimum, -1); if (!is.null(r)) return(r)
  }
  # Gauss-form C·e^{-(v - m)²/(2s²)}, fx |X| for X ~ N(0, 1)
  cf <- loglin(function(t) cbind(t, t^2))
  if (!is.null(cf) && cf[3] < 0) {
    s2 <- snap(-1 / (2 * cf[3])); m <- snap(cf[2] * s2)
    C <- exp(cf[1] + m^2 / (2 * s2)); sd <- sqrt(s2)
    if (check(function(t) C * exp(-(t - m)^2 / (2 * s2)))) {
      num <- if (m == 0) sprintf("%s^2", v) else sprintf("(%s)^2", x_minus(m, v))
      ex <- if (s2 == 0.5) sprintf("e^{-%s}", num) else sprintf("e^{-\\frac{%s}{%s}}", num, ntex(2 * s2))
      K <- snap(C * sd * sqrt(2 * pi), 1e-9)
      Phi <- sprintf("\\Phi\\left(%s\\right)", if (s2 == 1) x_minus(m, v) else sprintf("\\frac{%s}{%s}", x_minus(m, v), fmt(sd)))
      const <- if (is.finite(lo)) snap(-K * pnorm((lo - m) / sd), 1e-9) else 0
      return(list(tex = paste0(if (isTRUE(all.equal(C, 1))) "" else ctex(C), ex),
                  F_tex = cdf_cases(affine_tex(const, K, Phi), lo, hi, v)))
    }
  }
  # C·v^k·e^{-λv} (gamma-form)
  if (all(pts > 0)) {
    cf <- loglin(function(t) cbind(log(t), t))
    if (!is.null(cf)) {
      C <- snap(exp(cf[1])); k <- snap(cf[2]); lam <- snap(-cf[3])
      if (lam > 0 && check(function(t) C * t^k * exp(-lam * t))) {
        return(list(tex = paste0(if (isTRUE(all.equal(C, 1))) "" else ntex(C), pow_tex(v, k), sprintf("e^{-%s}", lin_x(lam, v))),
                    F_tex = NULL))
      }
    }
  }
  NULL
}

# Genkend en standardfordeling ---------------------------------------------------------
recognize_density <- function(f, lo, hi, EX, V, v = "x") {
  s <- sqrt(max(V, 0))
  pts <- support_points(lo, hi, EX, s)

  # Uniform: konstant på et endeligt interval
  if (is.finite(lo) && is.finite(hi)) {
    if (dens_match(f, function(x) dunif(x, lo, hi), pts)) {
      return(list(
        key = "uniform", name = tpl("\\text{Uniform}(`a`, `b`)", a = lo, b = hi),
        why = "Tætheden er konstant på et begrænset interval.",
        F_tex = cdf_cases(sprintf("\\dfrac{%s}{%s}", x_minus(lo, v), fmt(hi - lo)), lo, hi, v),
        r_code = sprintf("punif(%s, %s, %s)", v, rnum(lo), rnum(hi)),
        interval = function(a, b) {
          a2 <- max(a, lo); b2 <- min(b, hi)
          list(tex = NULL, step = tpl("P(`a` < X < `b`) = \\frac{`b2` - `a2`}{`w`}", a = a, b = b, a2 = a2, b2 = b2, w = hi - lo))
        }
      ))
    }
    cf <- fit_poly(f, lo, hi)
    if (!is.null(cf)) {
      d <- length(cf) - 1
      P <- poly_cdf_coefs(cf, lo)
      Fp <- function(x) sum(P * x^(seq_along(P) - 1))
      return(list(
        key = "polynomial", name = sprintf("\\text{polynomium af grad } %d", d),
        why = "Tætheden er et polynomium, så den kan integreres ledvis og eksakt.",
        f_tex = poly_tex(cf, v),
        F_tex = cdf_cases(poly_tex(P, v), lo, hi, v),
        r_code = NULL,
        interval = function(a, b) {
          a2 <- max(a, lo); b2 <- min(b, hi)
          list(tex = NULL, step = tpl("P(`a` < X < `b`) = F(`b2`) - F(`a2`) = `fb` - `fa` = `v`",
                                      a = a, b = b, a2 = a2, b2 = b2, fb = ntex(Fp(b2)), fa = ntex(Fp(a2)), v = ntex(Fp(b2) - Fp(a2))))
        }
      ))
    }
    return(NULL)
  }

  # Eksponential og gamma: støtte [0, ∞)
  if (lo == 0 && is.infinite(hi) && EX > 0 && V > 0) {
    lam <- snap(1 / EX, 1e-6)
    if (dens_match(f, function(x) dexp(x, lam), pts)) {
      return(list(
        key = "exponential", name = tpl("\\text{Exponential}(\\lambda = `l`)", l = ntex(lam)),
        why = sprintf("Tætheden har formen \\(f(%s) = \\lambda e^{-\\lambda %s}\\) for \\(%s > 0\\), med \\(\\lambda = 1/E = %s\\).", v, v, v, ntex(lam)),
        F_tex = cdf_cases(sprintf("1 - e^{-%s}", lin_x(lam, v)), 0, Inf, v),
        r_code = sprintf("pexp(%s, rate = %s)", v, rnum(lam)),
        interval = function(a, b) {
          a2 <- max(a, 0)
          ea <- if (a2 == 0) "1" else sprintf("e^{-%s}", fmt(lam * a2))
          eb <- if (is.infinite(b)) "0" else sprintf("e^{-%s}", fmt(lam * b))
          tex <- if (is.infinite(b)) ea else if (a2 == 0) paste("1 -", eb) else paste(ea, "-", eb)
          list(tex = tex, step = sprintf("P(%s < X < %s) = F(%s) - F(%s) = (1 - %s) - (1 - %s) = %s",
                                         fmt(a), fmt(b), fmt(b), fmt(a2), eb, ea, tex))
        }
      ))
    }
    alpha <- snap(EX^2 / V, 1e-6); lam <- snap(EX / V, 1e-6)
    if (dens_match(f, function(x) dgamma(x, alpha, lam), pts)) {
      int_alpha <- abs(alpha - round(alpha)) < 1e-9
      Ftex <- if (int_alpha) {
        terms <- vapply(0:(alpha - 1), function(k) {
          if (k == 0) "1" else if (k == 1) lin_x(lam, v) else sprintf("\\frac{(%s)^{%d}}{%d!}", lin_x(lam, v), k, k)
        }, "")
        cdf_cases(sprintf("1 - e^{-%s}\\left(%s\\right)", lin_x(lam, v), paste(terms, collapse = " + ")), 0, Inf, v)
      } else {
        sprintf("\\frac{\\gamma(%s,\\, %s)}{\\Gamma(%s)} \\text{ (ingen elementær formel)}", fmt(alpha), lin_x(lam, v), fmt(alpha))
      }
      return(list(
        key = "gamma", name = tpl("\\text{Gamma}(\\alpha = `a`,\\ \\lambda = `l`)", a = ntex(alpha), l = ntex(lam)),
        why = sprintf("Tætheden har formen \\(f(%s) \\propto %s^{\\alpha-1} e^{-\\lambda %s}\\) for \\(%s > 0\\), med \\(\\alpha = E^2/\\operatorname{Var} = %s\\) og \\(\\lambda = E/\\operatorname{Var} = %s\\).",
                      v, v, v, v, ntex(alpha), ntex(lam)),
        F_tex = Ftex,
        r_code = sprintf("pgamma(%s, shape = %s, rate = %s)", v, rnum(alpha), rnum(lam)),
        interval = NULL
      ))
    }
    return(NULL)
  }

  # Normal: støtte (-∞, ∞)
  if (is.infinite(lo) && is.infinite(hi) && V > 0) {
    mu <- snap(EX, 1e-6); s2 <- snap(V, 1e-6); sd <- sqrt(s2)
    if (dens_match(f, function(x) dnorm(x, mu, sd), pts)) {
      std <- mu == 0 && s2 == 1
      Ftex <- if (std) sprintf("\\Phi(%s)", v) else sprintf("\\Phi\\left(\\frac{%s}{%s}\\right)", x_minus(mu, v), fmt(sd))
      return(list(
        key = "normal", name = tpl("N(\\mu = `m`,\\ \\sigma^2 = `s`)", m = mu, s = s2),
        why = sprintf("Tætheden har formen \\(f(%s) \\propto e^{-(%s-\\mu)^2/(2\\sigma^2)}\\) på hele den reelle akse, med \\(\\mu = E = %s\\) og \\(\\sigma^2 = \\operatorname{Var} = %s\\).",
                      v, v, fmt(mu), fmt(s2)),
        F_tex = Ftex,
        r_code = sprintf("pnorm(%s, mean = %s, sd = %s)", v, rnum(mu), rnum(sd)),
        interval = function(a, b) {
          ph <- function(t) if (is.infinite(t)) (if (t > 0) "1" else "0") else sprintf("\\Phi(%s)", fmt(round((t - mu) / sd, 4)))
          tex <- if (is.infinite(a)) ph(b) else if (is.infinite(b)) paste("1 -", ph(a)) else paste(ph(b), "-", ph(a))
          list(tex = tex, step = sprintf("P(%s < X < %s) = F(%s) - F(%s) = %s", fmt(a), fmt(b), fmt(b), fmt(a), tex))
        }
      ))
    }
  }
  NULL
}
