# Stamfunktioner med reglerne fra Kiderlens "Overblik over integrationsregler" -------------
#
# En lille, deterministisk integrator. Den kender KUN reglerne fra noterne:
#   1. x^α -> x^(α+1)/(α+1) (α ≠ -1)   2. 1/x -> log(x)   3. e^x -> e^x
#   4. cos(x) -> sin(x)                 5. sin(x) -> -cos(x)
#   (a) log(x) -> x log(x) - x          (b) e^(kx) -> e^(kx)/k
#   (c) a^x -> a^x/log(a)               (d) cos(kx) -> sin(kx)/k (og sin(kx) tilsvarende)
# kombineret med linearitet, partiel integration (polynomium gange e^(kx), sin, cos,
# a^x eller log) og substitution (u = h(x), når h'(x) står som faktor).
#
# Til sidst "gør den prøve" som i noterne: F differentieres med D(), og F'(x) sammenlignes
# med integranden i flere punkter. Passer det ikke, returneres NULL, så appen aldrig viser
# en forkert stamfunktion. Kan reglerne ikke løse integralet, returneres også NULL.

# Polynomier som koefficientvektorer: p[k + 1] er koefficienten til x^k -------------------
ptrim <- function(p) { while (length(p) > 1 && abs(p[length(p)]) < 1e-14) p <- p[-length(p)]; p }
padd <- function(a, b) {
  n <- max(length(a), length(b))
  ptrim(c(a, rep(0, n - length(a))) + c(b, rep(0, n - length(b))))
}
pmul <- function(a, b) {
  r <- rep(0, length(a) + length(b) - 1)
  for (i in seq_along(a)) for (j in seq_along(b)) r[i + j - 1] <- r[i + j - 1] + a[i] * b[j]
  ptrim(r)
}
pderiv <- function(p) if (length(p) <= 1) 0 else p[-1] * seq_len(length(p) - 1)
pint <- function(p) c(0, p / seq_along(p))

# Division med m + kx: a(x) = (kx + m) q(x) + R
pdiv_lin <- function(a, m, k) {
  r <- -m / k; n <- length(a) - 1
  if (n == 0) return(list(q = 0, R = a[1]))
  b <- numeric(n); b[n] <- a[n + 1]
  if (n >= 2) for (j in (n - 1):1) b[j] <- a[j + 1] + r * b[j + 1]
  list(q = b / k, R = a[1] + r * b[1])
}

has_x <- function(e) "x" %in% all.names(e)
is_call <- function(e, f) is.call(e) && identical(as.character(e[[1]]), f)
is_neg <- function(e) is_call(e, "-") && length(e) == 2

# e som polynomium i x, eller NULL
poly_of <- function(e) {
  if (is.numeric(e)) return(e)
  if (!has_x(e)) {
    v <- tryCatch(eval(e, baseenv()), error = function(z) NA)
    return(if (is.numeric(v) && length(v) == 1 && is.finite(v)) v else NULL)
  }
  if (is.symbol(e)) return(if (identical(e, quote(x))) c(0, 1) else NULL)
  f <- as.character(e[[1]])
  if (f == "(") return(poly_of(e[[2]]))
  if (f %in% c("+", "-")) {
    a <- poly_of(e[[2]]); if (is.null(a)) return(NULL)
    if (length(e) == 2) return(if (f == "-") -a else a)
    b <- poly_of(e[[3]]); if (is.null(b)) return(NULL)
    return(padd(a, if (f == "-") -b else b))
  }
  if (f == "*") {
    a <- poly_of(e[[2]]); b <- poly_of(e[[3]])
    return(if (is.null(a) || is.null(b)) NULL else pmul(a, b))
  }
  if (f == "/") {
    if (has_x(e[[3]])) return(NULL)
    a <- poly_of(e[[2]])
    return(if (is.null(a)) NULL else a / eval(e[[3]], baseenv()))
  }
  if (f == "^") {
    a <- poly_of(e[[2]])
    if (is.null(a) || has_x(e[[3]])) return(NULL)
    n <- eval(e[[3]], baseenv())
    if (n < 0 || n != round(n) || n > 12) return(NULL)
    r <- 1; for (i in seq_len(n)) r <- pmul(r, a)
    return(r)
  }
  NULL
}

# Lineært udtryk kx + m som c(m, k) med k ≠ 0, ellers NULL
lin_of <- function(e) { p <- poly_of(e); if (is.null(p) || length(p) != 2) NULL else p }

# Byggeklodser, der forenkler undervejs, så resultatet kan læses -------------------------
num_expr <- function(v) {
  if (abs(v - round(v)) < 1e-12) return(round(v))
  f <- as_fraction(v, 1000, 1e-12)
  if (is.null(f)) return(v)
  q <- call("/", abs(f[1]), f[2])
  if (f[1] < 0) call("-", q) else q
}
numval <- function(e) {
  if (is.numeric(e)) return(e)
  if (is_call(e, "/") && is.numeric(e[[2]]) && is.numeric(e[[3]])) return(e[[2]] / e[[3]])
  if (is_neg(e)) { v <- numval(e[[2]]); return(if (is.na(v)) NA else -v) }
  NA
}
s_neg <- function(a) {
  v <- numval(a)
  if (!is.na(v)) return(num_expr(-v))
  if (is_neg(a)) return(a[[2]])
  call("-", a)
}
s_add <- function(a, b) {
  va <- numval(a); vb <- numval(b)
  if (!is.na(va) && va == 0) return(b)
  if (!is.na(vb) && vb == 0) return(a)
  if (!is.na(va) && !is.na(vb)) return(num_expr(va + vb))
  if (!is.na(vb) && vb < 0) return(call("-", a, num_expr(-vb)))
  if (is_neg(b)) return(call("-", a, b[[2]]))
  if (is_neg(a)) return(s_sub(b, a[[2]]))
  call("+", a, b)
}
s_sub <- function(a, b) {
  va <- numval(a); vb <- numval(b)
  if (!is.na(vb) && vb == 0) return(a)
  if (!is.na(va) && va == 0) return(s_neg(b))
  if (!is.na(va) && !is.na(vb)) return(num_expr(va - vb))
  if (!is.na(vb) && vb < 0) return(call("+", a, num_expr(-vb)))
  if (is_neg(b)) return(s_add(a, b[[2]]))
  call("-", a, b)
}
s_mul <- function(a, b) {
  va <- numval(a); vb <- numval(b)
  if (!is.na(va) && !is.na(vb)) return(num_expr(va * vb))
  if ((!is.na(va) && va == 0) || (!is.na(vb) && vb == 0)) return(0)
  if (!is.na(vb)) return(s_mul(b, a))                       # tallet forrest
  if (!is.na(va)) {
    if (va == 1) return(b)
    if (va < 0) return(s_neg(s_mul(num_expr(-va), b)))
    if (is_neg(b)) return(s_neg(s_mul(a, b[[2]])))
    if (is_call(b, "*") && !is.na(numval(b[[2]]))) return(s_mul(num_expr(va * numval(b[[2]])), b[[3]]))
    return(call("*", num_expr(va), b))
  }
  if (is_neg(a)) return(s_neg(s_mul(a[[2]], b)))
  if (is_neg(b)) return(s_neg(s_mul(a, b[[2]])))
  # Tallet forrest: x · (½ · e) -> ½ · (x · e)
  if (is_call(b, "*") && !is.na(numval(b[[2]]))) return(s_mul(b[[2]], s_mul(a, b[[3]])))
  if (is_call(a, "*") && !is.na(numval(a[[2]]))) return(s_mul(a[[2]], s_mul(a[[3]], b)))
  call("*", a, b)
}

# Tal og udtryk til forklaringsteksten: 1/2 i stedet for 0.5
frac_txt <- function(v) { f <- as_fraction(v, 1000, 1e-12); if (is.null(f)) fmt_txt(v) else sprintf("%d/%d", f[1], f[2]) }
par_tex <- function(e) if (is_call(e, "+") || (is_call(e, "-") && length(e) == 3)) sprintf("\\left(%s\\right)", to_tex(e)) else to_tex(e)
s_div <- function(a, k) {
  vk <- numval(k)
  if (!is.na(vk)) s_mul(num_expr(1 / vk), a) else call("/", a, k)
}

poly_expr <- function(p) {
  p <- ptrim(p); out <- 0
  for (k in rev(seq_along(p) - 1)) {
    cf <- p[k + 1]
    if (abs(cf) < 1e-14) next
    xk <- if (k == 1) quote(x) else call("^", quote(x), k)
    term <- if (k == 0) num_expr(cf) else s_mul(num_expr(cf), xk)
    out <- if (!is.na(numval(out)) && numval(out) == 0) term else s_add(out, term)
  }
  out
}

# Faktorer i et produkt/kvotient: list(e, inv), hvor inv = står i nævneren
flatten_factors <- function(e, inv = FALSE) {
  if (is_call(e, "(")) return(flatten_factors(e[[2]], inv))
  if (is_call(e, "*")) return(c(flatten_factors(e[[2]], inv), flatten_factors(e[[3]], inv)))
  if (is_call(e, "/")) return(c(flatten_factors(e[[2]], inv), flatten_factors(e[[3]], !inv)))
  if (is_neg(e)) return(c(list(list(e = -1, inv = FALSE)), flatten_factors(e[[2]], inv)))
  list(list(e = e, inv = inv))
}

# Er p et konstant multiplum af q? Returnerer faktoren eller NA
poly_ratio <- function(p, q) {
  p <- ptrim(p); q <- ptrim(q)
  if (length(p) != length(q) || all(abs(q) < 1e-14)) return(NA)
  i <- which.max(abs(q)); r <- p[i] / q[i]
  if (max(abs(p - r * q)) < 1e-10 * max(1, abs(p))) r else NA
}

# Selve integratoren ------------------------------------------------------------------------
int_tex <- function(e, F) sprintf("\\int %s\\,dx = %s", to_tex(e), to_tex(F))

integ_rec <- function(e, st, d = 0) {
  if (d > 14) return(NULL)
  note <- function(text, F, tex = NULL) {
    if (d <= 3) st$steps <- c(st$steps, list(step(text, if (is.null(tex)) int_tex(e, F) else tex)))
    F
  }
  if (is_call(e, "(")) return(integ_rec(e[[2]], st, d))
  if (!has_x(e)) return(note("Konstant: regel 1 med \\(\\alpha = 0\\).", s_mul(e, quote(x))))

  p <- poly_of(e)
  if (!is.null(p)) return(note("Polynomium: regel 1 på hvert led, \\(\\int x^n\\,dx = \\frac{x^{n+1}}{n+1}\\).", poly_expr(pint(p))))

  if (is_call(e, "+") || is_call(e, "-")) {
    if (length(e) == 2) { A <- integ_rec(e[[2]], st, d + 1); return(if (is.null(A)) NULL else s_neg(A)) }
    A <- integ_rec(e[[2]], st, d + 1); if (is.null(A)) return(NULL)
    B <- integ_rec(e[[3]], st, d + 1); if (is.null(B)) return(NULL)
    return(note("Integrér led for led.", if (is_call(e, "+")) s_add(A, B) else s_sub(A, B)))
  }
  if (is_call(e, "*") || is_call(e, "/")) return(integ_product(e, st, d))

  if (is_call(e, "^")) {
    base <- e[[2]]; ex <- e[[3]]
    if (!has_x(ex)) {
      n <- eval(ex, baseenv()); L <- lin_of(base)
      if (is.null(L)) return(NULL)
      sub <- if (L[2] != 1 || L[1] != 0) " med substitution \\(u = kx + m\\)" else ""
      if (abs(n + 1) < 1e-12) return(note(paste0("Regel 2: \\(\\int \\frac{1}{x}\\,dx = \\ln(x)\\)", sub, "."), s_mul(num_expr(1 / L[2]), call("log", base))))
      return(note(paste0("Regel 1 med \\(\\alpha = ", ntex(n), "\\)", sub, "."),s_mul(num_expr(1 / (L[2] * (n + 1))), call("^", base, num_expr(n + 1)))))
    }
    if (!has_x(base)) {
      L <- lin_of(ex); if (is.null(L)) return(NULL)
      den <- if (L[2] == 1) call("log", base) else s_mul(num_expr(L[2]), call("log", base))
      return(note("(c): \\(\\int a^x\\,dx = \\frac{a^x}{\\ln(a)}\\).", call("/", e, den)))
    }
    return(NULL)
  }
  if (is_call(e, "sqrt")) return(integ_rec(call("^", e[[2]], call("/", 1, 2)), st, d))

  fn <- if (is.call(e)) as.character(e[[1]]) else ""
  if (fn %in% c("exp", "sin", "cos", "log") && length(e) == 2) {
    arg <- e[[2]]; L <- lin_of(arg)
    if (is.null(L)) return(NULL)
    k <- L[2]; simple <- k == 1 && L[1] == 0
    return(switch(fn,
      exp = note(if (simple) "Regel 3: \\(\\int e^x\\,dx = e^x\\)." else "(b): \\(\\int e^{kx}\\,dx = \\frac{e^{kx}}{k}\\) (substitution \\(u = kx\\)).", s_mul(num_expr(1 / k), e)),
      cos = note(if (simple) "Regel 4: \\(\\int \\cos(x)\\,dx = \\sin(x)\\)." else "(d): \\(\\int \\cos(kx)\\,dx = \\frac{\\sin(kx)}{k}\\).", s_mul(num_expr(1 / k), call("sin", arg))),
      sin = note(if (simple) "Regel 5: \\(\\int \\sin(x)\\,dx = -\\cos(x)\\)." else "Som (d): \\(\\int \\sin(kx)\\,dx = -\\frac{\\cos(kx)}{k}\\).", s_mul(num_expr(-1 / k), call("cos", arg))),
      log = note("(a): \\(\\int \\ln(x)\\,dx = x\\ln(x) - x\\) (regel 2 + partiel integration).",
                 s_mul(num_expr(1 / k), s_sub(s_mul(arg, call("log", arg)), arg)))))
  }
  NULL
}

integ_product <- function(e, st, d) {
  note <- function(text, F, tex = NULL) {
    if (d <= 3) st$steps <- c(st$steps, list(step(text, if (is.null(tex)) int_tex(e, F) else tex)))
    F
  }
  fs <- flatten_factors(e)
  cst <- 1; p <- 1; q <- 1; g <- list()
  for (f in fs) {
    if (!has_x(f$e)) { cst <- if (f$inv) s_div(cst, f$e) else s_mul(cst, f$e); next }
    pf <- poly_of(f$e)
    if (!is.null(pf)) { if (f$inv) q <- pmul(q, pf) else p <- pmul(p, pf); next }
    if (f$inv) return(NULL)
    g <- c(g, list(f$e))
  }
  times_c <- function(F) s_mul(cst, F)
  q <- ptrim(q); p <- ptrim(p)

  if (!length(g)) {
    if (length(q) == 1) return(times_c(integ_rec(poly_expr(p / q), st, d + 1)))
    qx <- poly_expr(q)
    if (length(p) == 1 && length(q) == 2 && abs(q[1]) < 1e-14) {  # c/(kx): regel 2 direkte
      return(note("Regel 2: \\(\\int \\frac{1}{x}\\,dx = \\ln(x)\\).", times_c(s_mul(num_expr(p / q[2]), call("log", quote(x))))))
    }
    r <- poly_ratio(p, pderiv(q))
    if (!is.na(r)) {
      F <- s_mul(num_expr(r), call("log", qx))
      return(note("Substitution \\(u\\) = nævneren: tælleren er \\(u'(x)\\), og \\(\\int \\frac{u'}{u}\\,dx = \\ln(u)\\) (regel 2).", times_c(F)))
    }
    if (length(q) == 2) {                                     # p/(kx + m): polynomiumsdivision
      dv <- pdiv_lin(p, q[1], q[2])
      F <- s_add(poly_expr(pint(dv$q)), s_mul(num_expr(dv$R / q[2]), call("log", qx)))
      return(note("Polynomiumsdivision, derefter regel 1 og regel 2 med substitution.", times_c(F)))
    }
    if (all(abs(q[-length(q)]) < 1e-14)) {                    # p / (c xⁿ): led for led med negative potenser
      n <- length(q) - 1; cq <- q[length(q)]; F <- 0
      for (j in seq_along(p) - 1) {
        cf <- p[j + 1] / cq; if (abs(cf) < 1e-14) next
        a <- j - n
        term <- if (a == -1) s_mul(num_expr(cf), call("log", quote(x))) else s_mul(num_expr(cf / (a + 1)), call("^", quote(x), num_expr(a + 1)))
        F <- s_add(F, term)
      }
      return(note("Skriv som potenser af x og brug regel 1 og 2 led for led.", times_c(F)))
    }
    return(NULL)
  }
  if (length(g) != 1 || length(q) != 1) return(NULL)
  p <- p / q
  ge <- g[[1]]
  fn <- if (is.call(ge)) as.character(ge[[1]]) else ""

  # Substitution: h'(x) står som faktor foran exp(h), sin(h) eller cos(h)
  if (fn %in% c("exp", "sin", "cos")) {
    hp <- poly_of(ge[[2]])
    if (!is.null(hp) && length(hp) >= 3) {
      r <- poly_ratio(p, pderiv(hp))
      if (!is.na(r)) {
        F <- switch(fn, exp = s_mul(num_expr(r), ge), sin = s_mul(num_expr(-r), call("cos", ge[[2]])),
                    cos = s_mul(num_expr(r), call("sin", ge[[2]])))
        fu <- switch(fn, exp = "e^{u}", sin = "\\sin(u)", cos = "\\cos(u)")
        Fu <- switch(fn, exp = "e^{u}", sin = "-\\cos(u)", cos = "\\sin(u)")
        rt <- to_tex(num_expr(r)); rt <- if (rt == "1") "" else paste(rt, "")
        tex <- sprintf("\\int %s\\,dx = %s\\int %s\\,du = %s%s = %s  \\quad \\text{med } u = %s,\\ du = %s\\,dx",
                       to_tex(e), rt, fu, rt, Fu, to_tex(times_c(F)), to_tex(ge[[2]]), par_tex(poly_expr(pderiv(hp))))
        return(note(sprintf("Substitution: faktoren foran er \\(%s\\) gange \\(u'(x)\\), så integralet bliver et simpelt integral i \\(u\\).",
                            ntex(r)), times_c(F), tex))
      }
    }
  }
  if (length(p) == 1) {
    G <- integ_rec(ge, st, d + 1)
    return(if (is.null(G)) NULL else times_c(s_mul(num_expr(p), G)))
  }

  # Partiel integration: polynomiet differentieres, den anden faktor integreres
  is_pow_a <- is_call(ge, "^") && !has_x(ge[[2]])
  if (fn %in% c("exp", "sin", "cos") || is_pow_a) {
    if (is.null(lin_of(if (is_pow_a) ge[[3]] else ge[[2]]))) return(NULL)
    G <- integ_rec(ge, st, d + 1); if (is.null(G)) return(NULL)
    px <- poly_expr(p); dpx <- poly_expr(pderiv(p))
    rest_int <- s_mul(dpx, G)
    R <- integ_rec(rest_int, st, d + 1); if (is.null(R)) return(NULL)
    F <- s_sub(s_mul(px, G), R)
    tex <- sprintf("\\int %s\\,dx = %s \\cdot \\left(%s\\right) - \\int %s \\cdot \\left(%s\\right)dx = %s",
                   to_tex(e), par_tex(px), to_tex(G), par_tex(dpx), to_tex(G), to_tex(times_c(F)))
    return(note(sprintf("Partiel integration med \\(f(x) = %s\\) (differentieres) og \\(g'(x) = %s\\) (integreres): \\(\\int f g'\\,dx = [f g] - \\int f' g\\,dx\\).",
                        to_tex(px), to_tex(ge)), times_c(F), tex))
  }
  if (fn == "log") {
    L <- lin_of(ge[[2]]); if (is.null(L)) return(NULL)
    P <- pint(p)                                              # g(x) = ∫ p, f(x) = log(kx + m)
    dv <- pdiv_lin(P * L[2], L[1], L[2])                      # ∫ P · k/(kx + m) dx
    R <- s_add(poly_expr(pint(dv$q)), s_mul(num_expr(dv$R / L[2]), call("log", ge[[2]])))
    F <- s_sub(s_mul(poly_expr(P), ge), R)
    tex <- sprintf("\\int %s\\,dx = %s \\cdot %s - \\int %s \\cdot \\frac{%s}{%s}\\,dx = %s",
                   to_tex(e), par_tex(poly_expr(P)), to_tex(ge), par_tex(poly_expr(P)),
                   fmt(L[2]), to_tex(ge[[2]]), to_tex(times_c(F)))
    fprime <- if (L[1] == 0 && L[2] == 1) "\\frac{1}{x}" else sprintf("\\frac{%s}{%s}", fmt(L[2]), to_tex(ge[[2]]))
    return(note(sprintf("Partiel integration som i (a): \\(f(x) = %s\\) differentieres (\\(f' = %s\\)), og \\(g'(x) = %s\\) integreres.",
                        to_tex(ge), fprime, to_tex(poly_expr(p))), times_c(F), tex))
  }
  NULL
}

# "Gør prøve": F'(x) skal være lig integranden
check_antideriv <- function(F, e) {
  dF <- tryCatch(D(F, "x"), error = function(z) NULL)
  if (is.null(dF)) return(FALSE)
  xs <- c(-2.3, -0.7, 0.37, 0.81, 1.23, 1.77, 2.41, 3.6, 5.2)
  ev <- function(ex) suppressWarnings(vapply(xs, function(x) {
    v <- tryCatch(eval(ex, list2env(list(x = x), parent = baseenv())), error = function(z) NA_real_)
    if (length(v) == 1) as.numeric(v) else NA_real_
  }, numeric(1)))
  a <- ev(dF); b <- ev(e)
  ok <- is.finite(a) & is.finite(b)
  sum(ok) >= 3 && max(abs(a[ok] - b[ok]) / pmax(1, abs(b[ok]))) < 1e-8
}

antiderivative <- function(f_expr) {
  e <- if (is.character(f_expr)) str2lang(f_expr) else f_expr
  st <- new.env(); st$steps <- list()
  F <- tryCatch(integ_rec(e, st), error = function(z) NULL)
  if (is.null(F) || !check_antideriv(F, e)) return(NULL)
  # Samme deltrin kan opstå flere gange (fx ∫ e^{-2x} i hver runde partiel integration)
  keep <- !duplicated(vapply(st$steps, function(s) paste(s$text, s$tex), ""))
  list(F = F, steps = st$steps[keep])
}
