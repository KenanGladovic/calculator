# LOTUS: E[g(X)] for en standardfordeling som integral eller sum ----------------------------------------------
#
# Fælles for Simulation (E[g(X)], i to trin, "R code: which integral?") og loven om total forventning
# (motor_total_forventning.R). exact_expect() giver tallet, mc_lotus() også formlerne og R-koden, og
# def_integral_hand() regner et bestemt integral i hånden med en stamfunktion fra antiderivative().

cont_support <- function(dist, P) {
  switch(dist, uniform = c(P$a, P$b), exponential = c(0, Inf), gamma = c(0, Inf), normal = c(-Inf, Inf))
}

# Den eksakte værdi af E[h(X)] til sammenligning (sum eller integral)
exact_expect <- function(dist, P, h) {
  spec <- dist_spec(dist)
  if (spec$kind == "disc") {
    # Hele halen tages med (op til 5000 værdier), fordi h(x) kan vokse hurtigt, fx e^x
    sup <- spec$support(P)
    xs <- seq(sup[1], if (is.finite(sup[2])) sup[2] else sup[1] + 5000)
    p <- spec$d(xs, P)
    v <- suppressWarnings(h(xs))
    ok <- p > 0 & is.finite(v)
    return(sum(v[ok] * p[ok]))
  }
  s <- cont_support(dist, P)
  integ_or_inf(function(x) h(x) * spec$d(x, P), s[1], s[2])
}

# E[g(X)] som integral eller sum (LOTUS) ---------------------------------------------------------------------
#
# Fælles for "E[g(X)]" og "R code: which integral?". g_txt er et udtryk i x. k: en faktor uden for mean().
# shift > 0: variablen tæller fiaskoer (rgeom/rnbinom uden + 1), K = X − shift med X fra [IPSR].
# prob = TRUE: g_txt er en hændelse, og resultatet er P(hændelse) = integralet af tætheden over den.

mc_var_range_tex <- function(dist, P) {
  switch(dist, uniform = sprintf("%s < x < %s", val_tex(P$a), val_tex(P$b)), normal = "x \\in \\mathbb{R}", "x > 0")
}

mc_lim_tex <- function(v) if (is.infinite(v)) (if (v > 0) "\\infty" else "-\\infty") else val_tex(v)

mc_lotus <- function(dist, P, g_txt, k = 1, shift = 0, prob = FALSE) {
  spec <- dist_spec(dist)
  g_lang <- str2lang(g_txt)
  g <- make_fun(g_txt, "x")
  kpref <- if (abs(k - 1) < 1e-12) "" else paste0(val_tex(k), " \\cdot ")
  out <- list(disc = spec$kind == "disc", k = k)
  if (!out$disc) {
    s <- cont_support(dist, P); lo <- s[1]; hi <- s[2]
    fexpr <- cont_density_expr(dist, P)$f
    if (dist == "uniform") fexpr <- if (P$b - P$a == 1) "1" else fexpr
    ftex <- if (dist == "uniform") val_tex(1 / (P$b - P$a)) else to_tex(str2lang(fexpr))
    dK <- function(x) spec$d(x, P)
    out$dens_tex <- sprintf("f_X(x) = %s \\quad \\text{for } %s%s", ftex, mc_var_range_tex(dist, P),
                            if (dist == "normal") "" else ", \\text{ and 0 otherwise}")
    lt <- mc_lim_tex(lo); ht <- mc_lim_tex(hi)
    integrand <- if (prob) str2lang(fexpr) else call("*", g_lang, str2lang(fexpr))
    if (nzchar(kpref)) integrand <- call("*", k, integrand)
    chk <- if (prob) function(x) k * dK(x) else function(x) k * g(x) * dK(x)
    S <- sym_simplify_x(integrand, lo, hi, chk)
    if (prob) {
      iv <- event_intervals(g_txt, lo, hi)
      ev <- var_tex(g_txt)
      simp <- if (is.null(S)) paste0(kpref, ftex) else S$tex
      piece <- function(body) paste(vapply(seq_len(nrow(iv)), function(i) sprintf("\\int_{%s}^{%s} %s \\, dx", mc_lim_tex(iv$from[i]),
                                                                              mc_lim_tex(iv$to[i]), body), ""), collapse = " + ")
      if (!nrow(iv)) { pieces <- "0"; raw <- "0" } else { pieces <- piece(simp); raw <- piece(ftex) }
      out$label <- sprintf("%sP(%s)", kpref, ev)
      out$general <- sprintf("P(%s) = E\\left[1_{\\{%s\\}}\\right] = \\int_{\\{x \\,:\\, %s\\}} f_X(x) \\, dx", ev, ev, to_tex(g_lang))
      lhs <- paste0(kpref, if (nzchar(kpref)) paste0("\\left(", raw, "\\right)") else raw)
      out$insert <- if (identical(lhs, pieces)) pieces else sprintf("%s = %s", lhs, pieces)
      out$main <- sprintf("%s = %s", out$label, pieces)
      out$value <- k * integ_intervals(dK, iv)
      out$exists <- TRUE
      body_r <- if (is.null(S)) paste(deparse(integrand), collapse = "") else paste(deparse(S$expr), collapse = "")
      out$code <- vapply(seq_len(max(1, nrow(iv))), function(i) if (!nrow(iv)) "0" else
        sprintf("integrate(function(x) %s, %s, %s)$value", body_r, rnum(iv$from[i]), rnum(iv$to[i])), "")
    } else {
      gtex <- to_tex(g_lang)
      gp <- if (top_pm(gtex)) sprintf("\\left(%s\\right)", gtex) else gtex
      simp <- if (is.null(S)) sprintf("%s%s \\cdot %s", kpref, gp, ftex) else S$tex
      out$label <- sprintf("%sE[g(X)]", kpref)
      out$general <- sprintf("E[g(X)] = \\int_{%s}^{%s} g(x) f_X(x) \\, dx", lt, ht)
      out$insert <- sprintf("%s\\int_{%s}^{%s} %s \\cdot %s \\, dx = \\int_{%s}^{%s} %s \\, dx", kpref, lt, ht, gp, ftex, lt, ht, simp)
      out$main <- sprintf("\\int_{%s}^{%s} %s \\, dx", lt, ht, simp)
      out$simplified <- !is.null(S)
      # integranden (forkortet, hvis det lykkedes) og grænserne til def_integral_hand()
      out$integrand <- if (is.null(S)) integrand else S$expr
      out$lo <- lo; out$hi <- hi
      out$value <- k * exact_expect(dist, P, g)
      out$exists <- is.finite(integ_or_inf(function(x) abs(g(x)) * dK(x), lo, hi))
      body_r <- paste(deparse(if (is.null(S)) integrand else S$expr, width.cutoff = 500), collapse = "")
      out$code <- sprintf("integrate(function(x) %s, %s, %s)$value", body_r, rnum(lo), rnum(hi))
    }
    return(out)
  }
  # Diskret: en sum over de mulige værdier
  sup <- spec$support(P) - shift
  dK <- function(x) spec$d(x + shift, P)
  pmf_rhs <- if (shift == 0) sub("^P\\(X = k\\) = ", "", spec$pmf_par(P, val_tex)) else if (dist == "geometric")
    sprintf("%s^{k} \\cdot %s", pow_base(1 - P$p, val_tex), val_tex(P$p))
  else sprintf("\\binom{k + %s}{k} %s^{%s} %s^{k}", fmt(P$m - 1), pow_base(P$p, val_tex), fmt(P$m), pow_base(1 - P$p, val_tex))
  ks <- if (is.finite(sup[2])) sprintf("k = %s, %s, \\ldots, %s", fmt(sup[1]), fmt(sup[1] + 1), fmt(sup[2]))
        else sprintf("k = %s, %s, %s, \\ldots", fmt(sup[1]), fmt(sup[1] + 1), fmt(sup[1] + 2))
  out$dens_tex <- sprintf("P(X = k) = %s, \\quad %s", pmf_rhs, ks)
  top <- if (is.finite(sup[2])) fmt(sup[2]) else "\\infty"
  cap <- if (is.finite(sup[2])) sup[2] else sup[1] + 5000
  xs <- seq(sup[1], cap)
  p <- dK(xs)
  gk <- to_tex(do.call(substitute, list(g_lang, list(x = quote(k)))))
  pmf_r <- switch(dist, poisson = sprintf("dpois(k, %s)", rnum(P$lambda)), binomial = sprintf("dbinom(k, %s, %s)", P$n, rnum(P$p)),
                  bernoulli = sprintf("dbinom(k, 1, %s)", rnum(P$p)),
                  geometric = if (shift) sprintf("dgeom(k, %s)", rnum(P$p)) else sprintf("dgeom(k - 1, %s)", rnum(P$p)),
                  pascal = if (shift) sprintf("dnbinom(k, %s, %s)", P$m, rnum(P$p)) else sprintf("dnbinom(k - %s, %s, %s)", P$m, P$m, rnum(P$p)))
  g_r <- paste(deparse(do.call(substitute, list(g_lang, list(x = quote(k))))), collapse = "")
  kcode <- sprintf("k <- %s:%s", rnum(sup[1]), rnum(if (is.finite(sup[2])) sup[2] else sup[1] + 200))
  if (prob) {
    inside <- suppressWarnings(g(xs)); inside[is.na(inside)] <- FALSE
    ev <- var_tex(g_txt)
    out$label <- sprintf("%sP(%s)", kpref, ev)
    out$general <- sprintf("P(%s) = \\sum_{k \\,:\\, %s} P(X = k)", ev, to_tex(do.call(substitute, list(g_lang, list(x = quote(k))))))
    out$main <- sprintf("%s = %s\\sum_{k \\,:\\, %s} %s", out$label, kpref, to_tex(do.call(substitute, list(g_lang, list(x = quote(k))))), pmf_rhs)
    out$insert <- out$main
    out$value <- k * sum(p[inside])
    out$exists <- TRUE
    out$code <- c(kcode, sprintf("sum(%s[%s])", pmf_r, g_r))
  } else {
    gp <- if (top_pm(gk)) sprintf("\\left(%s\\right)", gk) else gk
    out$label <- sprintf("%sE[g(X)]", kpref)
    out$general <- sprintf("E[g(X)] = \\sum_{k=%s}^{%s} g(k) P(X = k)", fmt(sup[1]), top)
    out$main <- sprintf("%s\\sum_{k=%s}^{%s} %s \\cdot %s", kpref, fmt(sup[1]), top, gp, pmf_rhs)
    out$insert <- out$main
    terms <- suppressWarnings(abs(g(xs)) * p)
    terms[p == 0] <- 0
    tot <- sum(terms)
    out$exists <- is.finite(tot) && (is.finite(sup[2]) || sum(tail(terms, 100)) < 1e-10 * max(1, tot))
    out$value <- if (out$exists) k * exact_expect(dist, P, function(x) g(x - shift)) else Inf
    out$code <- c(kcode, sprintf("sum(%s * %s)", g_r, pmf_r))
  }
  out
}

# Et bestemt integral i hånden: en stamfunktion G med reglerne fra "Overblik integrationsregler" og grænserne
# indsat, [G(x)]_a^b = G(b) − G(a). En uendelig grænse tages som grænseværdi (G ved ±50 og ±100 skal være ens).
# NULL, når reglerne ikke finder en stamfunktion, eller G(b) − G(a) ikke passer med den numeriske værdi.
# Giver list(G, G_tex, steps = reglerne, tex = "\Big[G(x)\Big]_a^b = G(b) - G(a) = … = værdi", value)
def_integral_hand <- function(f_lang, lo, hi, value) {
  AD <- tryCatch(antiderivative(f_lang), error = function(e) NULL)
  if (is.null(AD) || !is.finite(value)) return(NULL)
  G <- AD$F
  Gv <- function(v) suppressWarnings(tryCatch(as.numeric(eval(G, list(x = v))), error = function(e) NA_real_))
  lim <- function(s) {
    g1 <- Gv(50 * s); g2 <- Gv(100 * s)
    if (length(g2) == 1 && is.finite(g1) && is.finite(g2) && abs(g1 - g2) < 1e-9) snap(g2, 1e-9) else NA_real_
  }
  Ga <- if (is.finite(lo)) snap(Gv(lo), 1e-12) else lim(-1)
  Gb <- if (is.finite(hi)) snap(Gv(hi), 1e-12) else lim(1)
  if (length(Ga) != 1 || length(Gb) != 1 || !is.finite(Ga) || !is.finite(Gb) ||
      abs(Gb - Ga - value) > 1e-6 * max(1, abs(value))) return(NULL)
  Gt <- to_tex(G)
  at <- function(v, g) if (is.finite(v)) sprintf("G(%s)", mc_lim_tex(v)) else sprintf("\\lim_{x \\to %s\\infty} G(x)", if (v < 0) "-" else "")
  minus <- function(g) if (g < 0) sprintf("- \\left(%s\\right)", num_exact_tex(g)) else paste("-", num_exact_tex(g))
  parts <- c(sprintf("\\Big[G(x)\\Big]_{%s}^{%s}", mc_lim_tex(lo), mc_lim_tex(hi)), paste(at(hi, Gb), "-", at(lo, Ga)),
             paste(num_exact_tex(Gb), minus(Ga)), num_exact_tex(Gb - Ga))
  # tex: grænserne indsat i G(x); G_tex: stamfunktionen selv (står i trinnets tekst, så kæden bliver kort)
  list(G = G, G_tex = Gt, steps = AD$steps, tex = paste(unique(parts), collapse = " = "), value = Gb - Ga)
}

# Et tal som eksakt TeX, når det genkendes sikkert: brøk med nævner højst 200, eller en lille brøk gange π, e,
# ln 2, √2 … (recognize_constant). Ellers NULL. Lange brøker som 23507/943 gættes ikke
exact_tex_or_null <- function(v) {
  if (!is.finite(v)) return(NULL)
  s <- small_frac(v, 200)
  if (!is.null(s)) return(val_tex(s))
  rc <- recognize_constant(v)
  if (!is.null(rc) && grepl("\\\\pi|\\\\ln|\\\\sqrt|(^|[^a-z\\\\{])e($|[^a-z])", rc)) rc else NULL
}
num_exact_tex <- function(v) exact_tex_or_null(v) %||% fmt(v)

# R-kode, der regner E[e(X)] uden simulering: integrate() for kontinuert X, sum() over k for diskret X.
# Tætheden med [IPSR]'s parametre (dgeom(k - 1, …), dnorm med sd). Giver list(pre = "k <- 0:200" eller NULL, expr)
lotus_r_code <- function(dist, P, e_lang) {
  e_lang <- unparen_atoms(e_lang)
  spec <- dist_spec(dist)
  Pc <- lapply(P, rnum_code)
  if (spec$kind == "disc") {
    sup <- spec$support(P)
    ek <- do.call(substitute, list(e_lang, list(x = quote(k))))
    body <- call("*", ek, str2lang(spec$r_d("k", Pc)))
    return(list(pre = sprintf("k <- %s:%s", rnum(sup[1]), rnum(if (is.finite(sup[2])) sup[2] else sup[1] + 200)),
                expr = sprintf("sum(%s)", sd_code_nice(deparse1(body, width.cutoff = 500L)))))
  }
  s <- cont_support(dist, P)
  dens <- str2lang(sub("^p", "d", spec$r_p("x", Pc)))
  body <- if (identical(e_lang, 1)) dens else call("*", e_lang, dens)
  list(pre = NULL, expr = sprintf("integrate(function(x) %s, %s, %s)$value", sd_code_nice(deparse1(body, width.cutoff = 500L)),
                                  rnum(s[1]), rnum(s[2])))
}

# sd = sqrt(4) skrives sd = 2, når variansen er et kvadrattal (også i simuleringskoden)
sd_code_nice <- function(code) {
  m <- regmatches(code, gregexpr("sd = sqrt\\(([0-9.]+)\\)", code))
  for (i in seq_along(code)) for (t in unique(m[[i]])) {
    r <- sqrt(as.numeric(sub("sd = sqrt\\(([0-9.]+)\\)", "\\1", t)))
    if (abs(r - round(r, 4)) < 1e-12) code[i] <- gsub(t, paste("sd =", rnum(round(r, 4))), code[i], fixed = TRUE)
  }
  code
}

# Parenteser om et enkelt navn eller tal fjernes: 1/(x) → 1/x (deparse sætter selv de nødvendige parenteser)
unparen_atoms <- function(e) {
  if (!is.call(e)) return(e)
  if (identical(e[[1]], as.name("(")) && !is.call(e[[2]])) return(e[[2]])
  for (i in seq_along(e)[-1]) if (!is.null(e[[i]])) e[[i]] <- unparen_atoms(e[[i]])
  e
}
