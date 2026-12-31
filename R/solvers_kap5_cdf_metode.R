# Fordelingen af Z = g(X, Y) med CDF-metoden (siden cdfz) -------------------------------------------
#
# X og Y er uafhængige, hver Exponential(λ) eller Uniform(0, b), med tal. Z er X/(X + Y), X/Y, X + Y
# eller X − Y. F_Z(z) = P(Z ≤ z) skrives om til en ulighed i x og y og regnes som et itereret integral
# med stamfunktioner, med z som bogstav. Eksakt for begge Exponential (alle fire Z), begge Uniform med
# X/(X + Y) eller X/Y, og X + Y med samme Uniform(0, b). Andre kombinationer: siden siger det og henviser
# til Joint PDF med en talværdi af z. Kontrollen (F_Z i tre z mod numerisk integration) er sammenklappet.

CDFZ_TRANSFORMS <- c(ratio_sum = "X/(X + Y)", ratio = "X/Y", sum = "X + Y", diff = "X - Y")
CDFZ_Z_TEX <- c(ratio_sum = "\\frac{X}{X + Y}", ratio = "\\frac{X}{Y}", sum = "X + Y", diff = "X - Y")

# Små TeX-byggeklodser --------------------------------------------------------------------------------

# a·z + b, med konstanten først når kun z-leddet er negativt (2 − z)
cz_lin <- function(a, b, v = "z") {
  if (abs(a) < 1e-15) return(val_tex(b))
  if (abs(b) < 1e-15) return(coef_tex(a, v))
  if (a < 0 && b > 0) return(paste(val_tex(b), "-", coef_tex(-a, v)))
  paste(coef_tex(a, v), if (b < 0) "-" else "+", val_tex(abs(b)))
}

cz_fr <- function(num, den) if (identical(den, "1")) num else sprintf("\\frac{%s}{%s}", num, den)

# k gange t som én brøk: (1/2, "z") -> \frac{z}{2}, (2/3, "z") -> \frac{2z}{3}
cz_kv <- function(k, t) {
  f <- as_fraction(k, 1000)
  if (is.null(f)) return(coef_tex(k, t))
  sprintf("\\frac{%s}{%d}", if (f[1] == 1) t else paste0(f[1], t), f[2])
}

# k delt med t som én brøk: (1/2, "z") -> \frac{1}{2z}
cz_kover <- function(k, t) {
  f <- as_fraction(k, 1000)
  if (is.null(f)) return(sprintf("\\frac{%s}{%s}", val_tex(k), t))
  sprintf("\\frac{%d}{%s}", f[1], paste0(if (f[2] != 1) f[2], t))
}

# e^{-k t}
cz_e <- function(k, t) sprintf("e^{-%s%s}", if (abs(k - 1) < 1e-12) "" else val_tex(k), t)

# Tal som R-kode: brøk, hvis tallet er én, så koden giver samme tal som feltet
cz_rlit <- function(v) {
  f <- as_fraction(v, 1000)
  if (is.null(f)) rnum(v) else sprintf("%d/%d", f[1], f[2])
}

# En af de to marginale fordelinger -----------------------------------------------------------------------
cz_dist <- function(kind, txt, nm, i) {
  if (!kind %in% c("exp", "unif")) stop(sprintf("Choose a distribution for %s.", nm), call. = FALSE)
  what <- sprintf("%s for %s", if (kind == "exp") "λ" else "b", nm)
  v <- parse_num(txt, what)
  if (length(v) != 1 || !is.finite(v) || v <= 0) stop(sprintf("%s must be a positive number.", what), call. = FALSE)
  w <- tolower(nm)
  if (kind == "exp") {
    rp <- sprintf("lambda%d", i)
    list(kind = kind, v = v, hi = Inf, rpar = rp, name = sprintf("\\text{Exponential}(%s)", val_tex(v)),
         f_tex = coef_tex(v, cz_e(v, w)), sup = sprintf("%s > 0", w),
         d = function(x) dexp(x, v), p = function(x) pexp(x, v),
         rd = function(a) sprintf("dexp(%s, %s)", a, rp), rp_code = function(a) sprintf("pexp(%s, %s)", a, rp),
         rr = sprintf("rexp(N, %s)", rp))
  } else {
    rp <- sprintf("b%d", i)
    list(kind = kind, v = v, hi = v, rpar = rp, name = sprintf("\\text{Uniform}(0, %s)", val_tex(v)),
         f_tex = val_tex(1 / v), sup = sprintf("0 < %s < %s", w, val_tex(v)),
         d = function(x) dunif(x, 0, v), p = function(x) punif(x, 0, v),
         rd = function(a) sprintf("dunif(%s, 0, %s)", a, rp), rp_code = function(a) sprintf("punif(%s, 0, %s)", a, rp),
         rr = sprintf("runif(N, 0, %s)", rp))
  }
}

# Værdimængden (lo, hi) for Z, når X ∈ (0, a) og Y ∈ (0, b)
cz_range <- function(tr, X, Y) {
  switch(tr, ratio_sum = c(0, 1), ratio = c(0, Inf), sum = c(0, X$hi + Y$hi), diff = c(-Y$hi, X$hi))
}

# Området {Z ≤ z} som grænser for y givet x: list(lo(x), hi(x)) før skæring med R_XY
cz_ylim <- function(tr, z) {
  switch(tr,
    ratio_sum = list(lo = function(x) (1 - z) / z * x, hi = function(x) rep(Inf, length(x))),
    ratio = list(lo = function(x) x / z, hi = function(x) rep(Inf, length(x))),
    sum = list(lo = function(x) 0 * x, hi = function(x) z - x),
    diff = list(lo = function(x) x - z, hi = function(x) rep(Inf, length(x))))
}

# F_Z(z) som dobbeltintegral regnet numerisk (kun til kontrollen)
cz_numeric <- function(tr, X, Y, z) {
  L <- cz_ylim(tr, z)
  inner <- function(x) {
    lo <- max(0, L$lo(x)); hi <- min(Y$hi, L$hi(x))
    if (lo >= hi) 0 else integ(Y$d, lo, hi)
  }
  integ(function(xs) vapply(xs, function(x) X$d(x) * inner(x), 0), 0, X$hi)
}

# Tre z-værdier inde i R_Z til kontrollen
cz_check_points <- function(tr, X, Y, rng) {
  if (tr == "ratio_sum") return(c(1 / 4, 1 / 2, 3 / 4))
  if (tr == "ratio") return(c(1 / 2, 1, 2) * (if (X$kind == "unif" && Y$kind == "unif") X$v / Y$v else 1))
  a <- if (is.finite(rng[1])) rng[1] else if (is.finite(rng[2])) rng[2] - 4 else -2
  b <- if (is.finite(rng[2])) rng[2] else a + 4
  vapply(a + (b - a) * c(1, 2, 3) / 4, snap, 0)
}

# Trin 1–4: værdimængden, omskrivningen, c og den simultane tæthed --------------------------------------------
cz_first_steps <- function(tr, X, Y, rng) {
  lo_t <- if (is.finite(rng[1])) val_tex(rng[1]) else "-\\infty"
  hi_t <- if (is.finite(rng[2])) val_tex(rng[2]) else "\\infty"
  why <- switch(tr,
    ratio_sum = "Since \\(X > 0\\) and \\(Y > 0\\), \\(0 < X < X + Y\\), so \\(0 < Z < 1\\).",
    ratio = "Since \\(X > 0\\) and \\(Y > 0\\), \\(Z > 0\\), and \\(Z\\) can be arbitrarily large when \\(Y\\) is small.",
    sum = sprintf("Since \\(%s\\) and \\(%s\\), \\(%s < X + Y < %s\\).", up_xy(X$sup), up_xy(Y$sup), lo_t, hi_t),
    diff = sprintf("Since \\(%s\\) and \\(%s\\), \\(%s < X - Y < %s\\).", up_xy(X$sup), up_xy(Y$sup), lo_t, hi_t))
  ends <- c(if (is.finite(rng[1])) sprintf("F_Z(z) = 0 \\text{ for } z \\le %s \\quad (Z > %s \\text{ always})", lo_t, lo_t),
            if (is.finite(rng[2])) sprintf("F_Z(z) = 1 \\text{ for } z \\ge %s \\quad (Z < %s \\text{ always})", hi_t, hi_t))
  so <- if (length(ends) == 2) "So \\(F_Z(z) = P(Z \\le z)\\) is 0 before the range and 1 after it."
        else if (length(ends) == 1 && is.finite(rng[1])) "So \\(F_Z(z) = P(Z \\le z)\\) is 0 before the range, and it never reaches 1."
        else if (length(ends) == 1) "So \\(F_Z(z) = P(Z \\le z)\\) is 1 after the range, and it is never exactly 0."
        else "The range is all of \\(\\mathbb{R}\\), so \\(F_Z\\) is never exactly 0 or 1."
  s1 <- step(paste("The range of \\(Z\\).", why, so, book_ref("cdf")),
             sprintf("\\begin{aligned} %s \\end{aligned}", paste(paste0("&", c(sprintf("R_Z = (%s, %s)", lo_t, hi_t), ends)), collapse = " \\\\ ")))
  zin <- if (!is.finite(rng[2]) && is.finite(rng[1])) sprintf("z > %s", lo_t) else if (!is.finite(rng[1]) && !is.finite(rng[2])) "all z"
         else sprintf("%s < z < %s", lo_t, hi_t)
  rew <- switch(tr,
    ratio_sum = c("\\{Z \\le z\\} &= \\left\\{\\frac{X}{X + Y} \\le z\\right\\}",
                  "&= \\{X \\le z(X + Y)\\} && \\text{multiply by } X + Y > 0 \\text{: the inequality does not turn}",
                  "&= \\{(1 - z)X \\le zY\\}",
                  "&= \\left\\{Y \\ge \\frac{1 - z}{z} X\\right\\} && \\text{divide by } z > 0 \\text{: the inequality does not turn}"),
    ratio = c("\\{Z \\le z\\} &= \\left\\{\\frac{X}{Y} \\le z\\right\\}",
              "&= \\{X \\le zY\\} && \\text{multiply by } Y > 0 \\text{: the inequality does not turn}",
              "&= \\left\\{Y \\ge \\frac{1}{z} X\\right\\} && \\text{divide by } z > 0 \\text{: the inequality does not turn}"),
    sum = c("\\{Z \\le z\\} &= \\{X + Y \\le z\\}", "&= \\{Y \\le z - X\\} && \\text{subtract } X \\text{ on both sides}"),
    diff = c("\\{Z \\le z\\} &= \\{X - Y \\le z\\}", "&= \\{Y \\ge X - z\\} && \\text{add } Y - z \\text{ on both sides}"))
  s2 <- step(sprintf("Rewrite the event \\(\\{Z \\le z\\}\\) as an inequality in \\(X\\) and \\(Y\\), one line at a time, for %s:", if (zin == "all z") "all \\(z\\)" else sprintf("\\(%s\\)", zin)),
             sprintf("\\begin{aligned} %s \\end{aligned}", paste(rew, collapse = " \\\\ ")))
  s3 <- switch(tr,
    ratio_sum = step("Write \\(c\\) for the constant in front of \\(X\\). It is positive, because \\(0 < z < 1\\):",
                     "c = \\frac{1 - z}{z} > 0, \\qquad F_Z(z) = P(Y \\ge cX)"),
    ratio = step("Write \\(c\\) for the constant in front of \\(X\\). It is positive, because \\(z > 0\\):",
                 "c = \\frac{1}{z} > 0, \\qquad F_Z(z) = P(Y \\ge cX)"),
    NULL)
  joint <- if (X$kind == "exp" && Y$kind == "exp") {
    sprintf("%s \\cdot %s = %s", X$f_tex, Y$f_tex,
            coef_tex(X$v * Y$v, sprintf("e^{%s %s %s}", coef_tex(-X$v, "x"), "-", coef_tex(Y$v, "y"))))
  } else if (X$kind == "unif" && Y$kind == "unif") {
    sprintf("%s \\cdot %s = %s", X$f_tex, Y$f_tex, val_tex(1 / (X$v * Y$v)))
  } else sprintf("%s \\cdot %s", X$f_tex, Y$f_tex)
  s4 <- step(paste("\\(X\\) and \\(Y\\) are independent, so the joint PDF is the product of the marginal PDFs",
                   book_ref("uafh_kont"), sheet_ref("uafh_generelt"), sprintf("with \\(X \\sim %s\\) and \\(Y \\sim %s\\):", X$name, Y$name)),
             sprintf("f(x, y) = f_X(x) f_Y(y) = %s \\quad \\text{for } %s, \\; %s, \\text{ and 0 otherwise}", joint, X$sup, Y$sup))
  Filter(Negate(is.null), list(s1, s2, s3, s4))
}

# De eksakte udregninger: trin 5–7 og F_Z, f_Z ---------------------------------------------------------------
# Hver returnerer list(steps, F_rows, f_rows, cdf, pdf, name, name_why, rF (R-kode til F))

# X/(X + Y) og X/Y for to Exponential: F_Z = P(Y ≥ cX) = λ₁/(λ₁ + λ₂c)
cz_exact_A_EE <- function(tr, X, Y) {
  l1 <- X$v; l2 <- Y$v; r <- l2 / l1
  s_lc <- paste(val_tex(l1), "+", coef_tex(l2, "c"))
  steps <- list(
    step("The region \\(\\{y \\ge cx\\}\\) inside \\(R_{XY}\\) with limits (see the sketch under Draw plot): \\(x\\) from 0 to \\(\\infty\\), and for each \\(x\\), \\(y\\) from \\(cx\\) to \\(\\infty\\).",
         "F_Z(z) = P(Y \\ge cX) = \\int_0^{\\infty} \\int_{cx}^{\\infty} f(x, y) \\, dy \\, dx"),
    step("The inner integral over \\(y\\). \\(f_X(x)\\) does not depend on \\(y\\), so it is moved outside:",
         sprintf("\\int_{cx}^{\\infty} %s \\, dy = \\left[-%s\\right]_{y = cx}^{\\infty} = 0 - \\left(-%s\\right) = %s",
                 Y$f_tex, cz_e(l2, "y"), cz_e(l2, "cx"), cz_e(l2, "cx"))),
    step(sprintf("The outer integral over \\(x\\). \\(%s > 0\\), because \\(c > 0\\):", s_lc),
         sprintf("\\begin{aligned} F_Z(z) &= \\int_0^{\\infty} %s \\cdot %s \\, dx = \\int_0^{\\infty} %s \\, dx \\\\ &= \\left[-\\frac{%s}{%s} e^{-(%s)x}\\right]_0^{\\infty} = \\frac{%s}{%s} \\end{aligned}",
                 X$f_tex, cz_e(l2, "cx"), coef_tex(l1, sprintf("e^{-(%s)x}", s_lc)), val_tex(l1), s_lc, s_lc, val_tex(l1), s_lc)))
  if (tr == "ratio_sum") {
    den <- cz_lin(1 - r, r)
    Ft <- cz_fr("z", den)
    mid <- sprintf("\\frac{%s}{%s + %s} = \\frac{%s}{%s + %s}", val_tex(l1), val_tex(l1), coef_tex(l2, "\\frac{1 - z}{z}"),
                   coef_tex(l1, "z"), coef_tex(l1, "z"), if (l2 == 1) "(1 - z)" else paste0(val_tex(l2), "(1 - z)"))
    steps <- c(steps, list(step("Insert \\(c = \\frac{1 - z}{z}\\), and multiply the numerator and the denominator by \\(z\\):",
                                sprintf("F_Z(z) = %s = %s", mid, Ft))))
    F_rows <- list(c("0", "z \\le 0"), c(Ft, "0 < z < 1"), c("1", "z \\ge 1"))
    f_t <- if (identical(den, "1")) val_tex(r) else sprintf("\\frac{%s}{(%s)^{2}}", val_tex(r), den)
    f_rows <- list(c(f_t, "0 < z < 1"), c("0", "\\text{otherwise}"))
    cdf <- function(z) ifelse(z <= 0, 0, ifelse(z >= 1, 1, z / ((1 - r) * z + r)))
    pdf <- function(z) ifelse(z > 0 & z < 1, r / ((1 - r) * z + r)^2, 0)
    rF <- sprintf("F <- function(z) %s * z / ((%s - %s) * z + %s)   # for 0 < z < 1", X$rpar, X$rpar, Y$rpar, Y$rpar)
    uni <- abs(r - 1) < 1e-12
    name <- if (uni) "\\text{Uniform}(0, 1)"
    why <- if (uni) paste("\\(F_Z(z) = z\\) on \\((0, 1)\\), 0 before and 1 after, is the CDF of \\(\\text{Uniform}(0, 1)\\)", paste0(book_ref("uniform"), "."))
  } else {
    den <- cz_lin(1, r)
    Ft <- cz_fr("z", den)
    steps <- c(steps, list(step("Insert \\(c = \\frac{1}{z}\\), and multiply the numerator and the denominator by \\(z\\):",
                                sprintf("F_Z(z) = \\frac{%s}{%s + \\frac{%s}{z}} = \\frac{%s}{%s + %s} = %s", val_tex(l1), val_tex(l1), val_tex(l2),
                                        coef_tex(l1, "z"), coef_tex(l1, "z"), val_tex(l2), Ft))))
    F_rows <- list(c("0", "z \\le 0"), c(Ft, "z > 0"))
    f_rows <- list(c(sprintf("\\frac{%s}{(%s)^{2}}", val_tex(r), den), "z > 0"), c("0", "z \\le 0"))
    cdf <- function(z) ifelse(z <= 0, 0, z / (z + r))
    pdf <- function(z) ifelse(z > 0, r / (z + r)^2, 0)
    rF <- sprintf("F <- function(z) %s * z / (%s * z + %s)   # for z > 0", X$rpar, X$rpar, Y$rpar)
    name <- NULL; why <- NULL
  }
  list(steps = steps, F_rows = F_rows, f_rows = f_rows, cdf = cdf, pdf = pdf, name = name, name_why = why, rF = rF)
}

# X/(X + Y) og X/Y for to Uniform: P(Y ≥ cX) med to tilfælde, efter hvor linjen y = cx forlader rektanglet
cz_exact_A_UU <- function(tr, X, Y) {
  b1 <- X$v; b2 <- Y$v; K <- 1 / (b1 * b2)
  k1 <- b1 / (2 * b2); k2 <- b2 / (2 * b1)
  inner <- cz_fr(sprintf("%s - cx", val_tex(b2)), val_tex(b1 * b2))
  inner_p <- if (top_pm(inner)) sprintf("\\left(%s\\right)", inner) else inner
  prim <- cz_fr(sprintf("%s - \\frac{c x^{2}}{2}", coef_tex(b2, "x")), val_tex(b1 * b2))
  steps <- list(
    step(sprintf("The region \\(\\{y \\ge cx\\}\\) inside the rectangle \\(R_{XY}\\) (see the sketch under Draw plot). The line \\(y = cx\\) reaches the top \\(y = %s\\) at \\(x = \\frac{%s}{c}\\). Two cases, depending on whether that is to the right or to the left of \\(x = %s\\):",
                 val_tex(b2), val_tex(b2), val_tex(b1)),
         sprintf("\\begin{aligned} &\\text{Case 1: } \\tfrac{%s}{c} \\ge %s \\;\\Leftrightarrow\\; c \\le %s: && x \\text{ from 0 to } %s, \\; y \\text{ from } cx \\text{ to } %s \\\\ &\\text{Case 2: } \\tfrac{%s}{c} < %s \\;\\Leftrightarrow\\; c > %s: && x \\text{ from 0 to } \\tfrac{%s}{c}, \\; y \\text{ from } cx \\text{ to } %s \\end{aligned}",
                 val_tex(b2), val_tex(b1), val_tex(b2 / b1), val_tex(b1), val_tex(b2), val_tex(b2), val_tex(b1), val_tex(b2 / b1),
                 val_tex(b2), val_tex(b2))),
    step("The inner integral over \\(y\\) (the same in both cases):",
         sprintf("\\int_{cx}^{%s} %s \\, dy = \\left[%s\\right]_{y = cx}^{%s} = %s", val_tex(b2), val_tex(K), cz_kv(K, "y"), val_tex(b2), inner)),
    step("The outer integral over \\(x\\) in each case:",
         sprintf("\\begin{aligned} &\\text{Case 1: } \\int_0^{%s} %s \\, dx = \\left[%s\\right]_0^{%s} = 1 - %s \\\\ &\\text{Case 2: } \\int_0^{%s/c} %s \\, dx = \\left[%s\\right]_0^{%s/c} = %s \\end{aligned}",
                 val_tex(b1), inner_p, prim, val_tex(b1), cz_kv(k1, "c"), val_tex(b2), inner_p, prim, val_tex(b2), cz_kover(k2, "c"))))
  if (tr == "ratio") {
    zs <- b1 / b2
    steps <- c(steps, list(step(sprintf("Insert \\(c = \\frac{1}{z}\\). Case 1 is \\(\\frac{1}{z} \\le %s\\), i.e. \\(z \\ge %s\\):", val_tex(b2 / b1), val_tex(zs)),
      sprintf("\\begin{aligned} &\\text{Case 1, } z \\ge %s: && F_Z(z) = 1 - %s \\cdot \\frac{1}{z} = 1 - %s \\\\ &\\text{Case 2, } 0 < z < %s: && F_Z(z) = %s \\cdot z = %s \\end{aligned}",
              val_tex(zs), val_tex(k1), cz_kover(k1, "z"), val_tex(zs), val_tex(k2), cz_kv(k2, "z")))))
    F_rows <- list(c("0", "z \\le 0"), c(cz_kv(k2, "z"), sprintf("0 < z < %s", val_tex(zs))), c(paste("1 -", cz_kover(k1, "z")), sprintf("z \\ge %s", val_tex(zs))))
    f_rows <- list(c(val_tex(k2), sprintf("0 < z < %s", val_tex(zs))), c(cz_kover(k1, "z^{2}"), sprintf("z > %s", val_tex(zs))), c("0", "z \\le 0"))
    cdf <- function(z) ifelse(z <= 0, 0, ifelse(z < zs, k2 * z, 1 - k1 / z))
    pdf <- function(z) ifelse(z <= 0, 0, ifelse(z < zs, k2, k1 / z^2))
    rF <- sprintf("F <- function(z) ifelse(z < %s / %s, %s * z / (2 * %s), 1 - %s / (2 * %s * z))   # for z > 0",
                  X$rpar, Y$rpar, Y$rpar, X$rpar, X$rpar, Y$rpar)
  } else {
    zs <- b1 / (b1 + b2)
    steps <- c(steps, list(step(sprintf("Insert \\(c = \\frac{1 - z}{z}\\). Case 1 is \\(\\frac{1 - z}{z} \\le %s\\), i.e. \\(z \\ge %s\\):", val_tex(b2 / b1), val_tex(zs)),
      sprintf("\\begin{aligned} &\\text{Case 1, } %s \\le z < 1: && F_Z(z) = 1 - %s \\cdot \\frac{1 - z}{z} \\\\ &\\text{Case 2, } 0 < z < %s: && F_Z(z) = %s \\cdot \\frac{z}{1 - z} \\end{aligned}",
              val_tex(zs), val_tex(k1), val_tex(zs), val_tex(k2)))))
    F_rows <- list(c("0", "z \\le 0"), c(sprintf("%s \\cdot \\frac{z}{1 - z}", val_tex(k2)), sprintf("0 < z < %s", val_tex(zs))),
                   c(sprintf("1 - %s \\cdot \\frac{1 - z}{z}", val_tex(k1)), sprintf("%s \\le z < 1", val_tex(zs))), c("1", "z \\ge 1"))
    f_rows <- list(c(cz_kover(k2, "(1 - z)^{2}"), sprintf("0 < z < %s", val_tex(zs))), c(cz_kover(k1, "z^{2}"), sprintf("%s < z < 1", val_tex(zs))),
                   c("0", "\\text{otherwise}"))
    cdf <- function(z) ifelse(z <= 0, 0, ifelse(z >= 1, 1, ifelse(z < zs, k2 * z / (1 - z), 1 - k1 * (1 - z) / z)))
    pdf <- function(z) ifelse(z <= 0 | z >= 1, 0, ifelse(z < zs, k2 / (1 - z)^2, k1 / z^2))
    rF <- sprintf("F <- function(z) ifelse(z < %s / (%s + %s), %s * z / (2 * %s * (1 - z)), 1 - %s * (1 - z) / (2 * %s * z))   # for 0 < z < 1",
                  X$rpar, X$rpar, Y$rpar, Y$rpar, X$rpar, X$rpar, Y$rpar)
  }
  list(steps = steps, F_rows = F_rows, f_rows = f_rows, cdf = cdf, pdf = pdf, name = NULL, name_why = NULL, rF = rF)
}

# X + Y for to Exponential: trekanten 0 < x < z, 0 < y < z − x
cz_exact_B_EE <- function(X, Y) {
  l1 <- X$v; l2 <- Y$v; same <- abs(l1 - l2) < 1e-12
  steps <- list(
    step("The region \\(\\{y \\le z - x\\}\\) inside \\(R_{XY}\\) is a triangle (see the sketch under Draw plot): \\(x\\) from 0 to \\(z\\), and for each \\(x\\), \\(y\\) from 0 to \\(z - x\\).",
         "F_Z(z) = P(Y \\le z - X) = \\int_0^{z} \\int_0^{z - x} f(x, y) \\, dy \\, dx \\quad (z > 0)"),
    step("The inner integral over \\(y\\). \\(f_X(x)\\) does not depend on \\(y\\), so it is moved outside:",
         sprintf("\\int_0^{z - x} %s \\, dy = \\left[-%s\\right]_{y = 0}^{z - x} = 1 - %s", Y$f_tex, cz_e(l2, "y"), cz_e(l2, "(z - x)"))))
  e_diff <- sprintf("e^{%s}", coef_tex(l2 - l1, "x"))
  if (same) {
    l <- l1
    steps <- c(steps, list(step("The outer integral over \\(x\\). The two exponents cancel in the second integral, because the rates are equal:",
      sprintf("\\begin{aligned} F_Z(z) &= \\int_0^{z} %s \\left(1 - %s\\right) dx = \\int_0^{z} %s \\, dx - %s \\int_0^{z} 1 \\, dx \\\\ &= \\left[-%s\\right]_0^{z} - %s \\cdot z = 1 - %s - %s \\end{aligned}",
              X$f_tex, cz_e(l, "(z - x)"), X$f_tex, coef_tex(l, cz_e(l, "z")), cz_e(l, "x"), coef_tex(l, cz_e(l, "z")), cz_e(l, "z"),
              coef_tex(l, paste0("z ", cz_e(l, "z")))))))
    Ft <- sprintf("1 - (1 + %s) %s", coef_tex(l, "z"), cz_e(l, "z"))
    f_t <- coef_tex(l^2, paste0("z ", cz_e(l, "z")))
    cdf <- function(z) ifelse(z <= 0, 0, 1 - (1 + l * z) * exp(-l * z))
    pdf <- function(z) ifelse(z > 0, l^2 * z * exp(-l * z), 0)
    rF <- sprintf("F <- function(z) 1 - (1 + %s * z) * exp(-%s * z)   # for z > 0", X$rpar, X$rpar)
    name <- sprintf("\\text{Gamma}(2, %s)", val_tex(l))
    why <- sprintf("\\(f_Z(z) = %s\\) for \\(z > 0\\) is the PDF of \\(%s\\) %s. The same follows from the sum rule %s: the sum of two independent \\(\\text{Exponential}(%s)\\) is \\(\\text{Gamma}(2, %s)\\).",
                   f_t, name, book_ref("gamma"), sheet_ref("saetning_b"), val_tex(l), val_tex(l))
  } else {
    d <- l2 - l1
    steps <- c(steps, list(step(sprintf("The outer integral over \\(x\\). Write \\(%s = %s e^{%s}\\) and collect the exponents:", cz_e(l2, "(z - x)"), cz_e(l2, "z"), coef_tex(l2, "x")),
      sprintf("\\begin{aligned} F_Z(z) &= \\int_0^{z} %s \\left(1 - %s\\right) dx = \\int_0^{z} %s \\, dx - %s \\int_0^{z} %s \\, dx \\\\ &= \\left[-%s\\right]_0^{z} - %s \\left[\\frac{%s}{%s}\\right]_0^{z} = 1 - %s - \\frac{%s}{%s}\\left(%s - %s\\right) \\end{aligned}",
              X$f_tex, cz_e(l2, "(z - x)"), X$f_tex, coef_tex(l1, cz_e(l2, "z")), e_diff, cz_e(l1, "x"), coef_tex(l1, cz_e(l2, "z")), e_diff,
              val_tex(d), cz_e(l1, "z"), val_tex(l1), val_tex(d), cz_e(l1, "z"), cz_e(l2, "z")))))
    # Positiv nævner: 1 − (λ₂e^{−λ₁z} − λ₁e^{−λ₂z})/(λ₂ − λ₁), eller ombyttet når λ₁ > λ₂
    a <- if (d > 0) c(l2, l1) else c(l1, l2); ea <- if (d > 0) c(cz_e(l1, "z"), cz_e(l2, "z")) else c(cz_e(l2, "z"), cz_e(l1, "z"))
    Ft <- sprintf("1 - \\frac{%s - %s}{%s}", coef_tex(a[1], ea[1]), coef_tex(a[2], ea[2]), val_tex(abs(d)))
    f_t <- sprintf("\\frac{%s}{%s}\\left(%s - %s\\right)", val_tex(l1 * l2), val_tex(abs(d)),
                   if (d > 0) cz_e(l1, "z") else cz_e(l2, "z"), if (d > 0) cz_e(l2, "z") else cz_e(l1, "z"))
    cdf <- function(z) ifelse(z <= 0, 0, 1 - (l2 * exp(-l1 * z) - l1 * exp(-l2 * z)) / d)
    pdf <- function(z) ifelse(z > 0, l1 * l2 * (exp(-l1 * z) - exp(-l2 * z)) / d, 0)
    rF <- sprintf("F <- function(z) 1 - (%s * exp(-%s * z) - %s * exp(-%s * z)) / (%s - %s)   # for z > 0",
                  Y$rpar, X$rpar, X$rpar, Y$rpar, Y$rpar, X$rpar)
    name <- NULL; why <- NULL
    steps <- c(steps, list(step("Collect the terms:", sprintf("F_Z(z) = %s", Ft))))
  }
  list(steps = steps, F_rows = list(c("0", "z \\le 0"), c(Ft, "z > 0")), f_rows = list(c(f_t, "z > 0"), c("0", "z \\le 0")),
       cdf = cdf, pdf = pdf, name = name, name_why = why, rF = rF)
}

# X + Y for to Uniform(0, b) med samme b: to tilfælde, z ≤ b og b < z < 2b
cz_exact_B_UU <- function(X, Y) {
  b <- X$v; bb <- val_tex(b^2); b2 <- val_tex(2 * b^2)
  prim <- sprintf("-\\frac{(z - x)^{2}}{%s}", b2)
  m2b <- cz_lin(-1, 2 * b)
  steps <- list(
    step(sprintf("The region \\(\\{y \\le z - x\\}\\) inside the square \\(R_{XY}\\) (see the sketch under Draw plot). The line \\(y = z - x\\) cuts off a triangle when \\(z \\le %s\\). When \\(%s < z < %s\\), it cuts the top \\(y = %s\\) at \\(x = z - %s\\), so the integral over \\(x\\) is split there:",
                 val_tex(b), val_tex(b), val_tex(2 * b), val_tex(b), val_tex(b)),
         sprintf("\\begin{aligned} &\\text{Case 1, } 0 < z \\le %s: && x \\text{ from 0 to } z, \\; y \\text{ from 0 to } z - x \\\\ &\\text{Case 2, } %s < z < %s: && y \\text{ from 0 to } %s \\text{ for } x < z - %s, \\text{ and to } z - x \\text{ for } x > z - %s \\end{aligned}",
                 val_tex(b), val_tex(b), val_tex(2 * b), val_tex(b), val_tex(b), val_tex(b))),
    step("The inner integrals over \\(y\\):",
         sprintf("\\int_0^{z - x} %s \\, dy = %s, \\qquad \\int_0^{%s} %s \\, dy = %s", val_tex(1 / b^2), cz_fr("z - x", bb), val_tex(b), val_tex(1 / b^2), val_tex(1 / b))),
    step(sprintf("The outer integral over \\(x\\). A primitive of \\(%s\\) is \\(%s\\):", cz_fr("z - x", bb), prim),
         sprintf("\\begin{aligned} &\\text{Case 1: } \\int_0^{z} %s \\, dx = \\left[%s\\right]_0^{z} = %s \\\\ &\\text{Case 2: } \\int_0^{z - %s} %s \\, dx + \\int_{z - %s}^{%s} %s \\, dx = %s + \\left[%s\\right]_{z - %s}^{%s} = %s + \\frac{%s - (z - %s)^{2}}{%s} = 1 - \\frac{(%s)^{2}}{%s} \\end{aligned}",
                 cz_fr("z - x", bb), prim, cz_fr("z^{2}", b2), val_tex(b), val_tex(1 / b), val_tex(b), val_tex(b), cz_fr("z - x", bb),
                 cz_fr(sprintf("z - %s", val_tex(b)), val_tex(b)), prim, val_tex(b), val_tex(b),
                 cz_fr(sprintf("z - %s", val_tex(b)), val_tex(b)), bb, val_tex(b), b2, m2b, b2)))
  F_rows <- list(c("0", "z \\le 0"), c(cz_fr("z^{2}", b2), sprintf("0 < z \\le %s", val_tex(b))),
                 c(sprintf("1 - \\frac{(%s)^{2}}{%s}", m2b, b2), sprintf("%s < z < %s", val_tex(b), val_tex(2 * b))), c("1", sprintf("z \\ge %s", val_tex(2 * b))))
  f_rows <- list(c(cz_fr("z", bb), sprintf("0 < z \\le %s", val_tex(b))), c(cz_fr(m2b, bb), sprintf("%s < z < %s", val_tex(b), val_tex(2 * b))),
                 c("0", "\\text{otherwise}"))
  cdf <- function(z) ifelse(z <= 0, 0, ifelse(z >= 2 * b, 1, ifelse(z <= b, z^2 / (2 * b^2), 1 - (2 * b - z)^2 / (2 * b^2))))
  pdf <- function(z) ifelse(z <= 0 | z >= 2 * b, 0, ifelse(z <= b, z / b^2, (2 * b - z) / b^2))
  rF <- sprintf("F <- function(z) ifelse(z <= %s, z^2 / (2 * %s^2), 1 - (2 * %s - z)^2 / (2 * %s^2))   # for 0 < z < 2 * %s",
                X$rpar, X$rpar, X$rpar, X$rpar, X$rpar)
  list(steps = steps, F_rows = F_rows, f_rows = f_rows, cdf = cdf, pdf = pdf, name = NULL,
       name_why = "The PDF is a triangle. It is not one of the special distributions in [IPSR], so give \\(F_Z\\) or \\(f_Z\\).", rF = rF)
}

# X − Y for to Exponential: tilfældene z ≥ 0 og z < 0
cz_exact_C_EE <- function(X, Y) {
  l1 <- X$v; l2 <- Y$v; s <- l1 + l2
  ez <- sprintf("e^{%s}", coef_tex(l2, "z"))
  steps <- list(
    step("The region \\(\\{y \\ge x - z\\}\\) inside \\(R_{XY}\\) (see the sketch under Draw plot). The lower limit for \\(y\\) is \\(\\max(0, x - z)\\), so the cases \\(z \\ge 0\\) and \\(z < 0\\) are different:",
         "\\begin{aligned} &\\text{Case 1, } z \\ge 0: && y \\text{ from 0 for } 0 < x < z, \\text{ and from } x - z \\text{ for } x > z \\\\ &\\text{Case 2, } z < 0: && y \\text{ from } x - z > 0 \\text{ for all } x > 0 \\end{aligned}"),
    step("The inner integrals over \\(y\\):",
         sprintf("\\int_0^{\\infty} %s \\, dy = 1, \\qquad \\int_{x - z}^{\\infty} %s \\, dy = \\left[-%s\\right]_{y = x - z}^{\\infty} = %s",
                 Y$f_tex, Y$f_tex, cz_e(l2, "y"), cz_e(l2, "(x - z)"))),
    step(sprintf("The outer integral over \\(x\\). Use \\(%s \\cdot %s = %s %s\\):", cz_e(l1, "x"), cz_e(l2, "(x - z)"), ez, cz_e(s, "x")),
         sprintf("\\begin{aligned} &\\text{Case 1: } \\int_0^{z} %s \\, dx + %s \\int_z^{\\infty} %s \\, dx = 1 - %s + %s \\cdot \\frac{%s}{%s} = 1 - \\frac{%s}{%s} %s \\\\ &\\text{Case 2: } %s \\int_0^{\\infty} %s \\, dx = %s \\cdot \\frac{1}{%s} = \\frac{%s}{%s} %s \\end{aligned}",
                 X$f_tex, coef_tex(l1, ez), cz_e(s, "x"), cz_e(l1, "z"), coef_tex(l1, ez), cz_e(s, "z"), val_tex(s), val_tex(l2), val_tex(s), cz_e(l1, "z"),
                 coef_tex(l1, ez), cz_e(s, "x"), coef_tex(l1, ez), val_tex(s), val_tex(l1), val_tex(s), ez)))
  F_rows <- list(c(sprintf("\\frac{%s}{%s} %s", val_tex(l1), val_tex(s), ez), "z < 0"),
                 c(sprintf("1 - \\frac{%s}{%s} %s", val_tex(l2), val_tex(s), cz_e(l1, "z")), "z \\ge 0"))
  f_rows <- list(c(sprintf("\\frac{%s}{%s} %s", val_tex(l1 * l2), val_tex(s), ez), "z < 0"),
                 c(sprintf("\\frac{%s}{%s} %s", val_tex(l1 * l2), val_tex(s), cz_e(l1, "z")), "z \\ge 0"))
  cdf <- function(z) ifelse(z < 0, l1 / s * exp(l2 * z), 1 - l2 / s * exp(-l1 * z))
  pdf <- function(z) ifelse(z < 0, l1 * l2 / s * exp(l2 * z), l1 * l2 / s * exp(-l1 * z))
  rF <- sprintf("F <- function(z) ifelse(z < 0, %s / (%s + %s) * exp(%s * z), 1 - %s / (%s + %s) * exp(-%s * z))",
                X$rpar, X$rpar, Y$rpar, Y$rpar, Y$rpar, X$rpar, Y$rpar, X$rpar)
  list(steps = steps, F_rows = F_rows, f_rows = f_rows, cdf = cdf, pdf = pdf, name = NULL,
       name_why = "It is not one of the special distributions in [IPSR] (it is called a Laplace distribution when the rates are equal), so give \\(F_Z\\) or \\(f_Z\\).", rF = rF)
}

cz_exact <- function(tr, X, Y) {
  ee <- X$kind == "exp" && Y$kind == "exp"; uu <- X$kind == "unif" && Y$kind == "unif"
  if (tr %in% c("ratio_sum", "ratio") && ee) return(cz_exact_A_EE(tr, X, Y))
  if (tr %in% c("ratio_sum", "ratio") && uu) return(cz_exact_A_UU(tr, X, Y))
  if (tr == "sum" && ee) return(cz_exact_B_EE(X, Y))
  if (tr == "sum" && uu && abs(X$v - Y$v) < 1e-12) return(cz_exact_B_UU(X, Y))
  if (tr == "diff" && ee) return(cz_exact_C_EE(X, Y))
  NULL
}

# Påstanden "Z har fordelingen …": læses som i Multiple choice-tjekket og sammenlignes med F_Z
cz_claim <- function(show, Fz, pts) {
  txt <- trimws(norm_math(show))
  txt <- sub("^.*~", "", txt)
  txt <- sub("^\\s*(Exp|exp)\\s*\\(", "Exponential(", txt)
  txt <- sub("^\\s*(U|Unif|unif)\\s*\\(", "Uniform(", txt)
  rv <- tryCatch(mc_build_rv(str2lang(trimws(txt))), error = function(e)
    stop(sprintf("Cannot read the distribution '%s'. Write it as e.g. Uniform(0, 1), Gamma(2, 1) or Exponential(2).", show), call. = FALSE))
  ok <- all(abs(vapply(pts, function(z) rv$p(z) - Fz(z), 0)) < 1e-6)
  list(rv = rv, ok = ok)
}

# Skitsen af området for én z-værdi
cz_plot <- function(tr, X, Y, z0) {
  L <- cz_ylim(tr, z0)
  wx <- if (is.finite(X$hi)) X$hi else max(3 / X$v, if (tr %in% c("sum", "diff")) 1.3 * abs(z0) else 0, 1)
  wy <- if (is.finite(Y$hi)) Y$hi else max(3 / Y$v, if (tr == "sum") 1.3 * z0 else 0, 1)
  lab <- switch(tr, ratio_sum = sprintf("y = %s x", fmt_txt((1 - z0) / z0)), ratio = sprintf("y = %s x", fmt_txt(1 / z0)),
                sum = sprintf("y = %s - x", fmt_txt(z0)), diff = sprintf("y = x - %s", fmt_txt(z0)))
  function() {
    op <- par(mar = c(4.2, 4.2, 1, 1)); on.exit(par(op))
    plot(NA, xlim = c(0, wx), ylim = c(0, wy), asp = 1, xlab = "", ylab = "", bty = "l", las = 1)
    title(xlab = "x", line = 2.6); mtext("y", side = 2, line = 2.8, las = 1)
    rect(0, 0, wx, wy, col = COL_FILL, border = if (is.finite(X$hi) && is.finite(Y$hi)) COL_INK else NA, lwd = 1.5)
    t <- seq(0, wx, length.out = 401)
    lo <- pmax(0, L$lo(t)); hi <- pmin(wy, L$hi(t)); keep <- lo < hi
    if (any(keep)) polygon(c(t[keep], rev(t[keep])), c(lo[keep], rev(hi[keep])), col = COL_INK, density = 14, angle = 45, border = COL_MARK, lwd = 2)
    yl <- if (tr %in% c("ratio_sum", "ratio", "diff")) L$lo(t) else L$hi(t)
    lines(t, yl, col = COL_MARK, lwd = 2, lty = 2)
    inside <- which(yl > 0 & yl < wy)
    if (length(inside)) {
      j <- inside[ceiling(length(inside) / 2)]
      text(t[j], yl[j], lab, pos = 4, cex = 0.9, col = COL_MARK)
    }
  }
}

solve_cdfz <- function(xdist, xpar, ydist, ypar, transform, show = "") {
  if (!transform %in% names(CDFZ_TRANSFORMS)) stop("Choose Z.", call. = FALSE)
  tr <- transform
  X <- cz_dist(xdist, xpar, "X", 1); Y <- cz_dist(ydist, ypar, "Y", 2)
  rng <- cz_range(tr, X, Y)
  pts <- cz_check_points(tr, X, Y, rng)
  steps <- cz_first_steps(tr, X, Y, rng)
  E <- cz_exact(tr, X, Y)
  ztex <- CDFZ_Z_TEX[[tr]]
  answers <- list()
  code <- c("N <- 1000000", sprintf("%s <- %s", X$rpar, cz_rlit(X$v)), sprintf("%s <- %s", Y$rpar, cz_rlit(Y$v)),
            sprintf("X <- %s", X$rr), sprintf("Y <- %s", Y$rr), sprintf("Z <- %s", CDFZ_TRANSFORMS[[tr]]))
  zc <- pts[2]
  inner_code <- switch(tr, ratio_sum = sprintf("1 - %s", Y$rp_code("(1 - z) / z * x")), ratio = sprintf("1 - %s", Y$rp_code("x / z")),
                       sum = Y$rp_code("z - x"), diff = sprintf("1 - %s", Y$rp_code("x - z")))
  code <- c(code, sprintf("z <- %s", cz_rlit(zc)), "mean(Z <= z)   # simulated F_Z(z)",
            sprintf("integrate(function(x) %s * %s, 0, %s)$value   # F_Z(z) as an integral",
                    X$rd("x"), if (grepl("^1 - ", inner_code)) sprintf("(%s)", inner_code) else inner_code, if (is.finite(X$hi)) X$rpar else "Inf"))
  if (is.null(E)) {
    pmsg <- switch(tr, ratio_sum = "x/(x + y) <= 1/4", ratio = "x/y <= 1/2", sum = "x + y <= 1", diff = "x - y <= 1/2")
    fx_r <- function(D, w) {
      if (D$kind == "unif") return(cz_rlit(1 / D$v))
      l <- cz_rlit(D$v)
      if (D$v == 1) sprintf("exp(-%s)", w) else sprintf("%s*exp(-%s*%s)", l, l, w)
    }
    f_r <- setdiff(c(fx_r(X, "x"), fx_r(Y, "y")), "1")
    if (!length(f_r)) f_r <- "1"
    steps <- c(steps, list(step(
      sprintf("This page cannot find \\(F_Z(z)\\) exactly for \\(X \\sim %s\\), \\(Y \\sim %s\\) and \\(Z = %s\\): the limits do not give a closed form with the rules here. Find \\(F_Z\\) at a number instead: open the Joint PDF page (5 Two variables) and type the fields below, with the number for \\(z\\) the problem gives.",
              X$name, Y$name, ztex),
      sprintf("\\begin{aligned} &f(x, y): && \\texttt{%s} \\\\ &R_{XY}: && \\texttt{%s, %s} \\\\ &P(A): && \\texttt{%s} \\end{aligned}",
              paste(f_r, collapse = "*"), X$sup, Y$sup, pmsg))))
    Fz <- function(z) cz_numeric(tr, X, Y, z)
    for (z in pts) answers <- c(answers, list(answer(sprintf("F_Z(%s)", val_tex(z)), Fz(z), exact = FALSE, rel = "\\approx")))
    if (nzchar(trimws(show))) {
      cl <- cz_claim(show, Fz, pts)
      answers <- c(answers, list(answer(sprintf("\\text{Claim: } Z \\sim %s", cl$rv$name), if (cl$ok) "\\text{true (numerically)}" else "\\text{false}", rel = ":")))
    }
    res <- new_result(answers, steps, code = code)
    res$main <- 0; res$cdf <- NULL
    return(res)
  }
  steps <- c(steps, E$steps)
  Fcases <- cases_tex(E$F_rows); fcases <- cases_tex(E$f_rows)
  steps <- c(steps, list(
    step(if (any(is.finite(rng))) "\\(F_Z\\) for all \\(z\\), with the values outside the range from step 1:" else "\\(F_Z\\) for all \\(z\\):",
         sprintf("F_Z(z) = %s", Fcases)),
    step("The PDF is the derivative of the CDF where it exists:", sprintf("f_Z(z) = F_Z'(z) = %s", fcases))))
  if (!is.null(E$name)) steps <- c(steps, list(step(E$name_why, sprintf("Z = %s \\sim %s", ztex, E$name))))
  else steps <- c(steps, list(step(E$name_why %||% "It is not one of the special distributions in [IPSR], so give \\(F_Z\\) or \\(f_Z\\) as the answer.")))
  chk <- lapply(pts, function(z) {
    num <- cz_numeric(tr, X, Y, z); ex <- E$cdf(z)
    step(NULL, sprintf("F_Z(%s) = %s \\qquad \\text{numerical double integral: } %s", val_tex(z), fmt(ex), fmt(num)))
  })
  steps <- c(steps, list(step(NULL, sub = list(summary = "Check: \\(F_Z\\) in three values of \\(z\\) against numerical integration (not part of the proof)",
                                               steps = chk))))
  answers <- list(answer("F_Z(z)", Fcases), answer("f_Z(z)", fcases))
  if (!is.null(E$name)) answers <- c(answers, list(answer("Z", E$name, rel = "\\sim")))
  if (nzchar(trimws(show))) {
    cl <- cz_claim(show, E$cdf, unique(c(pts, rng[is.finite(rng)] + c(-0.5, 0.5)[is.finite(rng)], pts * 1.7)))
    answers <- c(answers, list(answer(sprintf("\\text{Claim: } Z \\sim %s", cl$rv$name), if (cl$ok) "\\text{true}" else "\\text{false}", rel = ":")))
    steps <- c(steps, list(step(if (cl$ok)
      sprintf("\\(F_Z\\) is the CDF of \\(%s\\) for all \\(z\\), and the CDF determines the distribution %s, so \\(Z \\sim %s\\) as claimed.", cl$rv$name, book_ref("cdf"), cl$rv$name)
      else sprintf("The claim is false: \\(F_Z(%s) = %s\\), but the CDF of \\(%s\\) is \\(%s\\) there.", val_tex(pts[2]), fmt(E$cdf(pts[2])), cl$rv$name, fmt(cl$rv$p(pts[2]))))))
  }
  code <- c(code, E$rF, "F(z)")
  z0 <- switch(tr, ratio_sum = 1 / 3, ratio = pts[1], sum = if (X$kind == "unif") pts[3] else pts[2], diff = pts[3])
  res <- new_result(answers, steps, code = code, plot = cz_plot(tr, X, Y, z0),
                    plot_caption = c(sprintf("<b>The region \\(\\{Z \\le z\\}\\)</b> for the example \\(z = %s\\) is hatched. The light area is \\(R_{XY}\\) (cut off at the edge when it is unbounded).", val_tex(z0)),
                                     "The dashed line is the boundary from step 2. Draw the same sketch with a general \\(z\\) on paper."))
  res$main <- 0
  res$cdf <- E$cdf; res$pdf <- E$pdf
  res
}
