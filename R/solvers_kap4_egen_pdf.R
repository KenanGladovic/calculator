# Kapitel 4: kontinuert variabel med given PDF (eller CDF) ----------------------------
#
# consts: parametre skrevet som navne i udtrykkene (fx lambda = 2). Formlerne vises med
# symbolet, og tallene regnes med testværdien, så et symbolsk svar kan tjekkes.

bounds_tex <- function(lo, hi) c(fmt(lo), fmt(hi))

consts_tex <- function(consts) {
  paste(vapply(names(consts), function(n) paste(to_tex(as.symbol(n)), "=", fmt(consts[[n]])), ""), collapse = ",\\ ")
}

consts_step <- function(consts) {
  if (!length(consts)) return(list())
  list(step("The parameters appear as symbols in the formulas. The numbers are computed with the test values, so you can check a symbolic answer by inserting them:",
            consts_tex(consts)))
}

# Stykkevis PDF ("x + 1 if -1 < x <= 0" …): oversæt til den nuværende form, find From og To ud fra
# stykkerne, og del integralerne op ved skiftepunkterne (i den kaldende solver). Ellers uændret
use_piecewise <- function(f_expr, lo, hi, envir = parent.frame()) {
  pw <- parse_piecewise(f_expr)
  if (is.null(pw)) return(list(f_expr = f_expr, lo = lo, hi = hi, pieces = NULL))
  local_integ_breaks(pw$breaks, envir = envir)
  list(f_expr = pw$expr, lo = pw$lo, hi = pw$hi, pieces = pw$pieces)
}

# Stykkerne i rækkefølge langs x-aksen, med c sat ind
pw_sorted <- function(pieces, cval = NULL) {
  pieces <- pieces[order(vapply(pieces, `[[`, 0, "lo"))]
  lapply(pieces, function(p) {
    e <- str2lang(p$expr)
    if (!is.null(cval)) e <- do.call(substitute, list(e, list(c = snap(cval))))
    p$tex_f <- to_tex(e)
    p
  })
}

# Gaffelforskriften med "0 otherwise"
pw_cases_tex <- function(pieces, cval = NULL) {
  rows <- lapply(pw_sorted(pieces, cval), function(p) c(p$tex_f, p$tex))
  cases_tex(c(rows, list(c("0", "\\text{otherwise}"))))
}

# Integralet delt ved skiftepunkterne: ∫_{-1}^{0} x·(x + 1) dx + ∫_{0}^{1} x·x dx
pw_int_tex <- function(pieces, mult = "", cval = NULL) {
  paste(vapply(pw_sorted(pieces, cval), function(p) {
    body <- if (nzchar(mult) && top_pm(p$tex_f)) sprintf("(%s)", p$tex_f) else p$tex_f
    sprintf("\\int_{%s}^{%s} %s%s\\,dx", fmt(p$lo), fmt(p$hi), mult, body)
  }, ""), collapse = " + ")
}

# Byg tætheden: finder c hvis udtrykket indeholder c. pieces: stykkerne fra use_piecewise()
build_density <- function(f_expr, lo, hi, consts = list(), pieces = NULL) {
  if (lo >= hi) stop("The lower limit must be less than the upper limit.", call. = FALSE)
  has_c <- expr_has_var(f_expr, "c")
  f1 <- make_fun(f_expr, "x", c(list(c = 1), consts))
  steps <- list()
  cval <- NULL
  b <- bounds_tex(lo, hi)
  ftex <- to_tex(str2lang(f_expr))
  if (!is.null(pieces)) {
    steps <- c(steps, list(step(sprintf("The PDF piece by piece. From and To are found from the pieces: \\(%s\\) and \\(%s\\).", b[1], b[2]),
                                paste0("f_X(x) = ", pw_cases_tex(pieces)))))
  }
  if (has_c) {
    f2 <- make_fun(f_expr, "x", c(list(c = 2), consts))
    probe <- seq(if (is.finite(lo)) lo else -5, if (is.finite(hi)) hi else 5, length.out = 7)[2:6]
    if (max(abs(f2(probe) - 2 * f1(probe))) > 1e-9 * max(1, abs(f1(probe)))) {
      stop("c must appear as a constant factor, e.g. c*x^2.", call. = FALSE)
    }
    I <- integ(f1, lo, hi)
    if (I <= 0) stop("The integral of the expression (with c = 1) is not positive.", call. = FALSE)
    cval <- 1 / I
    int_c <- if (is.null(pieces)) tpl("\\int_{`lo`}^{`hi`} `f` \\,dx", lo = b[1], hi = b[2], f = ftex) else pw_int_tex(pieces)
    steps <- c(steps, list(step("A PDF must integrate to 1. Take c outside the integral and solve:",
      tpl("`int` = c \\cdot `I` = 1 \\;\\Rightarrow\\; c = \\frac{1}{`I`} = `c`", int = int_c, I = I, c = cval))))
  }
  f <- make_fun(f_expr, "x", c(list(c = if (is.null(cval)) 1 else cval), consts))
  fs <- function(x) ifelse(x >= lo & x <= hi, f(x), 0)
  grid <- seq(if (is.finite(lo)) lo else -50, if (is.finite(hi)) hi else 50, length.out = 2001)
  if (any(f(grid) < -1e-10, na.rm = TRUE)) stop("The PDF is negative somewhere in the interval. A PDF must be ≥ 0.", call. = FALSE)
  tot <- integ(f, lo, hi)
  if (abs(tot - 1) > 1e-6) {
    stop(sprintf("The PDF integrates to %s, not 1. Write a constant c in the expression if it must be found.", fmt_txt(tot)), call. = FALSE)
  }
  list(f = f, fs = fs, cval = cval, steps = steps, lo = lo, hi = hi, ftex = ftex, b = b, f_expr = f_expr, pieces = pieces)
}

# Lille figur til trinnet med definitionen: PDF'en med arealet til venstre for et x i (a, b) skraveret.
# Ren SVG (ingen R-grafik og intet netværk). Arealet er både lyst fyldt og skraveret, så det ses i sort-hvid
pdf_area_svg <- function(fs, lo, hi, plo, phi, x0) {
  W <- 260; H <- 124; ml <- 12; mr <- 12; mt <- 22; mb <- 24
  pad <- 0.12 * (phi - plo)
  xa <- if (is.finite(lo)) plo - pad else plo; xb <- if (is.finite(hi)) phi + pad else phi
  xs <- seq(xa, xb, length.out = 241)
  ys <- vapply(xs, function(z) { v <- suppressWarnings(fs(z)); if (is.finite(v)) v else NA_real_ }, 0)
  ys[is.na(ys)] <- 0
  ymax <- stats::quantile(ys, 0.99, names = FALSE)
  if (!is.finite(ymax) || ymax <= 0) ymax <- max(ys, 1e-9)
  ys <- pmin(ys, ymax * 1.05)
  px <- function(x) ml + (x - xa) / (xb - xa) * (W - ml - mr)
  py <- function(y) H - mb - y / (ymax * 1.05) * (H - mt - mb)
  pts <- function(x, y) paste(sprintf("%.1f,%.1f", px(x), py(y)), collapse = " ")
  inside <- xs <= x0
  xl <- c(xs[inside], x0); yl <- c(ys[inside], fs(x0))
  area <- sprintf("%s %.1f,%.1f %.1f,%.1f", pts(xl, yl), px(x0), py(0), px(xa), py(0))
  tick <- function(v, lab) sprintf(paste0('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="%s"/>',
                                          '<text x="%.1f" y="%.1f" text-anchor="middle">%s</text>'),
                                   px(v), py(0), px(v), py(0) + 4, COL_MUTED, px(v), H - 8, lab)
  ticks <- c(if (is.finite(lo)) tick(lo, fmt_txt(lo)), if (is.finite(hi)) tick(hi, fmt_txt(hi)))
  paste0(
    sprintf('<svg class="cdf-area" viewBox="0 0 %d %d" width="%d" height="%d" role="img" aria-label="The PDF with the area to the left of x shaded. The shaded area is F(x).">', W, H, W, H),
    sprintf('<defs><pattern id="cdf-hatch" patternUnits="userSpaceOnUse" width="6" height="6" patternTransform="rotate(45)"><line x1="0" y1="0" x2="0" y2="6" stroke="%s" stroke-width="1.2"/></pattern></defs>', COL_INK),
    sprintf('<rect width="%d" height="%d" fill="#FFFFFF"/>', W, H),
    sprintf('<polygon points="%s" fill="%s"/><polygon points="%s" fill="url(#cdf-hatch)"/>', area, COL_FILL, area),
    sprintf('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="%s"/>', px(xa), py(0), px(xb), py(0), COL_MUTED),
    sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="2"/>', pts(xs, ys), COL_INK),
    sprintf('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="%s" stroke-width="1.5"/>', px(x0), py(0), px(x0), py(fs(x0)), COL_INK),
    sprintf('<g font-size="11" fill="%s" font-family="system-ui, sans-serif">%s', COL_MUTED, paste(ticks, collapse = "")),
    sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-style="italic" fill="%s">x</text>', px(x0), H - 8, COL_INK),
    sprintf('<text x="%d" y="14">shaded area = F(x), curve = f(x)</text></g></svg>', ml))
}

NUM_WORDS <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")

# Udledningen af CDF'en i syv trin: (1) definitionen med figuren, (2) hvorfor der deles op, (3)–(5) ét tilfælde
# før PDF'en, ét pr. stykke (arealet fra de tidligere stykker lægges til) og ét efter, (6) gaffelforskriften,
# (7) kontrollen. Stamfunktionerne kommer fra antiderivative() (Kiderlens integrationsregler med prøve), og
# "Recognize the distribution" og reglerne foldes ind under det første stykke. Ændrer ingen resultater:
# svaret F_X(x) er stadig rec$F_tex. Uden pæn stamfunktion vises kun det opstillede integral.
cdf_steps <- function(dens, rec = NULL, Fn, plo, phi) {
  lo <- dens$lo; hi <- dens$hi; B <- dens$b
  sub_c <- function(e) if (is.null(dens$cval)) e else do.call(substitute, list(e, list(c = snap(dens$cval))))
  pcs <- if (length(dens$pieces)) lapply(pw_sorted(dens$pieces), function(p) list(lo = p$lo, hi = p$hi, e = sub_c(str2lang(p$expr)), cond = p$tex))
         else list(list(lo = lo, hi = hi, e = sub_c(str2lang(dens$f_expr)), cond = NULL))
  to_t <- function(ex) do.call(substitute, list(ex, list(x = as.symbol("t"))))
  ivl <- function(a, b) if (is.finite(a) && is.finite(b)) tpl("`a` < x < `b`", a = fmt(a), b = fmt(b))
                        else if (is.finite(a)) tpl("x > `a`", a = fmt(a)) else if (is.finite(b)) tpl("x < `b`", b = fmt(b)) else "x \\in \\mathbb{R}"
  for (k in seq_along(pcs)) if (is.null(pcs[[k]]$cond)) pcs[[k]]$cond <- ivl(pcs[[k]]$lo, pcs[[k]]$hi)
  steps <- list()

  # (1) Definitionen
  x0 <- if (is.finite(lo) && is.finite(hi)) lo + 0.7 * (hi - lo) else find_quantile(Fn, 0.6, lo, hi)
  s1 <- step(paste("Definition of the CDF", book_ref("pdf") |> paste0(":"), "the area under the PDF to the left of \\(x\\).",
                   "The integration variable is called \\(t\\), because \\(x\\) is already used as the upper limit: \\(t\\) runs along the axis from \\(-\\infty\\) up to \\(x\\)."),
             "F_X(x) = P(X \\le x) = \\int_{-\\infty}^{x} f_X(t)\\,dt")
  s1$figure <- pdf_area_svg(dens$fs, lo, hi, plo, phi, x0)
  steps <- c(steps, list(s1))

  # De tilfælde, x kan ligge i: før, hvert stykke (og huller mellem stykkerne) og efter
  cases <- list()
  if (is.finite(lo)) cases <- c(cases, list(list(kind = "before", cond = tpl("x \\le `a`", a = B[1]))))
  prev <- lo
  for (k in seq_along(pcs)) {
    p <- pcs[[k]]
    if (k > 1 && p$lo > prev + 1e-12) cases <- c(cases, list(list(kind = "gap", lo = prev, hi = p$lo, cond = ivl(prev, p$lo))))
    cases <- c(cases, list(c(p, list(kind = "piece", k = k))))
    prev <- p$hi
  }
  if (is.finite(hi)) cases <- c(cases, list(list(kind = "after", cond = tpl("x \\ge `b`", b = B[2]))))

  # (2) Hvorfor der deles op
  n <- length(cases)
  why <- if (length(pcs) > 1) sprintf("\\(f_X\\) has its own formula on each piece and is 0 outside \\((%s, %s)\\), so there are %s cases, depending on where \\(x\\) lies. On each piece, the area from the earlier pieces is added.", B[1], B[2], NUM_WORDS[n] %||% as.character(n))
         else if (n == 1) "\\(f_X\\) is given by one formula on the whole real line, so there is only one case."
         else sprintf("\\(f_X\\) is 0 outside \\((%s, %s)\\), so there are %s cases, depending on where \\(x\\) lies.", B[1], B[2], NUM_WORDS[n])
  steps <- c(steps, list(step(why, paste(vapply(cases, `[[`, "", "cond"), collapse = ", \\qquad "))))

  # (3)–(5) Tilfældene
  rows <- list(); allG <- TRUE; checks <- character(); first_piece <- TRUE
  for (ci in seq_along(cases)) {
    cs <- cases[[ci]]
    lab <- sprintf("Case %d, \\(%s\\):", ci, cs$cond)
    if (cs$kind == "before") {
      steps <- c(steps, list(step(paste(lab, "no area yet. The PDF is 0 to the left of", paste0("\\(", B[1], "\\),"), "and the integral of 0 is 0."),
                                  "F_X(x) = \\int_{-\\infty}^{x} 0\\,dt = 0")))
      rows <- c(rows, list(c("0", cs$cond)))
    } else if (cs$kind == "gap") {
      A <- snap(Fn(cs$lo))
      steps <- c(steps, list(step(paste(lab, "no new area, because the PDF is 0 here. The area so far is kept."),
                                  tpl("F_X(x) = \\int_{-\\infty}^{`a`} f_X(t)\\,dt + \\int_{`a`}^{x} 0\\,dt = `A`", a = fmt(cs$lo), A = val_tex(A)))))
      rows <- c(rows, list(c(val_tex(A), cs$cond)))
    } else if (cs$kind == "after") {
      steps <- c(steps, list(step(paste(lab, "all of the area. The PDF is 0 to the right of", paste0("\\(", B[2], "\\),"), "so nothing more is added."),
                                  tpl("F_X(x) = \\int_{`a`}^{`b`} f_X(t)\\,dt + \\int_{`b`}^{x} 0\\,dt = 1 + 0 = 1", a = B[1], b = B[2]))))
      rows <- c(rows, list(c("1", cs$cond)))
    } else {
      pl <- cs$lo; e <- cs$e; f_t <- to_tex(to_t(e)); plt <- fmt(pl)
      if (top_pm(f_t)) f_t <- sprintf("(%s)", f_t)
      A <- if (cs$k == 1) 0 else snap(Fn(pl))
      head <- if (cs$k > 1) tpl("F_X(x) = \\int_{-\\infty}^{`p`} f_X(t)\\,dt + \\int_{`p`}^{x} `f`\\,dt", p = plt, f = f_t)
              else if (is.finite(pl)) tpl("F_X(x) = \\int_{-\\infty}^{`p`} 0\\,dt + \\int_{`p`}^{x} `f`\\,dt", p = plt, f = f_t)
              else tpl("F_X(x) = \\int_{-\\infty}^{x} `f`\\,dt", f = f_t)
      part <- if (cs$k > 1) sprintf("part of the area: the pieces to the left give \\(F_X(%s) = %s\\), and the area from \\(%s\\) up to \\(x\\) is added.", plt, val_tex(A), plt)
              else "part of the area: integrate the PDF from the lower limit up to \\(x\\)."
      AD <- tryCatch(antiderivative(e), error = function(z) NULL)
      G <- AD$F
      Gval <- function(v) suppressWarnings(tryCatch(as.numeric(eval(G, list(x = v))), error = function(z) NA_real_))
      Ga <- if (is.null(G)) NA else if (is.finite(pl)) Gval(pl) else {
        g1 <- Gval(-50); g2 <- Gval(-100)
        if (is.finite(g1) && is.finite(g2) && abs(g1 - g2) < 1e-9) snap(g2) else NA
      }
      fold <- c(if (first_piece && !is.null(rec)) list(step(paste("Recognize the distribution:", rec$why,
                  "(Found by comparing the PDF with the special distributions at 25 points.)"),
                  paste0(if (!is.null(rec$f_tex)) paste0("f_X(x) = ", rec$f_tex, " \\;\\Rightarrow\\; ") else "X \\sim ", rec$name))),
                if (is.finite(Ga)) AD$steps)
      first_piece <- FALSE
      if (!is.finite(Ga)) {
        allG <- FALSE
        s <- step(paste(lab, part, "The rules from the overview of integration rules find no antiderivative, so the integral is only set up here."), head)
      } else {
        G_t <- to_tex(to_t(G)); Gx <- to_tex(G)
        Ga_tex <- if (is.finite(pl)) val_tex(Ga) else sprintf("\\lim_{t \\to -\\infty} %s", G_t)
        minus_Ga <- if (Ga < 0) sprintf(" - (%s)", val_tex(Ga)) else sprintf(" - %s", val_tex(Ga))
        Apre <- if (cs$k > 1) paste0(val_tex(A), " + ") else ""
        R <- s_add(G, num_expr(A - Ga))
        parts <- c(paste0(Apre, tpl("\\left[`G`\\right]_{`p`}^{x}", G = G_t, p = plt)),
                   if (!is.finite(pl)) paste0(Gx, " - ", Ga_tex), paste0(Apre, Gx, minus_Ga), to_tex(R))
        s <- step(paste(lab, part, tpl("An antiderivative is \\(G(t) = `G`\\):", G = G_t)),
                  paste(c(head, unique(parts)), collapse = " = "))
        rows <- c(rows, list(c(to_tex(R), cs$cond)))
        checks <- c(checks, paste0("\\frac{d}{dx}\\Big(", to_tex(R), "\\Big) = ", to_tex(e)))
        cs$R <- R
      }
      if (length(fold)) s$sub <- list(summary = if (!is.null(rec)) "The distribution and the integration rules used" else "The integration rules used", steps = fold)
      steps <- c(steps, list(s))
      if (!is.null(cs$R)) cases[[ci]]$R <- cs$R
    }
  }

  # Formlerne tjekkes mod den numeriske CDF, før de vises (ellers vises svaret som før)
  if (allG) {
    Rs <- Filter(Negate(is.null), lapply(cases, `[[`, "R"))
    pc <- Filter(function(cs) cs$kind == "piece", cases)
    ok <- all(vapply(pc, function(cs) {
      a <- if (is.finite(cs$lo)) cs$lo else cs$hi - 5; b <- if (is.finite(cs$hi)) cs$hi else cs$lo + 5
      if (!is.finite(a)) a <- -5; if (!is.finite(b)) b <- 5
      z <- seq(a, b, length.out = 7)[2:6]
      v <- vapply(z, function(x) suppressWarnings(as.numeric(eval(cs$R, list(x = x)))), 0)
      all(is.finite(v)) && max(abs(v - vapply(z, Fn, 0))) < 1e-6
    }, TRUE))
    if (!ok || length(Rs) != length(pc)) allG <- FALSE
  }

  # (6) Den samlede gaffelforskrift
  if (allG) {
    steps <- c(steps, list(step("All cases together: the CDF is", paste0("F_X(x) = ", cases_tex(rows)))))
  } else if (!is.null(rec)) {
    steps <- c(steps, list(step("All cases together: the CDF is", paste0("F_X(x) = ", rec$F_tex))))
  } else {
    r2 <- list(c(tpl("\\int_{`lo`}^{x} f_X(t)\\,dt", lo = B[1]),
                 if (is.finite(hi)) tpl("`lo` \\le x < `hi`", lo = B[1], hi = B[2]) else tpl("x \\ge `lo`", lo = B[1])))
    if (is.finite(lo)) r2 <- c(list(c("0", tpl("x < `lo`", lo = B[1]))), r2)
    if (is.finite(hi)) r2 <- c(r2, list(c("1", tpl("x \\ge `hi`", hi = B[2]))))
    steps <- c(steps, list(step(
      "All cases together. The PDF does not look like a special distribution, so the integral must be solved by hand. The table below gives values to check the answer with.",
      paste0("F_X(x) = ", cases_tex(r2)))))
  }

  # (7) Kontrol
  if (allG) {
    ends <- c(if (is.finite(lo)) tpl("F_X(`lo`) = 0", lo = B[1]) else "\\lim_{x \\to -\\infty} F_X(x) = 0",
              if (is.finite(hi)) tpl("F_X(`hi`) = 1", hi = B[2]) else "\\lim_{x \\to \\infty} F_X(x) = 1")
    steps <- c(steps, list(step("Check, not needed in the answer: differentiating gives the PDF back, and \\(F_X\\) goes from 0 to 1.",
                                paste0(paste(checks, collapse = ", \\qquad "), ", \\qquad ", paste(ends, collapse = ", \\quad ")))))
  }
  steps
}

# Spørgsmålet Cov(U, V) med U og V skrevet i x: Cov = E[UV] − E[U]E[V], hver middelværdi med LOTUS.
# Integralerne deles, hvor tætheden (stykkerne) eller en |·| skifter regel, i trinnene og i beregningen
cov_question <- function(U_txt, V_txt, dens, consts = list()) {
  lo <- dens$lo; hi <- dens$hi; f <- dens$f
  Ue <- str2lang(U_txt); Ve <- str2lang(V_txt)
  kinks <- abs_breaks(list(Ue, Ve), lo, hi, consts)
  local_integ_breaks(sort(unique(c(INTEG_STATE$breaks, kinks))))
  # Tætheden som TeX på et delinterval: stykkets udtryk, eller hele udtrykket med c sat ind
  f_plain <- {
    e <- str2lang(dens$f_expr)
    if (!is.null(dens$cval)) e <- do.call(substitute, list(e, list(c = snap(dens$cval))))
    to_tex(e)
  }
  pieces <- if (length(dens$pieces)) pw_sorted(dens$pieces, dens$cval)
  f_on <- function(m) {
    if (is.null(pieces)) return(f_plain)
    for (p in pieces) if (m > p$lo && m < p$hi) return(p$tex_f)
    NULL
  }
  ends <- sort(unique(c(lo, kinks, unlist(lapply(pieces, function(p) c(p$lo, p$hi))), hi)))
  ends <- ends[ends >= lo & ends <= hi]
  wrap <- function(t) if (top_pm(t)) sprintf("(%s)", t) else t
  int_tex <- function(g_tex) {
    parts <- character()
    for (i in seq_along(ends)[-1]) {
      a <- ends[i - 1]; b <- ends[i]
      m <- if (is.finite(a) && is.finite(b)) (a + b) / 2 else if (is.finite(a)) a + 1 else b - 1
      ft <- f_on(m)
      if (!is.null(ft)) parts <- c(parts, sprintf("\\int_{%s}^{%s} %s \\cdot %s\\,dx", fmt(a), fmt(b), g_tex, wrap(ft)))
    }
    paste(parts, collapse = " + ")
  }
  mean_of <- function(e) integ_or_inf(function(x) make_fun(paste(deparse(e), collapse = ""), "x", consts)(x) * f(x), lo, hi)
  UVe <- call("*", Ue, Ve)
  EU <- mean_of(Ue); EV <- mean_of(Ve); EUV <- mean_of(UVe)
  Ut <- var_tex(U_txt); Vt <- var_tex(V_txt); UVt <- up_xy(to_tex(UVe))
  ux <- wrap(to_tex(Ue)); vx <- wrap(to_tex(Ve))
  vt <- function(v) if (is.finite(v)) val_tex(v) else "\\text{does not exist}"
  lotus <- function(name, g_tex, v) {
    step(NULL, sprintf("E[%s] = %s = %s", name, int_tex(g_tex), vt(v)))
  }
  lbl <- sprintf("\\operatorname{Cov}(%s, %s)", Ut, Vt)
  steps <- list(
    step(paste("Covariance", book_ref("kovarians"), "Use \\(\\operatorname{Cov}(U, V) = E[UV] - E[U]E[V]\\):"),
         sprintf("%s = E[%s] - E[%s]\\,E[%s]", lbl, UVt, Ut, Vt)),
    step(paste("The three expected values with LOTUS", book_ref("kont_forv"),
               if (length(kinks) || length(pieces) > 1) "The integrals are split where the PDF or \\(|x|\\) changes rule:" else ":"),
         sprintf("E[%s] = %s = %s", UVt, int_tex(paste(ux, "\\cdot", vx)), vt(EUV))),
    lotus(Ut, ux, EU), lotus(Vt, vx, EV))
  ok <- is.finite(EU) && is.finite(EV) && is.finite(EUV)
  pv <- function(v) if (v < 0) sprintf("\\left(%s\\right)", val_tex(v)) else val_tex(v)
  cv <- if (ok) EUV - EU * EV
  steps <- c(steps, list(if (ok) {
    step("Insert:", sprintf("%s = %s - %s \\cdot %s = %s", lbl, val_tex(EUV), pv(EU), pv(EV), val_tex(cv)))
  } else {
    step("One of the expected values does not exist (the integral diverges), so the covariance does not exist:",
         sprintf("%s\\ \\text{does not exist}", lbl))
  }))
  line <- function(nm, e, v) {
    if (is.finite(v)) sprintf("%-3s <- integrate(function(x) %s * f(x), lo, hi)$value", nm, e)
    else sprintf("# %s does not exist: the integral diverges", nm)
  }
  code <- c(line("EU", sprintf("(%s)", U_txt), EU), line("EV", sprintf("(%s)", V_txt), EV),
            line("EUV", sprintf("(%s) * (%s)", U_txt, V_txt), EUV), if (ok) "EUV - EU * EV   # Cov(U, V)")
  list(steps = steps, answer = answer(lbl, if (ok) cv else "\\text{does not exist}"), code = code)
}

COV_INDEP_NOTE <- paste("\\(U\\) and \\(V\\) are both functions of \\(X\\), so they are usually not independent.",
                        "\\(\\operatorname{Cov}(U, V) = 0\\) only means that they are uncorrelated: it does not mean that they are independent",
                        "(e.g. \\(X\\) and \\(|X|\\) for \\(X \\sim \\text{Uniform}(-1, 1)\\)).")

find_quantile <- function(Fn, u, lo, hi) {
  L <- if (is.finite(lo)) lo else { l <- -1; while (Fn(l) > u) l <- l * 2; l }
  H <- if (is.finite(hi)) hi else { h <- 1; while (Fn(h) < u) h <- h * 2; h }
  uniroot(function(z) Fn(z) - u, c(L, H), tol = 1e-10)$root
}

# Hændelse i x som tekst til mellemregningerne: {x : x > 1/2} = (1/2, 1)
event_tex <- function(expr, iv) {
  sprintf("\\{x : %s\\} = %s", to_tex(str2lang(expr)), intervals_tex(iv))
}

# questions: liste af list(type, a, b) som i kapitel 3. Typerne er
#   "point": F(x) i x = a        "interval": P(a < X < b)     "quantile": fraktil q = a
#   "eg": E[g(X)] og Var(g(X))   "prob": P(A)                  "cond": P(A | B)
# Uden questions bruges de gamle argumenter x0, a, b, q, g_expr, event_expr og cond_expr.
solve_custom_cont <- function(f_expr, lo, hi, x0 = NA, a = NA, b = NA, q = NA, g_expr = "",
                              event_expr = "", cond_expr = "", consts = list(), check_expr = "",
                              questions = NULL) {
  # Spørgsmålene om et punkt, et interval og en fraktil bruger de samme beregninger som før
  numq <- function(s, what) if (is.null(s) || !nzchar(trimws(s))) NA else parse_num_c(s, what, consts)
  extra_q <- list()
  for (qq in questions %||% list()) {
    switch(qq$type,
      point = if (is.na(x0)) x0 <- numq(qq$a, "x"),
      interval = if (is.na(a)) { a <- numq(qq$a, "a"); b <- numq(qq$b, "b") },
      quantile = if (is.na(q)) q <- numq(qq$a, "q"),
      extra_q <- c(extra_q, list(qq)))
  }
  pw <- use_piecewise(f_expr, lo, hi)
  f_expr <- pw$f_expr; lo <- pw$lo; hi <- pw$hi
  dens <- build_density(f_expr, lo, hi, consts, pieces = pw$pieces)
  f <- dens$f; B <- dens$b
  steps <- c(consts_step(consts), dens$steps)
  Fn <- function(t) if (t <= lo) 0 else integ(f, lo, min(t, hi))
  # E[g(X)] som ét integral, eller delt ved skiftepunkterne for en stykkevis PDF
  lotus_tex <- function(mult, f_tex) {
    if (is.null(pw$pieces)) tpl("\\int_{`lo`}^{`hi`} `m``f` \\,dx", lo = B[1], hi = B[2], m = mult, f = f_tex)
    else pw_int_tex(pw$pieces, mult, dens$cval)
  }

  EX <- integ_or_inf(function(x) x * f(x), lo, hi)
  EX2 <- integ_or_inf(function(x) x^2 * f(x), lo, hi)
  V <- if (is.finite(EX) && is.finite(EX2)) EX2 - EX^2 else Inf
  moment_steps <- list(
    step(paste("Expected value", book_ref("kont_forv")) |> paste0(":"),
         tpl("E[X] = \\int_{`lo`}^{`hi`} x \\cdot f_X(x)\\,dx = `int` = `v`", lo = B[1], hi = B[2],
             int = lotus_tex("x \\cdot ", if (is.null(dens$cval)) dens$ftex else sub("\\bc\\b", fmt(dens$cval), dens$ftex)), v = EX)),
    step("Second moment:", tpl("E[X^2] = \\int_{`lo`}^{`hi`} x^2 f_X(x)\\,dx = `int``v`", lo = B[1], hi = B[2],
                               int = if (is.null(pw$pieces)) "" else paste0(pw_int_tex(pw$pieces, "x^2 \\cdot ", dens$cval), " = "), v = EX2)),
    step("Variance. The definition \\(\\operatorname{Var}(X) = E[(X - \\mu_X)^2]\\) is rewritten as the computational formula:",
         tpl("\\operatorname{Var}(X) = E\\big[(X - \\mu_X)^2\\big] = E[X^2] - (E[X])^2 = `a` - `b`^2 = `v`, \\quad \\sigma = `s`",
                                             a = EX2, b = fmtp(EX), v = V, s = sqrt(max(V, 0))))
  )
  answers <- list()
  if (!is.null(dens$cval)) answers <- c(answers, list(answer("c", dens$cval)))
  answers <- c(answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", V),
                             answer("\\sigma_X", sqrt(max(V, 0)), exact = FALSE)))
  cdef <- if (is.null(dens$cval)) "" else sprintf(", c = %s", rnum(dens$cval))
  pdef <- if (length(consts)) paste0(", ", paste(sprintf("%s = %s", names(consts), rnum(unlist(consts))), collapse = ", ")) else ""
  code <- c(sprintf("f <- function(x%s%s) %s", cdef, pdef, f_expr),
            sprintf("lo <- %s; hi <- %s", rnum(lo), rnum(hi)))
  if (!is.null(dens$cval)) code <- c(code,
                                     sprintf("# c found as 1 / integrate(function(x) f(x, c = 1), lo, hi)$value"))
  code <- c(code, "EX  <- integrate(function(x) x * f(x), lo, hi)$value",
            "EX2 <- integrate(function(x) x^2 * f(x), lo, hi)$value", "VarX <- EX2 - EX^2")

  # Fordelingsfunktionen: genkend en standardfordeling (svaret F_X(x)), og udled den i syv trin.
  # E[X], E[X²] og Var(X) bruges ikke i udledningen, så de står bagefter i deres egen foldede gruppe
  rec <- if (!length(consts) && is.finite(V)) recognize_density(f, lo, hi, EX, V) else NULL
  plo <- if (is.finite(lo)) lo else find_quantile(Fn, 0.001, lo, hi)
  phi <- if (is.finite(hi)) hi else find_quantile(Fn, 0.999, lo, hi)
  steps <- c(steps, cdf_steps(dens, rec, Fn, plo, phi),
             list(step(NULL, sub = list(summary = "Expected value, second moment and variance: \\(E[X]\\), \\(E[X^2]\\) and \\(\\operatorname{Var}(X)\\)",
                                        steps = moment_steps))))
  if (!is.null(rec) && !is.null(rec$r_code)) code <- c(code, sprintf("# X ~ %s, so F(x) is: %s", gsub("\\\\text\\{|\\}|\\\\", "", rec$name), rec$r_code))

  if (!is.na(x0)) {
    v <- Fn(x0)
    steps <- c(steps, list(step("The CDF at \\(x\\):", tpl("F_X(`x`) = P(X \\le `x`) = \\int_{`lo`}^{`x`} f_X(t)\\,dt = `v`", x = x0, lo = B[1], v = v))))
    answers <- c(answers, list(answer(tpl("F_X(`x`)", x = x0), v)))
    code <- c(code, sprintf("integrate(f, lo, %s)$value   # F(%s)", rnum(x0), rnum(x0)))
  }
  if (!is.na(a) && !is.na(b)) {
    if (a > b) stop("a must be less than b.", call. = FALSE)
    v <- integ(f, max(a, lo), min(b, hi))
    if (max(a, lo) >= min(b, hi)) v <- 0
    steps <- c(steps, list(step("Probability of an interval = the area under the PDF:", tpl("P(`a` < X < `b`) = \\int_{`a`}^{`b`} f_X(x)\\,dx = `v`", a = a, b = b, v = v))))
    ex <- if (!is.null(rec) && is.function(rec$interval) && v > 0) rec$interval(a, b)
    if (!is.null(ex)) steps <- c(steps, list(step("With the CDF from before, in exact form:", ex$step)))
    answers <- c(answers, list(answer(tpl("P(`a` < X < `b`)", a = a, b = b), v, exact_tex = ex$tex)))
    code <- c(code, sprintf("integrate(f, %s, %s)$value", rnum(max(a, lo)), rnum(min(b, hi))))
  }
  if (!is.na(q)) {
    if (q <= 0 || q >= 1) stop("q must lie strictly between 0 and 1.", call. = FALSE)
    v <- find_quantile(Fn, q, lo, hi)
    steps <- c(steps, list(step(if (q == 0.5) paste("A median \\(m\\) satisfies \\(P(X \\le m) \\ge \\tfrac12\\) and \\(P(X \\ge m) \\ge \\tfrac12\\)", sheet_ref("median"),
                                                     "For a continuous variable this means that \\(m\\) solves \\(F(m) = 1/2\\):") else "The quantile solves \\(F(x) = q\\):",
                                tpl("\\int_{`lo`}^{x} f_X(t)\\,dt = `q` \\;\\Rightarrow\\; x = `v`", lo = B[1],
                                    q = q, v = v))))
    answers <- c(answers, list(answer(if (q == 0.5) "\\text{median}" else tpl("x_{`q`}", q = q), v, exact = FALSE)))
    code <- c(code, sprintf("uniroot(function(x) integrate(f, lo, x)$value - %s, c(lo, hi))$root", rnum(q)))
  }
  if (nzchar(trimws(g_expr))) {
    g <- make_fun(g_expr, "x", consts)
    EG <- integ(function(x) g(x) * f(x), lo, hi)
    steps <- c(steps,
               list(step("LOTUS: \\(E[g(X)] = \\int g(x) f(x)\\,dx\\) (without first finding the distribution of \\(g(X)\\)):",
                                tpl("E[`g`] = \\int_{`lo`}^{`hi`} `g` \\cdot f_X(x)\\,dx = `v`",
                                    g = to_tex(str2lang(g_expr)), lo = B[1], hi = B[2], v = EG))))
    answers <- c(answers, list(answer("E[g(X)]", EG)))
    code <- c(code, sprintf("integrate(function(x) (%s) * f(x), lo, hi)$value", g_expr))
  }

  # Hændelse A og betingelse B, skrevet som betingelser i x
  has_A <- nzchar(trimws(event_expr)); has_B <- nzchar(trimws(cond_expr))
  if (has_A || has_B) {
    IA <- if (has_A) event_intervals(event_expr, lo, hi, consts)
    IB <- if (has_B) event_intervals(cond_expr, lo, hi, consts)
    if (has_A) {
      pA <- integ_intervals(f, IA)
      steps <- c(steps, list(step("The event A as a region on the x axis, and the probability as the area above it:",
                                  paste0("A = ", event_tex(event_expr, IA), ", \\quad P(A) = `v`") |> tpl(v = pA))))
      answers <- c(answers, list(answer("P(A)", pA)))
    }
    if (has_B) {
      pB <- integ_intervals(f, IB)
      if (pB <= 0) stop("P(B) = 0, so one cannot condition on B.", call. = FALSE)
      steps <- c(steps, list(step("The condition \\(B\\):", paste0("B = ", event_tex(cond_expr, IB), ", \\quad P(B) = `v`") |> tpl(v = pB))))
      answers <- c(answers, list(answer("P(B)", pB)))
      if (has_A) {
        IAB <- intersect_intervals(IA, IB)
        pAB <- integ_intervals(f, IAB)
        v <- pAB / pB
        steps <- c(steps, list(
          step("The intersection \\(A \\cap B\\):",
               tpl("A \\cap B = `iv`, \\quad P(A \\cap B) = `v`", iv = intervals_tex(IAB), v = pAB)),
          step("The definition of conditional probability:",
               tpl("P(A \\mid B) = \\frac{P(A \\cap B)}{P(B)} = \\frac{`n`}{`d`} = `v`", n = pAB, d = pB, v = v))))
        answers <- c(answers, list(answer("P(A \\mid B)", v)))
      }
      EXB <- integ_intervals(function(x) x * f(x), IB) / pB
      steps <- c(steps, list(step("Conditional expectation: use the conditional PDF \\(f(x)/P(B)\\) on \\(B\\):",
                                  tpl("E[X \\mid B] = \\frac{1}{P(B)} \\int_B x f_X(x)\\,dx = `v`", v = EXB))))
      answers <- c(answers, list(answer("E[X \\mid B]", EXB)))
    }
  }

  # Spørgsmål som rækker: E[g(X)], P(A), P(A | B) og Cov(U, V), med brugerens udtryk i svarnavnet
  empty <- function(s) is.null(s) || !nzchar(trimws(s))
  cov_notes <- list()
  for (qq in extra_q) {
    if (empty(qq$a)) next
    if (qq$type == "eg") {
      g <- make_fun(qq$a, "x", consts)
      EG <- integ_or_inf(function(x) g(x) * f(x), lo, hi)
      EG2 <- integ_or_inf(function(x) g(x)^2 * f(x), lo, hi)
      VG <- if (is.finite(EG) && is.finite(EG2)) EG2 - EG^2 else Inf
      gT <- var_tex(qq$a)
      steps <- c(steps, list(
        step(paste("LOTUS", book_ref("kont_forv"),
                   "Integrate \\(g(x) f(x)\\). There is no need to find the distribution of \\(g(X)\\) first:"),
             tpl("E[`g`] = \\int_{`lo`}^{`hi`} `gx` \\cdot f_X(x)\\,dx = `v`", g = gT, gx = to_tex(str2lang(qq$a)),
                 lo = B[1], hi = B[2], v = EG)),
        # Andet moment af g(X) med LOTUS, og variansen med de indsatte tal
        if (is.finite(EG2)) {
          step("Second moment of \\(g(X)\\), also with LOTUS:",
               tpl("E[(`g`)^2] = \\int_{`lo`}^{`hi`} (`gx`)^2 \\cdot f_X(x)\\,dx = `v`", g = gT, gx = to_tex(str2lang(qq$a)),
                   lo = B[1], hi = B[2], v = EG2))
        } else {
          step("Second moment of \\(g(X)\\), also with LOTUS. The integral diverges, so the variance is infinite:",
               tpl("E[(`g`)^2] = \\int_{`lo`}^{`hi`} (`gx`)^2 \\cdot f_X(x)\\,dx = \\infty \\;\\Rightarrow\\; \\operatorname{Var}(`g`) = \\infty",
                   g = gT, gx = to_tex(str2lang(qq$a)), lo = B[1], hi = B[2]))
        },
        if (is.finite(VG)) step("Variance with the computational formula:",
             tpl("\\operatorname{Var}(`g`) = E[(`g`)^2] - (E[`g`])^2 = `a` - `b`^2 = `v`", g = gT, a = EG2, b = fmtp(EG), v = VG))))
      answers <- c(answers, list(answer(sprintf("E[%s]", gT), EG), answer(sprintf("\\operatorname{Var}(%s)", gT), VG)))
      code <- c(code, sprintf("Eg  <- integrate(function(x) (%s) * f(x), lo, hi)$value", qq$a),
                if (is.finite(EG2)) c(sprintf("Eg2 <- integrate(function(x) (%s)^2 * f(x), lo, hi)$value", qq$a),
                                      "Eg2 - Eg^2   # Var(g(X))")
                else "# E[(g(X))^2] = Inf: the integral diverges, so Var(g(X)) is infinite")
    } else if (qq$type == "cov") {
      if (empty(qq$b)) next
      cq <- cov_question(qq$a, qq$b, dens, consts)
      steps <- c(steps, cq$steps)
      answers <- c(answers, list(cq$answer))
      code <- c(code, cq$code)
      cov_notes <- list(COV_INDEP_NOTE)
    } else if (qq$type == "prob") {
      IA <- event_intervals(qq$a, lo, hi, consts)
      pA <- integ_intervals(f, IA)
      steps <- c(steps, list(step("The event as a region on the x axis. The probability is the area under the PDF over the region:",
                                  paste0(event_tex(qq$a, IA), ", \\quad P(", var_tex(qq$a), ") = `v`") |> tpl(v = pA))))
      answers <- c(answers, list(answer(sprintf("P(%s)", var_tex(qq$a)), pA)))
    } else if (qq$type == "cond") {
      if (empty(qq$b)) next
      IA <- event_intervals(qq$a, lo, hi, consts); IB <- event_intervals(qq$b, lo, hi, consts)
      pB <- integ_intervals(f, IB)
      if (pB <= 0) stop("P(B) = 0, so one cannot condition on B.", call. = FALSE)
      pAB <- integ_intervals(f, intersect_intervals(IA, IB))
      At <- var_tex(qq$a); Bt <- var_tex(qq$b)
      steps <- c(steps, list(step(paste("Conditional probability", book_ref("betinget"), "The area over both \\(A\\) and \\(B\\) divided by the area over \\(B\\):"),
        tpl("P(`A` \\mid `B`) = \\frac{P(`A`,\\ `B`)}{P(`B`)} = \\frac{`n`}{`d`} = `v`", A = At, B = Bt, n = pAB,
            d = pB, v = pAB / pB))))
      answers <- c(answers, list(answer(sprintf("P(%s \\mid %s)", At, Bt), pAB / pB)))
    }
  }

  xs <- seq(plo, phi, length.out = 400)
  # Formlen for F står sidst, så de numeriske svar beholder deres plads
  if (!is.null(rec)) answers <- c(answers, list(answer("F_X(x)", rec$F_tex)))

  # Tjek af et symbolsk svar: udtrykket regnes med testværdierne og sammenlignes med svarene
  if (nzchar(trimws(check_expr))) {
    cv <- make_fun(check_expr, "x", consts)(0)
    nums <- Filter(function(a) is.numeric(a$value), answers)
    hit <- Filter(function(a) abs(a$value - cv) <= 1e-6 * max(1, abs(cv)), nums)
    steps <- c(steps, list(step(
      if (length(hit)) sprintf("Your expression gives the same number as %s. It is correct.",
                               paste(vapply(hit, function(a) sprintf("\\(%s\\)", a$label), ""), collapse = " and "))
      else "Your expression does not match any of the answers above with these test values. Check the calculation, or try other test values.",
      tpl("`e` = `v`", e = to_tex(str2lang(check_expr)), v = cv))))
    answers <- c(answers, list(answer("\\text{your expression}", cv, exact = FALSE)))
  }

  # Uden genkendelse: en tabel med F(x) til at tjekke en håndregning
  tab <- NULL
  if (is.null(rec)) {
    tx <- pretty(c(plo, phi), 10)
    tx <- tx[tx >= plo & tx <= phi]
    tab <- data.frame(check.names = FALSE, x = tx, "F(x) = P(X ≤ x)" = vapply(tx, Fn, numeric(1)))
  }
  has_ab <- !is.na(a) && !is.na(b)
  marks <- list(
    if (!is.na(x0)) list(x = x0, y0 = 0, y1 = Fn(x0)),
    if (has_ab) list(x = min(b, phi), y0 = Fn(a), y1 = Fn(b))
  )

  res <- new_result(answers, steps, code = code, table = tab,
    plot_caption = c(
      "<b>Left: the probability density function (PDF)</b> \\(f(x)\\) with the constant found inserted. The whole area under the curve is 1.",
      "<b>Right: the cumulative distribution function (CDF)</b> \\(F(x) = P(X \\le x)\\), the area to the left of x. It increases from 0 to 1.",
      if (has_ab) sprintf("The shaded area and the thick black line are both \\(P(%s < X < %s) = F(%s) - F(%s)\\).",
                          fmt_txt(a), fmt_txt(b), fmt_txt(b), fmt_txt(a)),
      if (!is.na(x0)) sprintf("The thick black line from 0 shows \\(F(%s)\\) as a height.", fmt_txt(x0))),
    plot = function() {
      par(mfrow = c(1, 2))
      y <- f(xs)
      plot(xs, y, type = "l", lwd = 2, col = COL_INK, xlab = "x", ylab = "f(x)", bty = "l", las = 1,
           ylim = c(0, max(y[is.finite(y)]) * 1.08))
      if (has_ab) {
        l2 <- max(a, plo); h2 <- min(b, phi)
        if (h2 > l2) { xx <- seq(l2, h2, length.out = 200)
          polygon(c(l2, xx, h2), c(0, f(xx), 0), col = COL_FILL, border = NA); lines(xs, y, lwd = 2, col = COL_INK) }
      }
      abline(h = 0, col = COL_GRID)

      xc <- seq(plo, phi, length.out = 80)
      plot(xc, vapply(xc, Fn, numeric(1)), type = "l", lwd = 2, col = COL_INK, ylim = c(0, 1),
           xlab = "x", ylab = "F(x) = P(X ≤ x)", bty = "l", las = 1)
      abline(h = c(0, 1), col = COL_GRID)
      draw_cdf_marks(marks)
    })
  res$recognized <- rec$key
  if (length(cov_notes)) res$notes <- c(res$notes, cov_notes)
  res$main <- 0
  res
}

# Fordelingen givet som CDF: differentiér symbolsk med D() og løs som en tæthed
solve_custom_cont_cdf <- function(F_expr, lo, hi, ..., consts = list()) {
  Fl <- tryCatch(str2lang(F_expr), error = function(e) stop("Cannot read F(x).", call. = FALSE))
  parse_safe(F_expr, c("x", names(consts)))
  dF <- tryCatch(D(Fl, "x"), error = function(e)
    stop("F(x) cannot be differentiated symbolically. Use only +, -, *, /, ^, exp, log, sqrt, sin and cos.", call. = FALSE))
  f_expr <- paste(deparse(dF, width.cutoff = 500), collapse = "")
  Ffun <- make_fun(F_expr, "x", consts)
  ends <- c(if (is.finite(lo)) lo else -1e8, if (is.finite(hi)) hi else 1e8)
  Fe <- suppressWarnings(Ffun(ends))
  warn <- NULL
  if (!all(is.finite(Fe)) || abs(Fe[1]) > 1e-4 || abs(Fe[2] - 1) > 1e-4) {
    warn <- sprintf("Check: F(%s) = %s and F(%s) = %s. A CDF must go from 0 to 1 on R_X.",
                    fmt_txt(lo), fmt_txt(Fe[1]), fmt_txt(hi), fmt_txt(Fe[2]))
  }
  res <- solve_custom_cont(f_expr, lo, hi, ..., consts = consts)
  pre <- list(
    step("The distribution is given by its CDF. The PDF is the derivative (differentiate with the usual rules):",
         sprintf("f_X(x) = F_X'(x) = \\frac{d}{dx}\\left(%s\\right) = %s", to_tex(Fl), to_tex(dF)))
  )
  res$steps <- c(pre, res$steps)
  res$answers <- c(res$answers, list(answer("f_X(x)", pdf_cases(to_tex(dF), lo, hi, "x"))))
  res$notes <- c(res$notes, warn)
  res$code <- c(sprintf("dF <- D(quote(%s), \"x\")   # f(x) = %s", F_expr, f_expr), res$code)
  res
}
