# Værktøjer: enkelt- og dobbeltintegraler med plot ---------------------------------------
# Enkeltintegral: solve_integral() (reglerne fra Kiderlens overblik) + plot af arealet under grafen.
# Dobbeltintegral: itereret integral som på Kiderlens slides "Rumfangberegning ved brug af integraler":
#   1. A(x) = ∫_{φ(x)}^{ψ(x)} f(x, y) dy med x fast,  2. V = ∫_a^b A(x) dx.
# Det indre integral regnes symbolsk med den symbolske motor (solvers_symbolsk.R), hvor den anden
# variabel er en konstant. Kan reglerne ikke bruges, regnes der numerisk. Svaret tjekkes altid
# med integrate().

# Synlig del af et interval: uendelige ender skæres, så plottet kan tegnes
finite_range <- function(a, b, width = 6) {
  if (is.finite(a) && is.finite(b)) return(c(a, b))
  if (is.finite(a)) return(c(a, a + width))
  if (is.finite(b)) return(c(b - width, b))
  c(-width / 2, width / 2)
}

# Udtryk som TeX, som i hånden (x^2 y^2, ikke {x}^{2} · {y}^{2}). Ganges et produkt ud ved
# forenklingen, fx (x + 1) ln(x), vises brugerens egen form i stedet, så man genkender den.
show_tex <- function(e, v) {
  e <- strip_paren(e)
  ms <- tryCatch(with_var(v, ms_of(e, function(z) NA)), error = function(err) NULL)
  if (is.null(ms) || (length(ms) > 1 && !is_fn(e, "+") && !is_fn(e, "-"))) return(to_tex(e))
  with_var(v, ms_tex(ms))
}

# Enkeltintegral --------------------------------------------------------------------------

solve_single_integral <- function(g_expr, a_txt = "", b_txt = "") {
  a <- opt_num(a_txt, "a")
  b <- opt_num(b_txt, "b")
  res <- solve_integral(g_expr, a, b)
  g <- make_fun(g_expr, "x")
  # Integranden skrevet op først, så man kan se, hvad der integreres
  ftex <- show_tex(str2lang(g_expr), "x")
  res$steps <- c(list(step("Funktionen, der integreres:", paste0("f(x) = ", ftex))), res$steps)

  # Uden grænser: kun stamfunktionen. Plottet viser f og en stamfunktion F (med k = 0)
  if (is.na(a) && is.na(b)) {
    Fl <- antiderivative(str2lang(g_expr))$F
    res$plot <- function() {
      xs <- seq(-3, 3, length.out = 400)
      fy <- suppressWarnings(g(xs)); fy[!is.finite(fy)] <- NA
      Fy <- suppressWarnings(vapply(xs, function(t) as.numeric(eval(Fl, list2env(list(x = t), parent = baseenv()))), 0))
      Fy[!is.finite(Fy)] <- NA
      yl <- range(c(fy, Fy, 0), na.rm = TRUE)
      plot(xs, fy, type = "n", xlab = "x", ylab = "", bty = "l", las = 1, ylim = yl)
      abline(h = 0, col = COL_GRID)
      lines(xs, fy, col = COL_INK, lwd = 2)
      lines(xs, Fy, col = COL_MARK, lwd = 2, lty = 2)
      legend("topleft", c("f(x)", "F(x), stamfunktion med k = 0"), col = c(COL_INK, COL_MARK), lty = c(1, 2), lwd = 2, bty = "n", cex = 0.85)
    }
    res$plot_caption <- "<b>Funktionen og en stamfunktion.</b> Hældningen af \\(F\\) i et punkt er lig med \\(f\\) i punktet, fordi \\(F'(x) = f(x)\\). Tilføj a og b for at se arealet."
    return(res)
  }
  rng <- finite_range(a, b)
  w <- diff(rng)
  res$plot <- function() {
    xs <- seq(rng[1] - 0.15 * w, rng[2] + 0.15 * w, length.out = 400)
    ys <- suppressWarnings(g(xs)); ys[!is.finite(ys)] <- NA
    xa <- seq(rng[1], rng[2], length.out = 300)
    ya <- suppressWarnings(g(xa)); ya[!is.finite(ya)] <- 0
    yl <- range(c(0, ys), na.rm = TRUE)
    plot(xs, ys, type = "n", xlab = "x", ylab = "f(x)", bty = "l", las = 1, ylim = yl)
    abline(h = 0, col = COL_GRID)
    polygon(c(xa[1], xa, xa[length(xa)]), c(0, ya, 0), col = COL_FILL, border = NA)
    lines(xs, ys, col = COL_INK, lwd = 2)
    if (is.finite(a)) segments(a, 0, a, g(a), lty = 2, lwd = 2, col = COL_MARK)
    if (is.finite(b)) segments(b, 0, b, g(b), lty = 2, lwd = 2, col = COL_MARK)
    text(mean(rng), mean(ya) / 2, "A", font = 3, col = COL_MARK)
  }
  res$plot_caption <- c(
    "<b>Arealet under grafen.</b> Det skraverede område er \\(A = \\int_a^b f(x)\\,dx\\). Hvor \\(f\\) er negativ, tæller arealet med minus.",
    if (!is.finite(a) || !is.finite(b)) "En uendelig grænse er skåret af i plottet. Integralet er stadig regnet til ∞.")
  res
}

# Integration af en sum af monomier i variablen v (de andre symboler er konstanter) ----------
# Regler: konstant, ∫ vⁿ dv = vⁿ⁺¹/(n + 1), ∫ 1/v dv = ln v og ∫ e^{av + b} dv = e^{av + b}/a.
# Giver list(F, rules) eller NULL, hvis et led ikke passer til reglerne.
ms_integrate <- function(ms, v) with_var(v, {
  rules <- character()
  out <- list()
  vsym <- as.symbol(v)
  for (m in ms) {
    # e^{…} afhænger kun af v, hvis eksponenten indeholder v (e^{-x} er en konstant, når der integreres i y)
    has_v <- vapply(m$f, function(fc) if (is.null(fc$base)) slin_has_y(fc[["e"]]) else !fac_free(fc), logical(1))
    if (!any(has_v)) {
      rules <- c(rules, "konst")
      out <- c(out, list(mono_mul(m, atom(vsym))))
      next
    }
    if (sum(has_v) != 1) return(NULL)
    key <- names(m$f)[has_v]
    fc <- m$f[[key]]
    rest <- mono(m$k, m$f[!has_v])
    if (!is.null(fc$base) && identical(fc$base, vsym) && slin_is_const(fc[["e"]])) {
      n <- slin_c(fc[["e"]])
      if (abs(n + 1) < 1e-12) {
        rules <- c(rules, "ln")
        out <- c(out, list(mono_mul(rest, atom(call("log", vsym)))))
      } else {
        rules <- c(rules, "pot")
        out <- c(out, list(mono_mul(mono(1 / (n + 1)), mono_mul(rest, atom(vsym, c(. = n + 1))))))
      }
      next
    }
    if (is.null(fc$base)) {
      # e^{lin}: koefficienten til v skal være uden v
      e <- fc[["e"]]
      a <- numeric()
      for (k in names(e)) {
        if (k == ".") next
        parts <- strsplit(k, " * ", fixed = TRUE)[[1]]
        nv <- sum(parts == v)
        if (nv > 1) return(NULL)
        if (nv == 1) {
          others <- parts[parts != v]
          a <- slin_add(a, setNames(e[[k]], if (length(others)) prod_key(others) else "."))
        } else if (has_var(str2lang(k), v)) return(NULL)
      }
      if (!length(a)) return(NULL)
      rules <- c(rules, "exp")
      div <- if (slin_is_const(a)) mono(1 / slin_c(a)) else if (length(a) == 1) {
        mono(1 / a[[1]], setNames(list(list(base = str2lang(names(a)), e = c(. = -1))), names(a)))
      } else atom(slin_to_expr(a), c(. = -1))
      out <- c(out, list(mono_mul(m, div)))
      next
    }
    return(NULL)
  }
  list(F = ms_combine(out), rules = unique(rules))
})

INT_RULE_TEX <- c(
  konst = "\\(\\int k\\,dv = kv\\)",
  pot = "\\(\\int v^n\\,dv = \\frac{v^{n+1}}{n+1}\\)",
  ln = "\\(\\int \\frac{1}{v}\\,dv = \\ln v\\)",
  exp = "\\(\\int e^{av}\\,dv = \\frac{e^{av}}{a}\\)")
int_rules_text <- function(r, v) {
  s <- gsub("v", v, unname(INT_RULE_TEX[intersect(names(INT_RULE_TEX), r)]), fixed = TRUE)
  if (length(s) <= 1) s else paste(paste(s[-length(s)], collapse = ", "), "og", s[length(s)])
}

# Sæt v = grænse ind i F og forenkl i variablen w (den ydre variabel, eller ingen)
ms_at <- function(F, v, bound, w) {
  e <- do.call(substitute, list(ms_expr(F), setNames(list(call("(", bound)), v)))
  with_var(w, ms_of(e, function(z) NA))
}

# Dobbeltintegral ---------------------------------------------------------------------------

solve_double_integral <- function(f_expr, order = c("dydx", "dxdy"), a_txt, b_txt, lo_txt, hi_txt) {
  order <- match.arg(order)
  ov <- if (order == "dydx") "x" else "y"        # ydre variabel
  iv <- if (order == "dydx") "y" else "x"        # indre variabel
  a <- parse_num(a_txt, ov)
  b <- parse_num(b_txt, ov)
  if (a >= b) stop(sprintf("Den nedre grænse for %s skal være mindre end den øvre.", ov), call. = FALSE)
  f2 <- make_fun_vars(f_expr, c("x", "y"))
  lo_f <- make_fun(lo_txt, ov)
  hi_f <- make_fun(hi_txt, ov)
  fl <- str2lang(f_expr); lol <- str2lang(lo_txt); hil <- str2lang(hi_txt)
  # Pæn TeX som i hånden (x^2 y^2, ikke {x}^{2} · {y}^{2}), ellers to_tex()
  nice <- show_tex
  ftex <- nice(fl, iv); lot <- nice(lol, ov); hit <- nice(hil, ov)
  bt <- function(v) if (is.infinite(v)) fmt(v) else { rc <- recognize_constant(v); if (is.null(rc)) fmt(v) else rc }
  at <- bt(a); btt <- bt(b)
  rel_a <- if (is.finite(a)) "\\le" else "<"; rel_b <- if (is.finite(b)) "\\le" else "<"

  # Tjek at området giver mening: nedre grænse under øvre for alle værdier af den ydre variabel
  rng <- finite_range(a, b)
  og <- seq(rng[1], rng[2], length.out = 201)
  lg <- lo_f(og); hg <- hi_f(og)
  if (any(lg > hg + 1e-12, na.rm = TRUE)) {
    stop(sprintf("Den nedre grænse %s skal være mindre end den øvre %s for alle %s mellem %s og %s. Byt dem om, eller tjek området D.",
                 lo_txt, hi_txt, ov, fmt_txt(a), fmt_txt(b)), call. = FALSE)
  }

  # Numerisk værdi: indre integral for hvert fast ydre punkt, derefter det ydre
  fval <- function(o, i) if (order == "dydx") f2(list(x = o, y = i)) else f2(list(x = i, y = o))
  inner_num <- function(t) {
    l <- lo_f(t); h <- hi_f(t)
    if (!is.finite(l) && !is.finite(h) || h <= l) return(0)
    integrate(function(i) fval(rep(t, length(i)), i), l, h, rel.tol = 1e-10, subdivisions = 500L)$value
  }
  num <- tryCatch(integrate(function(o) vapply(o, inner_num, numeric(1)), a, b, rel.tol = 1e-10, subdivisions = 500L),
                  error = function(e) stop(sprintf("Integralet kunne ikke beregnes numerisk (%s). Divergerer det?", conditionMessage(e)), call. = FALSE))
  V <- num$value

  Dtex <- sprintf("D = \\{(x, y) : %s %s %s %s %s,\\; %s \\le %s \\le %s\\}", at, rel_a, ov, rel_b, btt, lot, iv, hit)
  Atex <- sprintf("A(%s)", ov)
  # Integranden i parentes, når den er en sum: ∫ (x + y) dy, ikke ∫ x + y dy
  is_sum <- tryCatch(length(with_var(iv, ms_of(fl, function(z) NA))) > 1, error = function(e) FALSE)
  fint <- if (is_sum) paste0("\\left(", ftex, "\\right)") else ftex
  steps <- list(
    step("Funktionen, der integreres:", paste0("f(x, y) = ", ftex)),
    step("Tegn området \\(D\\) (se plottet). Den ydre variabel har faste grænser, den indre afhænger af den ydre:", Dtex),
    step(sprintf("Regn indefra og ud, som på Kiderlens slides \"Rumfangberegning ved brug af integraler\". Rækkefølgen er lige meget, når \\(f\\) er kontinuert (Fubinis sætning):"),
         sprintf("\\iint_D f(x, y)\\,dA = \\int_{%s}^{%s} \\left( \\int_{%s}^{%s} %s\\,d%s \\right) d%s = \\int_{%s}^{%s} %s\\,d%s",
                 at, btt, lot, hit, fint, iv, ov, at, btt, Atex, ov)))

  # Symbolsk: indre integral med den ydre variabel som konstant, derefter det ydre
  sym_ok <- FALSE
  exact <- NULL
  inner <- tryCatch({
    msf <- with_var(iv, ms_of(fl, function(z) NA))
    ms_integrate(msf, iv)
  }, error = function(e) NULL)
  if (!is.null(inner)) {
    A <- tryCatch(with_var(ov, ms_add(ms_at(inner$F, iv, hil, ov), ms_neg(ms_at(inner$F, iv, lol, ov)))), error = function(e) NULL)
    if (!is.null(A)) {
      Ftex <- with_var(iv, ms_tex(inner$F))
      A_tex <- with_var(ov, ms_tex(A))
      steps <- c(steps, list(step(
        sprintf("Indre integral: integrér \\(f(x, y) = %s\\) i \\(%s\\), mens \\(%s\\) holdes fast. Brug %s, og sæt grænserne ind:",
                ftex, iv, ov, int_rules_text(inner$rules, iv)),
        sprintf("%s = \\int_{%s}^{%s} %s\\,d%s = \\Big[ %s \\Big]_{%s = %s}^{%s = %s} = %s",
                Atex, lot, hit, fint, iv, Ftex, iv, lot, iv, hit, A_tex))))
      outer <- tryCatch(ms_integrate(A, ov), error = function(e) NULL)
      if (!is.null(outer)) {
        G <- outer$F
        Gex <- with_var(ov, ms_expr(G))
        Gv <- function(t) suppressWarnings(eval(Gex, list2env(setNames(list(t), ov), parent = baseenv())))
        Gb <- Gv(b); Ga <- Gv(a)
        val <- Gb - Ga
        if (is.finite(val) && abs(val - V) < 1e-7 * max(1, abs(V))) {
          sym_ok <- TRUE
          exact <- val_tex(val)
          Gtex <- with_var(ov, ms_tex(G))
          steps <- c(steps, list(step(
            sprintf("Ydre integral: integrér \\(%s = %s\\) i \\(%s\\) med %s, og sæt grænserne ind:", Atex, A_tex, ov, int_rules_text(outer$rules, ov)),
            sprintf("\\int_{%s}^{%s} %s\\,d%s = \\Big[ %s \\Big]_{%s}^{%s} = %s - \\left(%s\\right) = %s",
                    at, btt, if (length(A) > 1) paste0("\\left(", A_tex, "\\right)") else A_tex, ov, Gtex, at, btt,
                    val_tex(Gb), val_tex(Ga), exact))))
        }
      }
    }
  }
  if (!sym_ok) {
    steps <- c(steps, list(step(sprintf(
      "Reglerne (\\(\\int v^n\\,dv\\), \\(\\int e^{av}\\,dv\\) og konstanter) rækker ikke hele vejen her. Værdien er fundet numerisk; regn selv %s i hånden med partiel integration eller substitution.",
      if (is.null(inner)) "det indre integral" else "det ydre integral"))))
  }
  steps <- c(steps, list(step("Kontrol med numerisk integration (integrate() to gange, indefra og ud):",
    tpl("\\iint_D f(x, y)\\,dA = `v` \\quad (\\text{numerisk usikkerhed højst } `e`)", v = V, e = signif(num$abs.error, 2)))))
  if (is.null(exact)) exact <- recognize_constant(V)

  code <- c(
    sprintf("f <- function(x, y) %s", f_expr),
    sprintf("indre <- function(%s) integrate(function(%s) f(x, y), %s, %s)$value", ov, iv, lo_txt, hi_txt),
    sprintf("integrate(Vectorize(indre), %s, %s)$value   # ydre integral", rnum(a), rnum(b)))

  # Plot: området D til venstre (med én fast værdi af den ydre variabel), fladen f over D til højre
  # view: theta og phi drejer 3D-grafen, t0 er den faste værdi af den ydre variabel (den stiplede linje)
  plot_fn <- function(view = list()) {
    theta <- view[["theta"]] %||% -35
    phi <- view[["phi"]] %||% 25
    t0 <- view[["t0"]] %||% (rng[1] + 0.6 * diff(rng))
    t0 <- min(max(t0, rng[1]), rng[2])
    op <- par(mfrow = c(1, 2), mar = c(4, 4, 1.5, 1))
    on.exit(par(op))
    os <- seq(rng[1], rng[2], length.out = 300)
    lo <- lo_f(os); hi <- hi_f(os)
    lo[!is.finite(lo)] <- NA; hi[!is.finite(hi)] <- NA
    if (order == "dydx") { px <- c(os, rev(os)); py <- c(lo, rev(hi)) } else { px <- c(lo, rev(hi)); py <- c(os, rev(os)) }
    ok <- is.finite(px) & is.finite(py)
    plot(px[ok], py[ok], type = "n", xlab = "x", ylab = "y", bty = "l", las = 1, asp = NA)
    polygon(px[ok], py[ok], col = COL_FILL, border = NA)
    if (order == "dydx") { lines(os, lo, col = COL_INK, lwd = 2); lines(os, hi, col = COL_INK, lwd = 2) }
    else { lines(lo, os, col = COL_INK, lwd = 2); lines(hi, os, col = COL_INK, lwd = 2) }
    l0 <- lo_f(t0); h0 <- hi_f(t0)
    A0 <- tryCatch(inner_num(t0), error = function(e) NA)
    A0_txt <- sprintf("A(%s) = %s", fmt_txt(signif(t0, 3)), fmt_txt(signif(A0, 4)))
    if (is.finite(l0) && is.finite(h0)) {
      if (order == "dydx") {
        segments(t0, l0, t0, h0, lty = 2, lwd = 2, col = COL_MARK)
        text(t0, (l0 + h0) / 2, A0_txt, pos = 4, cex = 0.8, col = COL_MARK, xpd = NA)
      } else {
        segments(l0, t0, h0, t0, lty = 2, lwd = 2, col = COL_MARK)
        text((l0 + h0) / 2, t0, A0_txt, pos = 3, cex = 0.8, col = COL_MARK, xpd = NA)
      }
    }
    cx <- mean(px[ok]); cy <- mean(py[ok])
    text(cx, cy, "D", font = 3, col = COL_MARK)
    title(main = "Området D", font.main = 1, cex.main = 0.9, col.main = COL_MARK)

    # Fladen z = f(x, y) over D (NA uden for D, så kun D tegnes)
    xr <- range(px[ok]); yr <- range(py[ok])
    xg <- seq(xr[1], xr[2], length.out = 26); yg <- seq(yr[1], yr[2], length.out = 26)
    z <- outer(xg, yg, function(x, y) {
      inD <- if (order == "dydx") y >= lo_f(x) - 1e-12 & y <= hi_f(x) + 1e-12 else x >= lo_f(y) - 1e-12 & x <= hi_f(y) + 1e-12
      v <- suppressWarnings(f2(list(x = x, y = y)))
      ifelse(inD & is.finite(v), v, NA)
    })
    zr <- range(c(0, z), na.rm = TRUE)
    if (diff(zr) == 0) zr <- zr + c(-0.5, 0.5)
    pm <- persp(xg, yg, z, theta = theta, phi = phi, expand = 0.7, zlim = zr, col = COL_FILL, border = COL_INK,
                xlab = "x", ylab = "y", zlab = "f(x, y)", ticktype = "detailed", cex.axis = 0.7, lwd = 0.4)
    # Rumfanget som på slides: D på "gulvet" (z = 0) og lodrette streger fra D's rand op til grafen
    bx <- px[ok]; by <- py[ok]
    lines(trans3d(c(bx, bx[1]), c(by, by[1]), 0, pm), col = COL_INK, lwd = 1.5)
    idx <- unique(round(seq(1, length(bx), length.out = 40)))
    bz <- suppressWarnings(f2(list(x = bx[idx], y = by[idx])))
    okz <- is.finite(bz)
    if (any(okz)) {
      p0 <- trans3d(bx[idx][okz], by[idx][okz], 0, pm)
      p1 <- trans3d(bx[idx][okz], by[idx][okz], bz[okz], pm)
      segments(p0$x, p0$y, p1$x, p1$y, col = COL_MUTED, lwd = 0.8)
    }
    # Snittet ved den faste værdi t0: arealet af snittet er det indre integral A(t0)
    if (is.finite(l0) && is.finite(h0) && h0 > l0) {
      s <- seq(l0, h0, length.out = 60)
      sx <- if (order == "dydx") rep(t0, 60) else s
      sy <- if (order == "dydx") s else rep(t0, 60)
      sz <- suppressWarnings(f2(list(x = sx, y = sy)))
      if (all(is.finite(sz))) {
        top <- trans3d(sx, sy, sz, pm); bot <- trans3d(rev(sx), rev(sy), 0, pm)
        polygon(c(top$x, bot$x), c(top$y, bot$y), density = 40, angle = 45, col = COL_MARK, border = COL_MARK, lwd = 2)
      }
    }
    title(main = sprintf("Grafen af f over D. Snit: %s", A0_txt), font.main = 1, cex.main = 0.85, col.main = COL_MARK)
  }

  res <- new_result(
    list(answer("\\iint_D f(x, y)\\,dA", V, exact = FALSE, exact_tex = exact)),
    steps, code = code, plot = plot_fn,
    plot_caption = c(
      sprintf("<b>Til venstre: området D.</b> Den stiplede linje er én fast værdi af \\(%s\\). Langs den regnes det indre integral fra \\(%s = %s\\) til \\(%s = %s\\). Flyt linjen med skyderen.", ov, iv, lot, iv, hit),
      sprintf("<b>Til højre: grafen af \\(f\\) over D.</b> Det skraverede snit ved samme \\(%s\\) har arealet \\(A(%s)\\), det indre integral. Lægges alle snittene sammen (det ydre integral), fås rumfanget mellem grafen og \\(xy\\)-planen. Drej grafen med skyderne.", ov, ov),
      if (!is.finite(a) || !is.finite(b)) "En uendelig grænse er skåret af i plottet. Integralet er stadig regnet til ∞."))
  res$plot_height <- 380
  res$A_at <- inner_num          # det indre integral i ét punkt (til skyderen)
  res$view_range <- rng          # skyderens område for den faste værdi
  res$outer_var <- ov
  res
}
