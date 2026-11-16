# Værktøjer → Integraler: enkelt- og dobbeltintegraler med plot ----------------------------
#
# Enkeltintegral: solve_integral() (reglerne fra Kiderlens overblik) + plot af arealet under grafen.
# Dobbeltintegral: itereret integral som på Kiderlens slides "Rumfangberegning ved brug af integraler":
#   1. A(x) = ∫_{φ(x)}^{ψ(x)} f(x, y) dy med x fast,  2. V = ∫_a^b A(x) dx.
# Det indre integral regnes symbolsk (ms_integrate i R/motor_omraade.R), hvor den anden
# variabel er en konstant. Kan reglerne ikke bruges, regnes der numerisk. Svaret tjekkes altid
# med integrate().

# Synlig del af et interval: uendelige ender skæres, så plottet kan tegnes
finite_range <- function(a, b, width = 6) {
  if (is.finite(a) && is.finite(b)) return(c(a, b))
  if (is.finite(a)) return(c(a, a + width))
  if (is.finite(b)) return(c(b - width, b))
  c(-width / 2, width / 2)
}

# Enkeltintegral --------------------------------------------------------------------------

solve_single_integral <- function(g_expr, a_txt = "", b_txt = "") {
  a <- opt_num(a_txt, "a")
  b <- opt_num(b_txt, "b")
  res <- solve_integral(g_expr, a, b)
  g <- make_fun(g_expr, "x")
  # Integranden skrevet op først, så man kan se, hvad der integreres
  ftex <- show_tex(str2lang(g_expr), "x")
  res$steps <- c(list(step("The function to integrate:", paste0("f(x) = ", ftex))), res$steps)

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
      legend("topleft", c("f(x)", "F(x), antiderivative with k = 0"), col = c(COL_INK, COL_MARK), lty = c(1, 2), lwd = 2,
             bty = "n", cex = 0.85)
    }
    res$plot_caption <- "<b>The function and an antiderivative.</b> The slope of \\(F\\) at a point equals \\(f\\) at the point, because \\(F'(x) = f(x)\\). Add a and b to see the area."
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
    "<b>The area under the graph.</b> The shaded region is \\(A = \\int_a^b f(x)\\,dx\\). Where \\(f\\) is negative, the area counts with a minus.",
    if (!is.finite(a) || !is.finite(b)) "An infinite limit is cut off in the plot. The integral is still computed to ∞.")
  res
}

# Dobbeltintegral ---------------------------------------------------------------------------

solve_double_integral <- function(f_expr, order = c("dydx", "dxdy"), a_txt, b_txt, lo_txt, hi_txt) {
  order <- match.arg(order)
  ov <- if (order == "dydx") "x" else "y"        # ydre variabel
  iv <- if (order == "dydx") "y" else "x"        # indre variabel
  a <- parse_num(a_txt, ov)
  b <- parse_num(b_txt, ov)
  if (a >= b) stop(sprintf("The lower limit for %s must be less than the upper one.", ov), call. = FALSE)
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
    stop(sprintf("The lower limit %s must be less than the upper %s for all %s between %s and %s. Swap them, or check the region D.",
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
                  error = function(e) stop(sprintf("The integral could not be computed numerically (%s). Does it diverge?", conditionMessage(e)), call. = FALSE))
  V <- num$value

  Dtex <- sprintf("D = \\{(x, y) : %s %s %s %s %s,\\; %s \\le %s \\le %s\\}", at, rel_a, ov, rel_b, btt, lot, iv, hit)
  Atex <- sprintf("A(%s)", ov)
  # Integranden i parentes, når den er en sum: ∫ (x + y) dy, ikke ∫ x + y dy
  is_sum <- tryCatch(length(with_var(iv, ms_of(fl, function(z) NA))) > 1, error = function(e) FALSE)
  fint <- if (is_sum) paste0("\\left(", ftex, "\\right)") else ftex
  steps <- list(
    step("The function to integrate:", paste0("f(x, y) = ", ftex)),
    step("Draw the region \\(D\\) (see the plot). The outer variable has fixed limits, the inner one depends on the outer:", Dtex),
    step(sprintf("Compute from the inside out, as on Kiderlen's slides \"Rumfangberegning ved brug af integraler\". The order does not matter when \\(f\\) is continuous (Fubini's theorem):"),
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
    A <- tryCatch(with_var(ov, ms_add(ms_at(inner$F, iv, hil, ov), ms_neg(ms_at(inner$F, iv, lol, ov)))),
                  error = function(e) NULL)
    if (!is.null(A)) {
      Ftex <- with_var(iv, ms_tex(inner$F))
      A_tex <- with_var(ov, ms_tex(A))
      steps <- c(steps, list(step(
        sprintf("Inner integral: integrate \\(f(x, y) = %s\\) in \\(%s\\), while \\(%s\\) is held fixed. Use %s, and insert the limits:",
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
            sprintf("Outer integral: integrate \\(%s = %s\\) in \\(%s\\) with %s, and insert the limits:", Atex, A_tex, ov,
                    int_rules_text(outer$rules, ov)),
            sprintf("\\int_{%s}^{%s} %s\\,d%s = \\Big[ %s \\Big]_{%s}^{%s} = %s - \\left(%s\\right) = %s",
                    at, btt, if (length(A) > 1) paste0("\\left(", A_tex, "\\right)") else A_tex, ov, Gtex, at, btt,
                    val_tex(Gb), val_tex(Ga), exact))))
        }
      }
    }
  }
  if (!sym_ok) {
    steps <- c(steps, list(step(sprintf(
      "The rules (\\(\\int v^n\\,dv\\), \\(\\int e^{av}\\,dv\\) and constants) do not go all the way here. The value is found numerically; compute %s by hand with integration by parts or substitution.",
      if (is.null(inner)) "the inner integral" else "the outer integral"))))
  }
  steps <- c(steps, list(step("Check with numerical integration (integrate() twice, from the inside out):",
    tpl("\\iint_D f(x, y)\\,dA = `v` \\quad (\\text{numerical uncertainty at most } `e`)", v = V,
        e = signif(num$abs.error, 2)))))
  if (is.null(exact)) exact <- recognize_constant(V)

  code <- c(
    sprintf("f <- function(x, y) %s", f_expr),
    sprintf("indre <- function(%s) integrate(function(%s) f(x, y), %s, %s)$value", ov, iv, lo_txt, hi_txt),
    sprintf("integrate(Vectorize(indre), %s, %s)$value   # outer integral", rnum(a), rnum(b)))

  # Plot: området D til venstre (med én fast værdi af den ydre variabel), fladen f over D til højre
  # view: theta og phi drejer 3D-grafen (skyderne under Plot)
  plot_fn <- function(view = list()) {
    theta <- view[["theta"]] %||% -35
    phi <- view[["phi"]] %||% 25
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
    t0 <- rng[1] + 0.6 * diff(rng)
    l0 <- lo_f(t0); h0 <- hi_f(t0)
    if (is.finite(l0) && is.finite(h0)) {
      if (order == "dydx") segments(t0, l0, t0, h0, lty = 2, lwd = 2, col = COL_MARK) else segments(l0, t0, h0, t0, lty = 2, lwd = 2, col = COL_MARK)
    }
    cx <- mean(px[ok]); cy <- mean(py[ok])
    text(cx, cy, "D", font = 3, col = COL_MARK)
    title(main = "The region D", font.main = 1, cex.main = 0.9, col.main = COL_MARK)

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
    title(main = "The graph of f over D", font.main = 1, cex.main = 0.9, col.main = COL_MARK)
  }

  res <- new_result(
    list(answer("\\iint_D f(x, y)\\,dA", V, exact = FALSE, exact_tex = exact)),
    steps, code = code, plot = plot_fn,
    plot_caption = c(
      sprintf("<b>On the left: the region D.</b> The dashed line is one fixed value of \\(%s\\). Along it the inner integral is computed from \\(%s = %s\\) to \\(%s = %s\\).", ov, iv, lot, iv, hit),
      "<b>On the right: the graph of \\(f\\) over D.</b> The double integral is the volume between the graph and the \\(xy\\) plane (with a sign where \\(f < 0\\)). Rotate the graph with the sliders.",
      if (!is.finite(a) || !is.finite(b)) "An infinite limit is cut off in the plot. The integral is still computed to ∞."))
  res$plot_height <- 380
  res
}

# Integral: stamfunktion med reglerne fra noterne (hvis de rækker) og numerisk værdi.
# Uden a og b: kun stamfunktionen (ubestemt integral).
solve_integral <- function(g_expr, a = NA, b = NA) {
  g <- make_fun(g_expr, "x")
  gl <- str2lang(g_expr)
  gtex <- to_tex(gl)
  sym <- antiderivative(gl)
  definite <- !is.na(a) || !is.na(b)
  if (definite && (is.na(a) || is.na(b))) stop("Give both a and b, or leave both empty for an antiderivative.", call. = FALSE)

  steps <- list()
  if (!is.null(sym)) {
    steps <- c(steps,
               list(step("Find an antiderivative with the rules from the overview of integration rules:")), sym$steps,
      list(step("The antiderivative (plus an arbitrary constant k):", sprintf("F(x) = %s", to_tex(sym$F))),
           step("Check: differentiate \\(F\\). The app has checked that \\(F'(x) = f(x)\\) at several points.",
                sprintf("F'(x) = %s", to_tex(gl)))))
  } else {
    steps <- c(steps, list(step(paste0("The rules from the notes (the 5 basic rules, (a)–(d), integration by parts and substitution) find no antiderivative.",
                                       if (definite) "The value is found numerically below." else "Give a and b to get the value numerically."))))
  }

  if (!definite) {
    if (is.null(sym)) stop("The rules from the notes find no antiderivative for this expression. Give a and b to get the value of the integral numerically.", call. = FALSE)
    return(new_result(list(answer(sprintf("\\int %s\\,dx", gtex), paste(to_tex(sym$F), "+ k"))), steps,
                      code = c(sprintf("F <- function(x) %s", paste(deparse(sym$F), collapse = "")),
                               sprintf("D(quote(%s), \"x\")   # check: should give the integrand",
                                       paste(deparse(sym$F), collapse = "")))))
  }

  if (a >= b) stop("a must be less than b.", call. = FALSE)
  r <- tryCatch(integrate(g, a, b, subdivisions = 2000L, rel.tol = 1e-12),
                error = function(e) stop(sprintf("The integral could not be computed (%s). Does it diverge?", conditionMessage(e)), call. = FALSE))
  v <- r$value
  closed <- recognize_constant(v)
  # Grænser som π/2 vises pænt i stedet for 1.5708
  bt <- function(x) if (is.infinite(x)) fmt(x) else { rc <- recognize_constant(x); if (is.null(rc)) fmt(x) else rc }
  a_num <- a; b_num <- b
  a <- bt(a_num); b <- bt(b_num)

  if (!is.null(sym) && is.finite(a_num) && is.finite(b_num)) {
    Fv <- function(t) eval(sym$F, list2env(list(x = t), parent = baseenv()))
    Fa <- Fv(a_num); Fb <- Fv(b_num)
    steps <- c(steps, list(step("Insert the limits:",
      tpl("\\int_{`a`}^{`b`} `g`\\,dx = \\Big[F(x)\\Big]_{`a`}^{`b`} = F(`b`) - F(`a`) = `fb` - `fa` = `v`",
          a = a, b = b, g = gtex, fb = Fb, fa = Fa, v = Fb - Fa))))
  } else if (!is.null(sym)) {
    steps <- c(steps,
               list(step("A limit is infinite: \\(F(x)\\) must be taken as a limit. The value is found numerically.")))
  }
  steps <- c(steps, list(
    step("Check with numerical integration (integrate()):",
         tpl("\\int_{`a`}^{`b`} `g` \\,dx = `v` \\quad (\\text{numerical uncertainty at most } `err`)", a = a, b = b,
             g = gtex, v = v, err = signif(r$abs.error, 2)))))
  if (!is.null(closed) && closed != fmt(v)) {   # "1 = 1" giver ingen mening
    steps <- c(steps, list(step("The number is recognized as a nice constant, the exact answer:", sprintf("%s = %s", closed, fmt(v)))))
  } else if (is.null(sym)) {
    steps <- c(steps, list(step("The number does not look like a simple fraction or a fraction times \\(\\pi\\), \\(e\\), \\(\\ln 2\\) or \\(\\sqrt{2}\\). Compare with your own exact value as a decimal number.")))
  }
  answers <- list(answer(tpl("\\int_{`a`}^{`b`} `g`\\,dx", a = a, b = b, g = gtex), v, exact = FALSE,
                         exact_tex = closed))
  if (!is.null(sym)) answers <- c(answers, list(answer("F(x)", to_tex(sym$F))))
  new_result(answers, steps,
             code = c(sprintf("integrate(function(x) %s, %s, %s)$value", g_expr, rnum(a_num), rnum(b_num)),
                                      if (!is.null(sym)) sprintf("D(quote(%s), \"x\")   # check of the antiderivative",
                                                                 paste(deparse(sym$F), collapse = ""))))
}
