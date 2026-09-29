# Kapitel 4: Egen tæthed og transformationer ---------------------------------------

integ <- function(f, lo, hi) {
  r <- tryCatch(integrate(f, lo, hi, subdivisions = 2000L, rel.tol = 1e-10),
                error = function(e) stop(sprintf("Integralet kunne ikke beregnes numerisk (%s).", conditionMessage(e)), call. = FALSE))
  r$value
}

bounds_tex <- function(lo, hi) c(fmt(lo), fmt(hi))

# Byg tætheden: finder c hvis udtrykket indeholder c
build_density <- function(f_expr, lo, hi) {
  if (lo >= hi) stop("Nedre grænse skal være mindre end øvre grænse.", call. = FALSE)
  has_c <- expr_has_var(f_expr, "c")
  f1 <- make_fun(f_expr, "x", list(c = 1))
  steps <- list()
  cval <- NULL
  b <- bounds_tex(lo, hi)
  ftex <- to_tex(str2lang(f_expr))
  if (has_c) {
    f2 <- make_fun(f_expr, "x", list(c = 2))
    probe <- seq(if (is.finite(lo)) lo else -5, if (is.finite(hi)) hi else 5, length.out = 7)[2:6]
    if (max(abs(f2(probe) - 2 * f1(probe))) > 1e-9 * max(1, abs(f1(probe)))) {
      stop("c skal indgå som en konstant faktor, fx c*x^2.", call. = FALSE)
    }
    I <- integ(f1, lo, hi)
    if (I <= 0) stop("Integralet af udtrykket (med c = 1) er ikke positivt.", call. = FALSE)
    cval <- 1 / I
    steps <- c(steps, list(step("En tæthed skal integrere til 1. Sæt c uden for integralet og løs:",
      tpl("\\int_{`lo`}^{`hi`} `f` \\,dx = c \\cdot `I` = 1 \\;\\Rightarrow\\; c = \\frac{1}{`I`} = `c`",
          lo = b[1], hi = b[2], f = ftex, I = I, c = cval))))
  }
  f <- make_fun(f_expr, "x", list(c = if (is.null(cval)) 1 else cval))
  fs <- function(x) ifelse(x >= lo & x <= hi, f(x), 0)
  grid <- seq(if (is.finite(lo)) lo else -50, if (is.finite(hi)) hi else 50, length.out = 2001)
  if (any(f(grid) < -1e-10, na.rm = TRUE)) stop("Tætheden er negativ et sted i intervallet. En tæthed skal være ≥ 0.", call. = FALSE)
  tot <- integ(f, lo, hi)
  if (abs(tot - 1) > 1e-6) {
    stop(sprintf("Tætheden integrerer til %s, ikke 1. Skriv en konstant c i udtrykket, hvis den skal findes.", fmt_txt(tot)), call. = FALSE)
  }
  list(f = f, fs = fs, cval = cval, steps = steps, lo = lo, hi = hi, ftex = ftex, b = b, f_expr = f_expr)
}

find_quantile <- function(Fn, u, lo, hi) {
  L <- if (is.finite(lo)) lo else { l <- -1; while (Fn(l) > u) l <- l * 2; l }
  H <- if (is.finite(hi)) hi else { h <- 1; while (Fn(h) < u) h <- h * 2; h }
  uniroot(function(z) Fn(z) - u, c(L, H), tol = 1e-10)$root
}

solve_custom_cont <- function(f_expr, lo, hi, x0 = NA, a = NA, b = NA, q = NA, g_expr = "") {
  dens <- build_density(f_expr, lo, hi)
  f <- dens$f; B <- dens$b
  steps <- dens$steps
  Fn <- function(t) if (t <= lo) 0 else integ(f, lo, min(t, hi))

  EX <- integ(function(x) x * f(x), lo, hi)
  EX2 <- integ(function(x) x^2 * f(x), lo, hi)
  V <- EX2 - EX^2
  steps <- c(steps, list(
    step("Middelværdi:", tpl("E[X] = \\int_{`lo`}^{`hi`} x \\cdot f_X(x)\\,dx = \\int_{`lo`}^{`hi`} x \\cdot `f` \\,dx = `v`",
                             lo = B[1], hi = B[2], f = if (is.null(dens$cval)) dens$ftex else sub("\\bc\\b", fmt(dens$cval), dens$ftex), v = EX)),
    step("Andet moment:", tpl("E[X^2] = \\int_{`lo`}^{`hi`} x^2 f_X(x)\\,dx = `v`", lo = B[1], hi = B[2], v = EX2)),
    step("Varians via genvejsformlen:", tpl("\\operatorname{Var}(X) = E[X^2] - (E[X])^2 = `a` - `b`^2 = `v`, \\quad \\sigma = `s`",
                                             a = EX2, b = fmtp(EX), v = V, s = sqrt(max(V, 0))))
  ))
  answers <- list()
  if (!is.null(dens$cval)) answers <- c(answers, list(answer("c", dens$cval)))
  answers <- c(answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", V),
                             answer("\\sigma_X", sqrt(max(V, 0)), exact = FALSE)))
  cexpr <- if (is.null(dens$cval)) "" else sprintf(", c = %s", rnum(dens$cval))
  code <- c(sprintf("f <- function(x%s) %s", if (is.null(dens$cval)) "" else sprintf(", c = %s", rnum(dens$cval)), f_expr),
            sprintf("lo <- %s; hi <- %s", rnum(lo), rnum(hi)))
  if (!is.null(dens$cval)) code <- c(code, sprintf("# c fundet som 1 / integrate(function(x) f(x, c = 1), lo, hi)$value"))
  code <- c(code, "EX  <- integrate(function(x) x * f(x), lo, hi)$value",
            "EX2 <- integrate(function(x) x^2 * f(x), lo, hi)$value", "VarX <- EX2 - EX^2")

  if (!is.na(x0)) {
    v <- Fn(x0)
    steps <- c(steps, list(step("Fordelingsfunktionen i x:", tpl("F_X(`x`) = P(X \\le `x`) = \\int_{`lo`}^{`x`} f_X(t)\\,dt = `v`", x = x0, lo = B[1], v = v))))
    answers <- c(answers, list(answer(tpl("F_X(`x`)", x = x0), v)))
    code <- c(code, sprintf("integrate(f, lo, %s)$value   # F(%s)", rnum(x0), rnum(x0)))
  }
  if (!is.na(a) && !is.na(b)) {
    if (a > b) stop("a skal være mindre end b.", call. = FALSE)
    v <- integ(f, max(a, lo), min(b, hi))
    if (max(a, lo) >= min(b, hi)) v <- 0
    steps <- c(steps, list(step("Sandsynlighed for et interval = arealet under tætheden:", tpl("P(`a` < X < `b`) = \\int_{`a`}^{`b`} f_X(x)\\,dx = `v`", a = a, b = b, v = v))))
    answers <- c(answers, list(answer(tpl("P(`a` < X < `b`)", a = a, b = b), v)))
    code <- c(code, sprintf("integrate(f, %s, %s)$value", rnum(max(a, lo)), rnum(min(b, hi))))
  }
  if (!is.na(q)) {
    if (q <= 0 || q >= 1) stop("q skal ligge strengt mellem 0 og 1.", call. = FALSE)
    v <- find_quantile(Fn, q, lo, hi)
    steps <- c(steps, list(step(if (q == 0.5) "Medianen løser F(m) = 1/2:" else "Fraktilen løser F(x) = q:",
                                tpl("\\int_{`lo`}^{x} f_X(t)\\,dt = `q` \\;\\Rightarrow\\; x = `v`", lo = B[1], q = q, v = v))))
    answers <- c(answers, list(answer(if (q == 0.5) "\\text{median}" else tpl("x_{`q`}", q = q), v, exact = FALSE)))
    code <- c(code, sprintf("uniroot(function(x) integrate(f, lo, x)$value - %s, c(lo, hi))$root", rnum(q)))
  }
  if (nzchar(trimws(g_expr))) {
    g <- make_fun(g_expr, "x")
    EG <- integ(function(x) g(x) * f(x), lo, hi)
    steps <- c(steps, list(step("LOTUS: E[g(X)] = ∫ g(x) f(x) dx (uden først at finde fordelingen af g(X)):",
                                tpl("E[`g`] = \\int_{`lo`}^{`hi`} `g` \\cdot f_X(x)\\,dx = `v`",
                                    g = to_tex(str2lang(g_expr)), lo = B[1], hi = B[2], v = EG))))
    answers <- c(answers, list(answer("E[g(X)]", EG)))
    code <- c(code, sprintf("integrate(function(x) (%s) * f(x), lo, hi)$value", g_expr))
  }

  plo <- if (is.finite(lo)) lo else find_quantile(Fn, 0.001, lo, hi)
  phi <- if (is.finite(hi)) hi else find_quantile(Fn, 0.999, lo, hi)
  xs <- seq(plo, phi, length.out = 400)
  new_result(answers, steps, code = code,
    plot = function() {
      y <- f(xs)
      plot(xs, y, type = "l", lwd = 2, col = COL_INK, xlab = "x", ylab = "f(x)", bty = "l", las = 1,
           ylim = c(0, max(y[is.finite(y)]) * 1.08))
      if (!is.na(a) && !is.na(b)) {
        l2 <- max(a, plo); h2 <- min(b, phi)
        if (h2 > l2) { xx <- seq(l2, h2, length.out = 200)
          polygon(c(l2, xx, h2), c(0, f(xx), 0), col = COL_FILL, border = NA); lines(xs, y, lwd = 2, col = COL_INK) }
      }
      abline(h = 0, col = COL_GRID)
    })
}

# Transformation Y = g(X) -----------------------------------------------------------
# Med invers h(y) (g monoton): f_Y(y) = f_X(h(y)) |h'(y)|, h' findes symbolsk med D().
# Uden invers: CDF-metoden numerisk, F_Y(y) = P(g(X) <= y).

solve_transform <- function(f_expr, lo, hi, g_expr, h_expr = "", y0 = NA) {
  dens <- build_density(f_expr, lo, hi)
  f <- dens$f; B <- dens$b
  g <- make_fun(g_expr, "x")
  gtex <- to_tex(str2lang(g_expr))
  steps <- dens$steps
  EY <- integ(function(x) g(x) * f(x), lo, hi)
  EY2 <- integ(function(x) g(x)^2 * f(x), lo, hi)
  VY <- EY2 - EY^2
  steps <- c(steps, list(
    step("Middelværdi af Y med LOTUS (kræver ikke fordelingen af Y):",
         tpl("E[Y] = \\int_{`lo`}^{`hi`} `g` \\cdot f_X(x)\\,dx = `v`", lo = B[1], hi = B[2], g = gtex, v = EY)),
    step(NULL, tpl("E[Y^2] = \\int g(x)^2 f_X(x)\\,dx = `a`, \\quad \\operatorname{Var}(Y) = `a` - `b`^2 = `v`", a = EY2, b = fmtp(EY), v = VY))
  ))
  answers <- list(answer("E[Y]", EY), answer("\\operatorname{Var}(Y)", VY))
  code <- c(sprintf("f <- function(x) %s   # på [%s, %s]", if (is.null(dens$cval)) f_expr else sprintf("(function(c) %s)(%s)", f_expr, rnum(dens$cval)), rnum(lo), rnum(hi)),
            sprintf("g <- function(x) %s", g_expr),
            sprintf("integrate(function(x) g(x) * f(x), %s, %s)$value   # E[Y]", rnum(lo), rnum(hi)))

  # Y's værdimængde (numerisk)
  xg <- seq(if (is.finite(lo)) lo else -50, if (is.finite(hi)) hi else 50, length.out = 4001)
  gv <- g(xg)
  ends <- suppressWarnings(g(c(lo, hi)))
  ends <- ends[!is.nan(ends)]
  yr <- range(c(gv[is.finite(gv)], ends))            # Y's værdimængde (kan være uendelig)
  yplot <- range(gv[is.finite(gv)])                   # endeligt udsnit til plottet
  fY <- NULL

  if (nzchar(trimws(h_expr))) {
    h <- make_fun(h_expr, "y")
    hl <- str2lang(h_expr)
    dh <- tryCatch(D(hl, "y"), error = function(e) stop("Kan ikke differentiere h(y) symbolsk. Brug kun +, -, *, /, ^, exp, log og sqrt.", call. = FALSE))
    dhf <- function(y) { env <- list2env(list(y = y), parent = baseenv()); r <- eval(dh, env); if (length(r) == 1) rep(r, length(y)) else r }
    # tjek at h er invers til g
    xt <- quantile(xg, c(.2, .4, .6, .8))
    if (max(abs(h(g(xt)) - xt)) > 1e-6 * max(1, abs(xt))) {
      stop("h(y) ser ikke ud til at være den inverse af g(x) på intervallet: h(g(x)) ≠ x.", call. = FALSE)
    }
    incr <- g(xt[4]) > g(xt[1])
    fY <- function(y) ifelse(y >= yr[1] & y <= yr[2], f(h(y)) * abs(dhf(y)), 0)
    steps <- c(steps, list(
      step(sprintf("g er %s på intervallet, så transformationsformlen kan bruges med den inverse x = h(y):", if (incr) "voksende" else "aftagende"),
           "f_Y(y) = f_X\\big(h(y)\\big)\\,\\left|h'(y)\\right|"),
      step("Differentiér den inverse:", sprintf("h(y) = %s \\;\\Rightarrow\\; h'(y) = %s", to_tex(hl), to_tex(dh))),
      step("Indsæt:", sprintf("f_Y(y) = f_X\\!\\left(%s\\right) \\cdot \\left|%s\\right|, \\quad %s \\le y \\le %s",
                              to_tex(hl), to_tex(dh), fmt(yr[1]), fmt(yr[2])))
    ))
    code <- c(code, sprintf("h <- function(y) %s", h_expr),
              sprintf("dh <- D(quote(%s), \"y\")   # %s", h_expr, paste(deparse(dh), collapse = "")),
              "fY <- function(y) f(h(y)) * abs(eval(dh, list(y = y)))")
    if (!is.na(y0)) {
      v <- fY(y0)
      FY <- if (y0 <= yr[1]) 0 else if (y0 >= yr[2]) 1 else {
        hv <- h(y0); Fx <- integ(f, lo, hv)
        if (incr) Fx else 1 - Fx
      }
      steps <- c(steps, list(
        step(NULL, tpl("f_Y(`y`) = f_X(`h`) \\cdot |`d`| = `v`", y = y0, h = h(y0), d = dhf(y0), v = v)),
        step(if (incr) "Fordelingsfunktion: g voksende, så g(X) ≤ y ⇔ X ≤ h(y)." else "Fordelingsfunktion: g aftagende, så g(X) ≤ y ⇔ X ≥ h(y).",
             if (incr) tpl("F_Y(`y`) = F_X(h(`y`)) = F_X(`h`) = `v`", y = y0, h = h(y0), v = FY) else
               tpl("F_Y(`y`) = 1 - F_X(h(`y`)) = 1 - F_X(`h`) = `v`", y = y0, h = h(y0), v = FY))
      ))
      answers <- c(answers, list(answer(tpl("f_Y(`y`)", y = y0), v, exact = FALSE), answer(tpl("F_Y(`y`)", y = y0), FY)))
    }
  } else {
    steps <- c(steps, list(step("Uden invers bruges CDF-metoden: find F_Y(y) = P(g(X) ≤ y) og differentiér. Her beregnes den numerisk.",
                                "F_Y(y) = P\\big(g(X) \\le y\\big) = \\int_{\\{x:\\, g(x) \\le y\\}} f_X(x)\\,dx, \\qquad f_Y(y) = F_Y'(y)")))
    FYn <- function(y) sum(f(xg) * (gv <= y)) * (xg[2] - xg[1])
    if (!is.na(y0)) {
      FY <- min(1, max(0, FYn(y0)))
      set <- xg[gv <= y0]
      steps <- c(steps, list(step(sprintf("Mængden {x : g(x) ≤ %s} er ca. [%s, %s]%s.", fmt_txt(y0),
                                          if (length(set)) fmt_txt(min(set)) else "–", if (length(set)) fmt_txt(max(set)) else "–",
                                          if (length(set) && any(diff(which(gv <= y0)) > 1)) " (består af flere stykker)" else ""),
                                  tpl("F_Y(`y`) \\approx `v`", y = y0, v = FY))))
      answers <- c(answers, list(answer(tpl("F_Y(`y`)", y = y0), FY, exact = FALSE)))
    }
    eps <- diff(yplot) / 400
    fY <- function(y) vapply(y, function(t) max(0, (FYn(t + eps) - FYn(t - eps)) / (2 * eps)), numeric(1))
    code <- c(code, "# CDF-metoden: F_Y(y) = P(g(X) <= y); løs uligheden g(x) <= y for x og integrér f over den mængde")
  }

  ys <- seq(yplot[1], yplot[2], length.out = 300)
  res <- new_result(answers, steps, code = code,
    plot = function() {
      yy <- fY(ys); yy[!is.finite(yy)] <- NA
      top <- quantile(yy, 0.98, na.rm = TRUE) * 1.3
      plot(ys, yy, type = "l", lwd = 2, col = COL_INK, xlab = "y", ylab = expression(f[Y](y)), bty = "l", las = 1,
           ylim = c(0, max(top, 1e-9)))
      abline(h = 0, col = COL_GRID)
    })
  res
}
