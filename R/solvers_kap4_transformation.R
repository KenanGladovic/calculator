# Kapitel 4: transformation Y = g(X) -----------------------------------------------------------
#
# g deles op i monotone stykker. På hvert stykke findes den inverse h (numerisk, eller
# symbolsk hvis den er givet), og f_Y(y) = Σ f_X(h(y)) / |g'(h(y))|. Resultatet tilpasses
# derefter en pæn lukket form og sammenlignes med standardfordelingerne.

# g'(x): symbolsk med D() hvis muligt, ellers numerisk
deriv_fun <- function(g_expr, g, consts = list()) {
  dg <- tryCatch(D(str2lang(g_expr), "x"), error = function(e) NULL)
  if (!is.null(dg)) {
    return(list(expr = dg, f = function(x) {
      env <- list2env(c(list(x = x), consts), parent = baseenv()); r <- eval(dg, env)
      if (length(r) == 1) rep(r, length(x)) else r
    }))
  }
  list(expr = NULL, f = function(x) { h <- 1e-6 * pmax(1, abs(x)); (g(x + h) - g(x - h)) / (2 * h) })
}

# Del [L, H] i stykker hvor g er monoton
monotone_pieces <- function(g, dgf, L, H) {
  xg <- seq(L, H, length.out = 4001)
  gv <- g(xg)
  d <- sign(diff(gv))
  d[d == 0] <- NA
  # fyld flade/ukendte punkter med nabofortegn
  for (i in seq_along(d)) if (is.na(d[i]) && i > 1) d[i] <- d[i - 1]
  if (all(is.na(d))) stop("g is constant on the interval.", call. = FALSE)
  d[is.na(d)] <- d[which(!is.na(d))[1]]
  turns <- which(diff(d) != 0)
  cuts <- vapply(turns, function(i) {
    a <- xg[i]; b <- xg[i + 2]
    r <- tryCatch(uniroot(dgf, c(a, b), tol = 1e-12)$root, error = function(e) xg[i + 1])
    snap(r, 1e-9)   # vendepunktet 0 kommer ellers ud som 1e-15, og så bliver R_Y = (7.8e-8, ∞) for √|x|
  }, numeric(1))
  br <- c(L, cuts, H)
  lapply(seq_len(length(br) - 1), function(i) {
    a <- br[i]; b <- br[i + 1]
    list(a = a, b = b, incr = g(a + 0.75 * (b - a)) > g(a + 0.25 * (b - a)))
  })
}

# Potensen 1/2 som kvadratrod, så x_i = y^(1/2) vises som √y
sqrt_power <- function(e) {
  if (!is.call(e)) return(e)
  if (identical(e[[1]], as.name("^"))) {
    p <- tryCatch(eval(e[[3]], baseenv()), error = function(err) NA)
    if (is.numeric(p) && isTRUE(all.equal(p, 0.5))) return(call("sqrt", sqrt_power(e[[2]])))
  }
  as.call(lapply(as.list(e), sqrt_power))
}

# CDF-metoden for en ikke-monoton g ([IPSR] 4.1.3): F_Y(y) = P(g(X) <= y) skrevet med F_X i x_i(y) = g^{-1}(y),
# ét udtryk pr. del af R_Y (hvor de samme stykker er "delvist" med), og f_Y(y) = F_Y'(y) med kædereglen.
# Stykkerne er monotone; inv_on(pc, y) giver x_i(y) numerisk, hs de symbolske inverse, dtex skriver x_i'(y) pænt.
cdf_method_steps <- function(pieces, hs, lo, hi, ylo, yhi, inv_on, dtex) {
  # y^(1/2) skrives som √y, og et negativt led får parentes, når det ganges på
  hs <- lapply(hs, sqrt_power)
  par_neg <- function(t) if (startsWith(t, "-")) sprintf("\\left(%s\\right)", t) else t
  num_tex <- function(v) if (is.infinite(v)) (if (v > 0) "\\infty" else "-\\infty") else fmt(v)
  br <- sort(unique(c(ylo, yhi, unlist(lapply(pieces, function(p) c(p$ylo, p$yhi))))))
  br <- br[br >= ylo & br <= yhi]
  cases_F <- character(); cases_f <- character(); conds <- character()
  for (k in seq_len(length(br) - 1)) {
    y1 <- br[k]; y2 <- br[k + 1]
    ym <- if (is.finite(y1) && is.finite(y2)) (y1 + y2) / 2 else if (is.finite(y1)) y1 + 1 else y2 - 1
    # Intervaller for {x i stykket: g(x) <= y}: (venstre, højre) med tal eller x_i(y)
    iv <- list()
    for (i in seq_along(pieces)) {
      pc <- pieces[[i]]
      if (ym >= pc$yhi) iv[[length(iv) + 1]] <- list(l = pc$a, r = pc$b, lt = NULL, rt = NULL)
      else if (ym > pc$ylo) {
        xi <- inv_on(pc, ym)
        iv[[length(iv) + 1]] <- if (pc$incr) list(l = pc$a, r = xi, lt = NULL, rt = i) else list(l = xi, r = pc$b, lt = i, rt = NULL)
      }
    }
    iv <- iv[order(vapply(iv, `[[`, 0, "l"))]
    # Sæt sammen, når et interval slutter, hvor det næste begynder (fx (-√y, 0] og (0, √y])
    m <- list()
    for (a in iv) {
      n <- length(m)
      if (n && abs(m[[n]]$r - a$l) <= 1e-9 * max(1, abs(a$l))) { m[[n]]$r <- a$r; m[[n]]$rt <- a$rt }
      else m[[n + 1]] <- a
    }
    end_tex <- function(v, idx) if (!is.null(idx)) to_tex(hs[[idx]]) else num_tex(v)
    FX_at <- function(v, idx) sprintf("F_X\\left(%s\\right)", end_tex(v, idx))
    terms <- character(); dterms <- character()
    for (a in m) {
      right <- if (!is.null(a$rt) || a$r < hi) FX_at(a$r, a$rt) else "1"
      left <- if (!is.null(a$lt) || a$l > lo) FX_at(a$l, a$lt)
      terms <- c(terms, if (is.null(left)) right else sprintf("%s - %s", right, left))
      if (!is.null(a$rt)) dterms <- c(dterms, sprintf("+ f_X\\left(%s\\right) \\cdot %s", end_tex(NA, a$rt),
                                                      par_neg(dtex(D(hs[[a$rt]], "y")))))
      if (!is.null(a$lt)) dterms <- c(dterms, sprintf("- f_X\\left(%s\\right) \\cdot %s", end_tex(NA, a$lt),
                                                      par_neg(dtex(D(hs[[a$lt]], "y")))))
    }
    sets <- paste(vapply(m, function(a) sprintf("%s \\le X \\le %s", end_tex(a$l, a$lt), end_tex(a$r, a$rt)), ""),
                  collapse = " \\text{ or } ")
    conds <- c(conds, sprintf("y \\in (%s,\\ %s)", num_tex(y1), num_tex(y2)))
    cases_F <- c(cases_F, sprintf("P(%s) = %s", sets, paste(terms, collapse = " + ")))
    cases_f <- c(cases_f, sub("^\\+ ", "", paste(dterms, collapse = " ")))
  }
  one_case <- length(conds) == 1
  show <- function(lhs, vals) if (one_case) sprintf("%s = %s \\quad \\text{for } %s", lhs, vals, conds)
    else sprintf("%s = \\begin{cases} %s \\end{cases}", lhs,
                 paste(sprintf("%s, & %s", vals, conds), collapse = " \\\\ "))
  list(
    step(sprintf("Write \\(\\{g(X) \\le y\\}\\) as an event for \\(X\\). For \\(y \\in R_Y\\)%s:",
                 if (one_case) "" else ", the event changes where a piece is either fully included or not included at all"),
         show("F_Y(y) = P(g(X) \\le y)", cases_F)),
    step("Differentiate with the chain rule, \\(\\frac{d}{dy} F_X(x_i(y)) = f_X(x_i(y))\\, x_i'(y)\\):",
         show("f_Y(y) = F_Y'(y)", cases_f)))
}

solve_transform <- function(f_expr, lo, hi, g_expr, h_expr = "", y0 = NA, consts = list()) {
  # Navne som lambda får selv en testværdi, så man ikke skal huske feltet "Symbolske parametre"
  pw <- use_piecewise(f_expr, lo, hi)
  f_expr <- pw$f_expr; lo <- pw$lo; hi <- pw$hi
  consts <- auto_consts(c(f_expr, g_expr, h_expr), consts)
  auto <- attr(consts, "auto")
  dens <- build_density(f_expr, lo, hi, consts, pieces = pw$pieces)
  f <- dens$f; B <- dens$b
  g <- make_fun(g_expr, "x", consts)
  gl <- str2lang(g_expr)
  gtex <- to_tex(gl)
  # Parentes om g i LOTUS, når g er en sum: (e^{2x} - 1) · f_X(x), ikke e^{2x} - 1 · f_X(x)
  gtex_f <- if (is_fn(strip_paren(gl), "+") || is_fn(strip_paren(gl), "-")) paste0("\\left(", gtex, "\\right)") else gtex
  steps <- c(consts_step(consts), dens$steps)
  EY <- integ_or_inf(function(x) g(x) * f(x), lo, hi)
  EY2 <- integ_or_inf(function(x) g(x)^2 * f(x), lo, hi)
  VY <- if (is.finite(EY) && is.finite(EY2)) EY2 - EY^2 else Inf
  lotus_steps <- list(
    step(paste("Optional check with LOTUS (does not require the distribution of \\(Y\\))", book_ref("kont_forv")) |> paste0(":"),
         tpl("E[Y] = \\int_{`lo`}^{`hi`} `g` \\cdot f_X(x)\\,dx = `v`", lo = B[1], hi = B[2], g = gtex_f,
             v = val_tex(EY))),
    step(NULL, tpl("E[Y^2] = \\int g(x)^2 f_X(x)\\,dx = `a`, \\quad \\operatorname{Var}(Y) = E[Y^2] - E[Y]^2 = `a` - \\left(`b`\\right)^2 = `v`",
                   a = val_tex(EY2), b = val_tex(EY), v = val_tex(VY)))
  )
  answers <- list(answer("E[Y]", EY), answer("\\operatorname{Var}(Y)", VY))
  fdef <- if (is.null(dens$cval)) f_expr else sprintf("(function(c) %s)(%s)", f_expr, rnum(dens$cval))
  code <- c(sprintf("f <- function(x) %s   # on [%s, %s]", fdef, rnum(lo), rnum(hi)),
            sprintf("g <- function(x) %s", g_expr),
            sprintf("integrate(function(x) g(x) * f(x), %s, %s)$value   # E[Y]", rnum(lo), rnum(hi)))

  # Effektivt x-interval (uendelige ender skæres, hvor X næsten aldrig kommer)
  FX <- function(t) if (t <= lo) 0 else integ(f, lo, min(t, hi))
  L <- if (is.finite(lo)) lo else find_quantile(FX, 1e-12, lo, hi)
  H <- if (is.finite(hi)) hi else find_quantile(FX, 1 - 1e-12, lo, hi)
  D1 <- deriv_fun(g_expr, g, consts)
  pieces <- monotone_pieces(g, D1$f, L, H)

  # Y-værdier i stykkernes ender. Ved uendelige x-ender bruges grænseværdien g(±∞)
  end_val <- function(x, is_end_inf) {
    if (is_end_inf) { v <- suppressWarnings(g(x)); if (is.nan(v)) g(if (x > 0) H else L) else v } else g(x)
  }
  for (i in seq_along(pieces)) {
    pa <- pieces[[i]]
    ya <- if (i == 1 && is.infinite(lo)) end_val(-Inf, TRUE) else g(pa$a)
    yb <- if (i == length(pieces) && is.infinite(hi)) end_val(Inf, TRUE) else g(pa$b)
    pieces[[i]]$ylo <- min(ya, yb); pieces[[i]]$yhi <- max(ya, yb)
  }
  ylo <- min(vapply(pieces, `[[`, 0, "ylo")); yhi <- max(vapply(pieces, `[[`, 0, "yhi"))

  # Invers på et stykke: numerisk med uniroot
  # Endepunkter hvor g er uendelig (fx -log(x) i 0) rykkes en anelse ind
  inner <- function(pc) {
    w <- (pc$b - pc$a) * 1e-12
    c(if (is.finite(g(pc$a))) pc$a else pc$a + w, if (is.finite(g(pc$b))) pc$b else pc$b - w)
  }
  inv_on <- function(pc, y) {
    br <- inner(pc); ga <- g(br[1]); gb <- g(br[2])
    vapply(y, function(t) {
      if (t < min(ga, gb) || t > max(ga, gb)) return(NA_real_)
      uniroot(function(x) g(x) - t, br, tol = 1e-13)$root
    }, numeric(1))
  }
  fY <- function(y) vapply(y, function(t) {
    if (t <= ylo || t >= yhi) return(0)
    s <- 0
    for (pc in pieces) {
      x <- inv_on(pc, t)
      if (!is.na(x)) s <- s + f(x) / abs(D1$f(x))
    }
    s
  }, numeric(1))

  # Mellemregningerne følger [IPSR] Example 4.9 (Theorem 4.1 i [IPSR], Theorem 4.1′ på Ugeseddel 6):
  # 1. R_Y, 2. g' og monotoni, 3. x_1 = g^{-1}(y), 4. f_X(x_1)/|g'(x_1)| i x_1, 5. udtrykt i y,
  # 6. resultat med "0 ellers" og standardfordeling. LOTUS kommer til sidst som valgfri kontrol.
  one <- length(pieces) == 1
  ref <- book_ref("transformation")
  supp_tex <- sprintf("(%s,\\ %s)", fmt(lo), fmt(hi))
  ry_tex <- sprintf("(%s,\\ %s)", fmt(ylo), fmt(yhi))
  fl <- str2lang(f_expr)
  cval <- if (!is.null(dens$cval)) snap(dens$cval)
  x1 <- as.symbol("x_1")
  # Fortegn af et udtryk i variablen v på punkterne pts (bruges til |g'| og til at tjekke monotoni)
  sgn_at <- function(v, pts) function(e) {
    vals <- tryCatch(suppressWarnings(eval(e, list2env(c(setNames(list(pts), v), consts), parent = baseenv()))),
                     error = function(err) NA)
    if (length(vals) == 1) vals <- rep(vals, length(pts))
    if (any(!is.finite(vals))) NA else if (all(vals > 0)) 1 else if (all(vals < 0)) -1 else NA
  }
  pretty_tex <- function(e, v, sgn) tryCatch(with_var(v, ms_tex(ms_of(e, sgn))), error = function(err) to_tex(e))

  # 1. Værdimængden
  # Teksten i trinnene bruger \( \), så symbolerne vises som formler (KaTeX), ikke som x₁ og |g'(x₁)|
  steps <- c(steps, list(step(sprintf("The range \\(R_Y\\): \\(X\\) lies in \\(R_X = %s\\), so \\(Y = g(X)\\) lies in \\(R_Y = %s\\) %s.", supp_tex, ry_tex, ref),
                              sprintf("R_Y = g\\big(%s\\big) = %s", supp_tex, ry_tex))))

  # 2. g' og monotoni. Fortegnet af g' afgør, om g er voksende eller aftagende
  dg_tex <- if (!is.null(D1$expr)) pretty_tex(D1$expr, "x", sgn_at("x", y_pts(lo, hi)))
  if (one) {
    incr <- pieces[[1]]$incr
    steps <- c(steps, list(step(sprintf(
      "Check monotonicity: for \\(x \\in R_X = %s\\), \\(g'(x) %s 0\\), so \\(g\\) is strictly %s and differentiable. Therefore the transformation theorem applies %s %s:",
      supp_tex, if (incr) ">" else "<", if (incr) "increasing" else "decreasing", sheet_ref("thm41"), ref),
      paste0("\\begin{aligned} g'(x) &= ", if (!is.null(dg_tex)) dg_tex else "\\text{found numerically}",
             " \\\\ f_Y(y) &= \\begin{cases} \\dfrac{f_X(x_1)}{\\left|g'(x_1)\\right|}, & \\text{where } g(x_1) = y \\\\ 0, & \\text{if } g(x) = y \\text{ has no solution} \\end{cases} \\end{aligned}"))))
  } else {
    # Ikke monoton: Theorem 4.2 (sum over monotone stykker) er ikke pensum, så CDF-metoden bruges (Kenan, 28.12.2026)
    steps <- c(steps, list(step(sprintf(
      "Check monotonicity: \\(g'(x)\\) changes sign on \\(R_X = %s\\), so \\(g\\) is not monotone, and Theorem 4.1 cannot be used directly. Use the CDF method %s: find \\(F_Y(y) = P(g(X) \\le y)\\) as a probability for \\(X\\), and differentiate. \\(g\\) is monotone on each of the pieces %s:",
      supp_tex, ref, paste(vapply(pieces, function(p) sprintf("\\((%s, %s)\\)", fmt(p$a), fmt(p$b)), ""), collapse = ", ")),
      paste0(if (!is.null(dg_tex)) paste0("g'(x) = ", dg_tex, ", \\qquad ") else "",
             "F_Y(y) = P(Y \\le y) = P(g(X) \\le y), \\qquad f_Y(y) = F_Y'(y)"))))
  }

  # 3. Den inverse: given af brugeren, ellers fundet symbolsk ved at isolere x_1 i y = g(x_1)
  hs <- NULL
  inv_eqs <- NULL
  if (nzchar(trimws(h_expr))) {
    h <- make_fun(h_expr, "y", consts)
    hl <- str2lang(h_expr)
    parse_safe(h_expr, c("y", names(consts)))
    xt <- seq(pieces[[1]]$a, pieces[[1]]$b, length.out = 6)[2:5]
    if (max(abs(h(g(xt)) - xt)) > 1e-6 * max(1, abs(xt))) {
      stop("h(y) does not seem to be the inverse of g(x) when x is in R_X: h(g(x)) ≠ x.", call. = FALSE)
    }
    tryCatch(D(hl, "y"), error = function(e) stop("Cannot differentiate h(y) symbolically. Use only +, -, *, /, ^, exp, log and sqrt.", call. = FALSE))
    if (one) hs <- list(hl)
  } else {
    cands <- tryCatch(sym_inverse(do.call(substitute, list(gl, list(x = x1))), v = "x_1"), error = function(e) list())
    picked <- lapply(pieces, function(pc) pick_inverse(cands, g, pc, consts))
    if (length(cands) && !any(vapply(picked, is.null, logical(1)))) {
      hs <- lapply(picked, `[[`, "h")
      inv_eqs <- picked[[1]]$eqs
    }
  }

  sym <- NULL
  y_ok <- function(ex) tryCatch({
    yp <- y_pts(ylo, yhi)
    a <- eval(ex, list2env(c(list(y = yp), consts), parent = baseenv()))
    if (length(a) == 1) a <- rep(a, length(yp))
    b <- fY(yp)
    all(is.finite(a)) && max(abs(a - b)) <= 1e-6 * max(1, abs(b))
  }, error = function(e) FALSE)

  if (!is.null(hs) && one) {
    h1 <- hs[[1]]
    h1_tex <- to_tex(h1)
    steps <- c(steps, list(step(
      if (!is.null(inv_eqs)) "Find \\(x_1 = g^{-1}(y)\\): isolate \\(x_1\\) in \\(y = g(x_1)\\), one step at a time:" else "The inverse, as you have written it:",
      if (!is.null(inv_eqs)) inverse_tex(inv_eqs) else paste0("x_1 = ", h1_tex))))
    f1 <- do.call(substitute, list(fl, c(list(x = x1), if (!is.null(cval)) list(c = cval))))
    sx1 <- sgn_at("x_1", y_pts(lo, hi))
    steps <- c(steps, list(step(sprintf(
      "Check: \\(y \\in %s\\) gives \\(x_1 \\in %s = R_X\\), i.e. the range of \\(X\\): the \\(x\\) where \\(f_X(x) > 0\\) ([IPSR] 4.1.1). Therefore the part of \\(f_X\\) that is not 0 is used:",
      ry_tex, supp_tex),
                                paste0("f_X(x_1) = ", pretty_tex(f1, "x_1", sx1)))))
    code <- c(code, sprintf("h <- function(y) %s   # x_1 = g^{-1}(y)", paste(deparse(h1), collapse = "")),
              sprintf("dg <- D(quote(%s), \"x\")", g_expr),
              "fY <- function(y) f(h(y)) / abs(eval(dg, list(x = h(y))))   # Theorem 4.1′ (Ugeseddel 6)")

    # 4. Sæt ind: f_X(x_1) / |g'(x_1)|, stadig i x_1
    q <- NULL
    if (!is.null(D1$expr)) {
      dg1 <- do.call(substitute, list(D1$expr, list(x = x1)))
      s <- sx1(dg1)
      if (!is.na(s)) q <- tryCatch(with_var("x_1", {
        mf <- ms_of(f1, sx1)
        md <- ms_of(dg1, sx1)
        if (s < 0) md <- ms_neg(md)
        list(mf = mf, md = md, mq = ms_mul(mf, ms_inv(md)), s = s)
      }), error = function(e) NULL)
    }
    if (!is.null(q)) {
      with_var("x_1", {
        abs_tex <- ms_tex(q$md)
        fx_tex <- ms_tex(q$mf)
        q_tex <- ms_tex(q$mq)
        mid <- if (length(q$md) == 1 && length(q$mf) == 1 && fx_tex != "1") paste(fx_tex, "\\cdot", ms_tex(ms_inv(q$md)))
        q_expr <- ms_expr(q$mq)
      })
      chain <- unique(c(sprintf("\\frac{%s}{%s}", fx_tex, abs_tex), mid, q_tex))
      steps <- c(steps, list(
        step(sprintf("Insert. Since \\(g'(x_1) %s 0\\), \\(\\left|g'(x_1)\\right| = %sg'(x_1)\\):",
                     if (q$s > 0) ">" else "<", if (q$s > 0) "" else "-"),
             paste0("\\left|g'(x_1)\\right| = ", abs_tex)),
        step("Divide by \\(\\left|g'(x_1)\\right|\\), and keep everything in \\(x_1\\) for now:",
             paste0("f_Y(y) = \\frac{f_X(x_1)}{\\left|g'(x_1)\\right|} = ", paste(chain, collapse = " = ")))))

      # 5. Udtryk i y: sæt x_1 = g^{-1}(y) ind og forenkl. Nævn kun de potensregler, der blev brugt
      SYMV$rules <- character()
      ey <- do.call(substitute, list(q_expr, list(x_1 = call("(", h1))))
      my <- tryCatch(with_var("y", ms_of(ey, sgn_at("y", y_pts(ylo, yhi)))), error = function(e) NULL)
      rules <- SYMV$rules
      if (!is.null(my) && y_ok(ms_expr(my))) {
        y_tex0 <- ms_tex(my)
        my <- with_var("y", ms_collect_poly(my, sgn_at("y", y_pts(ylo, yhi))))
        y_tex <- ms_tex(my)
        chain_y <- if (y_tex0 != y_tex) paste(y_tex0, "=", y_tex) else y_tex
        sub_tex <- gsub("x_1", paste0("\\left(", h1_tex, "\\right)"), q_tex, fixed = TRUE)
        rt <- rules_text(rules)
        steps <- c(steps, list(step(
          paste0("Expressed in y: put \\(x_1 =", h1_tex, "\\)", if (nzchar(rt)) paste0(", and use", rt) else "", ":"),
          paste0("f_Y(y) = ", if (sub_tex != y_tex0) paste0(sub_tex, " = ") else "", chain_y))))
        sym <- list(tex = y_tex, expr = ms_expr(my))
      }
    }
  } else if (!is.null(hs)) {
    # Ikke monoton: CDF-metoden. x_i = g^{-1}(y) på stykke i, F_Y(y) skrevet med F_X, og f_Y = F_Y'
    steps <- c(steps, list(step("Find \\(x_i = g^{-1}(y)\\) on each piece (isolate \\(x\\) in \\(y = g(x)\\)):",
      paste(vapply(seq_along(hs), function(i) sprintf("x_{%d} = %s", i, to_tex(sqrt_power(hs[[i]]))), ""),
            collapse = ", \\quad "))))
    steps <- c(steps, cdf_method_steps(pieces, hs, lo, hi, ylo, yhi, inv_on,
                                       function(e) pretty_tex(e, "y", sgn_at("y", y_pts(ylo, yhi)))))
    same_range <- all(vapply(pieces, function(p) isTRUE(all.equal(c(p$ylo, p$yhi), c(ylo, yhi))), logical(1)))
    # En stykvis tæthed med betingelser, fx (x <= 0)*(x + 1), kan ikke forenkles symbolsk: så findes formen numerisk
    if (same_range && !grepl("[<>]", f_expr)) {
      SYMV$rules <- character()
      sym <- tryCatch(sym_fY(fl, hs, consts, ylo, yhi, fY, dens$cval), error = function(e) NULL)
      rt <- rules_text(SYMV$rules)
      if (!is.null(sym)) {
        steps <- c(steps, list(step(paste0("Insert \\(f_X\\) and add", if (nzchar(rt)) paste0(" (use ", rt, ")") else "", ":"),
                                    paste0("f_Y(y) = ", sym$tex))))
      }
    }
    code <- c(code, sprintf("FY <- function(y) integrate(function(x) f(x) * (g(x) <= y), %s, %s)$value   # F_Y(y) = P(g(X) <= y)",
                            rnum(lo), rnum(hi)))
  } else {
    code <- c(code, "# f_Y(y) = f(x_1) / |g'(x_1)|, where g(x_1) = y (x_1 is found numerically with uniroot)")
  }

  # 6. Resultat og standardfordeling
  cf <- if (!length(consts)) tryCatch(fit_closed_form(fY, ylo, yhi, "y"), error = function(e) NULL)
  rec <- if (!length(consts) && is.finite(VY)) tryCatch(recognize_density(fY, ylo, yhi, EY, VY, "y"), error = function(e) NULL)
  fY_tex <- if (!is.null(sym)) pdf_cases(sym$tex, ylo, yhi, "y") else if (!is.null(cf)) pdf_cases(cf$tex, ylo, yhi, "y")
  if (!is.null(fY_tex)) {
    steps <- c(steps, list(step("Result. For \\(y \\notin R_Y\\), \\(g(x) = y\\) has no solution, so \\(f_Y(y) = 0\\) there (Ugeseddel 6, Theorem 4.1′). Write \"0 otherwise\":",
                                paste0("f_Y(y) = ", fY_tex))))
    if (!is.null(sym)) code <- c(code, sprintf("fY_formula <- function(y) %s   # same as fY on R_Y", paste(deparse(sym$expr), collapse = "")))
  } else {
    steps <- c(steps, list(step("The expression could not be written in a simple form automatically. Simplify it by hand, and check with the plot and f_Y(y) at a point.")))
  }
  FY_tex <- if (!is.null(rec)) rec$F_tex else if (!is.null(cf)) cf$F_tex
  if (!is.null(rec)) {
    br <- book_ref(rec$key)
    steps <- c(steps, list(step(paste0("Compare with the special distributions", if (nzchar(br)) paste0(" ", br) else "", ". ", rec$why,
                                       " (The PDF of the special distribution is called \\(f(y)\\) here, because \\(f_X\\) is already used.)"),
                                paste("Y \\sim", rec$name))))
  } else if (length(consts)) {
    steps <- c(steps, list(step("With parameters as symbols, known special distributions are not checked automatically. Write a number instead of the parameter to check it.")))
  } else {
    steps <- c(steps,
               list(step("Y does not look like any of the special distributions (uniform, exponential, normal, gamma).")))
  }
  if (!is.null(FY_tex)) steps <- c(steps, list(step("Fordelingsfunktionen for \\(Y\\):", paste0("F_Y(y) = ", FY_tex))))

  # Rækkefølge som i opgaverne: f_Y(y), værdimængden, kendt fordeling, F_Y(y), derefter E og Var
  moments <- answers
  ry <- sprintf("(%s,\\ %s)", fmt(ylo), fmt(yhi))
  answers <- c(
    if (!is.null(fY_tex)) list(answer("f_Y(y)", fY_tex)),
    list(answer("R_Y", ry)),
    if (!is.null(rec)) list(answer("Y", rec$name, rel = "\\sim")),
    if (!is.null(FY_tex)) list(answer("F_Y(y)", FY_tex)),
    moments)
  if (!is.na(y0)) {
    v <- fY(y0)
    FY <- if (y0 <= ylo) 0 else if (y0 >= yhi) 1 else min(1, max(0, integ(fY, ylo, y0)))
    steps <- c(steps, list(step("At the point \\(y\\):", tpl("f_Y(`y`) = `v`, \\quad F_Y(`y`) = P(Y \\le `y`) = `F`", y = y0, v = v, F = FY))))
    answers <- c(answers, list(answer(tpl("f_Y(`y`)", y = y0), v, exact = FALSE), answer(tpl("F_Y(`y`)", y = y0), FY)))
  }
  # LOTUS til sidst: et tjek af E[Y] og Var(Y), ikke en del af bogens metode
  steps <- c(steps, lotus_steps)

  # Plotområde: Y-værdierne når X ligger mellem sin 0.5 %- og 99.5 %-fraktil
  yplot <- c(ylo, yhi)
  if (!is.finite(yplot[1]) || !is.finite(yplot[2])) {
    xa <- find_quantile(FX, 0.005, lo, hi); xb <- find_quantile(FX, 0.995, lo, hi)
    gr <- range(g(seq(xa, xb, length.out = 2001)), finite = TRUE)
    yplot <- c(if (is.finite(ylo)) ylo else gr[1], if (is.finite(yhi)) yhi else gr[2])
  }
  ys <- seq(yplot[1], yplot[2], length.out = 300)
  res <- new_result(answers, steps, code = code,
    plot_caption = "<b>The PDF of \\(Y = g(X)\\)</b>, \\(f_Y(y)\\). Note that it often has a completely different shape from \\(f_X\\), and that \\(R_Y\\) is the image of \\(R_X\\) under \\(g\\).",
    plot = function() {
      yy <- fY(ys); yy[!is.finite(yy)] <- NA
      top <- quantile(yy, 0.98, na.rm = TRUE) * 1.3
      plot(ys, yy, type = "l", lwd = 2, col = COL_INK, xlab = "y", ylab = expression(f[Y](y)), bty = "l", las = 1,
           ylim = c(0, max(top, 1e-9)))
      abline(h = 0, col = COL_GRID)
    })
  if (length(auto)) {
    res$notes <- c(res$notes, list(sprintf(
      "\\(%s\\) appears as a symbol in the formulas. The numbers (E[Y], the plot and the check of f_Y) are computed with the test value \\(%s\\). You can choose another under \"Symbolic parameters\".",
      paste(vapply(auto, function(a) to_tex(as.symbol(a)), ""), collapse = ", "),
      paste(sprintf("%s = %s", vapply(auto, function(a) to_tex(as.symbol(a)), ""), fmt_txt(unlist(consts[auto]))),
            collapse = ", "))))
  }
  if (length(consts)) {
    res$notes <- c(res$notes, list(
      "E[Y] and Var(Y) are computed with the test values and may depend on the parameters. They may be ∞ for some values and finite for others (e.g. \\(E[e^{2X}] = \\infty\\) for \\(X \\sim \\text{Exponential}(\\lambda)\\) when \\(\\lambda \\le 2\\))."))
  }
  res$recognized <- rec$key
  res$fY <- fY
  # Opgaven spørger typisk efter f_Y(y), så det er hovedsvaret, når det findes
  if (!is.null(fY_tex)) res$main <- which(vapply(answers, function(a) a$label == "f_Y(y)", logical(1)))[1]
  res
}
