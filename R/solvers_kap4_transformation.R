# Kapitel 4: transformation Y = g(X) -----------------------------------------------------------
#
# g deles op i monotone stykker. På hvert stykke findes den inverse h (symbolsk, når x kan
# isoleres, ellers numerisk), og f_Y(y) = Σ f_X(h(y)) / |g'(h(y))|. Resultatet tilpasses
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

# Parentes om et TeX-udtryk, der er en sum på yderste niveau: y + 1, men ikke e^{y + 1} eller (y + 1)^2
par_sum <- function(tex) {
  ch <- strsplit(tex, "")[[1]]
  depth <- cumsum((ch %in% c("{", "(")) - (ch %in% c("}", ")")))
  pos <- as.integer(gregexpr(" [+-] ", tex)[[1]])
  if (pos[1] > 0 && any(depth[pos] == 0)) sprintf("\\left(%s\\right)", tex) else tex
}

# {y}^{1/2} vist som √y i trinnene (kun visning)
half_as_sqrt <- function(tex) {
  gsub("\\{([^{}]*)\\}\\^\\{(\\\\left\\()?\\\\frac\\{1\\}\\{2\\}(\\\\right\\))?\\}", "\\\\sqrt{\\1}", tex)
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
    step(sprintf("Find \\(F_Y(y)\\): solve \\(g(X) \\le y\\) for \\(X\\), and write the probability with \\(F_X\\)%s:",
                 if (one_case) "" else ", the event changes where a piece is either fully included or not included at all"),
         show("F_Y(y) = P(g(X) \\le y)", cases_F)),
    step("Differentiate \\(F_Y\\). Remember the chain rule, \\(\\frac{d}{dy} F_X(x_i(y)) = f_X(x_i(y))\\, x_i'(y)\\):",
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
  # Kun c-trinnet står før de syv punkter. Testværdierne for λ, θ … hører til LOTUS, hvor de bruges
  steps <- dens$steps
  EY <- integ_or_inf(function(x) g(x) * f(x), lo, hi)
  EY2 <- integ_or_inf(function(x) g(x)^2 * f(x), lo, hi)
  VY <- if (is.finite(EY) && is.finite(EY2)) EY2 - EY^2 else Inf
  lotus_steps <- list(
    step(paste0("LOTUS ", book_ref("kont_forv"), ":"),
         tpl("E[Y] = \\int_{`lo`}^{`hi`} `g` \\cdot f_X(x)\\,dx = `v`", lo = B[1], hi = B[2], g = gtex_f,
             v = val_tex(EY))),
    step(NULL, tpl("E[Y^2] = \\int g(x)^2 f_X(x)\\,dx = `a`, \\quad \\operatorname{Var}(Y) = E[Y^2] - E[Y]^2 = `a` - \\left(`b`\\right)^2 = `v`",
                   a = val_tex(EY2), b = val_tex(EY), v = val_tex(VY)))
  )
  answers <- list(answer("E[Y]", EY), answer("\\operatorname{Var}(Y)", VY))
  fdef <- if (is.null(dens$cval)) f_expr else sprintf("(function(c) %s)(%s)", f_expr, rnum(dens$cval))
  code <- c(if (length(consts)) sprintf("%s <- %s   # test value", names(consts), rnum(unlist(consts))),
            sprintf("f <- function(x) %s   # on [%s, %s]", fdef, rnum(lo), rnum(hi)),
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

  # Mellemregningerne følger Kiderlens syv punkter fra opsamlingen (slide 12, Theorem 4.1′ på Ugeseddel 6), så
  # trinnenes numre er slidets: 1. R_X, 2. tjek g, 3. R_Y, 4. den inverse h, 5. h'(y), 6. indsæt, 7. gør prøve.
  # Er g ikke monoton, er 4-6 CDF-metoden ("gør det i hånden"). Bagefter: kendt fordeling, F_Y og LOTUS (foldet sammen)
  one <- length(pieces) == 1
  ref <- book_ref("transformation")
  supp_tex <- sprintf("(%s,\\ %s)", fmt(lo), fmt(hi))
  ry_tex <- sprintf("(%s,\\ %s)", fmt(ylo), fmt(yhi))
  fl <- str2lang(f_expr)
  # Fortegn af et udtryk i variablen v på punkterne pts (bruges til |h'| og til at tjekke monotoni)
  sgn_at <- function(v, pts) function(e) {
    vals <- tryCatch(suppressWarnings(eval(e, list2env(c(setNames(list(pts), v), consts), parent = baseenv()))),
                     error = function(err) NA)
    if (length(vals) == 1) vals <- rep(vals, length(pts))
    if (any(!is.finite(vals))) NA else if (all(vals > 0)) 1 else if (all(vals < 0)) -1 else NA
  }
  sgn_y <- sgn_at("y", y_pts(ylo, yhi))
  pretty_tex <- function(e, v, sgn) tryCatch(with_var(v, ms_tex(ms_of(e, sgn))), error = function(err) to_tex(e))
  add <- function(...) steps <<- c(steps, list(step(...)))

  # Den inverse: given af brugeren, ellers fundet symbolsk ved at isolere x i y = g(x)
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
    cands <- tryCatch(sym_inverse(gl), error = function(e) list())
    picked <- lapply(pieces, function(pc) pick_inverse(cands, g, pc, consts))
    if (length(cands) && !any(vapply(picked, is.null, logical(1)))) {
      hs <- lapply(picked, `[[`, "h")
      inv_eqs <- picked[[1]]$eqs
    }
  }

  # f_Y symbolsk. En stykvis tæthed med betingelser, fx (x <= 0)*(x + 1), og stykker med hver sin del af R_Y
  # kan ikke samles i ét udtryk: så findes formen numerisk
  sym <- NULL
  rules <- character()
  same_range <- all(vapply(pieces, function(p) isTRUE(all.equal(c(p$ylo, p$yhi), c(ylo, yhi))), logical(1)))
  if (!is.null(hs) && same_range && !grepl("[<>]", f_expr)) {
    SYMV$rules <- character()
    sym <- tryCatch(sym_fY(fl, hs, consts, ylo, yhi, fY, dens$cval), error = function(e) NULL)
    rules <- SYMV$rules
  }
  cf <- if (!length(consts)) tryCatch(fit_closed_form(fY, ylo, yhi, "y"), error = function(e) NULL)
  rec <- if (!length(consts) && is.finite(VY)) tryCatch(recognize_density(fY, ylo, yhi, EY, VY, "y"), error = function(e) NULL)
  body_tex <- if (!is.null(sym)) sym$tex else if (!is.null(cf)) cf$tex
  fY_tex <- if (!is.null(body_tex)) pdf_cases(body_tex, ylo, yhi, "y")
  FY_tex <- if (!is.null(rec)) rec$F_tex else if (!is.null(cf)) cf$F_tex

  # 1. R_X
  add(paste0("Find \\(R_X\\), the \\(x\\) where \\(f_X(x) > 0\\):"), sprintf("R_X = %s", supp_tex))

  # 2. Tjek g. Fortegnet af g' afgør, om g er voksende eller aftagende
  dg_tex <- if (!is.null(D1$expr)) pretty_tex(D1$expr, "x", sgn_at("x", y_pts(lo, hi)))
  if (one) {
    incr <- pieces[[1]]$incr
    # g' kan være 0 i x = 0 (fx x^3), og g er stadig strengt monoton
    flat <- lo < 0 && hi > 0 && isTRUE(abs(D1$f(0)) < 1e-12)
    add(sprintf("Check \\(g\\): it is differentiable and strictly %s on \\(R_X\\)%s, so the transformation theorem can be used %s:",
                if (incr) "increasing" else "decreasing", if (flat) " (\\(g'(x) = 0\\) only at \\(x = 0\\))" else "",
                sheet_ref("thm41")),
        sprintf("g'(x)%s %s 0 \\quad \\text{for } x \\in %s", if (!is.null(dg_tex)) paste(" =", dg_tex) else "",
                if (incr) (if (flat) "\\ge" else ">") else if (flat) "\\le" else "<", supp_tex))
  } else {
    # Enderne er R_X's egne (fx -∞), ikke de afskårne L og H
    cut_tex <- vapply(c(lo, vapply(pieces[-1], `[[`, 0, "a"), hi), fmt, "")
    # Theorem 4.2 (sum over monotone stykker) er ikke pensum, så CDF-metoden bruges (Kenan, 28.12.2026)
    add(sprintf("Check \\(g\\): \\(g'(x)\\) changes sign on \\(R_X\\), so \\(g\\) is not monotone, and the transformation theorem cannot be used. Do it by hand with the CDF method %s:", ref),
        sprintf("%s\\text{monotone only on each of } %s", if (!is.null(dg_tex)) sprintf("g'(x) = %s, \\qquad ", dg_tex) else "",
                paste(sprintf("(%s,\\ %s)", cut_tex[-length(cut_tex)], cut_tex[-1]), collapse = " \\text{ and } ")))
  }

  # 3. R_Y fra enderne af R_X
  if (one) {
    ends <- if (incr) c(ylo, yhi) else c(yhi, ylo)
    add("Find \\(R_Y\\). \\(g\\) is strictly monotone, so the ends of \\(R_X\\) give the ends of \\(R_Y\\):",
        tpl("\\begin{aligned} x \\to `a`: &\\quad g(x) \\to `ga` \\\\ x \\to `b`: &\\quad g(x) \\to `gb` \\end{aligned} \\qquad \\Rightarrow \\qquad R_Y = `r`",
            a = lo, b = hi, ga = ends[1], gb = ends[2], r = ry_tex))
  } else {
    add("Find \\(R_Y\\), all the values \\(g(x)\\) takes on \\(R_X\\):", sprintf("R_Y = \\{g(x) : x \\in R_X\\} = %s", ry_tex))
  }

  no_inverse <- "\\(x\\) could not be isolated automatically in \\(y = g(x)\\), so the values are found numerically. You can write the inverse in the field \"Inverse\"."
  rt <- rules_text(rules)
  use_rt <- if (nzchar(rt)) paste0(" Simplify with ", rt, ".") else ""
  rows <- character()
  if (one && !is.null(hs)) {
    h1 <- hs[[1]]
    h1_tex <- to_tex(h1)
    # 4. Den inverse
    add(if (!is.null(inv_eqs)) "Find the inverse function \\(h\\): set \\(y = g(x)\\), and isolate \\(x\\):" else "The inverse function \\(h\\), as you have written it:",
        if (!is.null(inv_eqs)) sub(" \\end{aligned}", " = h(y) \\end{aligned}", half_as_sqrt(inverse_tex(inv_eqs)), fixed = TRUE)
        else paste0("h(y) = ", h1_tex))
    # 5. h'(y) og |h'(y)|. Fortegnet er det samme som for g'
    dh <- D(h1, "y")
    dh_tex <- pretty_tex(dh, "y", sgn_y)
    abs_h <- if (incr) dh else call("-", call("(", dh))
    abs_tex <- pretty_tex(abs_h, "y", sgn_y)
    add(sprintf("Compute \\(h'(y)\\). It is %s, so \\(|h'(y)| = %sh'(y)\\):", if (incr) "positive" else "negative", if (incr) "" else "-"),
        half_as_sqrt(if (incr) sprintf("|h'(y)| = h'(y) = %s", dh_tex)
                     else sprintf("h'(y) = %s, \\qquad |h'(y)| = %s", dh_tex, abs_tex)))
    # 6. Indsæt: |h'(y)| · f_X(h(y)), først med h(y) sat ind, så forenklet
    if (!is.null(sym)) {
      fh <- do.call(substitute, list(fl, c(list(x = call("(", h1)), if (!is.null(dens$cval)) list(c = snap(dens$cval)))))
      prod_row <- function(tex) if (abs_tex == "1") tex else sprintf("%s \\cdot %s", par_sum(abs_tex), par_sum(tex))
      rows <- unique(half_as_sqrt(c(prod_row(to_tex(fh)), prod_row(pretty_tex(fh, "y", sgn_y)), sym$tex)))
    }
    rows <- c("\\left|h'(y)\\right| \\cdot f_X\\big(h(y)\\big)", rows)
    txt6 <- paste0("Insert in the formula \\(f_Y(y) = |h'(y)|\\, f_X(h(y))\\) for \\(y \\in R_Y\\)",
                   if (is.finite(ylo) || is.finite(yhi)) ", and write \"0 otherwise\"", ".", use_rt)
    code <- c(code, sprintf("h <- function(y) %s   # the inverse of g", paste(deparse(h1), collapse = "")),
              sprintf("dh <- D(quote(%s), \"y\")   # h'(y)", paste(deparse(h1), collapse = "")),
              "fY <- function(y) abs(eval(dh, list(y = y))) * f(h(y))   # Theorem 4.1′ (Ugeseddel 6)")
  } else if (!is.null(hs)) {
    # 4.-6. CDF-metoden: F_Y(y) skrevet med F_X, og f_Y = F_Y'
    steps <- c(steps, cdf_method_steps(pieces, hs, lo, hi, ylo, yhi, inv_on, function(e) pretty_tex(e, "y", sgn_y)))
    if (!is.null(sym)) rows <- sym$tex
    txt6 <- paste0("Insert \\(f_X\\), and write \"0 otherwise\" for \\(y \\notin R_Y\\).", use_rt)
    code <- c(code, sprintf("FY <- function(y) integrate(function(x) f(x) * (g(x) <= y), %s, %s)$value   # F_Y(y) = P(g(X) <= y)",
                            rnum(lo), rnum(hi)))
  } else {
    add(no_inverse)
    txt6 <- "The result:"
    code <- c(code, "# f_Y(y) = f(x) / |g'(x)|, where g(x) = y (x is found numerically with uniroot)")
  }
  if (!is.null(fY_tex)) {
    chain <- if (length(rows)) paste0("f_Y(y) &= ", paste(rows, collapse = " \\\\ &= "), " \\\\[6pt] ") else ""
    # Er R_Y hele R, er der intet "0 otherwise", og sidste linje i kæden er svaret
    full <- length(rows) && identical(fY_tex, body_tex)
    add(txt6, if (full) sprintf("\\begin{aligned} f_Y(y) &= %s \\end{aligned}", paste(rows, collapse = " \\\\ &= "))
              else sprintf("\\begin{aligned} %sf_Y(y) &= %s \\end{aligned}", chain, fY_tex))
    if (!is.null(sym)) code <- c(code, sprintf("fY_formula <- function(y) %s   # f_Y(y) on R_Y", paste(deparse(sym$expr), collapse = "")))
    # 7. Gør prøve: f_Y ≥ 0 og arealet er 1, regnet numerisk ud fra det udtryk, der står i svaret
    fcheck <- if (!is.null(sym)) make_fun(paste(deparse(sym$expr), collapse = ""), "y", consts) else fY
    area <- tryCatch(integ(fcheck, ylo, yhi), error = function(e) NA)
    if (is.finite(area) && abs(area - 1) < 1e-4) {
      add("Check: \\(f_Y(y) \\ge 0\\), and the total area is 1:",
          tpl("\\int_{`lo`}^{`hi`} `b`\\,dy = 1", lo = ylo, hi = yhi,
              b = par_sum(body_tex)))
      if (!is.null(sym)) code <- c(code, sprintf("integrate(fY_formula, %s, %s)$value   # check: must be 1", rnum(ylo), rnum(yhi)))
    }
  } else {
    add("The expression could not be written in a simple form automatically. Simplify it by hand, and check with the plot and \\(f_Y(y)\\) at a point.")
  }

  # Efter de syv punkter: standardfordeling og F_Y
  if (!is.null(rec)) {
    br <- book_ref(rec$key)
    add(paste0("Is it a special distribution", if (nzchar(br)) paste0(" ", br) else "", "? Yes. ", rec$why,
               " (The PDF of the special distribution is called \\(f(y)\\) here, because \\(f_X\\) is already used.)"),
        paste("Y \\sim", rec$name))
  } else if (length(consts)) {
    add("With parameters as symbols, known special distributions are not checked automatically. Write a number instead of the parameter to check it.")
  } else {
    add("Is it a special distribution? No, \\(Y\\) does not look like any of them (uniform, exponential, normal, gamma).")
  }
  if (!is.null(FY_tex)) add("The CDF of \\(Y\\), if the problem asks for it:", paste0("F_Y(y) = ", FY_tex))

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
  # LOTUS til sidst og foldet sammen: E[Y] og Var(Y) uden f_Y, ikke en del af transformationen
  steps <- c(steps, list(step(NULL, sub = list(
    summary = "\\(E[Y]\\) and \\(\\operatorname{Var}(Y)\\) with LOTUS (does not require the distribution of \\(Y\\))",
    steps = c(consts_step(consts), lotus_steps)))))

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
