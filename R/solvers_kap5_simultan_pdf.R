# To kontinuerte variable med simultan tæthed --------------------------------------------
#
# f(x, y) er tætheden på R_XY ([IPSR] 5.2.1 joint range, skrevet som uligheder, fx "0 <= y <= x <= 1") og 0 udenfor.
# D bruges kun om integrationsområdet for en hændelse A: D = R_XY ∩ A.
# Står c i f, findes c ud fra ∬_D f = 1. Uden spørgsmål gives c, de marginale tætheder f_X og f_Y
# og svaret på, om X og Y er uafhængige. Spørgsmål er list(type, a, b):
#   "prob":  P(A) med A skrevet som uligheder i x og y      "cond": P(A | B)
#   "expect": E[g(X, Y)]                                     "var":  Var(g(X, Y))
#   "cov":   Cov(U, V)                                       "corr": ρ(U, V)
#   "condx": f_{X|Y}(x | y0) med a = y0                      "condy": f_{Y|X}(y | x0) med a = x0
# order: "auto" (den rækkefølge, hvor reglerne rækker, og der er færrest stykker), "dydx" eller "dxdy".

# Ulighederne som R-betingelse, fx "0 <= y & y <= x & x <= 1"
atoms_r <- function(atoms) paste(vapply(atoms, function(a) sprintf("%s %s %s", deparse1(a$l), a$op, deparse1(a$r)), ""),
                                 collapse = " & ")

JPDF_ORDERS <- list(dydx = c(v = "y", w = "x"), dxdy = c(v = "x", w = "y"))

# Pæne punkter inde i (lo, hi) til et modeksempel, fx 1/4, 1/2 og 3/4 af intervallet
nice_pts <- function(lo, hi) {
  if (is.finite(lo) && is.finite(hi)) return(vapply(lo + (hi - lo) * c(0.25, 0.5, 0.75), snap, 0))
  if (is.finite(lo)) return(lo + c(0.5, 1, 2))
  if (is.finite(hi)) return(hi - c(0.5, 1, 2))
  c(-1, 0, 1)
}

# Uligheder som hændelse i X og Y, fx "X < \frac{Y}{2}"
event_tex2 <- function(atoms) up_xy(atoms_tex(atoms))

# f(x, y0) / f_Y(y0) som brøk med eksakt nævner, fx e^{x - 1} / (1 - e^{-1}).
# En fælles faktor i nævneren (her 1/2) forkortes ud
ms_subst_num <- function(ms, v, t0) {
  out <- lapply(ms, function(m) {
    f2 <- list()
    for (nm in names(m$f)) {
      fc <- m$f[[nm]]
      if (is.null(fc$base)) {
        e <- fc[["e"]]
        if (v %in% names(e)) {
          e[["."]] <- (if ("." %in% names(e)) e[["."]] else 0) + e[[v]] * t0
          e <- e[names(e) != v]
        }
        if (any(vapply(setdiff(names(e), "."), function(k) has_var(str2lang(k), v), logical(1)))) stop("not linear")
        if (all(names(e) == ".") && abs(e[["."]]) < 1e-15) next
        fc[["e"]] <- e
        f2[[nm]] <- fc
      } else if (identical(fc$base, as.symbol(v))) {
        if (!slin_is_const(fc[["e"]])) stop("not constant")
        m$k <- m$k * t0^slin_c(fc[["e"]])
      } else {
        if (has_var(fc$base, v)) stop("not simple")
        f2[[nm]] <- fc
      }
    }
    m$f <- f2
    m
  })
  ms_combine(out)
}

exact_ratio <- function(num_l, A, given, t0, free) {
  den <- ms_subst_num(A, given, snap(t0))
  # -a + b skrives b - a, så nævneren læses 1 - e^{-1}
  swap <- function(t) sub("^-(.*) \\+ ([^+-]+)$", "\\2 - \\1", t)
  full <- swap(with_var(free, ms_tex(den)))
  ks <- vapply(den, function(m) m$k, 0)
  k <- if (all(abs(abs(ks) - abs(ks[1])) < 1e-12)) abs(ks[1]) else 1
  den_k <- lapply(den, function(m) { m$k <- m$k / k; m })
  num <- with_var(free, ms_of(num_l, function(z) NA))
  num_k <- lapply(num, function(m) { m$k <- m$k / k; m })
  dt <- swap(with_var(free, ms_tex(den_k)))
  list(tex = if (length(den_k) == 1 && abs(den_k[[1]]$k - 1) < 1e-12 && !length(den_k[[1]]$f)) with_var(free, ms_tex(num_k))
             else sprintf("\\frac{%s}{%s}", with_var(free, ms_tex(num_k)), dt),
       den_full = full)
}

marg_cond <- function(pc, v) {
  if (is.finite(pc$a) && is.finite(pc$b)) sprintf("%s \\le %s \\le %s", bound_tex(pc$a), v, bound_tex(pc$b))
  else if (is.finite(pc$a)) sprintf("%s \\ge %s", v, bound_tex(pc$a))
  else if (is.finite(pc$b)) sprintf("%s \\le %s", v, bound_tex(pc$b)) else sprintf("%s \\in \\mathbb{R}", v)
}

# Facit som brøk (eller eksakt form) og som decimaltal, fx P(A) = 1/20 = 0.05. Intet trin, hvis der ikke
# findes en eksakt form, der er anderledes end decimaltallet
frac_dec_step <- function(lab, r) {
  ex <- frac_tex(r$value) %||% r$exact
  if (is.null(ex) || identical(ex, fmt(r$value))) return(list())
  rel <- if (isTRUE(all.equal(signif(r$value, DIGITS), r$value, tolerance = 1e-14))) "=" else "\\approx"
  list(step("The result as a fraction and as a decimal:", sprintf("%s = %s %s %s", lab, ex, rel, fmt(r$value))))
}

solve_joint_pdf <- function(f_expr, region_txt, questions = list(), order = "auto") {
  fl0 <- tryCatch(parse_safe(f_expr, c("x", "y", "c")),
                  error = function(e) stop(sprintf("f(x, y): %s", conditionMessage(e)), call. = FALSE))
  atoms <- region_atoms(region_txt)
  P <- list(dydx = region_pieces(atoms, "y", "x"), dxdy = region_pieces(atoms, "x", "y"))
  if (is.null(P$dydx) && is.null(P$dxdy)) {
    stop("The region cannot be written with limits. Write it as inequalities where x or y appears only once, e.g. 0 <= y <= x <= 1 or x^2 + y^2 <= 1, y >= 0.", call. = FALSE)
  }
  any_p <- if (!is.null(P$dydx)) P$dydx else P$dxdy
  if (!length(any_p)) stop("The region is empty: no points (x, y) satisfy all the inequalities.", call. = FALSE)
  inD <- region_test(atoms)
  Dtex <- atoms_tex(atoms)
  steps <- list()
  answers <- list()
  code <- c()

  # Normering: find c, eller tjek at tætheden integrerer til 1
  has_c <- "c" %in% all.vars(fl0)
  ord1 <- if (!is.null(P$dydx)) "dydx" else "dxdy"
  vw <- JPDF_ORDERS[[ord1]]
  if (has_c) {
    f1 <- do.call(substitute, list(fl0, list(c = 1)))
    I1 <- iter_integral(call("*", quote(c), call("(", f1)), P[[ord1]], vw[["v"]], vw[["w"]], "\\iint_{R_{XY}} f(x, y)\\,dA",
                        fxy = function(x, y) { r <- eval(f1, list2env(list(x = x, y = y), parent = baseenv())); if (length(r) == 1) rep(r, max(length(x), length(y))) else r })
    if (!is.finite(I1$value) || I1$value <= 0) stop("The integral of f without c is not positive and finite, so c cannot be found. Check f and the region.", call. = FALSE)
    cval <- 1 / I1$value
    ctex <- recognize_constant(cval) %||% fmt(cval)
    steps <- c(steps, list(step(sprintf("Find \\(c\\): a PDF integrates to 1 over the whole plane, and \\(f = 0\\) outside \\(R_{XY} = \\{%s\\}\\)", Dtex), "\\iint_{R_{XY}} f(x, y)\\,dA = 1")),
               I1$steps[-length(I1$steps)],
               list(step("Set the integral equal to 1, and solve for \\(c\\):", sprintf("c \\cdot %s = 1 \\quad\\Rightarrow\\quad c = %s", recognize_constant(I1$value) %||% fmt(I1$value), ctex))))
    cl <- if (!is.null(rat(snap(cval)))) num_lang(snap(cval)) else cval
    fl <- do.call(substitute, list(fl0, list(c = cl)))
    answers <- c(answers, list(answer("c", cval, exact_tex = if (is.null(frac_tex(cval))) ctex)))
  } else {
    fl <- fl0
  }
  fxy <- function(x, y) {
    r <- suppressWarnings(eval(fl, list2env(list(x = x, y = y), parent = baseenv())))
    if (length(r) == 1) r <- rep(r, max(length(x), length(y)))
    r
  }
  if (!has_c) {
    tot <- sum(vapply(P[[ord1]], function(pc) piece_num(fxy, vw[["v"]], vw[["w"]], pc), numeric(1)))
    if (abs(tot - 1) > 1e-5) {
      stop(sprintf("f integrates to %s over the region, not 1. Check f and the region, or write c in f (e.g. c*x*y) so that c is found.", fmt_txt(tot)), call. = FALSE)
    }
  }
  ftex <- show_tex(fl, "y")
  steps <- c(list(step(sprintf("The PDF is \\(f(x, y)\\) on its joint range \\(R_{XY}\\), the region where \\(f > 0\\), and 0 outside %s:",
                               book_ref("simultan_pdf")),
                       sprintf("f_{X,Y}(x, y) = \\begin{cases} %s & (x, y) \\in R_{XY} \\\\ 0 & \\text{otherwise} \\end{cases},\\qquad R_{XY} = \\{(x, y) : %s\\}",
                               ftex, Dtex))),
             steps)
  if (!has_c) steps <- c(steps, list(step("Check: the PDF integrates to 1 over \\(R_{XY}\\) (numerically):", "\\iint_{R_{XY}} f(x, y)\\,dA = 1")))

  # Marginaler: integrér den anden variabel ud
  marginal <- function(ord) {
    pcs <- P[[ord]]
    if (is.null(pcs)) return(NULL)
    v <- JPDF_ORDERS[[ord]][["v"]]; w <- JPDF_ORDERS[[ord]][["w"]]
    W <- toupper(w)
    fnum <- function(t) vapply(t, function(t1) {
      s <- 0
      for (pc in pcs) if (t1 >= pc$a && t1 <= pc$b) {
        l <- ev_at(pc$lo, w, t1); h <- ev_at(pc$hi, w, t1)
        if (!is.na(l) && !is.na(h) && h > l) s <- s + integrate(function(i) if (v == "y") fxy(rep(t1, length(i)), i) else fxy(i, rep(t1, length(i))), l, h, rel.tol = 1e-10)$value
        break
      }
      s
    }, numeric(1))
    rows <- list(); sub <- list(); ok <- TRUE
    for (pc in pcs) {
      is_ <- inner_sym(fl, v, w, pc)
      if (is.null(is_)) { ok <- FALSE; break }
      # Tjek det symbolske udtryk mod det numeriske i nogle punkter af stykket
      tt <- y_pts(pc$a, pc$b)
      sv <- ev_at(with_var(w, ms_expr(is_$A)), w, tt)
      if (any(is.na(sv)) || max(abs(sv - fnum(tt))) > 1e-6 * max(1, abs(sv))) { ok <- FALSE; break }
      At <- ms_tex0(is_$A, w)
      fint <- if (length(is_$msf) > 1) sprintf("\\left(%s\\right)", with_var(v, ms_tex(is_$msf))) else with_var(v, ms_tex(is_$msf))
      sub <- c(sub, list(sprintf("\\int_{%s}^{%s} %s\\,d%s = \\Big[ %s \\Big]_{%s = %s}^{%s = %s} = %s",
                                 bound_tex(pc$lo), bound_tex(pc$hi), fint, v, with_var(v, ms_tex(is_$F)), v,
                                 bound_tex(pc$lo), v, bound_tex(pc$hi), At)))
      nr <- length(rows)
      if (nr && rows[[nr]]$tex == At && identical(rows[[nr]]$b, pc$a)) rows[[nr]]$b <- pc$b
      else rows[[nr + 1]] <- list(tex = At, a = pc$a, b = pc$b, A = is_$A)
    }
    lo <- min(vapply(pcs, `[[`, 0, "a")); hi <- max(vapply(pcs, `[[`, 0, "b"))
    EX <- integ_or_inf(function(t) t * fnum(t), lo, hi)
    E2 <- integ_or_inf(function(t) t^2 * fnum(t), lo, hi)
    tex <- if (ok) {
      body <- lapply(rows, function(r) c(r$tex, marg_cond(list(a = r$a, b = r$b), w)))
      cases_tex(c(body, list(c("0", "\\text{otherwise}"))))
    }
    list(ok = ok, tex = tex, rows = rows, sub = sub, f = fnum, lo = lo, hi = hi, E = EX, V = E2 - EX^2, pcs = pcs,
         v = v, w = w, W = W)
  }
  mX <- marginal("dydx"); mY <- marginal("dxdy")
  for (m in list(mX, mY)) {
    if (is.null(m)) next
    lab <- sprintf("f_%s(%s)", m$W, m$w)
    if (m$ok) {
      steps <- c(steps, list(
        step(sprintf("The marginal PDF of \\(%s\\): integrate \\(%s\\) out %s. For fixed \\(%s\\), \\(%s\\) runs between the limits from \\(R_{XY}\\)%s:",
                     m$W, m$v, book_ref("marginal_pdf"), m$w, m$v,
                     if (length(m$pcs) > 1) sprintf(", which change, so there are %d pieces", length(m$pcs)) else ""),
             paste0(sprintf("%s = \\int_{-\\infty}^{\\infty} f_{X,Y}(x, y)\\,d%s", lab, m$v), ",\\qquad ",
                    pieces_tex(m$pcs, m$v, m$w, "R_{XY}"))),
        step("Compute the inner integral for each piece:", if (length(m$sub) == 1) m$sub[[1]] else
             sprintf("\\begin{aligned} %s \\end{aligned}",
                     paste(vapply(m$sub, function(t) sub(" = ", " &= ", t, fixed = TRUE), ""), collapse = " \\\\ "))),
        step(sprintf("The marginal PDF of \\(%s\\), with 0 outside \\(R_%s\\):", m$W, m$W),
             paste(lab, "=", m$tex))))
      answers <- c(answers, list(answer(lab, m$tex)))
      if (length(m$rows) == 1) {
        rd <- tryCatch(recognize_density(m$f, m$lo, m$hi, m$E, m$V, m$w), error = function(e) NULL)
        if (!is.null(rd) && rd$key %in% c("uniform", "exponential", "normal", "gamma")) {
          steps <- c(steps, list(step(paste(rd$why, sprintf("So \\(%s\\) is a special distribution %s:", m$W, book_ref(rd$key))), sprintf("%s \\sim %s", m$W, rd$name))))
          answers <- c(answers, list(answer(m$W, rd$name, rel = "\\sim")))
        }
      }
    } else {
      steps <- c(steps, list(step(sprintf("The marginal PDF of \\(%s\\) could not be found with the rules. It is computed numerically when it is used below.", m$W))))
    }
  }

  # Uafhængighed
  if (!is.null(mX) && !is.null(mY)) {
    pcs <- P$dydx
    rect <- length(pcs) == 1 && is.numeric(pcs[[1]]$lo) && is.numeric(pcs[[1]]$hi)
    xs <- c(nice_pts(mX$lo, mX$hi), y_pts(mX$lo, mX$hi)); ys <- c(nice_pts(mY$lo, mY$hi), y_pts(mY$lo, mY$hi))
    gx <- rep(xs, each = length(ys)); gy <- rep(ys, length(xs))
    fxv <- mX$f(xs); fyv <- mY$f(ys)
    prod <- rep(fxv, each = length(ys)) * rep(fyv, length(xs))
    fv <- ifelse(inD(gx, gy), fxy(gx, gy), 0)
    same <- max(abs(prod - fv)) < 1e-7 * max(1, abs(fv))
    if (same) {
      ptex <- if (mX$ok && mY$ok && length(mX$rows) == 1 && length(mY$rows) == 1) {
        tryCatch(sprintf("f_X(x)\\,f_Y(y) = %s \\cdot %s = %s = f_{X,Y}(x, y)", paren_tex(mX$rows[[1]]$A, "x"),
                         paren_tex(mY$rows[[1]]$A, "y"),
                         with_var("y", ms_tex(ms_mul(mX$rows[[1]]$A, mY$rows[[1]]$A)))), error = function(e) NULL)
      }
      steps <- c(steps, list(step(sprintf("Independence %s: \\(R_{XY}\\) is a rectangle, and the PDF can be written as a product \\(g(x)h(y)\\), here of the marginals. When \\(f_{X,Y}(x, y) = g(x)h(y)\\), \\(X\\) and \\(Y\\) are independent %s.",
                                          book_ref("uafh_kont"), sheet_ref("uafh_generelt")),
                                  ptex %||% "f_{X,Y}(x, y) = f_X(x)\\,f_Y(y)")))
    } else {
      # Et punkt, hvor f_X(x)f_Y(y) > 0, men hvor f_{X,Y} er anderledes (helst uden for R_XY)
      bad <- which(abs(prod - fv) > 1e-7 * max(1, abs(fv)))
      # Helst et punkt et stykke fra randen af R_XY, så det tydeligt ligger udenfor
      e <- 0.05 * max(1, diff(range(xs)), diff(range(ys)))
      far <- function(i) !any(inD(gx[i] + c(-e, e, -e, e, 0), gy[i] + c(-e, -e, e, e, 0)))
      outside <- bad[vapply(bad, far, logical(1))]
      if (!length(outside)) outside <- bad[!inD(gx[bad], gy[bad])]
      k <- if (length(outside)) outside[1] else bad[1]
      x0 <- gx[k]; y0 <- gy[k]
      fx0 <- mX$f(x0); fy0 <- mY$f(y0); f0 <- if (inD(x0, y0)) fxy(x0, y0) else 0
      why <- if (!rect && !inD(x0, y0)) {
        sprintf("\\(R_{XY}\\) is not a rectangle. E.g. \\((x, y) = (%s, %s)\\) lies outside \\(R_{XY}\\), so \\(f_{X,Y} = 0\\) there, while both marginals are positive:", val_tex(x0), val_tex(y0))
      } else sprintf("The PDF is not the product of the marginals. E.g. at \\((x, y) = (%s, %s)\\):", val_tex(x0),
                     val_tex(y0))
      ct <- function(v) recognize_constant(v) %||% fmt(v)
      steps <- c(steps, list(step(paste(sprintf("Independence %s:", book_ref("uafh_kont")), why),
        tpl("f_X(`x`)\\,f_Y(`y`) = `a` \\cdot `b` = `p` \\ne `f` = f_{X,Y}(`x`, `y`)", x = val_tex(x0), y = val_tex(y0),
            a = ct(fx0), b = ct(fy0), p = ct(fx0 * fy0), f = val_tex(f0))),
        step("So \\(X\\) and \\(Y\\) are not independent.")))
    }
    answers <- c(answers, list(answer("X \\text{ and } Y \\text{ independent}", if (same) "\\text{yes}" else "\\text{no}", rel = ":")))
  }

  # Integral over R_XY (eller D = R_XY ∩ A) i den bedste rækkefølge. name er områdets navn i trinnene
  best <- function(atoms2, integrand, label, name = "R_{XY}") {
    ords <- if (order == "auto") c("dydx", "dxdy") else order
    tries <- list()
    for (o in ords) {
      pcs <- region_pieces(atoms2, JPDF_ORDERS[[o]][["v"]], JPDF_ORDERS[[o]][["w"]])
      if (is.null(pcs)) next
      r <- iter_integral(integrand, pcs, JPDF_ORDERS[[o]][["v"]], JPDF_ORDERS[[o]][["w"]], label)
      r$order <- o; r$pcs <- pcs
      tries[[o]] <- r
      if (r$sym && length(pcs) <= 1) break
    }
    if (!length(tries)) stop("The event cannot be written with limits. Write it as inequalities where x or y appears only once.", call. = FALSE)
    score <- vapply(tries, function(r) (!r$sym) * 100 + length(r$pcs), numeric(1))
    r <- tries[[which.min(score)]]
    o <- JPDF_ORDERS[[r$order]]
    lim <- list(step(sprintf("The region of integration with explicit limits (see the sketch under Draw plot), with \\(%s\\) outermost and \\(%s\\) innermost%s:", o[["w"]], o[["v"]],
                             if (length(r$pcs) > 1) ". The limits change, so the region is split up" else ""),
                     pieces_tex(r$pcs, o[["v"]], o[["w"]], name)))
    # Skæringspunkterne: hvor to grænser mødes, findes ved at sætte dem lig hinanden
    mt <- if (name != "R_{XY}") piece_meets(r$pcs, o[["v"]], o[["w"]])
    if (length(mt)) {
      lim <- c(lim, list(step(sprintf("The limits of \\(%s\\) and the corners of the region: where two boundary curves meet, set them equal and solve for \\(%s\\). Insert in one of them to get the point \\((x, y)\\):",
                                      o[["v"]], o[["w"]]),
                              meets_tex(mt, o[["v"]], o[["w"]]))))
    }
    r$steps <- c(lim, r$steps)
    # Boksen "Write this on paper": grænserne i ord og hele udregningen som én kæde
    mt_all <- piece_meets(r$pcs, o[["v"]], o[["w"]])
    intro <- paste(vapply(seq_along(r$pcs), function(k) limits_sentence(r$pcs[[k]], o[["v"]], o[["w"]], mt_all,
                                                                        if (length(r$pcs) > 1) k), ""), collapse = " ")
    r$paper_step <- step(NULL, paper = list(intro = intro, lines = r$paper))
    r
  }
  prod_l <- function(g) call("*", call("(", g), call("(", fl))
  event_atoms <- function(txt, what) region_atoms(txt, what)
  empty <- function(s) is.null(s) || !nzchar(trimws(s))
  first_event <- NULL
  Eof <- function(g, label) best(atoms, prod_l(g), label)

  for (qq in questions) {
    a <- qq$a %||% ""; b <- qq$b %||% ""
    if (empty(a)) next
    if (qq$type == "prob") {
      A <- event_atoms(a, "The event")
      if (is.null(first_event)) first_event <- A
      lab <- sprintf("P(%s)", event_tex2(A))
      r <- best(c(atoms, A), fl, lab, "D")
      steps <- c(steps, list(r$paper_step, step(sprintf("\\(%s\\): call the event \\(A\\). The probability is the integral of the PDF over \\(D = R_{XY} \\cap A\\), the part of \\(R_{XY}\\) where the event holds %s:", lab, book_ref("simultan_pdf")),
                                  sprintf("A = \\{(x, y) : %s\\},\\qquad D = R_{XY} \\cap A,\\qquad %s = \\iint_D f(x, y)\\,dA", atoms_tex(A), lab))),
                 r$steps, frac_dec_step(lab, r))
      answers <- c(answers, list(answer(lab, r$value, exact_tex = if (is.null(frac_tex(r$value))) r$exact)))
      code <- c(code, sprintf("dobbelt(function(x, y) %s)   # P(A)", atoms_r(A)))
    } else if (qq$type == "cond") {
      if (empty(b)) next
      A <- event_atoms(a, "The event A"); B <- event_atoms(b, "The condition B")
      la <- event_tex2(A); lb <- event_tex2(B)
      rB <- best(c(atoms, B), fl, sprintf("P(%s)", lb), "R_{XY} \\cap B")
      rAB <- best(c(atoms, A, B), fl, sprintf("P(%s,\\ %s)", la, lb), "R_{XY} \\cap A \\cap B")
      if (rB$value <= 0) stop("P(B) = 0, so one cannot condition on B.", call. = FALSE)
      val <- rAB$value / rB$value
      steps <- c(steps, list(step(sprintf("Conditional probability %s. Call the events \\(A\\) and \\(B\\). The numerator integrates the PDF over \\(R_{XY} \\cap A \\cap B\\), the denominator over \\(R_{XY} \\cap B\\). Compute them separately:", book_ref("betinget")),
                                  sprintf("A = \\{(x, y) : %s\\},\\qquad B = \\{(x, y) : %s\\},\\qquad P(%s \\mid %s) = \\frac{P(%s,\\ %s)}{P(%s)}",
                                          atoms_tex(A), atoms_tex(B), la, lb, la, lb, lb))),
                 rAB$steps, rB$steps,
                 list(step("Divide the numerator by the denominator:", sprintf("P(%s \\mid %s) = \\frac{%s}{%s} = %s", la, lb,
                                                                rAB$exact %||% fmt(rAB$value), rB$exact %||% fmt(rB$value), recognize_constant(val) %||% fmt(val)))))
      answers <- c(answers, list(answer(sprintf("P(%s \\mid %s)", la, lb), val, exact_tex = if (is.null(frac_tex(val))) recognize_constant(val))))
    } else if (qq$type %in% c("expect", "var")) {
      g <- parse_safe(a, c("x", "y"))
      gt <- up_xy(to_tex(g))
      r <- Eof(g, sprintf("E[%s]", gt))
      steps <- c(steps, list(r$paper_step, step(sprintf("LOTUS for two variables %s: multiply \\(g(x, y) = %s\\) by the PDF, and integrate over \\(R_{XY}\\):", book_ref("lotus2"), to_tex(g)),
                                  sprintf("E[%s] = \\iint_{R_{XY}} %s \\cdot f(x, y)\\,dA", gt,
                                          if (is.call(g) && as.character(g[[1]]) %in% c("+", "-")) sprintf("\\left(%s\\right)", to_tex(g)) else to_tex(g)))), r$steps)
      if (qq$type == "expect") {
        answers <- c(answers,
                     list(answer(sprintf("E[%s]", gt), r$value, exact_tex = if (is.null(frac_tex(r$value))) r$exact)))
        code <- c(code, sprintf("dobbelt(function(x, y) %s)   # E[g(X, Y)]", a))
      } else {
        r2 <- Eof(call("^", call("(", g), 2), sprintf("E[(%s)^2]", gt))
        vv <- r2$value - r$value^2
        steps <- c(steps, r2$steps, list(step(sprintf("The variance %s:", book_ref("varians")),
          tpl("\\operatorname{Var}(`g`) = E[(`g`)^2] - (E[`g`])^2 = `a` - (`b`)^2 = `v`", g = gt,
              a = r2$exact %||% fmt(r2$value), b = r$exact %||% fmt(r$value), v = vv))))
        answers <- c(answers, list(answer(sprintf("\\operatorname{Var}(%s)", gt), vv)))
      }
    } else if (qq$type %in% c("cov", "corr")) {
      if (empty(b)) next
      U <- parse_safe(a, c("x", "y")); V <- parse_safe(b, c("x", "y"))
      Ut <- up_xy(to_tex(U)); Vt <- up_xy(to_tex(V))
      rUV <- Eof(call("*", call("(", U), call("(", V)), sprintf("E[%s \\cdot %s]", Ut, Vt))
      EU <- Eof(U, sprintf("E[%s]", Ut)); EV <- Eof(V, sprintf("E[%s]", Vt))
      cv <- rUV$value - EU$value * EV$value
      steps <- c(steps, list(step(sprintf("Covariance %s: \\(\\operatorname{Cov}(U, V) = E[UV] - E[U]E[V]\\). First \\(E[UV]\\) with LOTUS:", book_ref("kovarians")))),
                 rUV$steps,
                 list(step("\\(E[U]\\) and \\(E[V]\\) in the same way (only the results here):",
                           tpl("E[`u`] = `a`, \\qquad E[`v`] = `b`", u = Ut, v = Vt, a = EU$exact %||% fmt(EU$value),
                               b = EV$exact %||% fmt(EV$value))),
                      step("Insert:", tpl("\\operatorname{Cov}(`u`,\\ `v`) = `uv` - `a` \\cdot `b` = `r`", u = Ut, v = Vt, uv = rUV$exact %||% fmt(rUV$value),
                                           a = EU$exact %||% fmt(EU$value), b = fmtp(EV$value),
                                           r = recognize_constant(cv) %||% fmt(cv)))))
      if (qq$type == "cov") {
        answers <- c(answers, list(answer(sprintf("\\operatorname{Cov}(%s,\\ %s)", Ut, Vt), cv)))
      } else {
        VU <- Eof(call("^", call("(", U), 2), "")$value - EU$value^2
        VV <- Eof(call("^", call("(", V), 2), "")$value - EV$value^2
        rho <- cv / sqrt(VU * VV)
        steps <- c(steps,
                   list(step(sprintf("The correlation %s divides the covariance by the standard deviations:", book_ref("korrelation")),
          tpl("\\rho(`u`, `v`) = \\frac{\\operatorname{Cov}(`u`, `v`)}{\\sqrt{\\operatorname{Var}(`u`)\\operatorname{Var}(`v`)}} = \\frac{`c`}{\\sqrt{`a` \\cdot `b`}} = `r`",
              u = Ut, v = Vt, c = cv, a = VU, b = VV, r = rho))))
        answers <- c(answers, list(answer(sprintf("\\rho(%s,\\ %s)", Ut, Vt), rho, exact = FALSE, exact_tex = recognize_constant(rho))))
      }
    } else if (qq$type %in% c("condx", "condy")) {
      given <- if (qq$type == "condx") "y" else "x"
      free <- if (given == "y") "x" else "y"
      m <- if (given == "y") mY else mX
      ord <- if (given == "y") "dxdy" else "dydx"
      if (is.null(m) || is.null(P[[ord]])) stop("The region cannot be written with limits in the order the conditional PDF requires.", call. = FALSE)
      t0 <- parse_num(a, given)
      fm <- m$f(t0)
      G <- toupper(given); Fr <- toupper(free)
      if (!(fm > 0)) stop(sprintf("f_%s(%s) = 0, so one cannot condition on %s = %s. Choose a value inside R_%s.", G, fmt_txt(t0), G, fmt_txt(t0), G), call. = FALSE)
      pc <- Filter(function(p) t0 >= p$a && t0 <= p$b, P[[ord]])[[1]]
      lo <- ev_at(pc$lo, given, t0); hi <- ev_at(pc$hi, given, t0)
      lo <- if (is.na(lo)) -Inf else snap(lo); hi <- if (is.na(hi)) Inf else snap(hi)
      fsub <- do.call(substitute, list(fl, setNames(list(num_lang(snap(t0))), given)))
      mtex <- recognize_constant(fm) %||% fmt(fm)
      # Tæller over nævner som udtryk i den frie variabel
      cond_l <- call("/", call("(", fsub),
                     call("(", if (!is.null(rat(snap(fm)))) num_lang(snap(fm)) else str2lang(sprintf("%.15g", fm))))
      ctex <- if (!is.null(rat(snap(fm)))) tryCatch(with_var(free, ms_tex(ms_of(cond_l, function(z) NA))), error = function(e) NULL)
      if (is.null(ctex) && m$ok) {
        # Nævneren eksakt fra marginalens udtryk, fx 1/2 - e^{-1}/2
        row <- Filter(function(r) t0 >= r$a && t0 <= r$b, m$rows)[[1]]
        fr <- tryCatch(exact_ratio(fsub, row$A, given, t0, free), error = function(e) NULL)
        if (!is.null(fr)) { mtex <- fr$den_full; ctex <- fr$tex }
      }
      body <- ctex %||% sprintf("\\frac{%s}{%s}", show_tex(fsub, free), mtex)
      lab <- sprintf("f_{%s|%s}(%s \\mid %s)", Fr, G, free, val_tex(t0))
      cnd <- marg_cond(list(a = lo, b = hi), free)
      steps <- c(steps, list(step(sprintf("Conditional PDF %s: divide the joint PDF by the marginal at \\(%s = %s\\). First \\(f_%s(%s)\\) from the marginal above:",
                                          book_ref("betinget_pdf"), given, fmt(t0), G, fmt(t0)),
                                  sprintf("f_%s(%s) = %s", G, fmt(t0), mtex)),
                             step(sprintf("Insert \\(%s = %s\\) in \\(f(x, y)\\). It is only positive for \\(%s\\):",
                                          given, fmt(t0), cnd),
                                  sprintf("%s = \\frac{f_{X,Y}(%s)}{f_%s(%s)} = \\frac{%s}{%s} = %s", lab,
                                          if (given == "y") sprintf("x, %s", fmt(t0)) else sprintf("%s, y", fmt(t0)), G,
                                          fmt(t0), show_tex(fsub, free), mtex, body))))
      answers <- c(answers, list(answer(lab, cases_tex(list(c(body, cnd), c("0", "\\text{otherwise}"))))))
      condf <- function(s) (if (given == "y") fxy(s, rep(t0, length(s))) else fxy(rep(t0, length(s)), s)) / fm
      EC <- integ_or_inf(function(s) s * condf(s), lo, hi)
      steps <- c(steps, list(step(sprintf("Conditional expectation: integrate \\(%s\\) times the conditional PDF:", free),
                                  tpl("E[`F` \\mid `G` = `t`] = \\int_{`lo`}^{`hi`} `f` \\, f_{`F`|`G`}(`f` \\mid `t`)\\,d`f` = `e`", F = Fr, G = G, t = t0, lo = bound_tex(lo), hi = bound_tex(hi), f = free, e = EC))))
      answers <- c(answers, list(answer(sprintf("E[%s \\mid %s = %s]", Fr, G, val_tex(t0)), EC, exact_tex = if (is.null(frac_tex(EC))) recognize_constant(EC))))
    }
  }

  bx <- if (!is.null(P$dydx)) c(min(vapply(P$dydx, `[[`, 0, "a")), max(vapply(P$dydx, `[[`, 0, "b"))) else c(-Inf, Inf)
  by <- if (!is.null(P$dxdy)) c(min(vapply(P$dxdy, `[[`, 0, "a")), max(vapply(P$dxdy, `[[`, 0, "b"))) else c(-Inf, Inf)
  code <- c(sprintf("f <- function(x, y) ifelse(%s, %s, 0)", atoms_r(atoms), deparse1(fl)),
            "# Integral of g(x, y) f(x, y) over the plane: integrate() twice, from the inside out",
            sprintf("dobbelt <- function(g) integrate(Vectorize(function(x) integrate(function(y) g(x, y) * f(x, y), %s, %s)$value), %s, %s)$value",
                    rnum(by[1]), rnum(by[2]), rnum(bx[1]), rnum(bx[2])),
            "dobbelt(function(x, y) 1)   # check: 1",
            sprintf("fX <- function(x) integrate(function(y) f(x, y), %s, %s)$value   # marginal at a point",
                    rnum(by[1]), rnum(by[2])),
            code)

  # Skitse: R_XY lyst, D = R_XY ∩ A skraveret, med navne på kurverne, skæringspunkterne og samme skala på akserne
  plot_fn <- function() {
    pcsD <- P$dydx %||% list()
    xr <- if (is.null(P$dydx)) c(-3, 3) else finite_range(min(vapply(pcsD, `[[`, 0, "a")), max(vapply(pcsD, `[[`, 0, "b")))
    poly_of <- function(pcs) lapply(pcs, function(pc) {
      r <- finite_range(pc$a, pc$b)
      t <- seq(r[1], r[2], length.out = 200)
      list(t = t, lo = ev_at(pc$lo, "x", t), hi = ev_at(pc$hi, "x", t))
    })
    PD <- poly_of(pcsD)
    allv <- unlist(lapply(PD, function(p) c(p$lo, p$hi)))
    yr <- range(allv[is.finite(allv)], 0, 1, na.rm = TRUE)
    clipy <- function(v, lohi) { v[is.na(v)] <- lohi; pmin(pmax(v, yr[1] - 1), yr[2] + 1) }
    PA <- if (!is.null(first_event)) tryCatch(region_pieces(c(atoms, first_event), "y", "x"), error = function(e) NULL)
    op <- par(mar = c(4.2, 4.2, 1, 1)); on.exit(par(op))
    # asp = 1: samme skala på begge akser, så skitsen har den rigtige form
    plot(NA, xlim = xr, ylim = yr, asp = 1, xlab = "", ylab = "", bty = "l", las = 1)
    title(xlab = "x", line = 2.6); mtext("y", side = 2, line = 2.8, las = 1)
    abline(h = 0, v = 0, col = COL_GRID)
    for (p in PD) polygon(c(p$t, rev(p$t)), c(clipy(p$lo, yr[1] - 1), rev(clipy(p$hi, yr[2] + 1))), col = COL_FILL,
                          border = COL_INK, lwd = 1.5)
    if (length(PA)) for (p in poly_of(PA)) {
      polygon(c(p$t, rev(p$t)), c(clipy(p$lo, yr[1] - 1), rev(clipy(p$hi, yr[2] + 1))), col = COL_INK, density = 14,
              angle = 45, border = COL_MARK, lwd = 2)
    }
    for (pc in pcsD) if (is.finite(pc$a) && pc$a > xr[1]) abline(v = pc$a, lty = 3, col = COL_MUTED)
    # Randkurverne med navn (fx y = x og y = 2x²): R_XY's fuldt optrukne, hændelsens stiplede
    usr <- par("usr")
    xs <- seq(usr[1], usr[2], length.out = 301); ys <- seq(usr[3], usr[4], length.out = 301)
    for (at in atoms) draw_boundary(at, xs, ys, 1, COL_INK)
    if (length(PA)) for (at in first_event) draw_boundary(at, xs, ys, 2, COL_MARK)
    # Skæringspunkterne og hjørnerne, med koordinater
    cc <- rbind(region_corners(pcsD, "y", "x"), if (length(PA)) region_corners(PA, "y", "x"))
    if (length(cc) && nrow(cc)) {
      cc <- unique(round(cc, 9))
      points(cc[, 1], cc[, 2], pch = 19, cex = 1, col = COL_INK)
      if (nrow(cc) <= 8) text(cc[, 1], cc[, 2], apply(cc, 1, point_txt, frac = TRUE), pos = ifelse(cc[, 1] <= mean(xr), 2, 4),
                              offset = 0.4, cex = 0.85, col = COL_INK)
    }
    # Navnene R_XY og D inde i hver deres område
    gx <- rep(xs[seq(1, 301, 3)], 101); gy <- rep(ys[seq(1, 301, 3)], each = 101)
    inR <- inD(gx, gy)
    inA <- if (length(PA)) inR & region_test(first_event)(gx, gy) else rep(FALSE, length(gx))
    region_label(inR & !inA, gx, gy, expression(bold(R[XY])), COL_MARK)
    if (length(PA)) region_label(inA, gx, gy, "D", COL_MARK)
  }
  res <- new_result(answers, steps, code = code, plot = plot_fn,
    plot_caption = c(
      "<b>The joint range \\(R_{XY}\\)</b> is the light area where \\(f(x, y) > 0\\). The curves are named, and the points mark where they meet.",
      if (!is.null(first_event)) "<b>The region of integration \\(D = R_{XY} \\cap A\\)</b> (for the first \\(P(A)\\)) is hatched. It is the sketch the exam asks for.",
      "Both axes have the same scale. Dashed vertical lines show where the limits for \\(y\\) change, so the integral must be split up."))
  res$main <- 0
  res
}
