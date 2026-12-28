# Simultan tæthed, når X og Y er uafhængige og givet hver for sig ---------------------------------
#
# Hver variabel er en standardfordeling, en PDF eller en CDF på et interval. Den simultane tæthed
# er produktet f_X(x) f_Y(y). Middelværdier regnes med E[g(X)h(Y)] = E[g(X)]E[h(Y)], når udtrykket
# kan skilles ad (efter forkortning), ellers med dobbeltintegralet. P(A) og lignende spørgsmål går
# videre til solve_joint_pdf() med produktet som tæthed.

INDEP_VARS <- list(x = "X", y = "Y")

# Funktion af én variabel ud fra et udtryk, vektoriseret
indep_fun <- function(e, v) function(t) {
  r <- suppressWarnings(eval(e, list2env(setNames(list(t), v), parent = baseenv())))
  if (length(r) == 1) rep(r, length(t)) else r
}

# Punkter inde i (lo, hi) til at tjekke fortegn og monotoni, også når intervallet er uendeligt
indep_grid <- function(lo, hi) {
  if (is.finite(lo) && is.finite(hi)) return(seq(lo, hi, length.out = 403)[2:402])
  s <- c(seq(0.001, 1, length.out = 100), seq(1.1, 50, length.out = 200))
  if (is.finite(lo)) lo + s else if (is.finite(hi)) hi - s else c(-rev(s), s)
}

# Marginal tæthed for én variabel: list(f, lo, hi, steps, answers, code)
indep_marginal <- function(spec, v) {
  V <- INDEP_VARS[[v]]
  lo <- spec$lo; hi <- spec$hi
  steps <- list(); answers <- list()
  if (spec$kind == "dist") {
    # Parametre som brøker i udtrykket, fx 1/3*exp(-1/3*x) i stedet for 0.333333
    Ps <- lapply(spec$P, function(p) if (!is.null(rat(snap(p)))) deparse1(num_lang(snap(p))) else p)
    d <- cont_density_expr(spec$dist, Ps)
    if (!is.numeric(d$lo)) d$lo <- spec$P$a
    if (!is.numeric(d$hi)) d$hi <- spec$P$b
    f <- do.call(substitute, list(str2lang(d$f), list(x = as.name(v))))
    if (!length(all.vars(f))) f <- num_lang(snap(eval(f, baseenv())))   # Uniform: 1/(b - a) som ét tal
    lo <- d$lo; hi <- d$hi
    steps <- list(step(sprintf("\\(%s\\) has a standard distribution %s with PDF", V, book_ref(spec$dist)),
                       sprintf("%s \\sim %s, \\qquad f_%s(%s) = %s", V, dist_name_tex(spec$dist, spec$P, val_tex), V, v,
                               pdf_cases(to_tex(f), lo, hi, v))))
  } else {
    if (lo >= hi) stop(sprintf("%s: 'From' must be less than 'To'.", V), call. = FALSE)
    g <- tryCatch(parse_safe(spec$f, v), error = function(e) stop(sprintf("%s: %s", V, conditionMessage(e)), call. = FALSE))
    pts <- indep_grid(lo, hi)
    if (spec$kind == "cdf") {
      Ff <- indep_fun(g, v)
      ends <- c(if (is.finite(lo)) lo else -1e8, if (is.finite(hi)) hi else 1e8)
      Fe <- Ff(ends)
      f <- tryCatch(D(g, v), error = function(e)
        stop(sprintf("F_%s cannot be differentiated symbolically. Use only +, -, *, /, ^, exp, log, sqrt, sin and cos.", V),
             call. = FALSE))
      fv <- indep_fun(f, v)(pts)
      if (!all(is.finite(Fe)) || abs(Fe[1]) > 1e-6 || abs(Fe[2] - 1) > 1e-6) {
        stop(sprintf("F_%s is not a valid CDF: F_%s(%s) = %s and F_%s(%s) = %s, but a CDF goes from 0 to 1 on the range.",
                     V, V, fmt_txt(lo), fmt_txt(Fe[1]), V, fmt_txt(hi), fmt_txt(Fe[2])), call. = FALSE)
      }
      if (any(!is.finite(fv)) || any(fv < -1e-9)) {
        stop(sprintf("F_%s is not a valid CDF: it decreases somewhere between %s and %s, but a CDF is non-decreasing.",
                     V, fmt_txt(lo), fmt_txt(hi)), call. = FALSE)
      }
      Fcases <- support_rows(to_tex(g), lo, hi, v, outside_high = if (is.finite(hi)) "1")
      steps <- list(
        step(sprintf("\\(F_%s\\) is a valid CDF %s: it is \\(0\\) at the left end of the range, \\(1\\) at the right end, and non-decreasing in between (its derivative is \\(\\ge 0\\)):",
                     V, book_ref("cdf")),
             sprintf("F_%s(%s) = %s, \\qquad F_%s(%s) = %s,\\quad F_%s(%s) = %s", V, v, Fcases, V, bound_tex(lo),
                     val_tex(snap(Fe[1])), V, bound_tex(hi), val_tex(snap(Fe[2])))),
        step(sprintf("The PDF is the derivative of the CDF %s:", book_ref("pdf")),
             sprintf("f_%s(%s) = F_%s'(%s) = \\frac{d}{d%s}\\left(%s\\right) = %s", V, v, V, v, v, to_tex(g),
                     pdf_cases(to_tex(f), lo, hi, v))))
      answers <- list(answer(sprintf("f_%s(%s)", V, v), pdf_cases(to_tex(f), lo, hi, v)))
    } else {
      f <- g
      fv <- indep_fun(f, v)(pts)
      tot <- integ_or_inf(indep_fun(f, v), lo, hi)
      if (any(!is.finite(fv)) || any(fv < -1e-9)) {
        stop(sprintf("f_%s is negative somewhere between %s and %s, so it is not a PDF.", V, fmt_txt(lo), fmt_txt(hi)),
             call. = FALSE)
      }
      if (!is.finite(tot) || abs(tot - 1) > 1e-6) {
        stop(sprintf("f_%s must integrate to 1 over its range, but the integral from %s to %s is %s.", V, fmt_txt(lo),
                     fmt_txt(hi), fmt_txt(tot)), call. = FALSE)
      }
      steps <- list(step(sprintf("\\(%s\\) has the given PDF (it is \\(\\ge 0\\) and integrates to 1):", V),
                         sprintf("f_%s(%s) = %s, \\qquad \\int_{%s}^{%s} f_%s(%s)\\,d%s = 1", V, v,
                                 pdf_cases(to_tex(f), lo, hi, v), bound_tex(lo), bound_tex(hi), V, v, v)))
    }
  }
  list(f = f, lo = lo, hi = hi, steps = steps, answers = answers, fn = indep_fun(f, v),
       code = sprintf("f%s <- function(%s) %s", V, v, deparse1(f)))
}

# g som c · g₁(x) · g₂(y) efter forkortning. NULL, hvis en faktor indeholder både x og y
indep_separate <- function(e) {
  k <- 1; ex <- c(x = 0, y = 0); other <- list()
  bad <- FALSE
  walk <- function(e, p) {
    if (bad) return(invisible())
    if (is_fn(e, "(")) return(walk(e[[2]], p))
    if (is_fn(e, "*")) { walk(e[[2]], p); return(walk(e[[3]], p)) }
    if (is_fn(e, "/")) { walk(e[[2]], p); return(walk(e[[3]], -p)) }
    if (is_fn(e, "-") && length(e) == 2) { k <<- k * (-1)^p; return(walk(e[[2]], p)) }
    vs <- intersect(all.vars(e), c("x", "y"))
    if (!length(vs)) { k <<- k * eval(e, baseenv())^p; return(invisible()) }
    if (is_fn(e, "^") && !length(intersect(all.vars(e[[3]]), c("x", "y")))) return(walk(e[[2]], p * eval(e[[3]], baseenv())))
    if (is.symbol(e)) { ex[[as.character(e)]] <<- ex[[as.character(e)]] + p; return(invisible()) }
    if (length(vs) > 1) { bad <<- TRUE; return(invisible()) }
    key <- deparse1(e)
    if (is.null(other[[key]])) other[[key]] <<- list(e = e, v = vs, p = 0)
    other[[key]]$p <<- other[[key]]$p + p
  }
  walk(e, 1)
  if (bad) return(NULL)
  pow <- function(b, p) if (p == 1) b else call("^", b, num_lang(p))
  part <- function(v) {
    num <- list(); den <- list()
    add <- function(b, p) {
      if (abs(p) < 1e-12) return()
      if (p > 0) num[[length(num) + 1]] <<- pow(b, p) else den[[length(den) + 1]] <<- pow(b, -p)
    }
    add(as.name(v), ex[[v]])
    for (o in other) if (o$v == v) add(if (is.symbol(o$e) || is.call(o$e) && !is_fn(o$e, "^")) o$e else call("(", o$e), o$p)
    if (!length(num) && !length(den)) return(NULL)
    prod <- function(L) Reduce(function(a, b) call("*", a, b), L)
    top <- if (length(num)) prod(num) else 1
    if (length(den)) call("/", top, prod(den)) else top
  }
  list(k = snap(k), gx = part("x"), gy = part("y"))
}

indep_join <- function(s) {
  parts <- Filter(Negate(is.null), list(s$gx, s$gy))
  e <- if (length(parts)) Reduce(function(a, b) call("*", a, b), parts) else num_lang(s$k)
  if (length(parts) && s$k != 1) e <- call("*", num_lang(s$k), e)
  e
}

# Led i en sum med fortegn (kun øverste niveau)
indep_terms <- function(e, sgn = 1) {
  e <- strip_paren(e)
  if (is_fn(e, "+") && length(e) == 3) return(c(indep_terms(e[[2]], sgn), indep_terms(e[[3]], sgn)))
  if (is_fn(e, "-") && length(e) == 3) return(c(indep_terms(e[[2]], sgn), indep_terms(e[[3]], -sgn)))
  list(list(e = e, s = sgn))
}

E_tex <- function(g) sprintf("E[%s]", up_xy(to_tex(g)))
e_plain <- function(g) gsub("\\s", "", toupper(sprintf("E[%s]", deparse1(g))))
val_or_tex <- function(v) recognize_constant(v) %||% fmt(v)

solve_joint_indep <- function(X, Y, questions = list(), order = "auto") {
  mX <- indep_marginal(X, "x"); mY <- indep_marginal(Y, "y")
  M <- list(x = mX, y = mY)
  steps <- c(mX$steps, mY$steps)
  answers <- c(mX$answers, mY$answers)
  notes <- list(); code <- c(mX$code, mY$code)
  rng <- function(m, v) {
    if (is.finite(m$lo) && is.finite(m$hi)) sprintf("%s < %s < %s", rnum(m$lo), v, rnum(m$hi))
    else if (is.finite(m$lo)) sprintf("%s > %s", v, rnum(m$lo))
    else if (is.finite(m$hi)) sprintf("%s < %s", v, rnum(m$hi)) else NULL
  }
  reg <- paste(c(rng(mX, "x"), rng(mY, "y")), collapse = ", ")
  rtex <- sprintf("%s,\\ %s", support_txt(mX, "x"), support_txt(mY, "y"))
  fl <- call("*", call("(", mX$f), call("(", mY$f))
  steps <- c(steps, list(step(sprintf("\\(X\\) and \\(Y\\) are independent, so the joint PDF is the product of the marginal PDFs %s. It is positive on the rectangle \\(R_{XY}\\):",
                                      book_ref("uafh_kont")),
                              sprintf("f_{X,Y}(x, y) = f_X(x)\\, f_Y(y) = %s \\cdot %s \\quad\\text{for } (x, y) \\in R_{XY} = \\{(x, y) : %s\\},\\ \\text{otherwise } 0",
                                      paren(to_tex(mX$f)), paren(to_tex(mY$f)), rtex))))

  # Middelværdier: cache efter label, så E[X] kun regnes og vises én gang
  cache <- new.env()
  add_ans <- function(lab, val) {
    if (is.na(val) || lab %in% vapply(answers, `[[`, "", "label")) return()
    answers <<- c(answers, list(answer(lab, val, exact_tex = if (is.null(frac_tex(val))) recognize_constant(val))))
  }
  E1 <- function(g, v) {
    lab <- E_tex(g)
    if (!is.null(cache[[lab]])) return(cache[[lab]])
    m <- M[[v]]; V <- INDEP_VARS[[v]]
    gf <- indep_fun(g, v)
    h <- function(t) gf(t) * m$fn(t)
    absv <- integ_or_inf(function(t) abs(h(t)), m$lo, m$hi)
    val <- if (is.finite(absv)) integ_or_inf(h, m$lo, m$hi) else NA
    tex <- sprintf("%s = \\int_{%s}^{%s} %s \\cdot f_%s(%s)\\,d%s = \\int_{%s}^{%s} %s \\cdot %s\\,d%s",
                   lab, bound_tex(m$lo), bound_tex(m$hi), paren(to_tex(g)), V, v, v, bound_tex(m$lo), bound_tex(m$hi),
                   paren(to_tex(g)), paren(to_tex(m$f)), v)
    if (is.na(val)) {
      steps <<- c(steps, list(step(sprintf("LOTUS %s, as a single integral:", book_ref("lotus")), paste(tex, "= \\infty"))))
      notes <<- c(notes, sprintf("Warning: \\(%s\\) does not exist, because the integral \\(\\int |g| f\\) diverges. Expressions that need it do not exist either.", lab))
    } else {
      steps <<- c(steps, list(step(sprintf("LOTUS %s, as a single integral:", book_ref("lotus")), paste(tex, "=", val_or_tex(val)))))
      add_ans(lab, val)
      code <<- c(code, sprintf("integrate(function(%s) %s * f%s(%s), %s, %s)$value   # %s", v,
                               if (is.symbol(g)) deparse1(g) else sprintf("(%s)", deparse1(g)), V, v,
                               rnum(m$lo), rnum(m$hi), e_plain(g)))
    }
    r <- list(value = val, tex = if (is.na(val)) NA else val_or_tex(val))
    cache[[lab]] <- r
    r
  }
  dbl <- function(g) {
    gf <- function(x, y) {
      r <- suppressWarnings(eval(g, list2env(list(x = x, y = y), parent = baseenv())))
      if (length(r) == 1) rep(r, max(length(x), length(y))) else r
    }
    inner <- function(x0, absv) {
      v <- tryCatch(integrate(function(y) { r <- gf(rep(x0, length(y)), y) * mY$fn(y); if (absv) abs(r) else r },
                              mY$lo, mY$hi, rel.tol = 1e-10)$value, error = function(e) NA)
      v
    }
    tryCatch(integrate(Vectorize(function(x) inner(x, FALSE) * mX$fn(x)), mX$lo, mX$hi, rel.tol = 1e-9)$value,
             error = function(e) NA)
  }
  # E[g(X, Y)] for ét led: skilles ad, hvis det kan, ellers dobbeltintegral
  E_term <- function(g) {
    s <- indep_separate(g)
    lab <- E_tex(g)
    if (!is.null(cache[[lab]])) return(cache[[lab]])
    if (is.null(s)) {
      val <- dbl(g)
      steps <<- c(steps, list(step(sprintf("\\(%s\\) cannot be written as \\(g(X)h(Y)\\), so use LOTUS for two variables %s with the double integral over \\(R_{XY}\\):",
                                           up_xy(to_tex(g)), book_ref("lotus2")),
                                   sprintf("%s = \\iint_{R_{XY}} %s \\cdot f_X(x) f_Y(y)\\,dA = \\int_{%s}^{%s}\\int_{%s}^{%s} %s \\cdot %s \\cdot %s\\,dy\\,dx = %s",
                                           lab, paren(to_tex(g)), bound_tex(mX$lo), bound_tex(mX$hi), bound_tex(mY$lo),
                                           bound_tex(mY$hi), paren(to_tex(g)), paren(to_tex(mX$f)), paren(to_tex(mY$f)),
                                           if (is.na(val)) "?" else val_or_tex(val)))))
      if (is.na(val)) notes <<- c(notes, sprintf("Warning: \\(%s\\) could not be computed; it may not exist.", lab))
      r <- list(value = val, tex = if (is.na(val)) NA else val_or_tex(val), sep = FALSE)
    } else {
      eX <- if (!is.null(s$gx)) E1(s$gx, "x"); eY <- if (!is.null(s$gy)) E1(s$gy, "y")
      parts <- Filter(Negate(is.null), list(eX, eY))
      if (!is.null(eX) && !is.null(eY)) {
        code <<- c(code, sprintf("# %s = %s%s * %s", e_plain(g), if (s$k == 1) "" else paste0(rnum(s$k), " * "),
                                 e_plain(s$gx), e_plain(s$gy)))
      }
      val <- s$k * prod(vapply(parts, `[[`, 0, "value"))
      kt <- if (s$k == 1) "" else paste0(val_tex(s$k), " \\cdot ")
      if (!is.null(eX) && !is.null(eY)) {
        steps <<- c(steps, list(step(sprintf("\\(%s\\) is a function of \\(X\\) times a function of \\(Y\\), and \\(X\\) and \\(Y\\) are independent, so \\(E[g(X)h(Y)] = E[g(X)]\\,E[h(Y)]\\) %s:",
                                             up_xy(to_tex(g)), sheet_ref("uafh_generelt")),
                                     sprintf("%s = %s%s\\,%s = %s%s \\cdot %s = %s", lab, kt, E_tex(s$gx), E_tex(s$gy), kt,
                                             eX$tex, eY$tex, if (is.na(val)) "\\text{does not exist}" else val_or_tex(val)))))
      } else if (s$k != 1 && length(parts)) {
        steps <<- c(steps, list(step("Take the constant outside:", sprintf("%s = %s%s = %s", lab, kt,
                                     E_tex(if (is.null(s$gx)) s$gy else s$gx),
                                     if (is.na(val)) "\\text{does not exist}" else val_or_tex(val)))))
      }
      r <- list(value = val, tex = if (is.na(val)) NA else val_or_tex(val), sep = TRUE)
    }
    add_ans(lab, r$value)
    cache[[lab]] <- r
    r
  }
  # E[g] med linearitet over leddene
  E_any <- function(g) {
    tm <- indep_terms(g)
    if (length(tm) == 1 && tm[[1]]$s == 1) return(E_term(tm[[1]]$e))
    rs <- lapply(tm, function(t) E_term(t$e))
    val <- sum(vapply(seq_along(tm), function(i) tm[[i]]$s * rs[[i]]$value, 0))
    sgn <- function(i, first) if (tm[[i]]$s < 0) " - " else if (first) "" else " + "
    lhs <- paste0(vapply(seq_along(tm), function(i) paste0(sgn(i, i == 1), E_tex(tm[[i]]$e)), ""), collapse = "")
    rhs <- paste0(vapply(seq_along(tm), function(i) paste0(sgn(i, i == 1), if (is.na(rs[[i]]$value)) "?" else paren(rs[[i]]$tex)), ""), collapse = "")
    lab <- E_tex(g)
    steps <<- c(steps, list(step(sprintf("The expected value is linear %s:", book_ref("linearitet")),
                                 sprintf("%s = %s = %s = %s", lab, lhs, rhs, if (is.na(val)) "?" else val_or_tex(val)))))
    add_ans(lab, val)
    list(value = val, tex = if (is.na(val)) NA else val_or_tex(val))
  }
  check <- list()
  add_check <- function(g, r) {
    if (is.na(r$value)) return()
    d <- dbl(g)
    if (!is.na(d)) check[[length(check) + 1]] <<- sprintf("%s = \\iint_{R_{XY}} %s \\cdot f_{X,Y}(x, y)\\,dA = %s", E_tex(g),
                                                          paren(to_tex(g)), val_or_tex(d))
    if (!is.na(d) && abs(d - r$value) > 1e-6 * max(1, abs(d))) {
      notes <<- c(notes, sprintf("Warning: the double integral gives \\(%s\\), not \\(%s\\). Check the input.", fmt(d), fmt(r$value)))
    }
  }
  empty <- function(s) is.null(s) || !nzchar(trimws(s))
  generic <- list()

  for (qq in questions) {
    a <- qq$a %||% ""; b <- qq$b %||% ""
    if (empty(a)) next
    if (qq$type %in% c("prob", "cond")) {
      generic[[length(generic) + 1]] <- qq
    } else if (qq$type %in% c("condx", "condy")) {
      fr <- if (qq$type == "condx") "x" else "y"; gv <- if (fr == "x") "y" else "x"
      F <- INDEP_VARS[[fr]]; G <- INDEP_VARS[[gv]]; m <- M[[fr]]
      t0 <- parse_num(a, gv)
      lab <- sprintf("f_{%s|%s}(%s \\mid %s)", F, G, fr, val_tex(t0))
      steps <- c(steps, list(step(sprintf("\\(X\\) and \\(Y\\) are independent %s, so conditioning on \\(%s = %s\\) does not change the PDF of \\(%s\\):",
                                          book_ref("uafh_kont"), G, fmt(t0), F),
                                  sprintf("f_{%s|%s}(%s \\mid %s) = f_%s(%s) = %s \\qquad\\left(\\text{because } \\frac{f_X(x) f_Y(y)}{f_%s(%s)} = f_%s(%s)\\right)",
                                          F, G, fr, gv, F, fr, pdf_cases(to_tex(m$f), m$lo, m$hi, fr), G, gv, F, fr))))
      answers <- c(answers, list(answer(lab, pdf_cases(to_tex(m$f), m$lo, m$hi, fr))))
    } else if (qq$type %in% c("expect", "var")) {
      g <- parse_safe(a, c("x", "y")); gt <- up_xy(to_tex(g))
      r <- E_any(g)
      add_check(g, r)
      if (qq$type == "var") {
        r2 <- E_any(call("^", call("(", g), 2))
        if (!is.na(r$value) && !is.na(r2$value)) {
          vv <- r2$value - r$value^2
          steps <- c(steps, list(step(sprintf("The variance %s:", book_ref("varians")),
            tpl("\\operatorname{Var}(`g`) = E[(`g`)^2] - (E[`g`])^2 = `a` - (`b`)^2 = `v`", g = gt, a = r2$tex, b = r$tex, v = vv))))
          answers <- c(answers, list(answer(sprintf("\\operatorname{Var}(%s)", gt), vv)))
        }
      }
    } else if (qq$type %in% c("cov", "corr")) {
      if (empty(b)) next
      U <- parse_safe(a, c("x", "y")); V <- parse_safe(b, c("x", "y"))
      Ut <- up_xy(to_tex(U)); Vt <- up_xy(to_tex(V))
      UV <- call("*", call("(", U), call("(", V))
      su <- indep_separate(UV)
      UVs <- if (!is.null(su)) indep_join(su) else UV
      steps <- c(steps, list(step(sprintf("Covariance %s:", book_ref("kovarians")),
                                  tpl("\\operatorname{Cov}(`u`,\\ `v`) = E[`u` \\cdot `v`] - E[`u`]\\,E[`v`]", u = Ut, v = Vt))))
      if (!identical(deparse1(UVs), deparse1(UV))) {
        steps <- c(steps, list(step("First simplify the product \\(UV\\):",
                                    sprintf("%s \\cdot %s = %s", up_xy(par_tex(U)), up_xy(par_tex(V)), up_xy(to_tex(UVs))))))
      }
      rUV <- E_any(UVs); rU <- E_any(U); rV <- E_any(V)
      add_check(UVs, rUV); add_check(U, rU); add_check(V, rV)
      ok <- !any(is.na(c(rUV$value, rU$value, rV$value)))
      if (!ok) {
        notes <- c(notes, sprintf("Warning: \\(\\operatorname{Cov}(%s, %s)\\) does not exist, because one of the expected values does not exist.", Ut, Vt))
        next
      }
      cv <- rUV$value - rU$value * rV$value
      code <- c(code, sprintf("# Cov = %s - %s * %s", e_plain(UVs), e_plain(U), e_plain(V)))
      steps <- c(steps, list(step("Insert:", tpl("\\operatorname{Cov}(`u`,\\ `v`) = `uv` - `a` \\cdot `b` = `r`", u = Ut, v = Vt,
                                                 uv = rUV$tex, a = paren(rU$tex), b = paren(rV$tex), r = val_or_tex(cv)))))
      if (qq$type == "cov") {
        answers <- c(answers, list(answer(sprintf("\\operatorname{Cov}(%s,\\ %s)", Ut, Vt), cv)))
      } else {
        rU2 <- E_any(call("^", call("(", U), 2)); rV2 <- E_any(call("^", call("(", V), 2))
        VU <- rU2$value - rU$value^2; VV <- rV2$value - rV$value^2
        if (is.na(VU) || is.na(VV)) {
          notes <- c(notes, "Warning: a variance does not exist, so the correlation does not exist.")
          next
        }
        rho <- cv / sqrt(VU * VV)
        steps <- c(steps, list(step(sprintf("The correlation %s divides the covariance by the standard deviations:", book_ref("korrelation")),
          tpl("\\rho(`u`, `v`) = \\frac{\\operatorname{Cov}(`u`, `v`)}{\\sqrt{\\operatorname{Var}(`u`)\\operatorname{Var}(`v`)}} = \\frac{`c`}{\\sqrt{`a` \\cdot `b`}} = `r`",
              u = Ut, v = Vt, c = cv, a = VU, b = VV, r = rho))))
        answers <- c(answers, list(answer(sprintf("\\rho(%s,\\ %s)", Ut, Vt), rho, exact = FALSE, exact_tex = recognize_constant(rho))))
      }
    }
  }
  if (length(check)) {
    steps <- c(steps, list(step("Check with the double integral over \\(R_{XY}\\) (gives the same):",
                                sprintf("\\begin{aligned} %s \\end{aligned}", paste(sub(" = ", " &= ", check, fixed = TRUE), collapse = " \\\\ ")))))
  }

  # P(A) og P(A | B): den almindelige simultane side med produktet som tæthed
  base <- tryCatch(solve_joint_pdf(deparse1(fl), reg, list(), order = order), error = function(e) NULL)
  plot_fn <- base$plot; cap <- base$plot_caption
  if (length(generic)) {
    if (is.null(base)) stop("P(A) needs both ranges to be bounded on at least one side, e.g. x > 0.", call. = FALSE)
    g1 <- solve_joint_pdf(deparse1(fl), reg, generic, order = order)
    steps <- c(steps, g1$steps[-seq_along(base$steps)])
    answers <- c(answers, g1$answers[-seq_along(base$answers)])
    code <- c(code, g1$code)
    plot_fn <- g1$plot; cap <- g1$plot_caption
  }
  res <- new_result(answers, steps, code = code, plot = plot_fn, notes = if (length(notes)) notes, plot_caption = cap)
  res$main <- 0
  res
}

support_txt <- function(m, v) {
  if (is.finite(m$lo) && is.finite(m$hi)) sprintf("%s < %s < %s", bound_tex(m$lo), v, bound_tex(m$hi))
  else if (is.finite(m$lo)) sprintf("%s > %s", v, bound_tex(m$lo))
  else if (is.finite(m$hi)) sprintf("%s < %s", v, bound_tex(m$hi)) else sprintf("%s \\in \\mathbb{R}", v)
}
