# Værktøjer → Lommeregner: en lille, lokal "Wolfram Alpha" i base R ----------------------
# Forenkl og gang ud bruger den symbolske motor (motor_symbolsk.R), differentiation bruger D(),
# integration genbruger Integraler, og ligninger, summer og grænseværdier regnes numerisk med
# symbolske trin, hvor det er muligt. Alt tjekkes numerisk, før det vises.

CAS_MODES <- c(
  "Simplify" = "simplify", "Expand" = "expand", "Compute value" = "value",
  "Differentiate" = "diff", "Integrate" = "integrate", "Solve equation" = "solve",
  "Sum Σ" = "sum", "Limit" = "limit", "Plot" = "plot")

# Tre eksempler pr. kategori. Det første vises, når kategorien vælges; knappen skifter til de næste.
# Felterne svarer til inputs på siden: expr, var, a, b, n (antal gange), idx (indeks i summen).
CAS_EXAMPLE_SETS <- list(
  simplify = list(list(expr = "exp(2*log(x))*x^3"), list(expr = "(x^2)^3/x"), list(expr = "sqrt(x)*x^(3/2)")),
  expand = list(list(expr = "(x+1)^2"), list(expr = "(x-2)*(x+3)"), list(expr = "(2*x-1)^3")),
  value = list(list(expr = "1/3 + 1/6"), list(expr = "choose(52,5)"), list(expr = "exp(-2)*2^3/factorial(3)")),
  diff = list(list(expr = "x^2*exp(-x)", n = "1"), list(expr = "log(1 + x^2)", n = "1"), list(expr = "x^3", n = "2")),
  integrate = list(list(expr = "x*sin(x)", a = "0", b = "pi/2"), list(expr = "x^2", a = "", b = ""),
                   list(expr = "2*exp(-2*x)", a = "0", b = "Inf")),
  solve = list(list(expr = "exp(2*x) - 1 = 3", a = "-10", b = "10"), list(expr = "x^2 = 4", a = "-10", b = "10"),
               list(expr = "1 - (5/6)^x = 1/2", a = "0", b = "20")),
  sum = list(list(expr = "1/2^k", idx = "k", a = "1", b = "Inf"),
             list(expr = "choose(5,k)*0.3^k*0.7^(5-k)", idx = "k", a = "0", b = "5"),
             list(expr = "k*exp(-2)*2^k/factorial(k)", idx = "k", a = "0", b = "Inf")),
  limit = list(list(expr = "sin(x)/x", a = "0"), list(expr = "(1+1/n)^n", a = "Inf"),
               list(expr = "(exp(x)-1)/x", a = "0")),
  plot = list(list(expr = "x^2 - 2", a = "-3", b = "3"), list(expr = "exp(-x^2/2)/sqrt(2*pi)", a = "-4", b = "4"),
              list(expr = "3*x^2", a = "0", b = "1")))

# Hvad eksemplet viser (står under kategorien på siden)
CAS_EXAMPLE_ABOUT <- list(
  simplify = c("Rules for powers: e^{2 ln x} = x²", "(x²)³/x = x⁵", "√x · x^{3/2} = x²"),
  expand = c("Square of a sum", "To parenteser", "Third power"),
  value = c("Fractions are added exactly", "Number of poker hands", "Poisson(2): P(X = 3)"),
  diff = c("The product rule", "The chain rule", "Second derivative"),
  integrate = c("Integration by parts", "Antiderivative (no limits)", "Exponential(2) integrates to 1"),
  solve = c("Isolate x with ln", "Two solutions", "Smallest number of throws so that P(at least one six) ≥ ½"),
  sum = c("Geometric series", "Binomial(5, 0.3): the sum of the PMF is 1", "E[X] for Poisson(2)"),
  limit = c("Known limit", "The definition of e", "Derivative of eˣ at 0"),
  plot = c("Parabola", "The PDF of the standard normal distribution", "The PDF 3x² on (0, 1)"))

# Del "venstre = højre" ved et enkelt lighedstegn (ikke <=, >=, == eller !=)
split_eq <- function(text) {
  m <- regexpr("(?<![<>=!])=(?!=)", text, perl = TRUE)
  if (m < 0) return(NULL)
  c(substr(text, 1, m - 1), substr(text, m + 1, nchar(text)))
}

cas_parse <- function(text) {
  text <- trimws(norm_math(text %||% ""))
  if (!nzchar(text)) stop("Write an expression, e.g. exp(2*log(x))*x^3.", call. = FALSE)
  e <- tryCatch(str2lang(text), error = function(err) {
    tip <- if (grepl("[0-9][a-zA-Z(]", text)) " Remember * between a number and a variable, e.g. 2*x." else ""
    stop(sprintf("Cannot read '%s'.%s", text, tip), call. = FALSE)
  })
  check_expr(e, all.vars(e))
  e
}

# Variablen: den, brugeren har skrevet, ellers x, hvis den findes, ellers den første i alfabetet
cas_var <- function(e, var = "") {
  var <- trimws(var %||% "")
  if (nzchar(var)) return(var)
  v <- setdiff(all.vars(e), SAFE_CONSTS)
  if ("x" %in% v) "x" else if (length(v)) sort(v)[1] else "x"
}

# Værdi i punkterne pts for variablen v; andre bogstaver får værdien 1.3 (kun til tjek)
cas_eval <- function(e, v, pts) {
  others <- setdiff(all.vars(e), c(v, SAFE_CONSTS))
  env <- list2env(c(setNames(list(pts), v), setNames(as.list(rep(1.3, length(others))), others)), parent = SAFE_ENV)
  r <- suppressWarnings(tryCatch(eval(e, env), error = function(err) rep(NA_real_, length(pts))))
  if (length(r) == 1) rep(r, length(pts)) else r
}

same_values <- function(e1, e2, v) {
  pts <- c(0.37, 0.81, 1.23, 2.41, 3.7)
  a <- cas_eval(e1, v, pts); b <- cas_eval(e2, v, pts)
  ok <- is.finite(a) & is.finite(b)
  sum(ok) >= 2 && max(abs(a[ok] - b[ok]) / pmax(1, abs(a[ok]))) < 1e-8
}

# Fælles plot: én eller flere kurver i variablen v på [a, b], evt. med markerede punkter
cas_curves <- function(exprs, labels, v, a = -5, b = 5, mark = NULL) {
  force(exprs); force(labels); force(mark)
  function() {
    xs <- seq(a, b, length.out = 500)
    ys <- lapply(exprs, function(e) { y <- cas_eval(e, v, xs); y[!is.finite(y)] <- NA; y })
    yl <- range(c(unlist(ys), 0), na.rm = TRUE)
    if (!all(is.finite(yl))) return(invisible())
    plot(xs, ys[[1]], type = "n", xlab = v, ylab = "", bty = "l", las = 1, ylim = yl)
    abline(h = 0, col = COL_GRID)
    if (a < 0 && b > 0) abline(v = 0, col = COL_GRID)
    ltys <- c(1, 2, 3)
    for (i in seq_along(ys)) lines(xs, ys[[i]], lwd = 2, lty = ltys[i], col = if (i == 1) COL_INK else COL_MARK)
    if (length(mark)) points(mark, rep(0, length(mark)), pch = 19, cex = 1.2, col = COL_MARK)
    if (length(labels) > 1) legend("topleft", labels, lty = ltys[seq_along(labels)], lwd = 2,
                                   col = c(COL_INK, COL_MARK, COL_MARK)[seq_along(labels)], bty = "n", cex = 0.85)
  }
}

value_tex <- function(v) {
  if (!is.finite(v)) return(fmt(v))
  fr <- frac_tex(v)
  if (!is.null(fr)) return(fr)
  rc <- recognize_constant(v)
  if (is.null(rc)) fmt(v) else rc
}

solve_cas <- function(text, mode = "simplify", var = "", a = "", b = "", n = "1", idx = "k") {
  text <- trimws(text %||% "")
  eq <- split_eq(text)
  if (!is.null(eq) && mode != "solve") stop("An equals sign is only used under \"Solve equation\". Write only the expression here.", call. = FALSE)
  switch(mode,
    simplify = cas_simplify(text, var, expand = FALSE),
    expand = cas_simplify(text, var, expand = TRUE),
    value = cas_value(text),
    diff = cas_diff(text, var, n),
    integrate = {
      v <- cas_var(cas_parse(text), var)
      if (v != "x") stop("Integrate uses x as the variable. Write the expression with x.", call. = FALSE)
      solve_single_integral(text, a, b)
    },
    solve = cas_solve(text, var, a, b),
    sum = cas_sum(text, idx, a, b),
    limit = cas_limit(text, var, a),
    plot = cas_plot(text, var, a, b),
    stop("Unknown choice.", call. = FALSE))
}

# Forenkl / gang ud --------------------------------------------------------------------------
cas_simplify <- function(text, var, expand) {
  e <- cas_parse(text)
  v <- cas_var(e, var)
  SYMV$rules <- character()
  SYMV$expand <- expand
  on.exit(SYMV$expand <- FALSE)
  ms <- tryCatch(with_var(v, ms_of(e, function(z) NA)), error = function(err) NULL)
  orig <- to_tex(e)
  if (is.null(ms)) stop("The expression cannot be simplified with the rules here. Try Compute value or Plot.", call. = FALSE)
  out <- with_var(v, ms_tex(ms))
  ex <- with_var(v, ms_expr(ms))
  if (!same_values(e, ex, v)) stop("The simplification could not be confirmed numerically, so it is not shown. Check the expression.",
                                   call. = FALSE)
  rt <- rules_text(SYMV$rules)
  how <- if (expand) "Expand the brackets, and collect like terms" else "Collect like terms and factors"
  steps <- list(
    step("The expression, as you have written it:", orig),
    step(paste0(how, if (nzchar(rt)) paste0(". Use", rt) else "", ":"), paste(orig, "=", out)),
    step(sprintf("Check: the two expressions give the same value at five points (\\(%s = 0.37, 0.81, 1.23, 2.41, 3.7\\)).", v)))
  new_result(list(answer(orig, out)), steps,
             code = c(sprintf("f <- function(%s) %s", v, text),
                      sprintf("g <- function(%s) %s", v, paste(deparse(ex), collapse = "")),
                      "f(1.23) - g(1.23)   # should give 0"),
             plot = if (length(setdiff(all.vars(e), c(v, SAFE_CONSTS))) == 0) cas_curves(list(e), "f", v),
             plot_caption = "<b>The graph of the expression.</b> The simplified expression has the same graph where both are defined.")
}

# Beregn værdi -------------------------------------------------------------------------------
cas_value <- function(text) {
  e <- cas_parse(text)
  vars <- setdiff(all.vars(e), SAFE_CONSTS)
  if (length(vars)) {
    stop(sprintf("The expression contains %s. Insert numbers, or choose Simplify, Differentiate or Solve equation.", paste(vars, collapse = ", ")), call. = FALSE)
  }
  v <- eval(e, SAFE_ENV)
  if (!is.numeric(v) || length(v) != 1) stop("The expression must give a single number.", call. = FALSE)
  ex <- value_tex(v)
  new_result(list(answer(to_tex(e), v, exact = FALSE, exact_tex = ex)),
             list(step("The expression:", to_tex(e)), step("The value (exact, if it can be recognized as a fraction or a constant):", paste(to_tex(e), "=", ex, if (ex != fmt(v)) paste("\\approx", fmt(v)) else ""))),
             code = text)
}

# Differentiér ------------------------------------------------------------------------------
# Navnet på den n'te afledte: f'(x), f''(x), f'''(x), derefter f^{(4)}(x) osv.
deriv_label <- function(n, v = "x") {
  if (n <= 3) sprintf("f%s(%s)", strrep("'", n), v) else sprintf("f^{(%d)}(%s)", n, v)
}

cas_diff <- function(text, var, n_txt) {
  e <- cas_parse(text)
  v <- cas_var(e, var)
  n <- parse_int(n_txt, "Number of times", 1)
  if (n > 6) stop("At most 6 times.", call. = FALSE)
  d <- e
  for (i in seq_len(n)) d <- tryCatch(D(d, v), error = function(err) stop("The expression cannot be differentiated with D(). Use only +, -, *, /, ^, exp, log, sqrt, sin and cos.", call. = FALSE))
  pretty <- tryCatch({
    ms <- with_var(v, ms_of(d, function(z) NA))
    if (same_values(d, with_var(v, ms_expr(ms)), v)) with_var(v, ms_tex(ms)) else NULL
  }, error = function(err) NULL)
  out <- pretty %||% to_tex(d)
  lbl <- deriv_label(n, v)
  steps <- list(
    step("The function:", sprintf("f(%s) = %s", v, to_tex(e))),
    step(sprintf("Differentiate%s with the rules (sum, product, quotient and chain rule), as D() in R does:",
                 if (n > 1) sprintf(" %d times", n) else ""),
         sprintf("%s = %s", lbl, to_tex(d))))
  if (!is.null(pretty) && pretty != to_tex(d)) steps <- c(steps, list(step("Simplify:", sprintf("%s = %s", lbl, pretty))))
  dcode <- sprintf("quote(%s)", text)
  for (i in seq_len(n)) dcode <- sprintf("D(%s, \"%s\")", dcode, v)
  one_var <- length(setdiff(all.vars(e), c(v, SAFE_CONSTS))) == 0
  new_result(list(answer(lbl, out)), steps, code = dcode,
             plot = if (one_var) cas_curves(list(e, d), c(sprintf("f(%s)", v), lbl), v),
             plot_caption = "<b>The function and its derivative.</b> Where the derivative is 0, \\(f\\) has a horizontal tangent (e.g. a maximum or a minimum).")
}

# Løs ligning --------------------------------------------------------------------------------
cas_solve <- function(text, var, a_txt, b_txt) {
  eq <- split_eq(text)
  lhs_t <- if (is.null(eq)) text else eq[1]
  rhs_t <- if (is.null(eq)) "0" else eq[2]
  el <- cas_parse(lhs_t); er <- cas_parse(rhs_t)
  h_e <- call("-", el, er)
  v <- cas_var(h_e, var)
  others <- setdiff(all.vars(h_e), c(v, SAFE_CONSTS))
  if (length(others)) stop(sprintf("The equation may only contain %s. Insert numbers for %s.", v, paste(others, collapse = ", ")), call. = FALSE)
  a <- opt_num(a_txt, "From"); b <- opt_num(b_txt, "To")
  if (is.na(a)) a <- -10
  if (is.na(b)) b <- 10
  if (a >= b) stop("The search interval must have from < to.", call. = FALSE)
  h <- function(t) cas_eval(h_e, v, t)

  # Numerisk: fortegnsskift på et fint gitter, derefter uniroot
  g <- seq(a, b, length.out = 4001)
  hv <- h(g)
  roots <- g[which(hv == 0)]
  s <- which(is.finite(hv[-1]) & is.finite(hv[-length(hv)]) & sign(hv[-1]) * sign(hv[-length(hv)]) < 0)
  for (i in s) roots <- c(roots, tryCatch(uniroot(h, c(g[i], g[i + 1]), tol = 1e-13)$root, error = function(err) NA))
  # Rødder hvor kurven kun rører 0 (fx (x-1)^2 = 0): lokale minima af |h| tæt på 0
  ah <- abs(hv)
  mins <- which(diff(sign(diff(ah))) == 2) + 1
  for (i in mins) if (is.finite(ah[i]) && ah[i] < 1e-6) {
    o <- optimize(function(t) abs(h(t)), c(g[i - 1], g[i + 1]), tol = 1e-12)
    if (o$objective < 1e-9) roots <- c(roots, o$minimum)
  }
  roots <- sort(unique(round(roots[is.finite(roots)], 10)))
  if (!length(roots)) stop(sprintf("The equation has no solution for %s between %s and %s. Widen the search interval, or check the equation.", v, fmt_txt(a), fmt_txt(b)), call. = FALSE)

  eq_tex <- sprintf("%s = %s", to_tex(el), to_tex(er))
  steps <- list(step("The equation:", eq_tex))
  # Symbolsk: isolér variablen, når den kun står ét sted på venstre side og højre side er et tal
  exact <- rep(list(NULL), length(roots))
  if (!has_var(er, v) && has_var(el, v)) {
    cands <- tryCatch(sym_inverse(el, v = v, start = er), error = function(err) list())
    shown <- FALSE
    for (cd in cands) {
      val <- suppressWarnings(tryCatch(eval(cd$h, SAFE_ENV), error = function(err) NA))
      if (!is_num(val) || !is.finite(val)) next
      k <- which(abs(roots - val) < 1e-7 * max(1, abs(val)))
      if (!length(k)) next
      exact[[k[1]]] <- to_tex(cd$h)
      if (!shown) {
        steps <- c(steps, list(step(sprintf("Isolate \\(%s\\), one step at a time:", v), inverse_tex(cd$eqs))))
        shown <- TRUE
      }
    }
  }
  steps <- c(steps, list(step(sprintf("Numerically: search for sign changes of the left side minus the right side on \\([%s, %s]\\) (uniroot in R). Solutions outside the interval are not found:", fmt(a), fmt(b)),
    paste(vapply(seq_along(roots), function(i) sprintf("%s = %s", if (length(roots) > 1) sprintf("%s_{%d}", v, i) else v, fmt(roots[i])), ""), collapse = ", \\quad "))))
  answers <- lapply(seq_along(roots), function(i) {
    ex <- exact[[i]] %||% { vt <- value_tex(roots[i]); if (vt == fmt(roots[i])) NULL else vt }
    answer(if (length(roots) > 1) sprintf("%s_{%d}", v, i) else v, roots[i], exact = FALSE, exact_tex = ex)
  })
  res <- new_result(answers, steps,
                    code = c(sprintf("h <- function(%s) (%s) - (%s)", v, lhs_t, rhs_t),
                             sprintf("uniroot(h, c(%s, %s))$root   # one solution; split the interval for more",
                                     fmt_txt(roots[1] - 0.5), fmt_txt(roots[1] + 0.5))),
                    plot = cas_curves(list(h_e), "left − right", v, max(a, min(roots) - 2), min(b, max(roots) + 2),
                                      mark = roots),
                    plot_caption = "<b>The left side minus the right side.</b> The solutions are where the curve crosses 0 (the black dots).")
  if (length(roots) > 1) res$main <- 0
  res
}

# Sum ------------------------------------------------------------------------------------------
cas_sum <- function(text, idx, a_txt, b_txt) {
  e <- cas_parse(text)
  k <- trimws(idx %||% "")
  if (!nzchar(k)) k <- "k"
  others <- setdiff(all.vars(e), c(k, SAFE_CONSTS))
  if (length(others)) stop(sprintf("The sum may only contain the index %s. Insert numbers for %s, or correct the index.", k, paste(others, collapse = ", ")), call. = FALSE)
  a <- opt_num(a_txt, "From"); b <- opt_num(b_txt, "To")
  if (is.na(a)) a <- 0
  if (is.na(b)) stop("Write the upper limit, e.g. 10 or Inf.", call. = FALSE)
  if (a != round(a) || (is.finite(b) && b != round(b))) stop("The limits must be integers (or Inf).", call. = FALSE)
  f <- function(t) cas_eval(e, k, t)
  stex <- sprintf("\\sum_{%s=%s}^{%s} %s", k, fmt(a), fmt(b), to_tex(e))
  if (is.finite(b)) {
    if (b - a > 1e6) stop("At most a million terms.", call. = FALSE)
    ks <- seq(a, b)
    terms <- f(ks)
    if (any(!is.finite(terms))) stop("One of the terms is not a finite number.", call. = FALSE)
    S <- sum(terms)
    steps <- list(step("The sum:", stex),
                  step("Add the terms:", sprintf("%s = %s", stex, paste(c(fmt(head(terms, 4)), if (length(terms) > 5) "\\cdots", if (length(terms) > 4) fmt(tail(terms, 1))), collapse = " + "))))
    note <- NULL
  } else {
    Ns <- 10^(1:6)
    tt <- f(seq(a, a + max(Ns) - 1))
    bad <- which(!is.finite(tt))
    if (length(bad)) {
      # Fx 2^k/k!: både tæller og nævner bliver ∞ i R for store k, men leddene er da forsvindende små.
      # Er de sidste endelige led praktisk talt 0, er resten af summen også 0. Ellers divergerer den
      first <- bad[1]
      prev <- if (first > 21) tt[(first - 20):(first - 1)] else NA
      if (all(is.finite(prev)) && max(abs(prev)) < 1e-12 * max(1, abs(sum(tt[seq_len(first - 1)])))) {
        tt <- tt[seq_len(first - 1)]
      } else stop("The sum diverges (a term is not finite).", call. = FALSE)
    }
    part <- vapply(Ns, function(N) sum(tt[seq_len(min(N, length(tt)))]), 0)
    S <- part[length(part)]
    conv <- is.finite(S) && abs(part[6] - part[5]) < 1e-9 * max(1, abs(S))
    if (!is.finite(S)) stop("The sum diverges (a term is not finite).", call. = FALSE)
    tab <- data.frame(check.names = FALSE, "number of terms N" = format(Ns, scientific = FALSE, big.mark = " "),
                      "delsum" = part)
    steps <- list(step("The sum:", stex),
                  step("Infinite sum: look at the partial sums with more and more terms. If they stabilize, that is the value of the sum:", NULL))
    note <- if (!conv) list("The partial sums do not clearly stabilize. The sum may diverge, or converge slowly.") else NULL
  }
  ex <- value_tex(S)
  steps <- c(steps, list(step("Result:", paste(stex, "=", ex, if (ex != fmt(S)) paste("\\approx", fmt(S)) else ""))))
  res <- new_result(list(answer(stex, S, exact = FALSE, exact_tex = if (ex != fmt(S)) ex)), steps,
                    code = sprintf("sum(sapply(%s:%s, function(%s) %s))", fmt_txt(a),
                                   if (is.finite(b)) fmt_txt(b) else "1e6", k, text),
                    table = if (!is.finite(b)) tab, notes = note,
                    plot = function() {
                      kk <- seq(a, if (is.finite(b)) b else a + 29)
                      tt <- f(kk); ps <- cumsum(tt)
                      yl <- range(c(0, tt, ps), finite = TRUE)
                      plot(kk, tt, type = "h", lwd = 6, col = COL_FILL, xlab = k, ylab = "", bty = "l", las = 1,
                           ylim = yl, lend = 1)
                      lines(kk, ps, type = "b", pch = 19, lwd = 2, col = COL_INK)
                      abline(h = 0, col = COL_GRID)
                      legend("right", c("led", "delsum"), col = c(COL_FILL, COL_INK), lwd = c(6, 2),
                             bty = "n", cex = 0.85)
                    },
                    plot_caption = "<b>The terms and the partial sums.</b> The bars are the individual terms, the curve is the sum of the terms up to there. For an infinite sum the first 30 terms are shown.")
  res
}

# Grænseværdi ---------------------------------------------------------------------------------
cas_limit <- function(text, var, a_txt) {
  e <- cas_parse(text)
  v <- cas_var(e, var)
  others <- setdiff(all.vars(e), c(v, SAFE_CONSTS))
  if (length(others)) stop(sprintf("The expression may only contain %s. Insert numbers for %s.", v, paste(others, collapse = ", ")), call. = FALSE)
  a <- opt_num(a_txt, "Punkt")
  if (is.na(a)) stop(sprintf("Write the point %s tends to, e.g. 0 or Inf.", v), call. = FALSE)
  f <- function(t) cas_eval(e, v, t)
  hs <- 10^-(1:7)
  if (is.infinite(a)) {
    xs <- sign(a) * 10^(1:7)
    vals <- f(xs)
    L <- vals[length(vals)]
    tab <- data.frame(check.names = FALSE, v = xs, "f" = vals)
    names(tab) <- c(v, sprintf("f(%s)", v))
    ok <- is.finite(L) && abs(vals[7] - vals[6]) < 1e-5 * max(1, abs(L))
    sides <- NULL
  } else {
    left <- f(a - hs); right <- f(a + hs)
    tab <- data.frame(check.names = FALSE, "distance h" = hs, "f(a − h)" = left, "f(a + h)" = right)
    L <- (left[7] + right[7]) / 2
    ok <- all(is.finite(c(left[7], right[7]))) && abs(left[7] - right[7]) < 1e-5 * max(1, abs(L))
    sides <- c(left[7], right[7])
  }
  ltex <- sprintf("\\lim_{%s \\to %s} %s", v, fmt(a), to_tex(e))
  if (!ok) {
    msg <- if (!is.null(sides) && all(is.finite(sides))) sprintf("The limit from the left (%s) and from the right (%s) are different, so the limit does not exist.", fmt_txt(sides[1]), fmt_txt(sides[2]))
           else "The values do not stabilize, so the limit does not exist (or is ±∞)."
    stop(msg, call. = FALSE)
  }
  L <- signif(L, 8)
  ex <- value_tex(L)
  steps <- list(step("The limit:", ltex),
                step(sprintf("Insert \\(%s\\) closer and closer to %s (see the table). The values approach:", v,
                             if (is.infinite(a)) "∞" else sprintf("\\(%s\\) from both sides", fmt(a))),
                     paste(ltex, "\\approx", fmt(L))))
  new_result(list(answer(ltex, L, exact = FALSE, exact_tex = if (ex != fmt(L)) ex)), steps,
             code = sprintf("f <- function(%s) %s; f(%s)", v, text,
                            if (is.infinite(a)) "1e7" else sprintf("%s + 1e-7", fmt_txt(a))),
             table = tab,
             notes = list("The limit is found numerically. In the exam it must be shown by hand, e.g. with l'Hôpital's rule or a known limit such as \\((1 + 1/n)^n \\to e\\)."),
             plot = function() {
               xs <- if (is.infinite(a)) sign(a) * seq(1, 50, length.out = 400) else seq(a - 2, a + 2, length.out = 400)
               ys <- f(xs); ys[!is.finite(ys)] <- NA
               plot(xs, ys, type = "l", lwd = 2, col = COL_INK, xlab = v, ylab = "", bty = "l", las = 1,
                    ylim = range(c(ys, L), na.rm = TRUE))
               abline(h = L, lty = 2, lwd = 2, col = COL_MARK)
               if (!is.infinite(a)) abline(v = a, col = COL_GRID)
             },
             plot_caption = sprintf("<b>The function near %s.</b> The dashed line is the limit %s.",
                                    if (is.infinite(a)) "∞" else sprintf("\\(%s = %s\\)", v, fmt(a)), fmt_txt(L)))
}

# Plot ----------------------------------------------------------------------------------------
cas_plot <- function(text, var, a_txt, b_txt) {
  e <- cas_parse(text)
  v <- cas_var(e, var)
  others <- setdiff(all.vars(e), c(v, SAFE_CONSTS))
  if (length(others)) stop(sprintf("The expression may only contain %s. Insert numbers for %s.", v, paste(others, collapse = ", ")), call. = FALSE)
  a <- opt_num(a_txt, "From"); b <- opt_num(b_txt, "To")
  if (is.na(a)) a <- -5
  if (is.na(b)) b <- 5
  if (!is.finite(a) || !is.finite(b) || a >= b) stop("Plot requires two finite limits with from < to.", call. = FALSE)
  xs <- seq(a, b, length.out = 600)
  ys <- cas_eval(e, v, xs); ys[!is.finite(ys)] <- NA
  if (all(is.na(ys))) stop("The function has no finite values on the interval.", call. = FALSE)
  res <- new_result(list(answer(sprintf("f(%s)", v), to_tex(e))),
    list(step("The function:", sprintf("f(%s) = %s", v, to_tex(e))),
         step(sprintf("Press \"Draw plot\" to see the graph on \\([%s, %s]\\).", fmt(a), fmt(b)))),
    code = sprintf("curve(%s, from = %s, to = %s, xname = \"%s\")", text, fmt_txt(a), fmt_txt(b), v),
    plot = function() {
      plot(xs, ys, type = "l", lwd = 2, col = COL_INK, xlab = v, ylab = sprintf("f(%s)", v), bty = "l", las = 1)
      abline(h = 0, col = COL_GRID)
      if (a < 0 && b > 0) abline(v = 0, col = COL_GRID)
    })
  res
}
