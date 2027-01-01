# Simulering (Monte Carlo) ------------------------------------------------------------
#
# Store tals lov: gennemsnittet af N uafhængige kopier af g(X) nærmer sig E[g(X)].
# Integraler: ∫_a^b g(x) dx = (b - a) · E[g(U)] med U ~ Uniform(a, b).
# set.seed() gør resultatet reproducerbart, så appen er deterministisk.

cont_support <- function(dist, P) {
  switch(dist, uniform = c(P$a, P$b), exponential = c(0, Inf), gamma = c(0, Inf), normal = c(-Inf, Inf))
}

# Den eksakte værdi af E[h(X)] til sammenligning (sum eller integral)
exact_expect <- function(dist, P, h) {
  spec <- dist_spec(dist)
  if (spec$kind == "disc") {
    # Hele halen tages med (op til 5000 værdier), fordi h(x) kan vokse hurtigt, fx e^x
    sup <- spec$support(P)
    xs <- seq(sup[1], if (is.finite(sup[2])) sup[2] else sup[1] + 5000)
    p <- spec$d(xs, P)
    v <- suppressWarnings(h(xs))
    ok <- p > 0 & is.finite(v)
    return(sum(v[ok] * p[ok]))
  }
  s <- cont_support(dist, P)
  integ_or_inf(function(x) h(x) * spec$d(x, P), s[1], s[2])
}

mc_summary_steps <- function(est, se, N) {
  list(
    step("The law of large numbers: the mean of many independent simulations approaches the expected value. The uncertainty (the standard error) decreases as \\(1/\\sqrt{N}\\):",
         tpl("\\text{SE} = \\frac{s}{\\sqrt{N}} = `se`", se = se)),
    step("An approximate 95 % interval for the true value:",
         tpl("`e` \\pm 1.96 \\cdot `se` = [`l`, `u`]", e = est, se = se, l = est - 1.96 * se, u = est + 1.96 * se))
  )
}

running_mean_plot <- function(vals, exact, ylab) {
  function() {
    n <- length(vals)
    idx <- unique(round(exp(seq(log(10), log(n), length.out = 300))))
    rm <- cumsum(vals)[idx] / idx
    plot(idx, rm, type = "l", log = "x", lwd = 2, col = COL_INK, xlab = "number of simulations (logarithmic axis)",
         ylab = ylab, bty = "l", las = 1, ylim = range(c(rm[-(1:5)], exact), finite = TRUE))
    if (is.finite(exact)) abline(h = exact, col = COL_MARK, lty = 2, lwd = 2)
  }
}

solve_mc_expect <- function(dist, P, g_expr = "x", N = 1000000, seed = 1) {
  if (N < 10 || N > 1e7) stop("N must lie between 10 and 10,000,000.", call. = FALSE)
  spec <- dist_spec(dist)
  g <- make_fun(g_expr, "x")
  set.seed(seed)
  x <- DIST_SAMPLERS[[dist]]$r(N, P)
  gx <- g(x)
  if (any(!is.finite(gx))) stop("g(x) gives infinite or invalid values for some of the simulated x.",
                                call. = FALSE)
  est <- mean(gx); s <- sd(gx); se <- s / sqrt(N)
  ex <- exact_expect(dist, P, g)
  ex2 <- exact_expect(dist, P, function(t) g(t)^2)
  exV <- if (is.finite(ex) && is.finite(ex2)) ex2 - ex^2 else NA
  gtex <- to_tex(str2lang(g_expr))
  name <- dist_name_tex(dist, P)

  steps <- c(list(
    step(sprintf("Simulate \\(N = %s\\) independent values of \\(X\\), and compute \\(g(x)\\) for each:",
                 format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)),
         sprintf("X_1, \\ldots, X_N \\sim %s, \\quad g(x) = %s", name, gtex)),
    mc_lotus_step(dist, P, g_expr),
    step("The estimate is the mean:", tpl("\\hat{E}[g(X)] = \\frac{1}{N} \\sum_{i=1}^{N} g(X_i) = `e`", e = est)),
    step("The variance of \\(g(X)\\) is estimated by the sample variance:",
         tpl("\\widehat{\\operatorname{Var}}(g(X)) = s^2 = `v`", v = s^2)),
    lln_step(N, est, se, list(var = sprintf("g(X) = %s", to_tex(str2lang(gsub("\\bx\\b", "X", g_expr, perl = TRUE)))), target = "E[g(X)]"))
  ), mc_summary_steps(est, se, N))
  if (is.finite(ex)) {
    steps <- c(steps, list(step(
      if (spec$kind == "disc") "Exact value for comparison (sum over the possible values):" else "Exact value for comparison (numerical integral):",
      tpl("E[g(X)] = `e`, \\quad \\text{difference} = `d` \\approx `k` \\cdot \\text{SE}", e = ex, d = est - ex,
          k = round((est - ex) / se, 2)))))
  }

  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- %s", DIST_SAMPLERS[[dist]]$code(P)),
            sprintf("Y <- %s   # Y = g(X)", gsub("\\bx\\b", "X", g_expr)),
            "mean(Y)             # estimate of E[g(X)]",
            "var(Y)              # estimate of Var(g(X))",
            "sd(Y) / sqrt(N)     # standard error")
  answers <- list(answer("\\hat{E}[g(X)]", est, exact = FALSE),
                  answer("\\widehat{\\operatorname{Var}}(g(X))", s^2, exact = FALSE),
                  answer("\\text{SE}", se, exact = FALSE))
  if (is.finite(ex)) answers <- c(answers, list(answer("E[g(X)]\\ (\\text{exact})", ex, exact = FALSE)))
  if (is.finite(exV)) answers <- c(answers,
                                   list(answer("\\operatorname{Var}(g(X))\\ (\\text{exact})", exV, exact = FALSE)))

  res <- new_result(answers, steps, code = code,
    notes = list("The same seed gives the same numbers every time. Change the seed to see how much the estimate varies."),
    plot_caption = c("<b>Running mean.</b> The curve shows the mean of the first \\(n\\) simulations. The dashed black line is the exact value. As \\(n\\) grows, the curve settles around it: that is the law of large numbers."),
    plot = running_mean_plot(gx, ex, "mean of g(X)"))
  res$code_first <- TRUE   # opgaven beder om R-koden, så den står lige under svaret
  res
}

solve_mc_integral <- function(g_expr, a, b, N = 1000000, seed = 1) {
  if (!is.finite(a) || !is.finite(b)) stop("The limits must be finite. For infinite limits: write the integral as E[g(X)] for a suitable distribution.", call. = FALSE)
  if (a >= b) stop("a must be less than b.", call. = FALSE)
  if (N < 10 || N > 1e7) stop("N must lie between 10 and 10,000,000.", call. = FALSE)
  g <- make_fun(g_expr, "x")
  set.seed(seed)
  u <- runif(N, a, b)
  gu <- g(u)
  if (any(!is.finite(gu))) stop("g(x) gives infinite or invalid values in the interval.", call. = FALSE)
  w <- b - a
  est <- w * mean(gu); se <- w * sd(gu) / sqrt(N)
  ex <- integ_or_inf(g, a, b)
  gtex <- to_tex(str2lang(g_expr))

  steps <- c(list(
    step("Write the integral as an expected value. If \\(U \\sim \\text{Uniform}(a, b)\\), the PDF is \\(1/(b - a)\\), so:",
         tpl("\\int_{`a`}^{`b`} `g` \\,dx = (b - a) \\cdot E[g(U)] = `w` \\cdot E[g(U)]", a = a, b = b,
             g = gtex, w = w)),
    step(sprintf("Simulate \\(N = %s\\) uniform values, and take the mean:",
                 format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)),
         tpl("\\int \\approx `w` \\cdot \\frac{1}{N}\\sum_{i=1}^{N} g(U_i) = `w` \\cdot `m` = `e`", w = w,
             m = mean(gu), e = est)),
    lln_step(N, mean(gu), sd(gu) / sqrt(N),
             list(var = "g(U)\\text{ with }U \\sim \\text{Uniform}(a, b)", target = "E[g(U)]"))
  ), mc_summary_steps(est, se, N))
  if (is.finite(ex)) steps <- c(steps, list(step("Exact value with integrate() for comparison:", tpl("\\int_{`a`}^{`b`} `g`\\,dx = `e`", a = a, b = b, g = gtex, e = ex))))

  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- runif(N, min = %s, max = %s)", rnum(a), rnum(b)),
            sprintf("Y <- %s", gsub("\\bx\\b", "X", g_expr)),
            if (a == 0 && b == 1) "mean(Y)                  # Monte Carlo estimate"
            else sprintf("(%s - %s) * mean(Y)          # Monte Carlo estimate", rnum(b), rnum(a)),
            if (a == 0 && b == 1) "sd(Y) / sqrt(N)          # standard error"
            else sprintf("(%s - %s) * sd(Y) / sqrt(N)  # standard error", rnum(b), rnum(a)),
            sprintf("integrate(function(x) %s, %s, %s)$value   # exact for comparison", g_expr, rnum(a), rnum(b)))
  answers <- list(answer("\\text{MC estimate}", est, exact = FALSE), answer("\\text{SE}", se, exact = FALSE))
  if (is.finite(ex)) answers <- c(answers, list(answer(tpl("\\int_{`a`}^{`b`} `g`\\,dx", a = a, b = b, g = gtex), ex)))

  res <- new_result(answers, steps, code = code,
    notes = list("The same seed gives the same numbers every time. Change the seed to see how much the estimate varies."),
    plot_caption = "<b>Running estimate</b> of the integral after \\(n\\) simulations. The dashed black line is the exact value.",
    plot = running_mean_plot(w * gu, ex, "estimate of the integral"))
  res$code_first <- TRUE
  res
}

# Sætning om store tals lov, som kan skrives af (eksamen spørger "hvad siger store tals lov,
# og hvordan bruges den her?")
lln_step <- function(N, est, se, what) {
  step(sprintf("For the answer: by the law of large numbers, the mean of \\(N\\) independent copies of \\(%s\\) tends to \\(%s\\) as \\(N \\to \\infty\\). Therefore the mean of the \\(N = %s\\) simulated values is an estimate of \\(%s\\). Here the estimate is \\(%s\\) with standard error \\(%s\\).",
               what$var, what$target, format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE), what$target,
               fmt_txt(est), fmt_txt(se)))
}

solve_mc_two_stage <- function(distX, PX, distY, y_exprs, N = 1000000, seed = 1) {
  if (N < 10 || N > 1e7) stop("N must lie between 10 and 10,000,000.", call. = FALSE)
  specY <- dist_spec(distY)
  pars <- names(Y_GIVEN_X[[distY]]$params)
  missing <- pars[!nzchar(trimws(unlist(y_exprs[pars])))]
  if (length(missing)) stop(sprintf("Write the parameter %s of Y as an expression in x, e.g. x.", paste(missing, collapse = ", ")), call. = FALSE)
  pfun <- lapply(setNames(pars, pars), function(nm) make_fun(y_exprs[[nm]], "x"))
  Pof <- function(x) lapply(pfun, function(f) f(x))
  set.seed(seed)
  x <- DIST_SAMPLERS[[distX]]$r(N, PX)
  Py <- Pof(x)
  y <- suppressWarnings(DIST_SAMPLERS[[distY]]$r(N, Py))
  if (any(!is.finite(y))) stop("Y's parameters give invalid values for some x, e.g. a negative variance or rate.",
                               call. = FALSE)
  est <- mean(y); s <- sd(y); se <- s / sqrt(N)

  cm <- function(t) specY$mean(Pof(t)); cv <- function(t) specY$var(Pof(t))
  EY <- exact_expect(distX, PX, cm)
  VY <- exact_expect(distX, PX, cv) + exact_expect(distX, PX, function(t) cm(t)^2) - EY^2
  ytex <- sprintf("\\text{%s}", sub("\\(.*", "", Y_GIVEN_X[[distY]]$label))
  if (distY == "normal") ytex <- "N"
  ypar <- paste(vapply(pars, function(nm) to_tex(str2lang(y_exprs[[nm]])), ""), collapse = ",\\ ")
  Nf <- format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)
  steps <- list(
    step(sprintf("Simulate in two stages. First \\(N = %s\\) values of \\(X\\), then for each \\(x\\) one value of \\(Y\\) with the parameters \\(x\\) gives:", Nf),
         sprintf("X_i \\sim %s, \\qquad Y_i \\mid X_i = x \\sim %s(%s)", dist_name_tex(distX, PX), ytex, ypar)),
    step("The estimate of \\(E[Y]\\) is the mean of the simulated \\(Y\\) values:",
         tpl("\\bar{Y} = \\frac{1}{N}\\sum_{i=1}^N Y_i = `e`", e = est)),
    lln_step(N, est, se, list(var = "Y", target = "E[Y]")),
    step("Exact value for comparison, with the law of total expectation and total variance:",
         tpl("E[Y] = E\\big[E[Y \\mid X]\\big] = `e`, \\qquad \\operatorname{Var}(Y) = E[\\operatorname{Var}(Y \\mid X)] + \\operatorname{Var}(E[Y \\mid X]) = `v`", e = EY, v = VY)))
  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- %s", DIST_SAMPLERS[[distX]]$code(PX)),
            sprintf("Y <- %s   # one Y for each X", Y_GIVEN_X[[distY]]$code(lapply(y_exprs, function(e) gsub("\\bx\\b", "X", e)))),
            "mean(Y)              # estimate of E[Y]",
            "var(Y)               # estimate of Var(Y)")
  answers <- list(answer("\\bar{Y}", est, exact = FALSE),
                  answer("\\widehat{\\operatorname{Var}}(Y)", s^2, exact = FALSE),
                  answer("\\text{SE}", se, exact = FALSE), answer("E[Y]\\ (\\text{exact})", EY),
                  answer("\\operatorname{Var}(Y)\\ (\\text{exact})", VY))
  res <- new_result(answers, steps, code = code,
    notes = list("The same seed gives the same numbers every time. Change the seed to see how much the estimate varies."),
    plot_caption = "<b>Running mean</b> of \\(Y\\) after \\(n\\) simulations. The dashed black line is the exact \\(E[Y]\\).",
    plot = running_mean_plot(y, EY, "mean of Y"))
  res$code_first <- TRUE
  res
}

# E[g(X)] som integral eller sum (LOTUS) ---------------------------------------------------------------------
#
# Fælles for "E[g(X)]" og "R code: which integral?". g_txt er et udtryk i x. k: en faktor uden for mean().
# shift > 0: variablen tæller fiaskoer (rgeom/rnbinom uden + 1), K = X − shift med X fra [IPSR].
# prob = TRUE: g_txt er en hændelse, og resultatet er P(hændelse) = integralet af tætheden over den.

mc_var_range_tex <- function(dist, P) {
  switch(dist, uniform = sprintf("%s < x < %s", val_tex(P$a), val_tex(P$b)), normal = "x \\in \\mathbb{R}", "x > 0")
}

mc_lim_tex <- function(v) if (is.infinite(v)) (if (v > 0) "\\infty" else "-\\infty") else val_tex(v)

mc_lotus <- function(dist, P, g_txt, k = 1, shift = 0, prob = FALSE) {
  spec <- dist_spec(dist)
  g_lang <- str2lang(g_txt)
  g <- make_fun(g_txt, "x")
  kpref <- if (abs(k - 1) < 1e-12) "" else paste0(val_tex(k), " \\cdot ")
  out <- list(disc = spec$kind == "disc", k = k)
  if (!out$disc) {
    s <- cont_support(dist, P); lo <- s[1]; hi <- s[2]
    fexpr <- cont_density_expr(dist, P)$f
    if (dist == "uniform") fexpr <- if (P$b - P$a == 1) "1" else fexpr
    ftex <- if (dist == "uniform") val_tex(1 / (P$b - P$a)) else to_tex(str2lang(fexpr))
    dK <- function(x) spec$d(x, P)
    out$dens_tex <- sprintf("f_X(x) = %s \\quad \\text{for } %s%s", ftex, mc_var_range_tex(dist, P),
                            if (dist == "normal") "" else ", \\text{ and 0 otherwise}")
    lt <- mc_lim_tex(lo); ht <- mc_lim_tex(hi)
    integrand <- if (prob) str2lang(fexpr) else call("*", g_lang, str2lang(fexpr))
    if (nzchar(kpref)) integrand <- call("*", k, integrand)
    chk <- if (prob) function(x) k * dK(x) else function(x) k * g(x) * dK(x)
    S <- sym_simplify_x(integrand, lo, hi, chk)
    if (prob) {
      iv <- event_intervals(g_txt, lo, hi)
      ev <- var_tex(g_txt)
      simp <- if (is.null(S)) paste0(kpref, ftex) else S$tex
      piece <- function(body) paste(vapply(seq_len(nrow(iv)), function(i) sprintf("\\int_{%s}^{%s} %s \\, dx", mc_lim_tex(iv$from[i]),
                                                                              mc_lim_tex(iv$to[i]), body), ""), collapse = " + ")
      if (!nrow(iv)) { pieces <- "0"; raw <- "0" } else { pieces <- piece(simp); raw <- piece(ftex) }
      out$label <- sprintf("%sP(%s)", kpref, ev)
      out$general <- sprintf("P(%s) = E\\left[1_{\\{%s\\}}\\right] = \\int_{\\{x \\,:\\, %s\\}} f_X(x) \\, dx", ev, ev, to_tex(g_lang))
      lhs <- paste0(kpref, if (nzchar(kpref)) paste0("\\left(", raw, "\\right)") else raw)
      out$insert <- if (identical(lhs, pieces)) pieces else sprintf("%s = %s", lhs, pieces)
      out$main <- sprintf("%s = %s", out$label, pieces)
      out$value <- k * integ_intervals(dK, iv)
      out$exists <- TRUE
      body_r <- if (is.null(S)) paste(deparse(integrand), collapse = "") else paste(deparse(S$expr), collapse = "")
      out$code <- vapply(seq_len(max(1, nrow(iv))), function(i) if (!nrow(iv)) "0" else
        sprintf("integrate(function(x) %s, %s, %s)$value", body_r, rnum(iv$from[i]), rnum(iv$to[i])), "")
    } else {
      gtex <- to_tex(g_lang)
      gp <- if (top_pm(gtex)) sprintf("\\left(%s\\right)", gtex) else gtex
      simp <- if (is.null(S)) sprintf("%s%s \\cdot %s", kpref, gp, ftex) else S$tex
      out$label <- sprintf("%sE[g(X)]", kpref)
      out$general <- sprintf("E[g(X)] = \\int_{%s}^{%s} g(x) f_X(x) \\, dx", lt, ht)
      out$insert <- sprintf("%s\\int_{%s}^{%s} %s \\cdot %s \\, dx = \\int_{%s}^{%s} %s \\, dx", kpref, lt, ht, gp, ftex, lt, ht, simp)
      out$main <- sprintf("\\int_{%s}^{%s} %s \\, dx", lt, ht, simp)
      out$simplified <- !is.null(S)
      out$value <- k * exact_expect(dist, P, g)
      out$exists <- is.finite(integ_or_inf(function(x) abs(g(x)) * dK(x), lo, hi))
      body_r <- paste(deparse(if (is.null(S)) integrand else S$expr, width.cutoff = 500), collapse = "")
      out$code <- sprintf("integrate(function(x) %s, %s, %s)$value", body_r, rnum(lo), rnum(hi))
    }
    return(out)
  }
  # Diskret: en sum over de mulige værdier
  sup <- spec$support(P) - shift
  dK <- function(x) spec$d(x + shift, P)
  pmf_rhs <- if (shift == 0) sub("^P\\(X = k\\) = ", "", spec$pmf_par(P, val_tex)) else if (dist == "geometric")
    sprintf("%s^{k} \\cdot %s", pow_base(1 - P$p, val_tex), val_tex(P$p))
  else sprintf("\\binom{k + %s}{k} %s^{%s} %s^{k}", fmt(P$m - 1), pow_base(P$p, val_tex), fmt(P$m), pow_base(1 - P$p, val_tex))
  ks <- if (is.finite(sup[2])) sprintf("k = %s, %s, \\ldots, %s", fmt(sup[1]), fmt(sup[1] + 1), fmt(sup[2]))
        else sprintf("k = %s, %s, %s, \\ldots", fmt(sup[1]), fmt(sup[1] + 1), fmt(sup[1] + 2))
  out$dens_tex <- sprintf("P(X = k) = %s, \\quad %s", pmf_rhs, ks)
  top <- if (is.finite(sup[2])) fmt(sup[2]) else "\\infty"
  cap <- if (is.finite(sup[2])) sup[2] else sup[1] + 5000
  xs <- seq(sup[1], cap)
  p <- dK(xs)
  gk <- to_tex(do.call(substitute, list(g_lang, list(x = quote(k)))))
  pmf_r <- switch(dist, poisson = sprintf("dpois(k, %s)", rnum(P$lambda)), binomial = sprintf("dbinom(k, %s, %s)", P$n, rnum(P$p)),
                  bernoulli = sprintf("dbinom(k, 1, %s)", rnum(P$p)),
                  geometric = if (shift) sprintf("dgeom(k, %s)", rnum(P$p)) else sprintf("dgeom(k - 1, %s)", rnum(P$p)),
                  pascal = if (shift) sprintf("dnbinom(k, %s, %s)", P$m, rnum(P$p)) else sprintf("dnbinom(k - %s, %s, %s)", P$m, P$m, rnum(P$p)))
  g_r <- paste(deparse(do.call(substitute, list(g_lang, list(x = quote(k))))), collapse = "")
  kcode <- sprintf("k <- %s:%s", rnum(sup[1]), rnum(if (is.finite(sup[2])) sup[2] else sup[1] + 200))
  if (prob) {
    inside <- suppressWarnings(g(xs)); inside[is.na(inside)] <- FALSE
    ev <- var_tex(g_txt)
    out$label <- sprintf("%sP(%s)", kpref, ev)
    out$general <- sprintf("P(%s) = \\sum_{k \\,:\\, %s} P(X = k)", ev, to_tex(do.call(substitute, list(g_lang, list(x = quote(k))))))
    out$main <- sprintf("%s = %s\\sum_{k \\,:\\, %s} %s", out$label, kpref, to_tex(do.call(substitute, list(g_lang, list(x = quote(k))))), pmf_rhs)
    out$insert <- out$main
    out$value <- k * sum(p[inside])
    out$exists <- TRUE
    out$code <- c(kcode, sprintf("sum(%s[%s])", pmf_r, g_r))
  } else {
    gp <- if (top_pm(gk)) sprintf("\\left(%s\\right)", gk) else gk
    out$label <- sprintf("%sE[g(X)]", kpref)
    out$general <- sprintf("E[g(X)] = \\sum_{k=%s}^{%s} g(k) P(X = k)", fmt(sup[1]), top)
    out$main <- sprintf("%s\\sum_{k=%s}^{%s} %s \\cdot %s", kpref, fmt(sup[1]), top, gp, pmf_rhs)
    out$insert <- out$main
    terms <- suppressWarnings(abs(g(xs)) * p)
    terms[p == 0] <- 0
    tot <- sum(terms)
    out$exists <- is.finite(tot) && (is.finite(sup[2]) || sum(tail(terms, 100)) < 1e-10 * max(1, tot))
    out$value <- if (out$exists) k * exact_expect(dist, P, function(x) g(x - shift)) else Inf
    out$code <- c(kcode, sprintf("sum(%s * %s)", g_r, pmf_r))
  }
  out
}

# Trinnet med E[g(X)] som integral eller sum, til tilstanden E[g(X)]
mc_lotus_step <- function(dist, P, g_expr) {
  L <- mc_lotus(dist, P, g_expr)
  step(if (L$disc) sprintf("The value being estimated: \\(X\\) is discrete, so \\(E[g(X)]\\) is a sum %s:", book_ref("lotus"))
       else sprintf("The value being estimated, by LOTUS %s:", book_ref("kont_forv")),
       sprintf("%s = %s", sub(" \\\\, dx$", "", sub("^E\\[g\\(X\\)\\] = ", "E[g(X)] = ", L$general)) |> paste0(if (L$disc) "" else " \\, dx"),
               if (L$disc) L$main else sub("^.*? = ", "", L$insert)))
}

# R-kode → hvilket integral (Sommer 2025, Opg 3) -------------------------------------------------------------
solve_mc_from_code <- function(code) {
  p <- mck_parse(code)
  rv <- p$rv
  A <- mck_affine(p$outputs[[p$main]]$expr)
  h <- A$h; vsym <- p$sym; shift <- rv$shift
  lifted <- FALSE
  if (shift > 0) {
    hl <- mck_lift_shift(h, p$sym, shift)
    if (!is.null(hl)) { h <- hl; vsym <- ".B"; shift <- 0; lifted <- TRUE }
  }
  hx <- mck_unparen(do.call(substitute, list(h, setNames(list(quote(x)), vsym))))
  if (length(setdiff(all.vars(hx), "x"))) mck_stop("mean(...) uses an unknown name: %s.", paste(setdiff(all.vars(hx), "x"), collapse = ", "))
  g_txt <- paste(deparse(hx, width.cutoff = 500), collapse = "")
  make_fun(g_txt, "x")
  prob <- is.call(hx) && as.character(hx[[1]]) %in% c("<", ">", "<=", ">=", "==", "!=", "&", "|", "!")
  L <- mc_lotus(rv$dist, rv$P, g_txt, k = A$k, shift = shift, prob = prob)
  if (abs(A$d) > 1e-12) {
    L$main <- paste(L$main, if (A$d > 0) "+" else "-", val_tex(abs(A$d)))
    L$value <- L$value + A$d
  }
  Nf <- format(rv$n, big.mark = ".", decimal.mark = ",", scientific = FALSE)
  name <- dist_name_tex(rv$dist, rv$P, val_tex)
  out_txt <- p$outputs[[p$main]]$text

  # 1. Læs koden
  why_r <- switch(rv$fun,
    rexp = "rexp's rate is [IPSR]'s \\(\\lambda\\).",
    runif = "runif(N, a, b) is Uniform(a, b), and runif(N) is Uniform(0, 1).",
    rnorm = sprintf("rnorm takes the standard deviation, not the variance: sd \\(= %s\\) means \\(\\sigma^2 = %s\\).", val_tex(rv$sd), val_tex(rv$P$sigma2)),
    rgamma = if (isTRUE(rv$scale)) sprintf("rgamma with scale: \\(\\lambda = 1/\\text{scale} = %s\\).", val_tex(rv$P$lambda)) else "rgamma's rate is [IPSR]'s \\(\\lambda\\).",
    rbinom = "rbinom(N, size, prob) is Binomial(size, prob).",
    rpois = "rpois(N, lambda) is Poisson(\\(\\lambda\\)).",
    rgeom = if (lifted) "rgeom counts the failures before the first success, so rgeom(N, p) + 1 counts the trials: that is [IPSR]'s Geometric(p)."
            else sprintf("rgeom counts the failures before the first success, so \\(X\\) starts at 0. It is not [IPSR]'s Geometric(p), which counts trials: \\(X + 1 \\sim %s\\).", name),
    rnbinom = if (lifted) sprintf("rnbinom counts the failures, so rnbinom(N, m, p) + %s counts the trials: that is [IPSR]'s Pascal(m, p).", fmt(rv$P$m))
              else sprintf("rnbinom counts the failures before the \\(m\\)-th success, so \\(X\\) starts at 0. It is not [IPSR]'s Pascal(m, p): \\(X + %s \\sim %s\\).", fmt(rv$P$m), name))
  xname <- if (rv$shift > 0 && !lifted) sprintf("X + %s \\sim %s", fmt(rv$shift), name) else sprintf("X \\sim %s", name)
  gdesc <- if (prob) sprintf("\\texttt{mean} \\text{ of } 1_{\\{%s\\}}", var_tex(g_txt)) else sprintf("g(x) = %s", to_tex(hx))
  kdesc <- if (abs(A$k - 1) > 1e-12) sprintf(" The factor \\(%s\\) outside mean() is multiplied onto the integral.", val_tex(A$k)) else ""
  steps <- list(step(
    paste0(sprintf("Read the code: it simulates \\(N = %s\\) independent values of \\(X\\) and takes the mean of %s. ", Nf,
                   if (prob) sprintf("the indicator of \\(%s\\) (TRUE = 1, FALSE = 0)", var_tex(g_txt)) else "\\(Y = g(X)\\)"),
           why_r, kdesc, if (!is.null(p$seed)) " set.seed() only fixes the random numbers."),
    sprintf("%s, \\quad %s, \\quad N = %s", xname, gdesc, Nf)))
  # 2. Tætheden
  steps <- c(steps, list(step(if (L$disc) sprintf("The PMF of \\(X\\) with its range %s:", book_ref("pmf")) else
                                sprintf("The PDF of \\(X\\) with its range \\(R_X\\) %s:", book_ref("pdf")), L$dens_tex)))
  # 3. LOTUS
  steps <- c(steps, list(step(
    if (prob) paste("A mean of TRUE/FALSE values estimates a probability. \\(E[1_A] = P(A)\\), and the probability is", if (L$disc) "a sum of the PMF over the event (\\(X\\) is discrete, so it is a sum, not an integral):" else "the integral of the PDF over the event:")
    else if (L$disc) sprintf("\\(X\\) is discrete, so \\(E[g(X)]\\) is a sum, not an integral %s:", book_ref("lotus"))
    else sprintf("LOTUS %s with the limits from \\(R_X\\):", book_ref("kont_forv")),
    L$general)))
  # 4. Indsæt
  steps <- c(steps, list(step(
    if (L$disc) "Insert:" else if (isTRUE(L$simplified) || prob) paste0("Insert, and simplify", if (nzchar(kdesc)) " (the factor outside mean() is multiplied in)" else "", ":")
    else "Insert (the product could not be simplified, so it is left as it is):", L$insert)))
  if (!L$exists) {
    steps <- c(steps, list(step(
      sprintf("But \\(E[|g(X)|] = \\infty\\): the %s of \\(|g(x)|\\) times the %s diverges, so \\(E[g(X)]\\) does not exist. The law of large numbers requires a finite mean, so it cannot be used here: mean(Y) does not settle down as \\(N\\) grows, and the code does not approximate a number.",
              if (L$disc) "sum" else "integral", if (L$disc) "PMF" else "PDF"))))
    answers <- list(answer("\\text{The code approximates}", L$main, rel = ":"), answer("E[g(X)]", "\\text{does not exist}", rel = ":"))
    res <- new_result(answers, steps, code = L$code)
    res$main <- 1
    return(res)
  }
  xi <- function(t) gsub("(?<![A-Za-z\\\\])X(?![A-Za-z_])", "X_i", up_xy(t), perl = TRUE)
  ybar <- if (prob) sprintf("Y_i = 1_{\\{%s\\}}", xi(to_tex(hx))) else sprintf("Y_i = g(X_i) = %s", xi(to_tex(hx)))
  target <- if (prob) L$label else "E[g(X)]"
  steps <- c(steps, list(
    step(sprintf("The law of large numbers %s: if \\(Y_1, \\ldots, Y_N\\) are independent with the same distribution and finite mean \\(E[Y]\\), then \\(\\bar{Y}_N = \\frac{1}{N}\\sum_{i=1}^N Y_i\\) converges in probability to \\(E[Y]\\):", book_ref("lln")),
         "P\\left(\\left|\\bar{Y}_N - E[Y]\\right| \\ge \\varepsilon\\right) \\to 0 \\text{ as } N \\to \\infty, \\text{ for every } \\varepsilon > 0"),
    step(sprintf("Why the method works: the \\(X_i\\) are independent and identically distributed, so the \\(Y_i\\) are too %s, and \\(E[Y] = %s\\) is finite. So for \\(N = %s\\), mean(Y) is close to \\(E[Y]\\) with high probability%s:",
                 sheet_ref("saetning_a2"), if (prob) sprintf("P(%s)", var_tex(g_txt)) else "E[g(X)]", Nf,
                 if (nzchar(kdesc)) sprintf(", and %s is close to the integral", out_txt) else ""),
         sprintf("%s, \\qquad %s\\bar{Y}_N \\approx %s", ybar, if (abs(A$k - 1) > 1e-12) paste0(val_tex(A$k), " \\cdot ") else "", L$main))))
  others <- p$outputs[-p$main]
  if (length(others)) {
    desc <- vapply(others, function(o) {
      t <- o$text
      what <- if (grepl("^sd\\(.*\\)\\s*/\\s*sqrt\\(", t)) "estimates the standard error of mean(Y), i.e. how much the estimate varies"
        else if (grepl("^var\\(", t)) "estimates the variance \\(\\operatorname{Var}(Y)\\)"
        else if (grepl("^sd\\(", t)) "estimates the standard deviation of \\(Y\\)"
        else if (grepl("^mean\\(", t)) "is another mean: it estimates the expected value of its argument"
        else if (grepl("^length\\(", t)) "is the number of simulations \\(N\\)"
        else "is not explained by this page"
      sprintf("\"%s\" %s.", t, what)
    }, "")
    steps <- c(steps, list(step(paste("The other lines:", paste(desc, collapse = " ")))))
  }
  steps <- c(steps, list(step(NULL, paper = list(
    intro = "Which integral the code approximates, and why (the law of large numbers).",
    lines = list(
      list(text = "The distribution of X:", tex = L$dens_tex),
      list(text = if (L$disc) "X is discrete, so the expected value is a sum:" else "LOTUS:", tex = L$general),
      list(text = "Insert:", tex = L$insert),
      list(text = "The law of large numbers (i.i.d. with finite mean):", tex = "P\\left(\\left|\\bar{Y}_N - E[Y]\\right| \\ge \\varepsilon\\right) \\to 0 \\text{ for } N \\to \\infty"),
      list(text = sprintf("The \\(Y_i\\) are i.i.d. with finite mean, so for large \\(N\\), %s is close to:", out_txt), tex = L$main))))))
  steps <- c(steps, list(step(NULL, sub = list(summary = "Numerical check of the integral (not needed for the answer)",
    steps = list(step("integrate() (or the sum) in R gives:", sprintf("%s \\approx %s", L$main, fmt(L$value))))))))
  answers <- list(answer("\\text{The code approximates}", L$main, rel = ":"), answer("\\text{Value}", L$value, exact = FALSE))
  res <- new_result(answers, steps, code = c("# The integral (sum) numerically, as a check", L$code))
  res$main <- 1
  res
}
