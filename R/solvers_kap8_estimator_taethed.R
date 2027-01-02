# Kapitel 8.2: estimatorer, når observationerne har en egen tæthed f(x; θ) -------------------------
#
# solve_estimator_density(): X₁, …, Xₙ uafhængige med tætheden f(x; θ) på (lo, hi), hvor grænserne må
# afhænge af θ (fx 0 < x < θ). Først findes E[X₁] og Var(X₁) = E[X₁²] − (E[X₁])² som formler i θ:
#   1. symbolsk, når x·f og x²·f er summer af potenser af x (motor_symbolsk/ms_integrate),
#   2. ellers som en potens a·θᵏ, der passer med numerisk integration i flere værdier af θ,
#   3. ellers kun som tal for den værdi af θ, opgaven nævner (theta0).
# Derefter regnes bias og MSE af estimatoren som for standardfordelingerne (solve_estimator_sym).

# ∫ g(x) dx fra lo til hi med theta som symbol. g, lo og hi er R-udtryk. Giver list(expr, tex, g_tex,
# F_tex) eller NULL, hvis reglerne i ms_integrate ikke rækker
sym_def_integral <- function(g, lo, hi) {
  sg <- function(z) NA
  ms <- tryCatch(with_var("x", ms_of(g, sg)), error = function(e) NULL)
  if (is.null(ms)) return(NULL)
  I <- tryCatch(ms_integrate(ms, "x"), error = function(e) NULL)
  if (is.null(I)) return(NULL)
  Fe <- with_var("x", ms_expr(I$F))
  at <- function(b) do.call(substitute, list(Fe, list(x = b)))
  r <- tryCatch(with_var("theta", ms_of(call("-", call("(", at(hi)), call("(", at(lo))), sg)), error = function(e) NULL)
  if (is.null(r)) return(NULL)
  ex <- with_var("theta", ms_expr(r))
  list(expr = ex, tex = est_tex(ex, "theta"),
       g_tex = tex_pretty_pow(with_var("x", ms_tex(ms))), F_tex = tex_pretty_pow(with_var("x", ms_tex(I$F))))
}

# a·θᵏ, der passer med fun i tre værdier af θ (k et helt eller halvt tal, a en pæn brøk), ellers NULL
fit_theta_power <- function(fun, ths) {
  v <- vapply(ths, fun, 0)
  if (any(!is.finite(v)) || any(v <= 0)) return(NULL)
  k <- log(v[2] / v[1]) / log(ths[2] / ths[1])
  if (abs(k * 2 - round(k * 2)) > 1e-6) return(NULL)
  k <- round(k * 2) / 2
  a <- snap(v[1] / ths[1]^k, 1e-8)
  if (abs(a * ths[3]^k - v[3]) > 1e-7 * max(1, abs(v[3]))) return(NULL)
  ae <- num_expr(a)
  expr <- if (k == 0) ae else {
    pw <- if (k == 1) quote(theta) else call("^", quote(theta), k)
    if (identical(ae, 1)) pw else call("*", ae, pw)
  }
  list(expr = expr, tex = est_tex(expr, "theta"))
}

# dist_tex: navnet på en standardfordeling, der regnes som egen tæthed (fx \text{Uniform}(0, \sqrt{\theta})), til første trin
solve_estimator_density <- function(f_expr, lo_txt, hi_txt, n_txt, est1, est2 = "", theta0 = NA, dist_tex = NULL) {
  est1 <- estim_read(est1, trimws(n_txt)); est2 <- estim_read(est2, trimws(n_txt))
  fl <- tryCatch(parse_safe(f_expr, c("x", "theta")), error = function(e) stop(sprintf("f(x; θ): %s", conditionMessage(e)), call. = FALSE))
  if (!"theta" %in% all.vars(fl)) stop("The PDF must contain the parameter theta.", call. = FALSE)
  bound <- function(txt, what) tryCatch(parse_safe(txt, "theta"), error = function(e) stop(sprintf("%s: %s", what, conditionMessage(e)), call. = FALSE))
  lo_e <- bound(lo_txt, "Lower limit"); hi_e <- bound(hi_txt, "Upper limit")
  at_th <- function(e, th) as.numeric(eval(e, list2env(list(theta = th), parent = baseenv())))
  num_int <- function(g, th) {
    f1 <- function(x) vapply(x, function(xi) as.numeric(eval(g, list2env(list(x = xi, theta = th), parent = baseenv()))), 0)
    tryCatch(integ(f1, at_th(lo_e, th), at_th(hi_e, th)), error = function(e) NA_real_)
  }
  # Værdier af θ til kontrol: omkring den nævnte værdi, ellers et sæt hvor f er en tæthed
  valid <- function(ths) all(vapply(ths, function(th) {
    tot <- tryCatch(num_int(fl, th), error = function(e) NA, warning = function(w) NA)
    is.finite(tot) && abs(tot - 1) < 1e-6
  }, logical(1)))
  sets <- c(if (!is.na(theta0)) list(theta0 * c(0.8, 1, 1.2)), list(c(0.3, 0.5, 0.7), c(1, 2, 3)))
  ths <- NULL
  for (s in sets) if (valid(s)) { ths <- s; break }
  if (is.null(ths)) {
    tot <- num_int(fl, if (is.na(theta0)) 2 else theta0)
    stop(sprintf("The PDF integrates to %s, not 1, for θ = %s. Check the expression and the limits.", fmt_txt(tot), fmt_txt(if (is.na(theta0)) 2 else theta0)), call. = FALSE)
  }
  lo_tex <- to_tex(lo_e); hi_tex <- to_tex(hi_e)
  ftex <- to_tex(fl)
  wrap_f <- if (top_pm(ftex)) sprintf("\\left(%s\\right)", ftex) else ftex

  intro <- if (!is.null(dist_tex)) list(step(sprintf("Each \\(X_i \\sim %s\\), so the PDF is \\(f(x) = %s\\) for \\(%s < x < %s\\).",
                                                     dist_tex, ftex, lo_tex, hi_tex)))
  # E[h(X₁)] = ∫ h(x) f(x) dx som formel i θ (LOTUS). lab er venstresiden, xk h(x) i TeX
  moment_h <- function(h, lab, xk) {
    g <- call("*", h, call("(", fl))
    if (top_pm(xk)) xk <- sprintf("\\left(%s\\right)", xk)
    S <- sym_def_integral(g, lo_e, hi_e)
    if (!is.null(S)) {
      ok <- tryCatch(abs(at_th(S$expr, ths[2]) - num_int(g, ths[2])) < 1e-7, error = function(e) FALSE)
      if (isTRUE(ok)) {
        return(list(expr = S$expr, tex = S$tex, how = "sym",
                    chain = sprintf("%s = \\int_{%s}^{%s} %s \\cdot %s\\,dx = \\int_{%s}^{%s} %s\\,dx = \\left[%s\\right]_{%s}^{%s} = %s",
                                    lab, lo_tex, hi_tex, xk, wrap_f, lo_tex, hi_tex, S$g_tex, S$F_tex, lo_tex, hi_tex, S$tex)))
      }
    }
    P <- fit_theta_power(function(t) num_int(g, t), ths)
    if (!is.null(P)) {
      return(list(expr = P$expr, tex = P$tex, how = "fit",
                  chain = sprintf("%s = \\int_{%s}^{%s} %s \\cdot %s\\,dx = %s", lab, lo_tex, hi_tex, xk, wrap_f, P$tex)))
    }
    list(expr = NULL, tex = NULL, how = "num", chain = sprintf("%s = \\int_{%s}^{%s} %s \\cdot %s\\,dx", lab, lo_tex, hi_tex, xk, wrap_f))
  }
  # Momenterne E[X₁ᵏ]
  moment <- function(k) moment_h(if (k == 1) quote(x) else call("^", quote(x), k), if (k == 1) "E[X_1]" else sprintf("E[X_1^{%d}]", k),
                                 if (k == 1) "x" else sprintf("x^{%d}", k))
  how_txt <- function(m) switch(m$how,
    sym = "Integrate term by term with \\(\\int x^a\\,dx = \\frac{x^{a+1}}{a+1}\\), and insert the limits:",
    fit = "Use \\(\\int_0^b x^a\\,dx = \\frac{b^{a+1}}{a+1}\\) for \\(a > -1\\), and simplify. The result is checked by numerical integration at several values of \\(\\theta\\):",
    num = "The integral cannot be reduced to a formula in \\(\\theta\\) with the rules here. It is computed with numbers below:")
  ests <- Filter(function(t) nzchar(trimws(t)), list(est1, est2))
  if (any(vapply(ests, est_uses_mean, logical(1)))) {
    return(estimator_mean_result(ests, n_txt, intro, moment_h, how_txt, fl, lo_e, hi_e, ths))
  }
  m1 <- moment(1); m2 <- moment(2)
  if (is.null(m1$expr) && is.na(theta0)) {
    stop("E[X₁] cannot be written as a formula in θ with the rules here. Write the value of θ the problem mentions, and it is computed with numbers.", call. = FALSE)
  }
  pre <- c(intro, list(
    step(sprintf("The expected value of one observation %s. %s", book_ref("kont_forv"), how_txt(m1)), m1$chain),
    step(sprintf("The second moment (LOTUS with \\(g(x) = x^2\\)). %s", how_txt(m2)), m2$chain)))
  # Variansen som formel: E[X²] − (E[X])², ellers en potens, ellers kun tal
  V <- NULL
  if (!is.null(m1$expr) && !is.null(m2$expr)) {
    d <- call("-", m2$expr, call("^", call("(", m1$expr), 2))
    vm <- tryCatch(with_var("theta", ms_of(d, function(z) NA)), error = function(e) NULL)
    V <- if (is.null(vm)) list(expr = d, tex = est_tex(d, "theta")) else list(expr = with_var("theta", ms_expr(vm)), tex = with_var("theta", ms_tex(vm)))
    pre <- c(pre, list(step(sprintf("The variance of one observation %s:", book_ref("kont_forv")),
      sprintf("\\operatorname{Var}(X_1) = E[X_1^2] - (E[X_1])^2 = %s - \\left(%s\\right)^2 = %s", m2$tex, m1$tex, V$tex))))
  } else {
    pre <- c(pre, list(step(sprintf("The variance of one observation %s. It cannot be written as a short formula in \\(\\theta\\) here, so it is written as \\(\\operatorname{Var}(X_1)\\) in what follows:", book_ref("kont_forv")),
                            "\\operatorname{Var}(X_1) = E[X_1^2] - (E[X_1])^2")))
  }
  var_num <- function(th) num_int(call("*", quote(x^2), call("(", fl)), th) - num_int(call("*", quote(x), call("(", fl)), th)^2

  answers <- list(); steps <- list(); check <- list()
  if (!is.null(m1$expr)) {
    dist <- list(label = "identically distributed with the PDF \\(f\\)", M = m1$expr, V = if (is.null(V)) quote(VarX1) else V$expr, par = "theta")
    r <- solve_estimator_sym(dist, n_txt, est1, est2, pre_steps = pre)
    # Pladsholderen for en varians uden formel skrives som Var(X₁)
    fix <- function(t) if (is.character(t)) gsub("VarX1", "\\operatorname{Var}(X_1)", t, fixed = TRUE) else t
    steps <- lapply(r$steps, function(s) {
      list(text = if (is.null(s$text)) NULL else gsub("VarX1", "\\text{Var}(X_1)", s$text, fixed = TRUE), tex = fix(s$tex))
    })
    answers <- c(list(answer("E[X_1]", m1$tex)), if (!is.null(V)) list(answer("\\operatorname{Var}(X_1)", V$tex)),
                 lapply(r$answers, function(a) { a$value <- fix(a$value); a }))
    check$mse <- r$check$mse
  } else {
    steps <- pre
  }
  # Tal for den nævnte værdi af θ: samme regning med E[X₁] og Var(X₁) som tal
  if (!is.na(theta0)) {
    e1 <- num_int(call("*", quote(x), call("(", fl)), theta0)
    e2 <- num_int(call("*", quote(x^2), call("(", fl)), theta0)
    v0 <- e2 - e1^2
    check$var_at <- v0
    th_tex <- val_tex(theta0)
    r0 <- solve_estimator_sym(list(label = "identically distributed", M = num_expr(snap(e1, 1e-8)), V = num_expr(snap(v0, 1e-8)), par = "theta"),
                              n_txt, est1, est2, target = rnum(theta0))
    steps <- c(steps, list(step(sprintf("Insert \\(\\theta = %s\\). The integrals are computed in R (see the R code):", th_tex),
      sprintf("E[X_1] = %s, \\qquad E[X_1^2] = %s, \\qquad \\operatorname{Var}(X_1) = %s - %s^2 = %s", val_tex(snap(e1, 1e-8)), val_tex(snap(e2, 1e-8)),
              val_tex(snap(e2, 1e-8)), sprintf("\\left(%s\\right)", val_tex(snap(e1, 1e-8))), val_tex(snap(v0, 1e-8))))))
    at0 <- character()
    for (a in r0$answers) {
      if (!grepl("MSE|^B\\(", a$label)) next
      lab <- sub("\\)$", sprintf(") \\\\text{ for } \\\\theta = %s", gsub("\\\\", "\\\\\\\\", th_tex)), a$label)
      answers <- c(answers, list(answer(lab, a$value)))
      at0 <- c(at0, sprintf("%s = %s", a$label, a$value))
    }
    steps <- c(steps, list(step(sprintf("Bias and MSE for \\(\\theta = %s\\): the same calculation as above with the numbers inserted.", th_tex),
                                paste(at0, collapse = ", \\qquad "))))
  }
  th_code <- if (is.na(theta0)) ths[2] else theta0
  rc <- function(line, comment) code_line(line, comment, 66)
  code <- c(rc(sprintf("theta <- %s", rnum(th_code)), if (is.na(theta0)) "example value to check the formulas" else "the value from the problem"),
            sprintf("f <- function(x) %s", deparse1(fl)),
            rc(sprintf("EX <- integrate(function(x) x * f(x), %s, %s)$value", deparse1(lo_e), deparse1(hi_e)), "E[X1]"),
            rc(sprintf("VX <- integrate(function(x) x^2 * f(x), %s, %s)$value - EX^2", deparse1(lo_e), deparse1(hi_e)), "Var(X1) = E[X1^2] - E[X1]^2"),
            "c(EX, VX)",
            if (!is.null(m1$expr)) c(
              if (grepl("^[A-Za-z]", trimws(n_txt))) code_line("n <- 10", "example value") else sprintf("n <- %s", trimws(n_txt)),
              unlist(lapply(r$check$parts, `[[`, "lines")), estim_code_show(r$check$parts, if (length(ests) > 1) 1:2 else "")))
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res$check <- check
  res
}

# T = c0 + c1·mean(g(X)) med LOTUS direkte: E[T] = c1·E[g(X₁)] + c0 og Var(T) = c1²·Var(g(X₁))/n, fordi Xᵢ er
# uafhængige og ens fordelte. Fremme står kun E[g(X₁)], E[T], bias og den unbiased estimator; varians og MSE er
# sammenklappet. moment_h, how_txt, fl, grænserne og ths kommer fra solve_estimator_density
estimator_mean_result <- function(ests, n_txt, intro, moment_h, how_txt, fl, lo_e, hi_e, ths) {
  n_sym <- grepl("^[A-Za-z]", trimws(n_txt))
  nv <- if (n_sym) quote(n) else parse_int(n_txt, "n", 1)
  two <- length(ests) > 1
  simp <- function(d) {
    m <- tryCatch(with_var("theta", ms_expr(ms_of(d, function(z) NA))), error = function(e) d)
    list(expr = m, tex = est_tex(m, "theta"))
  }
  ev <- function(e, th, nn) as.numeric(eval(e, list2env(list(theta = th, n = nn), parent = baseenv())))
  dedup <- function(x) x[c(TRUE, x[-1] != x[-length(x)])]
  steps <- intro; answers <- list(); mse_fun <- NULL; code <- character(); seen <- character()
  for (j in seq_along(ests)) {
    P <- est_mean_parse(ests[[j]], n_sym, nv)
    lab <- if (two) sprintf("\\hat\\theta_%d", j) else "\\hat\\theta"
    n_tex <- P$n_tex
    mg <- moment_h(P$h, sprintf("E[%s]", P$gX1), P$gx)
    if (is.null(mg$expr)) stop("E[g(X₁)] cannot be written as a formula in θ with the rules here.", call. = FALSE)
    if (!deparse1(P$h) %in% seen) {
      steps <- c(steps, list(step(sprintf("LOTUS %s with \\(g(x) = %s\\): \\(E[g(X_1)] = \\int g(x) f(x)\\,dx\\). %s",
                                          book_ref("kont_forv"), P$gx, how_txt(mg)), mg$chain)))
      seen <- c(seen, deparse1(P$h))
    }
    # E[T] med linearitet, alle led skrevet ud
    c1e <- if (is.numeric(P$c1)) num_expr(P$c1) else P$c1
    c0e <- if (is.numeric(P$c0)) num_expr(P$c0) else P$c0
    E <- simp(call("+", call("*", c1e, call("(", mg$expr)), c0e))
    one <- is.numeric(P$c1) && abs(P$c1 - 1) < 1e-12
    c1_tex <- if (is.numeric(P$c1)) val_tex(P$c1) else sprintf("\\left(%s\\right)", est_tex(P$c1, "theta"))
    wrap <- function(t) paste0(if (one) "" else paste0(c1_tex, " \\cdot "), t, P$c0_tex)
    links <- c(sprintf("E\\left[%s\\right]", P$mean_tex), sprintf("\\frac{1}{%s}\\sum_{i=1}^{%s} E[%s]", n_tex, n_tex, P$gXi),
               sprintf("\\frac{1}{%s} \\cdot %s E[%s]", n_tex, n_tex, P$gX1), sprintf("E[%s]", P$gX1),
               if (one && !nzchar(P$c0_tex)) mg$tex else paren(mg$tex))
    steps <- c(steps, list(step(
      sprintf("\\(%s = %s\\). The \\(X_i\\) are identically distributed, so \\(E[%s] = E[%s]\\) for all \\(i\\). The expected value is linear %s:",
              lab, P$T_tex, P$gXi, P$gX1, book_ref("linearitet")),
      paste(dedup(c(sprintf("E[%s]", lab), vapply(links, wrap, ""), E$tex)), collapse = " = "))))
    # Bias og den unbiased estimator
    B <- simp(call("-", E$expr, quote(theta)))
    zero <- all(vapply(list(c(ths[1], 3), c(ths[3], 11)), function(p) abs(ev(B$expr, p[1], p[2])) < 1e-10, logical(1)))
    Bt <- if (zero) "0" else B$tex
    steps <- c(steps, list(step(sprintf("Bias %s for the parameter \\(\\theta\\): %s", book_ref("estimator"),
                                        if (zero) sprintf("it is 0 for all values of \\(\\theta\\), so \\(%s\\) is unbiased.", lab)
                                        else sprintf("it is not 0, so \\(%s\\) is biased.", lab)),
                                paste(dedup(c(sprintf("B(%s) = E[%s] - \\theta", lab, lab), sprintf("%s - \\theta", E$tex), Bt)), collapse = " = "))))
    fx <- if (!zero) unbiased_fix(E$expr, quote(theta), lab, E$tex, "\\theta", "theta")
    if (!is.null(fx)) steps <- c(steps, list(fx$step))
    answers <- c(answers, list(answer(sprintf("E[%s]", lab), E$tex), answer(sprintf("B(%s)", lab), Bt),
                               answer(lab, if (zero) "\\text{unbiased}" else "\\text{biased}", rel = "\\text{ is }")))
    if (!is.null(fx)) {
      shown <- if (!is.null(fx$k) && is.numeric(P$c1) && !nzchar(P$c0_tex)) coef_tex(fx$k * P$c1, P$mean_tex) else fx$kt(paren(P$T_tex))
      answers <- c(answers, list(answer(unbiased_label(lab, two), sprintf("%s = %s", fx$kt(lab), shown), rel = ":")))
    }
    # Varians og MSE (sammenklappet): Var(g(X₁)) = E[g(X₁)²] − (E[g(X₁)])²
    h2r <- call("^", call("(", P$h), 2)
    h2 <- tryCatch(with_var("x", ms_expr(ms_of(h2r, function(z) NA))), error = function(e) h2r)
    g2x <- est_g_tex(h2); g2X1 <- est_x_to(g2x, "X_1")
    m2 <- moment_h(h2, sprintf("E[%s]", g2X1), g2x)
    sub <- list(step(sprintf("LOTUS with \\(g(x)^2 = %s\\). %s", g2x, how_txt(m2)), m2$chain))
    if (!is.null(m2$expr)) {
      Vg <- simp(call("-", m2$expr, call("^", call("(", mg$expr), 2)))
      VarT <- simp(call("/", call("*", call("^", call("(", c1e), 2), call("(", Vg$expr)), nv))
      c1sq <- if (one) "" else if (is.numeric(P$c1) && P$c1 > 0 && P$c1 == round(P$c1)) sprintf("%s^2 \\cdot ", c1_tex) else sprintf("\\left(%s\\right)^2 \\cdot ", c1_tex)
      MSE <- if (zero) VarT else simp(call("+", VarT$expr, call("^", call("(", B$expr), 2)))
      sub <- c(sub, list(
        step(sprintf("The variance of one term %s:", book_ref("kont_forv")),
             sprintf("\\operatorname{Var}(%s) = E[%s] - (E[%s])^2 = %s - \\left(%s\\right)^2 = %s", P$gX1, g2X1, P$gX1, m2$tex, mg$tex, Vg$tex)),
        step(sprintf("The \\(X_i\\) are independent, so the variance of the sum is the sum of the variances %s:", book_ref("summer")),
             sprintf("\\operatorname{Var}(%s) = %s\\frac{1}{%s^2} \\sum_{i=1}^{%s} \\operatorname{Var}(%s) = %s\\frac{\\operatorname{Var}(%s)}{%s} = %s",
                     lab, c1sq, n_tex, n_tex, P$gXi, c1sq, P$gX1, n_tex, VarT$tex)),
        step("The MSE is the variance plus the bias squared:",
             sprintf("\\operatorname{MSE}(%s) = \\operatorname{Var}(%s) + B(%s)^2 = %s%s = %s", lab, lab, lab, VarT$tex,
                     if (zero) " + 0" else sprintf(" + \\left(%s\\right)^2", B$tex), MSE$tex))))
      answers <- c(answers, list(answer(sprintf("\\operatorname{Var}(%s)", lab), VarT$tex), answer(sprintf("\\operatorname{MSE}(%s)", lab), MSE$tex)))
      if (!is.null(fx)) {
        ke <- if (is.null(fx$k)) call("/", quote(theta), call("(", E$expr)) else num_expr(fx$k)
        MU <- simp(call("*", call("^", call("(", ke), 2), call("(", VarT$expr)))
        sub <- c(sub, list(step(sprintf("\\(%s\\) is unbiased, so its MSE is its variance, and \\(\\operatorname{Var}(aT) = a^2 \\operatorname{Var}(T)\\):", fx$kt(lab)),
                                sprintf("\\operatorname{MSE}(%s) = %s^2 \\cdot \\operatorname{Var}(%s) = %s", fx$kt(lab),
                                        if (!is.null(fx$k) && fx$k > 0 && fx$k == round(fx$k)) fx$k_tex else sprintf("\\left(%s\\right)", fx$k_tex), lab, MU$tex))))
        answers <- c(answers, list(answer(sprintf("\\operatorname{MSE}(%s)", fx$kt(lab)), MU$tex)))
      }
      if (j == 1) mse_fun <- local({ e <- MSE$expr; function(...) eval(e, list2env(list(...), parent = baseenv())) })
    } else {
      sub <- c(sub, list(step("This integral cannot be written as a formula in \\(\\theta\\) here, so the variance and the MSE are not given.")))
    }
    steps <- c(steps, list(step(NULL, sub = list(summary = sprintf("Variance and MSE of \\(%s\\)", lab), steps = sub))))
    sfx <- if (two) j else ""
    code <- c(code, sprintf("EG%s <- integrate(function(x) %s * f(x), %s, %s)$value   # E[g(X1)]", sfx, deparse1(P$h), deparse1(lo_e), deparse1(hi_e)),
              sprintf("VG%s <- integrate(function(x) (%s)^2 * f(x), %s, %s)$value - EG%s^2   # Var(g(X1))", sfx, deparse1(P$h), deparse1(lo_e), deparse1(hi_e), sfx),
              code_linear(P$c1, P$c0, "theta", sfx, paste0("EG", sfx), paste0("VG", sfx)), sprintf("c(B%s, V%s, MSE%s)", sfx, sfx, sfx))
  }
  code <- c(if (n_sym) "n <- 10   # example value" else sprintf("n <- %s", rnum(nv)), sprintf("theta <- %s   # example value to check the formulas", rnum(ths[2])), sprintf("f <- function(x) %s", deparse1(fl)), code)
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res$check <- list(mse = mse_fun)
  res
}
