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
  list(expr = with_var("theta", ms_expr(r)), tex = with_var("theta", ms_tex(r)),
       g_tex = with_var("x", ms_tex(ms)), F_tex = with_var("x", ms_tex(I$F)))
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

solve_estimator_density <- function(f_expr, lo_txt, hi_txt, n_txt, est1, est2 = "", theta0 = NA) {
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

  # Momenterne E[X₁ᵏ] som formel i θ
  moment <- function(k) {
    g <- call("*", if (k == 1) quote(x) else call("^", quote(x), k), call("(", fl))
    lab <- if (k == 1) "E[X_1]" else sprintf("E[X_1^{%d}]", k)
    xk <- if (k == 1) "x" else sprintf("x^{%d}", k)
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
  m1 <- moment(1); m2 <- moment(2)
  if (is.null(m1$expr) && is.na(theta0)) {
    stop("E[X₁] cannot be written as a formula in θ with the rules here. Write the value of θ the problem mentions, and it is computed with numbers.", call. = FALSE)
  }
  how_txt <- function(m) switch(m$how,
    sym = "Integrate term by term with \\(\\int x^a\\,dx = \\frac{x^{a+1}}{a+1}\\), and insert the limits:",
    fit = "Use \\(\\int_0^b x^a\\,dx = \\frac{b^{a+1}}{a+1}\\) for \\(a > -1\\), and simplify. The result is checked by numerical integration at several values of \\(\\theta\\):",
    num = "The integral cannot be reduced to a formula in \\(\\theta\\) with the rules here. It is computed with numbers below:")
  pre <- list(
    step(sprintf("The expected value of one observation %s. %s", book_ref("kont_forv"), how_txt(m1)), m1$chain),
    step(sprintf("The second moment (LOTUS with \\(g(x) = x^2\\)). %s", how_txt(m2)), m2$chain))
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
  rc <- function(line, comment) sprintf("%-66s# %s", line, comment)
  code <- c(rc(sprintf("theta <- %s", rnum(th_code)), if (is.na(theta0)) "example value to check the formulas" else "the value from the problem"),
            sprintf("f <- function(x) %s", deparse1(fl)),
            rc(sprintf("EX <- integrate(function(x) x * f(x), %s, %s)$value", deparse1(lo_e), deparse1(hi_e)), "E[X1]"),
            rc(sprintf("VX <- integrate(function(x) x^2 * f(x), %s, %s)$value - EX^2", deparse1(lo_e), deparse1(hi_e)), "Var(X1) = E[X1^2] - E[X1]^2"),
            "c(EX, VX)")
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res$check <- check
  res
}
