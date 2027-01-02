# Kapitel 8: estimatorer (bias, varians og MSE) ------------------------------------------------
#
# solve_estimator(): bias, varians og MSE for lineære estimatorer Σ aᵢXᵢ (+ c), symbolsk i parameteren.
# solve_estimator_sym(): n som bogstav og estimatorer i xbar, S, xbar² og s2 (Ugeseddel 10).

# Estimatorer ----------------------------------------------------------------------------------
# E[X] = k·θ og Var(X) som TeX og som funktion af θ (θ er parameteren, der skal estimeres)
ESTIM_DISTS <- list(
  poisson = list(label = "Poisson(λ)", th = "\\lambda", k = 1, var_tex = "\\lambda", var = function(t) t),
  bernoulli = list(label = "Bernoulli(p)", th = "p", k = 1, var_tex = "p(1 - p)", var = function(t) t * (1 - t)),
  binomial = list(label = "Binomial(m, p), m known", th = "p", k = "m", var_tex = "m p(1 - p)",
                  var = function(t, m) m * t * (1 - t)),
  normal = list(label = "Normal N(μ, σ²)", th = "\\mu", k = 1, var_tex = "\\sigma^2", var = NULL),
  exp_mean = list(label = "Exponential(λ), mean θ = 1/λ", th = "\\theta", k = 1, var_tex = "\\theta^2",
                  var = function(t) t^2),
  uniform = list(label = "Uniform(0, θ)", th = "\\theta", k = 1 / 2, var_tex = "\\frac{\\theta^2}{12}",
                 var = function(t) t^2 / 12),
  # Regnes altid som en egen tæthed f = 1/(b − a) på (a, b) (solve_estimator_density)
  unif_ab = list(label = "Uniform(a, b), a and b in θ", th = "\\theta")
)

# Tætheden, når en standardfordeling regnes som egen tæthed (mean(g(x)) og Uniform(a, b)): f, grænser og navn i TeX
estim_as_density <- function(dist, a = "0", b = "theta") {
  if (dist == "uniform") return(list(f = "1/theta", lo = "0", hi = "theta", tex = "\\text{Uniform}(0, \\theta)"))
  if (dist == "exp_mean") return(list(f = "exp(-x/theta)/theta", lo = "0", hi = "Inf",
                                      tex = "\\text{Exponential}\\left(\\lambda = \\tfrac{1}{\\theta}\\right)"))
  if (dist != "unif_ab") return(NULL)
  bound <- function(txt, what) tryCatch(parse_safe(txt, "theta"), error = function(e) stop(sprintf("%s: %s", what, conditionMessage(e)), call. = FALSE))
  ae <- bound(a, "a"); be <- bound(b, "b")
  if (!"theta" %in% c(all.vars(ae), all.vars(be))) stop("a or b must contain theta.", call. = FALSE)
  # b − a forenklet, så f fx bliver 1/sqrt(theta) og ikke 1/(sqrt(theta) - 0)
  d <- if (identical(ae, 0)) be else tryCatch(with_var("theta", ms_expr(ms_of(call("-", be, call("(", ae)), function(z) NA))),
                                              error = function(e) call("-", be, call("(", ae)))
  list(f = deparse1(call("/", 1, if (is.call(d) && !is_fn(d, "sqrt")) call("(", d) else d)), lo = deparse1(ae), hi = deparse1(be),
       tex = sprintf("\\text{Uniform}(%s, %s)", to_tex(ae), to_tex(be)))
}

# Estimatoren som udtryk i x1, …, xn, S = x1 + … + xn og xbar = S/n. Giver koefficienterne aᵢ og konstanten c
estimator_coefs <- function(txt, n) {
  vars <- c(paste0("x", seq_len(n)), "S", "xbar")
  e <- tryCatch(parse_safe(txt, vars), error = function(err) stop(sprintf("The estimator: %s Use x1, …, x%d, the sum (x1 + ... + xn) or xbar.", conditionMessage(err), n), call. = FALSE))
  m <- mp_of(e, vars)
  lin <- mp_linear(m, length(vars))
  if (is.null(lin)) stop("The estimator must be linear in the observations, e.g. (x1 + x2)/2 or (x1 + ... + xn)/n.", call. = FALSE)
  a <- lin[2:(n + 1)] + lin[n + 2] + lin[n + 3] / n
  list(a = a, c = lin[1])
}

# Middelværdi og varians af én observation som R-udtryk i parametrene (til den symbolske estimator)
ESTIM_SYM <- list(
  poisson = list(M = quote(lambda), V = quote(lambda), par = "lambda"),
  bernoulli = list(M = quote(p), V = quote(p * (1 - p)), par = "p"),
  binomial = list(M = quote(m * p), V = quote(m * p * (1 - p)), par = "p"),
  normal = list(M = quote(mu), V = quote(sigma^2), par = c("mu", "sigma")),
  exp_mean = list(M = quote(theta), V = quote(theta^2), par = "theta"),
  uniform = list(M = quote(theta / 2), V = quote(theta^2 / 12), par = "theta")
)

est_tex <- function(e, var) {
  t <- tex_pretty_pow(tryCatch(with_var(var, ms_tex(ms_of(e, function(z) NA))), error = function(err) to_tex(e)))
  t <- gsub("([A-Za-z0-9}]+) \\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{\\1}{\\2}", t, perl = TRUE)
  t <- gsub("\\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{1}{\\1}", t, perl = TRUE)
  # \frac{1}{n} \sigma^{2} skrives \frac{\sigma^{2}}{n}, som i hånden
  gsub("\\\\frac\\{1\\}\\{([^{}]+)\\} (\\\\?[A-Za-z]+(\\^\\{[^{}]+\\})?)(?=$| [+-])", "\\\\frac{\\2}{\\1}", t,
       perl = TRUE)
}

# Er E[T] = c·θ, hvor c ≠ 0 ikke afhænger af parameteren (men gerne af n), er T/c unbiased: E[T/c] = E[T]/c = θ
# (linearitet). Giver NULL eller list(k = 1/c som tal eller TeX, kt = function(t) "k t", step = trinnet).
# E og tgt er R-udtryk, Et og th_tex deres TeX, pv navnet på parameteren
unbiased_fix <- function(E, tgt, lab, Et, th_tex, pv) {
  pars <- setdiff(union(all.vars(E), all.vars(tgt)), "n")
  ratio <- function(p, nn) {
    env <- list2env(c(setNames(as.list(rep(p, length(pars))), pars), list(n = nn)), parent = baseenv())
    as.numeric(eval(E, env)) / as.numeric(eval(tgt, env))
  }
  r <- tryCatch(outer(c(0.37, 1.9, 4.3), c(3, 7, 12), Vectorize(ratio)), error = function(e) NULL)
  if (is.null(r) || any(!is.finite(r))) return(NULL)
  if (max(abs(sweep(r, 2, r[1, ]))) > 1e-9 * max(1, abs(r))) return(NULL)   # c afhænger af parameteren
  if (any(abs(r[1, ]) < 1e-12) || all(abs(r[1, ] - 1) < 1e-10)) return(NULL)  # c = 0, eller allerede unbiased
  if (all(abs(r[1, ] - r[1, 1]) < 1e-9)) {
    k <- snap(1 / r[1, 1], 1e-9)
    k_tex <- val_tex(k); c_tex <- val_tex(snap(r[1, 1], 1e-9))
    kt <- function(t) coef_tex(k, t)
  } else {
    k <- NULL
    k_tex <- est_tex(call("/", call("(", tgt), call("(", E)), pv); c_tex <- est_tex(call("/", call("(", E), call("(", tgt)), pv)
    if (grepl(th_tex, paste(k_tex, c_tex), fixed = TRUE)) return(NULL)
    kt <- function(t) sprintf("%s %s", if (top_pm(k_tex)) sprintf("\\left(%s\\right)", k_tex) else k_tex, t)
  }
  list(k = k, k_tex = k_tex, kt = kt,
       step = step(sprintf("Unbiased estimator: \\(E[%s] = c \\cdot %s\\) with \\(c = %s\\), which is not 0 and does not depend on \\(%s\\). Divide by \\(c\\): by linearity %s, \\(%s\\) is unbiased:",
                           lab, paren(th_tex), c_tex, th_tex, book_ref("linearitet"), kt(lab)),
                   sprintf("E\\left[%s\\right] = %s \\cdot E[%s] = %s \\cdot %s = %s", kt(lab), k_tex, lab, k_tex, paren(Et), th_tex)))
}

unbiased_label <- function(lab, two) if (two) sprintf("\\text{Unbiased from } %s", lab) else "\\text{Unbiased}"

# Bruger estimatoren mean(…) eller sum(…)? Så regnes den som T = c0 + c1·mean(g(X)) i solve_estimator_density
est_uses_mean <- function(txt) grepl("\\b(mean|sum)\\s*\\(", txt %||% "")

# g(x) som TeX (forenklet, med kvadratrødder), og x skiftet ud med fx X_1
est_g_tex <- function(h) tex_pretty_pow(tryCatch(with_var("x", ms_tex(ms_of(h, function(z) NA))), error = function(err) to_tex(h)))
est_x_to <- function(t, i) gsub("(?<![A-Za-z\\\\])x(?![A-Za-z])", i, t, perl = TRUE)

# T = c0 + c1·(1/n)Σ g(Xᵢ) ud fra fx mean(x^2), sum(x^2)/n, 3*mean(x^2) eller xbar (g(x) = x). Én g pr. estimator.
# Giver g som R-udtryk, c0 og c1 (tal, eller udtryk i n) og TeX til mellemregningerne
est_mean_parse <- function(txt, n_sym, nv) {
  e <- tryCatch(parse_safe(txt, c("x", "xbar", "S", "s2", "n")), error = function(err) {
    stop(sprintf("The estimator: %s Use mean(g(x)), sum(g(x)), xbar and n.", conditionMessage(err)), call. = FALSE)
  })
  if ("s2" %in% all.vars(e)) stop("Write the estimator with mean(g(x)) alone, or with xbar and s2 without mean().", call. = FALSE)
  gs <- list()
  walk <- function(z) {
    if (is.symbol(z)) {
      if (identical(z, quote(x))) stop("x must stand inside mean() or sum(), e.g. mean(x^2).", call. = FALSE)
      if (identical(z, quote(xbar))) return(walk(quote(mean(x))))
      if (identical(z, quote(S))) return(walk(quote(sum(x))))
      return(z)
    }
    if (!is.call(z)) return(z)
    if (is_fn(z, "mean") || is_fn(z, "sum")) {
      if (length(z) != 2 || !identical(all.vars(z[[2]]), "x")) {
        stop("Inside mean() and sum() write one function of x, e.g. mean(x^2).", call. = FALSE)
      }
      gs[[deparse1(z[[2]])]] <<- z[[2]]
      return(if (is_fn(z, "sum")) quote(n * MG) else quote(MG))
    }
    as.call(c(z[[1]], lapply(as.list(z)[-1], walk)))
  }
  Tq <- walk(e)
  if (length(gs) != 1) stop("Use one function g(x) in each estimator, e.g. 3*mean(x^2) (not mean(x^2) + xbar).", call. = FALSE)
  if (!n_sym) Tq <- do.call(substitute, list(Tq, list(n = nv)))
  h <- gs[[1]]
  at <- function(e, mg, nn) as.numeric(eval(e, list2env(list(MG = mg, n = nn), parent = baseenv())))
  c1q <- tryCatch(D(Tq, "MG"), error = function(err) NULL)
  if (is.null(c1q)) stop("The estimator must be of the form a·mean(g(x)) + b.", call. = FALSE)
  c0q <- do.call(substitute, list(Tq, list(MG = 0))); c1q <- do.call(substitute, list(c1q, list(MG = 0)))
  lin_ok <- tryCatch(all(vapply(list(c(1.3, 5), c(-2.2, 9), c(0.6, 3)), function(p) {
    abs(at(Tq, p[1], p[2]) - at(c0q, 0, p[2]) - at(c1q, 0, p[2]) * p[1]) < 1e-9
  }, logical(1))), error = function(err) FALSE)
  if (!lin_ok) stop("The estimator must be of the form a·mean(g(x)) + b, e.g. 3*mean(x^2).", call. = FALSE)
  # Konstanter, der ikke afhænger af n, bliver tal
  cnum <- function(q) { v <- vapply(c(3, 7, 12), function(nn) at(q, 0, nn), 0)
    if (all(abs(v - v[1]) < 1e-12)) snap(v[1], 1e-9) else q }
  c0 <- cnum(c0q); c1 <- cnum(c1q)
  gx <- est_g_tex(h)
  gX <- function(i) est_x_to(gx, i)
  n_tex <- if (n_sym) "n" else fmt(nv)
  is_x <- identical(h, quote(x))
  mean_tex <- if (is_x) "\\bar X" else sprintf("\\frac{1}{%s}\\sum_{i=1}^{%s} %s", n_tex, n_tex, gX("X_i"))
  ktex <- function(k) if (is.numeric(k)) val_tex(k) else est_tex(k, "theta")
  times <- function(k, t) if (is.numeric(k)) coef_tex(k, t) else sprintf("\\left(%s\\right) %s", ktex(k), t)
  c0_tex <- if (is.numeric(c0) && abs(c0) < 1e-15) "" else if (is.numeric(c0) && c0 < 0) paste(" -", val_tex(-c0)) else paste(" +", ktex(c0))
  list(h = h, c0 = c0, c1 = c1, gx = gx, gX1 = gX("X_1"), gXi = gX("X_i"), mean_tex = mean_tex, n_tex = n_tex,
       is_x = is_x, times = times, c0_tex = c0_tex, T_tex = paste0(times(c1, mean_tex), c0_tex))
}

# Estimatoren som TeX med \bar X og S^2
est_show <- function(txt) {
  # S (summen) vises som Σ X_i, så den ikke forveksles med S² (stikprøvevariansen)
  e <- do.call(substitute, list(str2lang(txt), list(S = as.symbol("SUMXI"))))
  t <- to_tex(e)
  t <- gsub("SUMXI", "\\sum X_i", t, fixed = TRUE)
  t <- gsub("xbar", "\\bar X", t, fixed = TRUE)
  gsub("s2", "S^2", t, fixed = TRUE)
}

# Estimator i xbar, S (= n·xbar) og s2 (stikprøvevariansen), med n som tal eller bogstav.
# Koefficienterne til 1, xbar, xbar² og s2 findes med D(), så de må indeholde n (fx s2/n)
# dist er et navn i ESTIM_DISTS, eller list(label, M, V, par) med middelværdi og varians af én observation
# som R-udtryk (bruges af solve_estimator_density). pre_steps: trin, der skal stå først
solve_estimator_sym <- function(dist, n_txt, est1, est2 = "", m = NA, target = "", pre_steps = list()) {
  if (is.list(dist)) { D0 <- list(label = dist$label); Sy <- dist } else { D0 <- ESTIM_DISTS[[dist]]; Sy <- ESTIM_SYM[[dist]] }
  if (is.null(Sy)) stop("Unknown distribution.", call. = FALSE)
  pv <- Sy$par[1]
  n_sym <- grepl("^[A-Za-z]", trimws(n_txt))
  nv <- if (n_sym) as.symbol("n") else parse_int(n_txt, "n", 1)
  M <- Sy$M; V <- Sy$V
  if (identical(dist, "binomial")) { if (is.na(m)) stop("Write m.", call. = FALSE); M <- do.call(substitute, list(M, list(m = m))); V <- do.call(substitute, list(V, list(m = m))) }
  tgt <- if (nzchar(trimws(target %||% ""))) tryCatch(parse_safe(target, c(Sy$par, "n")), error = function(e) stop(sprintf("The parameter: %s", conditionMessage(e)), call. = FALSE)) else as.symbol(pv)
  th_tex <- to_tex(tgt)
  sub_n <- function(e) if (n_sym) e else do.call(substitute, list(e, list(n = nv)))
  ex_tex <- est_tex(M, pv); vx_tex <- est_tex(V, pv)
  steps <- c(pre_steps, list(
    step(sprintf("The sample %s: \\(X_1, \\dots, X_n\\) independent and %s with \\(E[X_i] = %s\\) and \\(\\operatorname{Var}(X_i) = %s\\). For \\(\\bar X\\) and \\(S^2\\) %s:",
                 book_ref("stikprove"), D0$label, ex_tex, vx_tex, book_ref("estimator_mv")),
         sprintf("E[\\bar X] = %s, \\quad \\operatorname{Var}(\\bar X) = %s, \\quad E[\\bar X^2] = \\operatorname{Var}(\\bar X) + (E[\\bar X])^2, \\quad E[S^2] = %s",
                 ex_tex, est_tex(call("/", V, if (n_sym) quote(n) else nv), pv), vx_tex))))
  answers <- list(); out <- list(); mse_fun <- NULL; vars <- list(); parts <- list()
  ests <- Filter(function(t) nzchar(trimws(t)), list(est1, est2))
  for (j in seq_along(ests)) {
    g <- tryCatch(parse_safe(ests[[j]], c("xbar", "S", "s2", "n")), error = function(e) stop(sprintf("The estimator: %s Use xbar, the sum (x1 + ... + xn) and s2 (and n).", conditionMessage(e)), call. = FALSE))
    g_sim <- g
    g <- sub_n(do.call(substitute, list(g, list(S = call("*", quote(n), quote(xbar))))))
    # Koefficienter: g = c0 + c1·xbar + c2·xbar² + c3·s2
    z <- list(xbar = 0, s2 = 0)
    at0 <- function(e) do.call(substitute, list(e, z))
    c3 <- tryCatch(at0(D(g, "s2")), error = function(e) NULL); d1 <- tryCatch(D(g, "xbar"), error = function(e) NULL)
    if (is.null(c3) || is.null(d1)) stop("The estimator must be a polynomial in xbar (at most degree 2) and s2.",
                                         call. = FALSE)
    c1 <- at0(d1); c2 <- call("/", at0(D(d1, "xbar")), 2); c0 <- at0(g)
    # Tjek, at g faktisk har den form (fx ingen xbar·s2 eller xbar³)
    chk <- function(xb, s, nn) { env <- list2env(list(xbar = xb, s2 = s, n = nn), parent = baseenv())
      abs(eval(g, env) - (eval(c0, env) + eval(c1, env) * xb + eval(c2, env) * xb^2 + eval(c3, env) * s)) }
    if (max(chk(1.3, 0.7, 7), chk(-2.1, 3.3, 11), chk(0.4, 1.9, 4)) > 1e-8) stop("The estimator must be a polynomial in xbar (at most degree 2) plus a term with s2.", call. = FALSE)
    Vn <- call("/", V, if (n_sym) quote(n) else nv)
    E <- call("+", call("+", c0, call("*", c1, call("(", M))), call("+", call("*", c2, call("(", call("+", Vn, call("^", call("(", M), 2)))), call("*", c3, call("(", V))))
    B <- call("-", E, call("(", tgt))
    lab <- if (length(ests) > 1) sprintf("\\hat\\theta_%d", j) else "\\hat\\theta"
    # Unbiased: bias 0 for alle afprøvede værdier af parametrene og n
    pars <- setdiff(all.vars(B), "n")
    zero <- all(vapply(list(c(0.3, 5), c(1.7, 12), c(0.45, 3)), function(pp) {
      env <- c(setNames(as.list(rep(pp[1], length(pars))), pars), list(n = pp[2]))
      abs(eval(B, list2env(env, parent = baseenv()))) < 1e-10
    }, logical(1)))
    Et <- est_tex(E, pv); Bt <- if (zero) "0" else est_tex(B, pv)
    linear <- isTRUE(all.equal(eval(c2, list2env(list(n = 5), parent = baseenv())), 0)) && isTRUE(all.equal(eval(c3, list2env(list(n = 5), parent = baseenv())), 0))
    parts[[j]] <- list(lines = code_sym(list(c0 = c0, c1 = c1, c2 = c2, c3 = c3), linear, paren_code(tgt), if (length(ests) > 1) j else ""),
                       sim = code_on_sample(deparse1(g_sim)))
    steps <- c(steps, list(
      step(sprintf("\\(%s = %s\\). Take the expected value term by term %s:", lab, est_show(ests[[j]]), book_ref("linearitet")), sprintf("E[%s] = %s", lab, Et)),
      step(sprintf("Bias %s for the parameter \\(%s\\): %s", book_ref("estimator"), th_tex, if (zero) "it is 0 for all values, so the estimator is unbiased." else "it is not 0, so the estimator is biased."),
           sprintf("B(%s) = E[%s] - %s = %s", lab, lab, th_tex, Bt))))
    answers <- c(answers, list(answer(sprintf("E[%s]", lab), Et), answer(sprintf("B(%s)", lab), Bt)))
    fx <- if (!zero) unbiased_fix(E, tgt, lab, Et, th_tex, pv)
    if (!is.null(fx)) steps <- c(steps, list(fx$step))
    if (linear) {
      Var <- call("*", call("^", call("(", c1), 2), call("(", Vn))
      MSE <- if (zero) Var else call("+", Var, call("^", call("(", B), 2))
      mt <- est_tex(MSE, pv)
      steps <- c(steps, list(step("The variance and MSE, \\(\\operatorname{Var}(a\\bar X + c) = a^2\\operatorname{Var}(\\bar X)\\) and \\(\\operatorname{MSE} = \\operatorname{Var} + B^2\\):",
                                  sprintf("\\operatorname{MSE}(%s) = %s", lab, mt))))
      answers <- c(answers, list(answer(sprintf("\\operatorname{MSE}(%s)", lab), mt)))
      vars <- c(vars, list(answer(sprintf("\\operatorname{Var}(%s)", lab), est_tex(Var, pv))))
      # MSE for den første estimator som funktion af parametrene og n (til kontrol i tests)
      if (j == 1) mse_fun <- local({ e <- MSE; function(...) eval(e, list2env(list(...), parent = baseenv())) })
      if (n_sym) {
        big <- tryCatch(eval(MSE, list2env(c(setNames(as.list(rep(0.7, length(setdiff(all.vars(MSE), "n")))), setdiff(all.vars(MSE), "n")), list(n = 1e8)), parent = baseenv())), error = function(e) NA)
        if (is.finite(big)) steps <- c(steps, list(step(if (abs(big) < 1e-6) sprintf("The MSE tends to 0 as \\(n \\to \\infty\\), so \\(%s\\) is consistent (Ugeseddel 10).", lab)
                                                        else sprintf("The MSE does not tend to 0 as \\(n \\to \\infty\\), so it cannot be concluded that \\(%s\\) is consistent.", lab))))
      }
    } else {
      steps <- c(steps, list(step("The estimator is not linear in the observations, so the variance requires fourth moments. The page gives only the expected value and the bias.")))
    }
    if (!is.null(fx)) {
      sh <- est_show(ests[[j]])
      answers <- c(answers, list(answer(unbiased_label(lab, length(ests) > 1),
                                        sprintf("%s = %s", fx$kt(lab), fx$kt(if (is.null(fx$k) && top_pm(sh)) sprintf("\\left(%s\\right)", sh) else sh)),
                                        rel = ":")))
    }
    out[[j]] <- list(zero = zero, lab = lab)
  }
  res <- new_result(c(answers, vars), steps, code = if (!is.list(dist)) estim_code(dist, n_txt, m, paren_code(tgt), parts))
  res$main <- 0
  # parts: linjerne til R-koden for en egen tæthed (solve_estimator_density)
  res$check <- list(mse = mse_fun, parts = parts)
  res
}

solve_estimator <- function(dist, n, est1, est2 = "", m = NA, target = "", a = "0", b = "theta") {
  est1 <- estim_read(est1, n); est2 <- estim_read(est2, n)
  if (is.null(estim_as_density(dist, a, b))) { est1 <- estim_plain_sums(est1); est2 <- estim_plain_sums(est2) }
  # mean(g(x)) og Uniform(a, b): LOTUS med tætheden (solve_estimator_density)
  if (dist == "unif_ab" || any(vapply(c(est1, est2), est_uses_mean, logical(1)))) {
    F <- estim_as_density(dist, a, b)
    if (is.null(F)) stop("mean(g(x)) works for Uniform, Exponential and an own PDF. For this distribution write the estimator with xbar and s2, e.g. (n - 1)/n*s2 + xbar^2 for mean(x^2).", call. = FALSE)
    return(solve_estimator_density(F$f, F$lo, F$hi, as.character(n), est1, est2, dist_tex = F$tex))
  }
  # Bogstavet n, \bar X^2, S^2 eller en anden parameter end standard: den symbolske vej
  sym_needed <- is.character(n) || any(grepl("xbar\\s*\\^|s2", c(est1, est2))) || nzchar(trimws(target %||% ""))
  if (sym_needed) return(solve_estimator_sym(dist, as.character(n), est1, est2, m, target))
  D <- ESTIM_DISTS[[dist]]
  if (is.null(D)) stop("Unknown distribution.", call. = FALSE)
  if (n < 1 || abs(n - round(n)) > 1e-9) stop("n must be an integer ≥ 1.", call. = FALSE)
  k <- if (identical(D$k, "m")) { if (is.na(m)) stop("Write m (the number of trials in each Binomial).", call. = FALSE); m } else D$k
  th <- D$th
  vt <- if (dist == "binomial") sprintf("%s p(1 - p)", fmt(m)) else D$var_tex
  Ex_tex <- coef_tex(k, th)
  steps <- list(step(sprintf("The sample %s: \\(X_1, \\dots, X_{%s}\\) independent and %s. Expected value and variance of one observation:", book_ref("stikprove"), fmt(n), sub("Exponential\\(λ\\), mean θ = 1/λ", "Exponential with mean \\\\(\\\\theta\\\\)", D$label)),
                     sprintf("E[X_i] = %s, \\qquad \\operatorname{Var}(X_i) = %s", Ex_tex, vt)))
  answers <- list(); out <- list(); vars <- list(); parts <- list()
  ests <- list(est1, est2); ests <- ests[nzchar(trimws(unlist(ests)))]
  for (j in seq_along(ests)) {
    cf <- estimator_coefs(gsub("\\bn\\b", rnum(n), ests[[j]], perl = TRUE), n)
    parts[[j]] <- code_coefs(cf, ESTIM_SYM[[dist]]$par[1], if (length(ests) > 1) j else "")
    sa <- sum(cf$a); sa2 <- sum(cf$a^2)
    lab <- if (length(ests) > 1) sprintf("\\hat{%s}_%d", th, j) else sprintf("\\hat{%s}", th)
    btheta <- k * sa - 1
    bias_tex <- paste0(coef_tex(btheta, th),
                       if (abs(cf$c) > 1e-15) paste0(if (cf$c > 0) " + " else " - ", val_tex(abs(cf$c))) else "")
    if (abs(btheta) < 1e-12 && abs(cf$c) > 1e-15) bias_tex <- val_tex(cf$c)
    unb <- abs(btheta) < 1e-12 && abs(cf$c) < 1e-15
    # Binomial: m p(1 - p) samles med koefficienten, så svaret er fx \frac{1}{1800} p(1 - p)
    var_tex <- if (dist == "binomial") coef_tex(sa2 * m, "p(1 - p)") else coef_tex(sa2, vt)
    mse_tex <- if (unb) var_tex else sprintf("%s + \\left(%s\\right)^2", var_tex, bias_tex)
    show_a <- if (n <= 8) paste(vapply(seq_len(n), function(i) sprintf("%s X_{%d}", if (abs(cf$a[i] - 1) < 1e-12) "" else val_tex(cf$a[i]), i), ""), collapse = " + ")
              else if (length(unique(round(cf$a, 12))) == 1) sprintf("%s \\sum_{i=1}^{%s} X_i", val_tex(cf$a[1]), fmt(n)) else "\\sum a_i X_i"
    steps <- c(steps, list(
      step(sprintf("\\(%s = %s\\). The expected value is linear %s:", lab, gsub("+ -", "- ", show_a, fixed = TRUE),
                   book_ref("linearitet")),
           sprintf("E[%s] = \\Big(\\sum a_i\\Big) E[X_1]%s = %s \\cdot %s%s = %s", lab,
                   if (abs(cf$c) > 1e-15) " + c" else "", val_tex(sa), paren(Ex_tex),
                   if (abs(cf$c) > 1e-15) paste0(" + ", val_tex(cf$c)) else "",
                   paste0(coef_tex(k * sa, th), if (abs(cf$c) > 1e-15) paste0(" + ", val_tex(cf$c)) else ""))),
      step(sprintf("Bias %s: \\(B(%s) = E[%s] - %s\\). %s", book_ref("estimator"), lab, lab, th, if (unb) "It is 0, so the estimator is unbiased." else "It is not 0, so the estimator is biased."),
           sprintf("B(%s) = %s", lab, if (unb) "0" else bias_tex)),
      step("The variance: the observations are independent, so \\(\\operatorname{Var}(\\sum a_i X_i) = \\sum a_i^2 \\operatorname{Var}(X_i)\\):",
           sprintf("\\operatorname{Var}(%s) = %s \\cdot %s = %s", lab, val_tex(sa2), paren(vt), var_tex)),
      step("The MSE is the variance plus the bias squared:",
           sprintf("\\operatorname{MSE}(%s) = \\operatorname{Var}(%s) + B(%s)^2 = %s", lab, lab, lab, mse_tex))))
    answers <- c(answers, list(answer(sprintf("B(%s)", lab), if (unb) "0" else bias_tex), answer(sprintf("\\operatorname{MSE}(%s)", lab), mse_tex)))
    vars <- c(vars, list(answer(sprintf("\\operatorname{Var}(%s)", lab), var_tex)))
    if (abs(cf$c) < 1e-15) {
      ps <- as.symbol(ESTIM_SYM[[dist]]$par[1])
      fx <- unbiased_fix(call("*", k * sa, ps), ps, lab, coef_tex(k * sa, th), th, as.character(ps))
      if (!is.null(fx)) {
        steps <- c(steps, list(fx$step))
        answers <- c(answers, list(answer(unbiased_label(lab, length(ests) > 1),
                                          sprintf("%s = %s", fx$kt(lab), fx$kt(gsub("+ -", "- ", show_a, fixed = TRUE))), rel = ":")))
      }
    }
    out[[j]] <- list(unb = unb, sa2 = sa2, lab = lab)
  }
  if (length(out) == 2) {
    if (out[[1]]$unb && out[[2]]$unb) {
      best <- if (out[[1]]$sa2 <= out[[2]]$sa2) 1 else 2
      steps <- c(steps, list(step(sprintf("Comparison: both are unbiased, so the one with the smallest variance (and thus the smallest MSE) is best. \\(%s\\) has \\(\\sum a_i^2 = %s\\) against \\(%s\\), so \\(%s\\) is best for all values of \\(%s\\).",
                                          out[[best]]$lab, val_tex(out[[best]]$sa2), val_tex(out[[3 - best]]$sa2),
                                          out[[best]]$lab, th))))
      answers <- c(answers, list(answer("\\text{best}", out[[best]]$lab, rel = ":")))
    } else {
      steps <- c(steps, list(step("Comparison: the smallest MSE is best. At least one is biased, so the MSE depends on the parameter; compare the expressions above for the relevant values.")))
    }
  }
  res <- new_result(c(answers, vars), steps, code = estim_code(dist, n, m, ESTIM_SYM[[dist]]$par[1], parts))
  res$main <- 0
  res
}
