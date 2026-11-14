# Kapitel 8: estimatorer (bias, varians og MSE) ------------------------------------------------
#
# solve_estimator(): bias, varians og MSE for lineære estimatorer Σ aᵢXᵢ (+ c), symbolsk i parameteren.
# solve_estimator_sym(): n som bogstav og estimatorer i xbar, S, xbar² og s2 (Ugeseddel 10).

# Estimatorer ----------------------------------------------------------------------------------
# E[X] = k·θ og Var(X) som TeX og som funktion af θ (θ er parameteren, der skal estimeres)
ESTIM_DISTS <- list(
  poisson = list(label = "Poisson(λ)", th = "\\lambda", k = 1, var_tex = "\\lambda", var = function(t) t),
  bernoulli = list(label = "Bernoulli(p)", th = "p", k = 1, var_tex = "p(1 - p)", var = function(t) t * (1 - t)),
  binomial = list(label = "Binomial(m, p), m kendt", th = "p", k = "m", var_tex = "m p(1 - p)",
                  var = function(t, m) m * t * (1 - t)),
  normal = list(label = "Normal N(μ, σ²)", th = "\\mu", k = 1, var_tex = "\\sigma^2", var = NULL),
  exp_mean = list(label = "Exponential(λ), middelværdien θ = 1/λ", th = "\\theta", k = 1, var_tex = "\\theta^2",
                  var = function(t) t^2),
  uniform = list(label = "Uniform(0, θ)", th = "\\theta", k = 1 / 2, var_tex = "\\frac{\\theta^2}{12}",
                 var = function(t) t^2 / 12)
)

# Estimatoren som udtryk i x1, …, xn, S = x1 + … + xn og xbar = S/n. Giver koefficienterne aᵢ og konstanten c
estimator_coefs <- function(txt, n) {
  vars <- c(paste0("x", seq_len(n)), "S", "xbar")
  e <- tryCatch(parse_safe(txt, vars), error = function(err) stop(sprintf("Estimatoren: %s Brug x1, …, x%d, S (summen) eller xbar.", conditionMessage(err), n), call. = FALSE))
  m <- mp_of(e, vars)
  lin <- mp_linear(m, length(vars))
  if (is.null(lin)) stop("Estimatoren skal være lineær i observationerne, fx (x1 + x2)/2 eller S/1800.", call. = FALSE)
  a <- lin[2:(n + 1)] + lin[n + 2] + lin[n + 3] / n
  list(a = a, c = lin[1])
}

# Koefficient gange et TeX-udtryk, fx "\frac{3}{10}\lambda"
coef_tex <- function(k, t) {
  if (abs(k) < 1e-15) return("0")
  if (abs(k - 1) < 1e-12) return(t)
  if (abs(k + 1) < 1e-12) return(paste0("-", t))
  sep <- if (grepl("^\\\\frac|^[0-9]", t) || top_pm(t)) " \\cdot " else " "
  paste0(val_tex(k), sep, if (top_pm(t)) sprintf("\\left(%s\\right)", t) else t)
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
  t <- tryCatch(with_var(var, ms_tex(ms_of(e, function(z) NA))), error = function(err) to_tex(e))
  t <- gsub("([A-Za-z0-9}]+) \\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{\\1}{\\2}", t, perl = TRUE)
  t <- gsub("\\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{1}{\\1}", t, perl = TRUE)
  # \frac{1}{n} \sigma^{2} skrives \frac{\sigma^{2}}{n}, som i hånden
  gsub("\\\\frac\\{1\\}\\{([^{}]+)\\} (\\\\?[A-Za-z]+(\\^\\{[^{}]+\\})?)(?=$| [+-])", "\\\\frac{\\2}{\\1}", t,
       perl = TRUE)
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
  if (is.null(Sy)) stop("Ukendt fordeling.", call. = FALSE)
  pv <- Sy$par[1]
  n_sym <- grepl("^[A-Za-z]", trimws(n_txt))
  nv <- if (n_sym) as.symbol("n") else parse_int(n_txt, "n", 1)
  M <- Sy$M; V <- Sy$V
  if (identical(dist, "binomial")) { if (is.na(m)) stop("Skriv m.", call. = FALSE); M <- do.call(substitute, list(M, list(m = m))); V <- do.call(substitute, list(V, list(m = m))) }
  tgt <- if (nzchar(trimws(target %||% ""))) tryCatch(parse_safe(target, c(Sy$par, "n")), error = function(e) stop(sprintf("Parameteren: %s", conditionMessage(e)), call. = FALSE)) else as.symbol(pv)
  th_tex <- to_tex(tgt)
  sub_n <- function(e) if (n_sym) e else do.call(substitute, list(e, list(n = nv)))
  ex_tex <- est_tex(M, pv); vx_tex <- est_tex(V, pv)
  steps <- c(pre_steps, list(
    step(sprintf("Stikprøven %s: \\(X_1, \\dots, X_n\\) uafhængige og %s med \\(E[X_i] = %s\\) og \\(\\operatorname{Var}(X_i) = %s\\). For \\(\\bar X\\) og \\(S^2\\) gælder %s:",
                 book_ref("stikprove"), D0$label, ex_tex, vx_tex, book_ref("estimator_mv")),
         sprintf("E[\\bar X] = %s, \\quad \\operatorname{Var}(\\bar X) = %s, \\quad E[\\bar X^2] = \\operatorname{Var}(\\bar X) + (E[\\bar X])^2, \\quad E[S^2] = %s",
                 ex_tex, est_tex(call("/", V, if (n_sym) quote(n) else nv), pv), vx_tex))))
  answers <- list(); out <- list(); mse_fun <- NULL
  ests <- Filter(function(t) nzchar(trimws(t)), list(est1, est2))
  for (j in seq_along(ests)) {
    g <- tryCatch(parse_safe(ests[[j]], c("xbar", "S", "s2", "n")), error = function(e) stop(sprintf("Estimatoren: %s Brug xbar, S og s2 (og n).", conditionMessage(e)), call. = FALSE))
    g <- sub_n(do.call(substitute, list(g, list(S = call("*", quote(n), quote(xbar))))))
    if (!n_sym) g <- do.call(substitute, list(g, list(n = nv)))
    # Koefficienter: g = c0 + c1·xbar + c2·xbar² + c3·s2
    z <- list(xbar = 0, s2 = 0)
    at0 <- function(e) do.call(substitute, list(e, z))
    c3 <- tryCatch(at0(D(g, "s2")), error = function(e) NULL); d1 <- tryCatch(D(g, "xbar"), error = function(e) NULL)
    if (is.null(c3) || is.null(d1)) stop("Estimatoren skal være et polynomium i xbar (højst grad 2) og s2.",
                                         call. = FALSE)
    c1 <- at0(d1); c2 <- call("/", at0(D(d1, "xbar")), 2); c0 <- at0(g)
    # Tjek, at g faktisk har den form (fx ingen xbar·s2 eller xbar³)
    chk <- function(xb, s, nn) { env <- list2env(list(xbar = xb, s2 = s, n = nn), parent = baseenv())
      abs(eval(g, env) - (eval(c0, env) + eval(c1, env) * xb + eval(c2, env) * xb^2 + eval(c3, env) * s)) }
    if (max(chk(1.3, 0.7, 7), chk(-2.1, 3.3, 11), chk(0.4, 1.9, 4)) > 1e-8) stop("Estimatoren skal være et polynomium i xbar (højst grad 2) plus et led med s2.", call. = FALSE)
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
    steps <- c(steps, list(
      step(sprintf("\\(%s = %s\\). Tag middelværdien led for led %s:", lab, est_show(ests[[j]]), book_ref("linearitet")), sprintf("E[%s] = %s", lab, Et)),
      step(sprintf("Bias %s for parameteren \\(%s\\): %s", book_ref("estimator"), th_tex, if (zero) "den er 0 for alle værdier, så estimatoren er unbiased." else "den er ikke 0, så estimatoren er biased."),
           sprintf("B(%s) = E[%s] - %s = %s", lab, lab, th_tex, Bt))))
    answers <- c(answers, list(answer(sprintf("E[%s]", lab), Et), answer(sprintf("B(%s)", lab), Bt)))
    if (linear) {
      Var <- call("*", call("^", call("(", c1), 2), call("(", Vn))
      MSE <- if (zero) Var else call("+", Var, call("^", call("(", B), 2))
      mt <- est_tex(MSE, pv)
      steps <- c(steps, list(step("Variansen og MSE, \\(\\operatorname{Var}(a\\bar X + c) = a^2\\operatorname{Var}(\\bar X)\\) og \\(\\operatorname{MSE} = \\operatorname{Var} + B^2\\):",
                                  sprintf("\\operatorname{MSE}(%s) = %s", lab, mt))))
      answers <- c(answers, list(answer(sprintf("\\operatorname{MSE}(%s)", lab), mt)))
      # MSE for den første estimator som funktion af parametrene og n (til kontrol i tests)
      if (j == 1) mse_fun <- local({ e <- MSE; function(...) eval(e, list2env(list(...), parent = baseenv())) })
      if (n_sym) {
        big <- tryCatch(eval(MSE, list2env(c(setNames(as.list(rep(0.7, length(setdiff(all.vars(MSE), "n")))), setdiff(all.vars(MSE), "n")), list(n = 1e8)), parent = baseenv())), error = function(e) NA)
        if (is.finite(big)) steps <- c(steps, list(step(if (abs(big) < 1e-6) sprintf("MSE går mod 0, når \\(n \\to \\infty\\), så \\(%s\\) er konsistent (Ugeseddel 10).", lab)
                                                        else sprintf("MSE går ikke mod 0, når \\(n \\to \\infty\\), så det kan ikke konkluderes, at \\(%s\\) er konsistent.", lab))))
      }
    } else {
      steps <- c(steps, list(step("Estimatoren er ikke lineær i observationerne, så variansen kræver fjerde momenter. Siden giver kun middelværdi og bias.")))
    }
    out[[j]] <- list(zero = zero, lab = lab)
  }
  res <- new_result(answers, steps)
  res$main <- 0
  res$check <- list(mse = mse_fun)
  res
}

solve_estimator <- function(dist, n, est1, est2 = "", m = NA, target = "") {
  # Bogstavet n, \bar X^2, S^2 eller en anden parameter end standard: den symbolske vej
  sym_needed <- is.character(n) || any(grepl("xbar\\s*\\^|s2", c(est1, est2))) || nzchar(trimws(target %||% ""))
  if (sym_needed) return(solve_estimator_sym(dist, as.character(n), est1, est2, m, target))
  D <- ESTIM_DISTS[[dist]]
  if (is.null(D)) stop("Ukendt fordeling.", call. = FALSE)
  if (n < 1 || abs(n - round(n)) > 1e-9) stop("n skal være et helt tal ≥ 1.", call. = FALSE)
  k <- if (identical(D$k, "m")) { if (is.na(m)) stop("Skriv m (antal forsøg i hver Binomial).", call. = FALSE); m } else D$k
  th <- D$th
  vt <- if (dist == "binomial") sprintf("%s p(1 - p)", fmt(m)) else D$var_tex
  Ex_tex <- coef_tex(k, th)
  steps <- list(step(sprintf("Stikprøven %s: \\(X_1, \\dots, X_{%s}\\) uafhængige og %s. Middelværdi og varians af én observation:", book_ref("stikprove"), fmt(n), sub("Exponential\\(λ\\), middelværdien θ = 1/λ", "Exponential med middelværdi \\\\(\\\\theta\\\\)", D$label)),
                     sprintf("E[X_i] = %s, \\qquad \\operatorname{Var}(X_i) = %s", Ex_tex, vt)))
  answers <- list(); out <- list()
  ests <- list(est1, est2); ests <- ests[nzchar(trimws(unlist(ests)))]
  for (j in seq_along(ests)) {
    cf <- estimator_coefs(ests[[j]], n)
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
      step(sprintf("\\(%s = %s\\). Middelværdien er lineær %s:", lab, gsub("+ -", "- ", show_a, fixed = TRUE),
                   book_ref("linearitet")),
           sprintf("E[%s] = \\Big(\\sum a_i\\Big) E[X_1]%s = %s \\cdot %s%s = %s", lab,
                   if (abs(cf$c) > 1e-15) " + c" else "", val_tex(sa), paren(Ex_tex),
                   if (abs(cf$c) > 1e-15) paste0(" + ", val_tex(cf$c)) else "",
                   paste0(coef_tex(k * sa, th), if (abs(cf$c) > 1e-15) paste0(" + ", val_tex(cf$c)) else ""))),
      step(sprintf("Bias %s: \\(B(%s) = E[%s] - %s\\). %s", book_ref("estimator"), lab, lab, th, if (unb) "Den er 0, så estimatoren er unbiased (central)." else "Den er ikke 0, så estimatoren er biased."),
           sprintf("B(%s) = %s", lab, if (unb) "0" else bias_tex)),
      step("Variansen: observationerne er uafhængige, så \\(\\operatorname{Var}(\\sum a_i X_i) = \\sum a_i^2 \\operatorname{Var}(X_i)\\):",
           sprintf("\\operatorname{Var}(%s) = %s \\cdot %s = %s", lab, val_tex(sa2), paren(vt), var_tex)),
      step("MSE er varians plus bias i anden:",
           sprintf("\\operatorname{MSE}(%s) = \\operatorname{Var}(%s) + B(%s)^2 = %s", lab, lab, lab, mse_tex))))
    answers <- c(answers, list(answer(sprintf("B(%s)", lab), if (unb) "0" else bias_tex), answer(sprintf("\\operatorname{MSE}(%s)", lab), mse_tex)))
    out[[j]] <- list(unb = unb, sa2 = sa2, lab = lab)
  }
  if (length(out) == 2) {
    if (out[[1]]$unb && out[[2]]$unb) {
      best <- if (out[[1]]$sa2 <= out[[2]]$sa2) 1 else 2
      steps <- c(steps, list(step(sprintf("Sammenligning: begge er unbiased, så den med mindst varians (og dermed mindst MSE) er bedst. \\(%s\\) har \\(\\sum a_i^2 = %s\\) mod \\(%s\\), så \\(%s\\) er bedst for alle værdier af \\(%s\\).",
                                          out[[best]]$lab, val_tex(out[[best]]$sa2), val_tex(out[[3 - best]]$sa2),
                                          out[[best]]$lab, th))))
      answers <- c(answers, list(answer("\\text{bedst}", out[[best]]$lab, rel = ":")))
    } else {
      steps <- c(steps, list(step("Sammenligning: mindst MSE er bedst. Mindst én er biased, så MSE afhænger af parameteren; sammenlign udtrykkene ovenfor for de relevante værdier.")))
    }
  }
  res <- new_result(answers, steps)
  res$main <- 0
  res
}
