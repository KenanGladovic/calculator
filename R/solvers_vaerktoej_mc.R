# Værktøjer → Multiple choice-tjek: påstandene og dommen ------------------------------------------
#
# Se docs/PLAN_multiple_choice.md. Kenan skriver et scenarie (variable, fordelinger, uafhængighed,
# afledte variable, parametre) og hvert udsagn som en kort påstand. Hver påstand får en dom på
# tre niveauer: "sand" (sikkert sand), "falsk" (sikkert falsk) eller "tvivl", plus "ikke"
# (kan ikke tjekkes, fx fordi den fælles fordeling mangler), "sand_alle" (sand for alle afprøvede
# parameterværdier, ikke et bevis) og "fejl" (udsagnet kan ikke læses).
#
# Scenariet og motorerne (opremsning, analytisk, simulering) ligger i R/motor_mc.R.
# Grundlaget står altid på resultatet. Alle funktioner har præfikset mc_.

MC_Z <- 4          # dommen bruger d ± 4·SE (10 udsagn pr. opgave)

# Dommen på tre niveauer ----------------------------------------------------------------------
# d = venstre − højre, se = usikkerheden på d (0 i de eksakte motorer), delta = tolerance
mc_verdict <- function(d, se, delta, op) {
  if (!is.finite(d)) return("tvivl")
  if (se == 0) {
    eq <- abs(d) <= delta
    ok <- switch(op, "==" = eq, "!=" = !eq, "<" = d < 0 && !eq, "<=" = d < 0 || eq, ">" = d > 0 && !eq,
                 ">=" = d > 0 || eq)
    return(if (ok) "sand" else "falsk")
  }
  lo <- d - MC_Z * se; hi <- d + MC_Z * se
  inside <- lo >= -delta && hi <= delta
  outside <- hi < -delta || lo > delta
  switch(op,
    "==" = if (inside) "sand" else if (outside) "falsk" else "tvivl",
    "!=" = if (outside) "sand" else if (inside) "falsk" else "tvivl",
    "<" = , "<=" = if (hi < -delta) "sand" else if (lo > delta) "falsk" else "tvivl",
    ">" = , ">=" = if (lo > delta) "sand" else if (hi < -delta) "falsk" else "tvivl")
}

# Tolerancen ud fra hvordan påstanden er skrevet: et decimaltal med k decimaler er afrundet
mc_delta_txt <- function(txt) {
  m <- regmatches(txt, gregexpr("(?<![A-Za-z_])[0-9]+\\.([0-9]+)", txt, perl = TRUE))[[1]]
  if (!length(m)) return(NA_real_)
  k <- min(nchar(sub("^[0-9]+\\.", "", m)))
  0.5 * 10^-k
}

# Størrelser ------------------------------------------------------------------------------------
# Indeholder udtrykket "|" (givet)? Inde i P() håndteres det af P selv
mc_has_bar <- function(e) {
  if (!is.call(e)) return(FALSE)
  if (is_fn(e, "|")) return(TRUE)
  if (is_fn(e, "P")) return(FALSE)
  any(vapply(as.list(e)[-1], mc_has_bar, TRUE))
}

MC_QFUNS <- c("E", "Var", "sd", "Cov", "cor", "P", "fraktil", "median")

# Middelværdi i en verden (vægtet eller simuleret med batches)
mc_wmean <- function(x, W) {
  if (W$kind == "enum") return(Q(sum(x * W$w), NULL, "exact: enumeration"))
  b <- vapply(split(x, W$batch), mean, 0)
  Q(mean(x), b, sprintf("simulation, N = %s", mc_fmtN(length(x))))
}

# Erstat mean_n(X, n) med en ny variabel med gennemsnittets fordeling
mc_sub_mean_n <- function(e, ctx) {
  if (!is.call(e)) return(e)
  if (is_fn(e, "mean_n")) {
    sc <- ctx$holder$sc
    v <- as.character(e[[2]]); n <- eval(e[[3]], list2env(sc$pv, parent = baseenv()))
    if (!v %in% names(sc$rvs)) mc_stop(sprintf("mean_n: '%s' must be a variable with a distribution.", v))
    nm <- sprintf(".M_%s_%s", v, n)
    if (is.null(sc$rvs[[nm]])) {
      rv <- mc_mean_rv(sc$rvs[[v]], n)
      if (is.null(rv)) {
        # Ingen eksakt fordeling: simulér gennemsnit, højst ca. 1e7 træk i alt
        base <- sc$rvs[[v]]
        reps <- max(1000, min(1e5, floor(1e7 / n)))
        rv <- list(disc = FALSE, name = "", d = function(x) rep(NA_real_, length(x)),
                   p = function(x) rep(NA_real_, length(x)),
                   q = function(u) rep(NA_real_, length(u)), lo = -Inf, hi = Inf, mean = NA, var = NA,
                   mom = function(k) NA,
                   r = function(k) rowMeans(matrix(base$r(n * k), nrow = k)), simonly = reps)
      }
      sc$rvs[[nm]] <- rv; sc$block_of[[nm]] <- nm
      if (!length(sc$sp$indep)) sc$sp$indep <- list(character())
      for (k in seq_along(sc$sp$indep)) sc$sp$indep[[k]] <- c(sc$sp$indep[[k]], nm)
      ctx$holder$sc <- sc
    }
    return(as.symbol(nm))
  }
  for (i in seq_along(e)[-1]) e[[i]] <- mc_sub_mean_n(e[[i]], ctx)
  e
}

mc_quantity <- function(e, ctx) {
  sc <- ctx$holder$sc
  ctx$sc <- sc
  if (is.numeric(e)) return(Q(e))
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (nm %in% names(sc$pv)) return(Q(sc$pv[[nm]]))
    if (nm %in% c("pi", "Inf")) return(Q(eval(e)))
    if (nm %in% names(sc$rvs) || nm %in% names(sc$sp$derived)) mc_stop(sprintf("'%s' is a random variable. Write e.g. E(%s) or P(%s > 0).", nm, nm, nm))
    mc_stop(sprintf("unknown name '%s'.", nm))
  }
  f <- as.character(e[[1]])
  args <- as.list(e)[-1]
  if (f == "(") return(mc_quantity(args[[1]], ctx))
  if (!f %in% MC_QFUNS) {
    if (!f %in% SAFE_FUNS) mc_stop(sprintf("the function '%s' is not allowed here.", f))
    qs <- lapply(args, mc_quantity, ctx = ctx)
    return(mc_q_combine(function(...) do.call(f, list(...)), qs))
  }
  prep <- function(g) mc_sub_mean_n(mc_expand(g, sc), ctx)
  sc2 <- function() ctx$holder$sc
  # "|" betyder "givet". E, Var og sd givet en hændelse H regnes som E(g · 1_H)/P(H); resten kan ikke tjekkes
  given <- f %in% c("E", "Var", "sd") && is_fn(strip_paren(args[[1]]), "|") && length(strip_paren(args[[1]])) == 3
  if (!given && f != "P" && any(vapply(args, mc_has_bar, TRUE))) {
    mc_uncheck(sprintf("%s(… | …) cannot be checked: \"given\" (|) is only read in P(A | B), E(g | H), Var(g | H) and sd(g | H)", f))
  }
  if (given) {
    gh <- strip_paren(args[[1]]); g <- gh[[2]]; H <- gh[[3]]
    if (mc_has_bar(g) || mc_has_bar(H)) mc_uncheck("only one | (given) can be read in E(g | H).")
    if (f != "E") {
      q2 <- mc_quantity(call("E", call("|", call("^", call("(", g), 2), H)), ctx)
      q1 <- mc_quantity(call("E", gh), ctx)
      r <- mc_q_combine(function(a, b) a - b^2, list(q2, q1))
      return(if (f == "sd") mc_q_combine(sqrt, list(r)) else r)
    }
    den <- mc_quantity(call("P", H), ctx)
    if (den$v <= 0) mc_uncheck("the condition has probability 0.")
    if (!is.null(den$b) && any(den$b * ctx$N / MC_BATCH < 30)) mc_uncheck("the condition is too rare in the simulation. Compute it by hand, or increase N.")
    num <- mc_quantity(call("E", call("*", call("(", g), call("(", H))), ctx)
    return(mc_q_combine(function(a, b) a / b, list(num, den)))
  }
  if (f == "E") {
    g <- prep(args[[1]]); s <- sc2()
    vs <- mc_vars(g, s); mc_need_joint(vs, s)
    W <- mc_enum_world(vs, s)
    if (!is.null(W)) {
      mc_check_dropped(g, vs, s)
      x <- mc_eval(g, W$env)
      if (!all(is.finite(x[W$w > 0]))) mc_numfail()
      return(mc_wmean(x, c(W, list(kind = "enum"))))
    }
    ex <- mc_E_exact(g, s); if (!is.null(ex)) return(ex)
    W <- c(mc_sim_world(vs, s, ctx$N, ctx$seed), list(kind = "sim"))
    return(mc_wmean(mc_eval(g, W$env), W))
  }
  if (f %in% c("Var", "sd")) {
    g <- args[[1]]
    q2 <- mc_quantity(call("E", call("^", call("(", g), 2)), ctx); q1 <- mc_quantity(call("E", g), ctx)
    r <- mc_q_combine(function(a, b) a - b^2, list(q2, q1))
    return(if (f == "sd") mc_q_combine(sqrt, list(r)) else r)
  }
  if (f %in% c("Cov", "cor")) {
    g <- args[[1]]; h <- args[[2]]
    if (!length(mc_vars(mc_expand(g, sc), sc)) || !length(mc_vars(mc_expand(h, sc), sc))) return(Q(0, NULL, "exact: constant"))
    qgh <- mc_quantity(call("E", call("*", call("(", g), call("(", h))), ctx)
    cv <- mc_q_combine(function(a, b, c) a - b * c,
                       list(qgh, mc_quantity(call("E", g), ctx), mc_quantity(call("E", h), ctx)))
    if (f == "Cov") return(cv)
    return(mc_q_combine(function(c, a, b) c / sqrt(a * b),
                        list(cv, mc_quantity(call("Var", g), ctx), mc_quantity(call("Var", h), ctx))))
  }
  if (f == "P") {
    A <- strip_paren(args[[1]])
    if (is_fn(A, "|") && length(A) == 3) {
      AB <- call("&", call("(", A[[2]]), call("(", A[[3]]))
      num <- mc_quantity(call("P", AB), ctx); den <- mc_quantity(call("P", A[[3]]), ctx)
      if (den$v <= 0) mc_uncheck("the condition has probability 0.")
      if (!is.null(den$b) && any(den$b * ctx$N / MC_BATCH < 30)) mc_uncheck("the condition is too rare in the simulation. Compute it by hand, or increase N.")
      return(mc_q_combine(function(a, b) a / b, list(num, den)))
    }
    g <- prep(A); s <- sc2()
    vs <- mc_vars(g, s); mc_need_joint(vs, s)
    W <- mc_enum_world(vs, s)
    if (!is.null(W)) return(mc_wmean(as.numeric(mc_eval(g, W$env)), c(W, list(kind = "enum"))))
    ex <- mc_P_exact(g, s); if (!is.null(ex)) return(ex)
    W <- c(mc_sim_world(vs, s, ctx$N, ctx$seed), list(kind = "sim"))
    return(mc_wmean(as.numeric(mc_eval(g, W$env)), W))
  }
  if (f %in% c("fraktil", "median")) {
    g <- prep(args[[1]]); s <- sc2()
    q <- if (f == "median") 0.5 else as.numeric(mc_quantity(args[[2]], ctx)$v)
    vs <- mc_vars(g, s); mc_need_joint(vs, s)
    if (length(vs) == 1 && identical(strip_paren(g), as.symbol(vs))) return(Q(s$rvs[[vs]]$q(q), NULL, "exact: quantile"))
    nl <- mc_normal_lin(g, s)
    if (!is.null(nl)) return(Q(qnorm(q, nl$mu, sqrt(nl$s2)), NULL, "exact: normal"))
    W <- mc_enum_world(vs, s)
    if (!is.null(W)) {
      x <- mc_eval(g, W$env); o <- order(x); cp <- cumsum(W$w[o])
      return(Q(x[o][which(cp >= q - 1e-12)[1]], NULL, "exact: enumeration"))
    }
    W <- mc_sim_world(vs, s, ctx$N, ctx$seed)
    x <- mc_eval(g, W$env)
    return(Q(quantile(x, q, names = FALSE), vapply(split(x, W$batch), quantile, 0, probs = q, names = FALSE),
             sprintf("simulation, N = %s", ctx$N)))
  }
}

# Fordelingen af et udtryk: eksakt PMF (diskret), normalfordelt, χ², eller NULL
mc_lhs_pmf <- function(g, ctx) {
  s <- ctx$holder$sc
  vs <- mc_vars(g, s); mc_need_joint(vs, s)
  W <- mc_enum_world(vs, s)
  if (is.null(W)) return(NULL)
  x <- round(mc_eval(g, W$env), 10)
  pm <- tapply(W$w, x, sum)
  list(x = as.numeric(names(pm)), p = as.numeric(pm))
}
mc_chisq_k <- function(g, s) {
  terms <- list(); stack <- list(strip_paren(g))
  while (length(stack)) {
    t <- strip_paren(stack[[1]]); stack <- stack[-1]
    if (is_fn(t, "+") && length(t) == 3) { stack <- c(stack, list(t[[2]], t[[3]])); next }
    terms <- c(terms, list(t))
  }
  used <- character()
  for (t in terms) {
    if (!is_fn(t, "^") || !isTRUE(all.equal(as_num(t[[3]]), 2))) return(NULL)
    nl <- mc_normal_lin(t[[2]], s)
    v <- mc_vars(t[[2]], s)
    if (is.null(nl) || length(v) != 1 || v %in% used || abs(nl$mu) > 1e-12 || abs(nl$s2 - 1) > 1e-12) return(NULL)
    used <- c(used, v)
  }
  if (!mc_joint_ok(used, s)) return(NULL)
  length(terms)
}

mc_dist_claim <- function(lhs, rhs, ctx) {
  s <- ctx$holder$sc
  g <- mc_sub_mean_n(mc_expand(lhs, s), ctx); s <- ctx$holder$sc
  C <- mc_build_rv(rhs, s$pv)
  vs <- mc_vars(g, s); mc_need_joint(vs, s)
  out <- function(verdict, basis, why, dist = NA) list(verdict = verdict, basis = basis, why = why, dist = dist)
  # 1. Opremsning
  pm <- mc_lhs_pmf(g, ctx)
  if (!is.null(pm)) {
    if (!C$disc) return(out("falsk", "exact: enumeration",
                            "the left side is discrete, but the claimed distribution is continuous", 1))
    bad <- pm$x[pm$p > 1e-15 & C$d(pm$x) == 0]
    if (length(bad)) return(out("falsk", "exact: enumeration", sprintf("the left side can be %s, which is not in the range of the claimed distribution", fmt_txt(bad[1])), max(pm$p[pm$x %in% bad])))
    xs <- sort(unique(c(pm$x, C$vals)))
    dd <- max(abs(vapply(xs, function(t) sum(pm$p[abs(pm$x - t) < 1e-9]), 0) - C$d(xs)))
    k <- which.max(abs(vapply(xs, function(t) sum(pm$p[abs(pm$x - t) < 1e-9]), 0) - C$d(xs)))
    return(out(if (dd < 1e-9) "sand" else "falsk", "exact: enumeration",
               if (dd < 1e-9) "the PMFs are equal at all points" else sprintf("the PMFs are different, e.g. at %s: %s against %s", fmt_txt(xs[k]),
                                                                            fmt_txt(sum(pm$p[abs(pm$x - xs[k]) < 1e-9])), fmt_txt(C$d(xs[k]))), dd))
  }
  # 2. Normalfordelt
  nl <- mc_normal_lin(g, s)
  if (!is.null(nl)) {
    ok <- identical(C$family, "normal") && abs(C$par$mu - nl$mu) < 1e-9 && abs(C$par$s2 - nl$s2) < 1e-9
    return(out(if (ok) "sand" else "falsk", "exact: linear combination of independent normal variables",
               sprintf("the left side is \\(N(%s, %s)\\)", val_tex(nl$mu), val_tex(nl$s2)), if (ok) 0 else 1))
  }
  # 3. χ²: sum af k kvadrerede uafhængige standardnormale
  k <- mc_chisq_k(g, s)
  if (!is.null(k)) {
    ok <- identical(C$family, "chisq") && abs(C$par$k - k) < 1e-9
    return(out(if (ok) "sand" else "falsk", "exact: sum of squared independent N(0, 1)",
               sprintf("the left side is \\(\\chi^2(%d)\\)", k), if (ok) 0 else 1))
  }
  # 4. Momenter: forkert middelværdi eller varians betyder falsk
  E1 <- tryCatch(mc_E_exact(g, s), error = function(e) NULL); E2 <- tryCatch(mc_E_exact(call("^", call("(", g), 2), s), error = function(e) NULL)
  if (!is.null(E1) && is.finite(E1$v) && is.finite(C$mean) && abs(E1$v - C$mean) > 1e-7 * max(1, abs(C$mean))) {
    return(out("falsk", E1$basis, sprintf("\\(E = %s\\), but the claimed distribution has \\(E = %s\\)", fmt(E1$v), fmt(C$mean)), abs(E1$v - C$mean)))
  }
  if (!is.null(E1) && !is.null(E2) && is.finite(E1$v) && is.finite(E2$v) && is.finite(C$var)) {
    V <- E2$v - E1$v^2
    if (abs(V - C$var) > 1e-7 * max(1, abs(C$var))) return(out("falsk", E2$basis, sprintf("\\(\\operatorname{Var} = %s\\), but the claimed distribution has \\(\\operatorname{Var} = %s\\)", fmt(V), fmt(C$var)), abs(V - C$var)))
  }
  # 5. Én kontinuert variabel: CDF eller PMF i punkter
  if (length(vs) == 1 && !s$rvs[[vs]]$disc && is.null(s$rvs[[vs]]$simonly)) {
    if (C$disc) {
      pts <- C$vals[seq_len(min(60, length(C$vals)))]
      ph <- vapply(pts, function(t) { q <- mc_P_exact(call("==", g, t), s); if (is.null(q)) NA else q$v }, 0)
      if (all(is.finite(ph))) {
        dd <- max(abs(ph - C$d(pts)), 1 - sum(ph) - (1 - sum(C$d(pts))))
        return(out(if (dd < 1e-7) "sand" else "falsk", "exact: one variable",
                   if (dd < 1e-7) "the probabilities agree at all points" else sprintf("e.g. \\(P(= %s) = %s\\) against %s", fmt(pts[which.max(abs(ph - C$d(pts)))]), fmt(ph[which.max(abs(ph - C$d(pts)))]), fmt(C$d(pts)[which.max(abs(ph - C$d(pts)))])), dd))
      }
    } else {
      pts <- C$q(c(0.05, 0.15, 0.3, 0.45, 0.5, 0.6, 0.75, 0.9, 0.97))
      Fh <- vapply(pts, function(t) { q <- mc_P_exact(call("<=", g, t), s); if (is.null(q)) NA else q$v }, 0)
      if (all(is.finite(Fh))) {
        dd <- max(abs(Fh - C$p(pts)))
        return(out(if (dd < 1e-6) "sand" else "falsk", "exact: CDF at 9 points (one variable)",
                   if (dd < 1e-6) "the CDFs are equal at all points checked" else sprintf("the CDFs are different, e.g. \\(F(%s) = %s\\) against %s", fmt(pts[which.max(abs(Fh - C$p(pts)))]), fmt(Fh[which.max(abs(Fh - C$p(pts)))]), fmt(C$p(pts)[which.max(abs(Fh - C$p(pts)))])), dd))
      }
    }
  }
  # 6. Simulering
  N <- if (length(vs) == 1 && !is.null(s$rvs[[vs]]$simonly)) s$rvs[[vs]]$simonly else ctx$N
  W <- mc_sim_world(vs, s, N, ctx$seed)
  x <- mc_eval(g, W$env)
  tol <- 0.005 + 2 / sqrt(N)
  sim_txt <- sprintf("simulation, N = %s", mc_fmtN(N))
  cmp <- sprintf("simulated \\(E = %s,\\ \\operatorname{Var} = %s\\), claimed \\(E = %s,\\ \\operatorname{Var} = %s\\)",
                 fmt(mean(x)), fmt(var(x)), fmt(C$mean), fmt(C$var))
  if (C$disc) {
    tb <- table(round(x, 10)) / N; xv <- as.numeric(names(tb))
    if (any(C$d(xv) == 0 & tb > 2 / sqrt(N))) return(out("falsk", sim_txt, paste("the left side takes values outside the claimed range.", cmp), 1))
    D <- max(abs(as.numeric(tb) - C$d(xv)))
  } else {
    xs <- sort(x)
    D <- max(abs(seq_len(N) / N - C$p(xs)), abs((seq_len(N) - 1) / N - C$p(xs)))
  }
  v <- if (D > tol) "falsk" else if (D + 2 / sqrt(N) <= 0.005) "sand" else "tvivl"
  out(v, sim_txt, sprintf("largest difference between the distributions \\(D = %s\\) (limit %s). %s", fmt(round(D, 5)), fmt(round(tol, 4)), cmp), D)
}

# Prædikater: uafh, samme, kontinuert, diskret, og R(g) == ...
mc_predicate <- function(e, ctx, op = NULL, rhs = NULL) {
  s <- ctx$holder$sc
  f <- as.character(e[[1]])
  out <- function(verdict, basis, why) list(verdict = verdict, basis = basis, why = why)
  if (f == "uafh") {
    g <- mc_expand(e[[2]], s); h <- mc_expand(e[[3]], s)
    v1 <- mc_vars(g, s); v2 <- mc_vars(h, s)
    b1 <- unique(unname(s$block_of[v1])); b2 <- unique(unname(s$block_of[v2]))
    if (!length(intersect(b1, b2)) && mc_joint_ok(c(v1, v2), s)) return(out("sand", "Ugeseddel 9, Sætning A′",
        "functions of different independent variables are independent"))
    vs <- unique(c(v1, v2)); mc_need_joint(vs, s)
    W <- mc_enum_world(vs, s)
    if (is.null(W)) return(out("tvivl", "", "can only be decided by hand for continuous variables that share variables"))
    a <- round(mc_eval(g, W$env), 10); b <- round(mc_eval(h, W$env), 10)
    pa <- tapply(W$w, a, sum); pb <- tapply(W$w, b, sum)
    for (x in names(pa)) for (y in names(pb)) {
      pj <- sum(W$w[a == as.numeric(x) & b == as.numeric(y)])
      if (abs(pj - pa[[x]] * pb[[y]]) > 1e-10) return(out("falsk", "exact: enumeration", sprintf("e.g. \\(P(%s, %s) = %s \\ne %s \\cdot %s\\)", x, y, fmt(pj), fmt(pa[[x]]), fmt(pb[[y]]))))
    }
    return(out("sand", "exact: enumeration", "the joint PMF is the product of the marginals in all cells"))
  }
  if (f == "samme") {
    a <- e[[2]]; b <- e[[3]]
    pa <- mc_lhs_pmf(mc_sub_mean_n(mc_expand(a, s), ctx), ctx); pb <- mc_lhs_pmf(mc_sub_mean_n(mc_expand(b, s), ctx), ctx)
    if (!is.null(pa) && !is.null(pb)) {
      xs <- sort(unique(c(pa$x, pb$x)))
      fa <- vapply(xs, function(t) sum(pa$p[abs(pa$x - t) < 1e-9]), 0); fb <- vapply(xs, function(t) sum(pb$p[abs(pb$x - t) < 1e-9]), 0)
      d <- max(abs(fa - fb))
      return(out(if (d < 1e-9) "sand" else "falsk", "exact: enumeration", if (d < 1e-9) "the PMFs are equal" else sprintf("the PMFs are different, e.g. at %s: %s against %s", fmt_txt(xs[which.max(abs(fa - fb))]), fmt_txt(fa[which.max(abs(fa - fb))]), fmt_txt(fb[which.max(abs(fa - fb))]))))
    }
    na <- mc_normal_lin(mc_expand(a, s), s); nb <- mc_normal_lin(mc_expand(b, s), s)
    if (!is.null(na) && !is.null(nb)) {
      ok <- abs(na$mu - nb$mu) < 1e-9 && abs(na$s2 - nb$s2) < 1e-9
      return(out(if (ok) "sand" else "falsk", "exact: normal",
                 sprintf("\\(N(%s, %s)\\) and \\(N(%s, %s)\\)", fmt(na$mu), fmt(na$s2), fmt(nb$mu), fmt(nb$s2))))
    }
    ma <- mc_quantity(call("E", a), ctx); mb <- mc_quantity(call("E", b), ctx)
    va <- mc_quantity(call("Var", a), ctx); vb <- mc_quantity(call("Var", b), ctx)
    if (is.null(ma$b) && is.null(mb$b) && abs(ma$v - mb$v) > 1e-7) return(out("falsk", ma$basis,
        sprintf("the means are different: %s against %s", fmt(ma$v), fmt(mb$v))))
    if (is.null(va$b) && is.null(vb$b) && abs(va$v - vb$v) > 1e-7) return(out("falsk", va$basis,
        sprintf("the variances are different: %s against %s", fmt(va$v), fmt(vb$v))))
    return(out("tvivl", "",
               "same mean and variance, but the distributions can still be different. Check by hand"))
  }
  if (f %in% c("kontinuert", "diskret")) {
    g <- mc_sub_mean_n(mc_expand(e[[2]], s), ctx); s <- ctx$holder$sc
    vs <- mc_vars(g, s)
    if (all(vapply(vs, function(v) s$rvs[[v]]$disc, logical(1)))) {
      return(out(if (f == "diskret") "sand" else "falsk", "exact",
                 "all variables in the expression are discrete, so the expression is discrete"))
    }
    mc_need_joint(vs, s)
    if (length(vs) == 1 && identical(strip_paren(g), as.symbol(vs))) {
      return(out(if (f == "kontinuert") "sand" else "falsk", "exact", sprintf("%s has a PDF", vs)))
    }
    W <- mc_sim_world(vs, s, min(ctx$N, 1e5), ctx$seed)
    x <- mc_eval(g, W$env); nu <- length(unique(round(x, 12)))
    if (nu >= 0.99 * length(x)) return(out(if (f == "kontinuert") "sand" else "falsk", "simulation, 100,000 outcomes",
                                           "no repeated values, so there are no points with positive probability"))
    if (nu <= 0.01 * length(x)) return(out(if (f == "diskret") "sand" else "falsk", "simulation, 100,000 outcomes",
                                           sprintf("only %d different values", nu)))
    return(out("tvivl", "simulation",
               "both repeated and different values. Check by hand whether there are points with positive probability"))
  }
  if (f == "R") {
    g <- mc_sub_mean_n(mc_expand(e[[2]], s), ctx); s <- ctx$holder$sc
    vs <- mc_vars(g, s); mc_need_joint(vs, s)
    # En variabel for sig selv med uendelig værdimængde {from, from + 1, …}
    from <- if (length(vs) == 1 && identical(strip_paren(g), as.symbol(vs))) s$rvs[[vs]]$from
    dots <- function(a) sprintf("\\(R = \\{%s, \\ldots\\}\\)", paste(fmt(a + 0:2), collapse = ", "))
    if (is_fn(rhs, "set_open")) {
      want <- as.numeric(eval(as.call(c(as.symbol("c"), as.list(rhs)[-1])), baseenv()))
      by <- diff(want)
      if (!length(by) || any(abs(by - by[1]) > 1e-9) || abs(by[1]) < 1e-9) {
        mc_stop("write at least two numbers with the same distance before the dots, e.g. {1, 2, 3, ...}.")
      }
      if (!is.null(from)) {
        ok <- by[1] == 1 && want[1] == from
        return(out(if ((op == "==") == ok) "sand" else "falsk", "exact", dots(from)))
      }
      pm <- mc_lhs_pmf(g, ctx)
      if (is.null(pm)) return(out("tvivl", "", "the range cannot be listed. Find it by hand"))
      if (all(vapply(vs, function(v) is.null(s$rvs[[v]]$from), TRUE))) {
        return(out(if (op == "==") "falsk" else "sand", "exact", "the range is finite"))
      }
      # Én værdi uden for mængden er et modbevis. Findes ingen, er mængden ikke vist
      got <- pm$x[pm$p > 1e-15]; k <- (got - want[1]) / by[1]
      bad <- got[k < -1e-9 | abs(k - round(k)) > 1e-9]
      if (length(bad)) return(out(if (op == "==") "falsk" else "sand", "exact: enumeration",
                                  sprintf("the value \\(%s\\) is possible, but it is not in the set", fmt(bad[1]))))
      return(out("tvivl", "", "all the values found are in the set. Check by hand that every number in the set is possible"))
    }
    if (is_fn(rhs, "set")) {
      if (!is.null(from)) return(out(if (op == "==") "falsk" else "sand", "exact", paste("the range is infinite:", dots(from))))
      want <- sort(as.numeric(eval(as.call(c(as.symbol("c"), as.list(rhs)[-1])), baseenv())))
      pm <- mc_lhs_pmf(g, ctx)
      if (is.null(pm)) return(out("falsk", "", "the expression is not discrete with a finite range"))
      got <- sort(pm$x[pm$p > 1e-15])
      ok <- length(got) == length(want) && all(abs(got - want) < 1e-9)
      return(out(if ((op == "==") == ok) "sand" else "falsk", "exact: enumeration",
                 sprintf("\\(R = \\{%s\\}\\)", paste(fmt(got), collapse = ", "))))
    }
    if (is_fn(rhs, "interval")) {
      a <- eval(rhs[[2]], baseenv()); b <- eval(rhs[[3]], baseenv())
      if (length(vs) && all(vapply(vs, function(v) s$rvs[[v]]$disc, logical(1)))) {
        return(out(if (op == "==") "falsk" else "sand", "exact",
                   paste("all variables in the expression are discrete, so the range is a set of points, not an interval.",
                         "An infinite set is written R(X) == {1, 2, 3, ...}")))
      }
      if (length(vs) == 1 && !s$rvs[[vs]]$disc) {
        rv <- s$rvs[[vs]]
        lo <- if (is.finite(rv$lo)) rv$lo else rv$q(1e-12); hi <- if (is.finite(rv$hi)) rv$hi else rv$q(1 - 1e-12)
        xs <- seq(lo, hi, length.out = 20001); y <- mc_eval(g, setNames(list(xs), vs))
        glo <- min(y); ghi <- max(y)
        if (!is.finite(rv$lo) && identical(strip_paren(g), as.symbol(vs))) glo <- -Inf
        if (!is.finite(rv$hi) && identical(strip_paren(g), as.symbol(vs))) ghi <- Inf
        same <- function(u, v) (is.infinite(u) && is.infinite(v) && sign(u) == sign(v)) || (is.finite(u) && is.finite(v) && abs(u - v) < 1e-6 * max(1, abs(v)))
        ok <- same(glo, a) && same(ghi, b)
        return(out(if ((op == "==") == ok) "sand" else "falsk", "exact: one variable",
                   sprintf("the range is from %s to %s", fmt(glo), fmt(ghi))))
      }
      return(out("tvivl", "", "the range can only be found for one continuous variable"))
    }
    mc_stop("R(…) is compared with {0, 1, 2}, {1, 2, 3, ...} or the interval (a, b).")
  }
  mc_stop(sprintf("unknown predicate '%s'.", f))
}

# Én påstand ------------------------------------------------------------------------------------
mc_preprocess <- function(txt) {
  t <- trimws(txt)
  t <- gsub("≤", "<=", t, fixed = TRUE); t <- gsub("≥", ">=", t, fixed = TRUE); t <- gsub("≠", "!=", t, fixed = TRUE)
  # Påstandene må skrives på engelsk eller dansk: or/eller, and/og, independent/uafh, same/samme, …
  t <- gsub("\\b(eller|or)\\b", "||", t, perl = TRUE)
  t <- gsub("\\b(og|and)\\b", "&&", t, perl = TRUE)
  t <- gsub("\\bindependent\\(", "uafh(", t, perl = TRUE)
  t <- gsub("\\bsame\\(", "samme(", t, perl = TRUE)
  t <- gsub("\\bcontinuous\\(", "kontinuert(", t, perl = TRUE)
  t <- gsub("\\bdiscrete\\(", "diskret(", t, perl = TRUE)
  t <- gsub("\\bquantile\\(", "fraktil(", t, perl = TRUE)
  # Andre stavemåder (kun foran en parentes, så variabelnavne som var eller corr ikke røres)
  t <- gsub("\\bcov\\(", "Cov(", t, perl = TRUE)
  t <- gsub("\\b(Cor|corr|Corr)\\(", "cor(", t, perl = TRUE)
  t <- gsub("\\bSD\\(", "sd(", t, perl = TRUE)
  t <- gsub("\\b(var|VAR)\\(", "Var(", t, perl = TRUE)
  t <- mc_square_brackets(t)
  # {1, 2, 3, ...} er en uendelig mængde. Prikkerne kan også være … eller . . . (kopieret fra PDF'en)
  t <- gsub("\\{([^}]*?),?\\s*(…|\\.\\s*\\.\\s*\\.)\\s*\\}", "set_open(\\1)", t, perl = TRUE)
  t <- gsub("\\{([^}]*)\\}", "set(\\1)", t, perl = TRUE)
  t <- sub("(R\\([^)]*\\)\\s*(==|!=)\\s*)\\(([^(),]+),([^()]+)\\)\\s*$", "\\1interval(\\3,\\4)", t, perl = TRUE)
  t
}

# E[...] og P[...] → E(...) og P(...). Den tilhørende ] findes ved at tælle klammer
mc_square_brackets <- function(t) {
  repeat {
    m <- regexpr("(?<![A-Za-z0-9_.])(E|P)\\[", t, perl = TRUE)
    if (m < 0) return(t)
    open <- m + attr(m, "match.length") - 1
    ch <- strsplit(t, "")[[1]]
    depth <- 0; close <- NA
    for (k in open:length(ch)) {
      if (ch[k] == "[") depth <- depth + 1
      if (ch[k] == "]") { depth <- depth - 1; if (depth == 0) { close <- k; break } }
    }
    if (is.na(close)) return(t)
    ch[open] <- "("; ch[close] <- ")"
    t <- paste(ch, collapse = "")
  }
}

# Påstanden som R-udtryk. Et enkelt = øverst (Cov(U, V) = 0) betyder ==
mc_claim_lang <- function(txt) {
  e <- str2lang(mc_preprocess(txt))
  if (is.call(e) && identical(e[[1]], as.name("="))) e[[1]] <- as.name("==")
  e
}

mc_eval_claim <- function(txt, sc_list, ctx0) {
  e <- tryCatch(mc_claim_lang(txt),
                error = function(err) mc_stop("cannot read the claim. Check brackets and signs such as == and <=."))
  f <- if (is.call(e)) as.character(e[[1]]) else ""
  eval_one <- function(sc) {
    ctx <- ctx0; ctx$holder <- new.env(); ctx$holder$sc <- sc
    if (f == "~") return(c(mc_dist_claim(e[[2]], e[[3]], ctx), list(lhs = NA, rhs = NA, se = 0)))
    if (f %in% c("uafh", "samme", "kontinuert", "diskret")) return(c(mc_predicate(e, ctx), list(lhs = NA, rhs = NA, se = 0, dist = NA)))
    if (f %in% c("==", "!=", "<", "<=", ">", ">=")) {
      if (is_fn(e[[2]], "R")) return(c(mc_predicate(e[[2]], ctx, f, e[[3]]),
                                       list(lhs = NA, rhs = NA, se = 0, dist = NA)))
      L <- mc_quantity(e[[2]], ctx); R <- mc_quantity(e[[3]], ctx)
      d <- mc_q_combine(function(a, b) a - b, list(L, R))
      if (!is.finite(d$v)) mc_numfail()
      se <- if (is.null(d$b)) 0 else sd(d$b) / sqrt(MC_BATCH)
      # Tolerancen kommer kun fra en side, der er et rent decimaltal (fx 0.57 eller 0.9)
      num_side <- Filter(function(z) is.numeric(z) || (is_fn(z, "-") && length(z) == 2 && is.numeric(z[[2]])),
                         list(e[[2]], e[[3]]))
      dl <- if (length(num_side)) mc_delta_txt(deparse1(num_side[[1]])) else NA
      sim <- !is.null(d$b)
      num <- grepl("numerical", d$basis)
      delta <- if (!is.na(dl)) dl else if (sim) 0.001 * max(1, abs(R$v)) else if (num) 1e-7 * max(1, abs(R$v)) else 1e-9 * max(1, abs(R$v))
      v <- mc_verdict(d$v, se, delta, f)
      return(list(verdict = v, basis = d$basis, why = "", lhs = L$v, rhs = R$v, se = se, dist = abs(d$v)))
    }
    mc_stop("a claim must be a comparison (==, <, …), a distribution claim (~) or a predicate (independent, same, continuous, discrete).")
  }
  # Parametre: afprøv faste værdier
  numfail_one <- function(err) list(verdict = "tvivl", basis = "", why = sprintf("%s, so the value cannot be decided", conditionMessage(err)), lhs = NA, rhs = NA, se = 0, dist = NA)
  if (length(sc_list) == 1) return(c(tryCatch(eval_one(sc_list[[1]]$sc), mc_numfail = numfail_one), list(param = NULL)))
  res <- lapply(sc_list, function(x) tryCatch(c(eval_one(x$sc), list(pv = x$label)),
    mc_uncheckable = function(err) list(verdict = "ikke", why = conditionMessage(err), pv = x$label, basis = ""),
    mc_numfail = function(err) list(verdict = "numfail", why = conditionMessage(err), pv = x$label, basis = "",
                                    lhs = NA, rhs = NA)))
  vs <- vapply(res, `[[`, "", "verdict")
  big <- isTRUE(attr(sc_list, "big"))
  # "n large" betyder grænsen n → ∞: i en sammenligning tæller kun n ≥ 1000. De små n vises stadig i tabellen
  lim <- big && f != "~"
  use <- if (lim) vapply(sc_list, function(x) all(unlist(x$sc$pv[attr(sc_list, "bigp")]) >= 1000), TRUE) else rep(TRUE, length(vs))
  # Kombinationer, hvor tallene er for store eller små til R, tæller hverken for eller imod
  nf <- vs == "numfail"
  nf_txt <- if (any(nf)) sprintf(". %d of %d combinations could not be computed precisely (the numbers are too large or too small for R) and are skipped", sum(nf), length(vs)) else ""
  if (any(nf) && !all(nf)) { res <- res[!nf]; vs <- vs[!nf]; use <- use[!nf] }
  rows <- data.frame(check.names = FALSE, "Value" = vapply(res, `[[`, "", "pv"), "Dom" = MC_VERDICT_TXT[vs],
                     "Left" = vapply(res, function(r) if (is.numeric(r$lhs) && is.finite(r$lhs)) fmt_txt(r$lhs) else "", ""),
                     "Right" = vapply(res, function(r) if (is.numeric(r$rhs) && is.finite(r$rhs)) fmt_txt(r$rhs) else "", ""))
  lim_txt <- ""
  if (lim && any(use)) {
    res <- res[use]; vs <- vs[use]
    lim_txt <- ". The parameter is large, so only the values from 1000 and up count (the limit); the smaller values are shown in the table"
  }
  first <- res[[1]]
  if (big && f == "~") {
    dd <- vapply(res, function(r) as.numeric(r$dist %||% NA), 0)
    rows[["Distance"]] <- fmt_txt(dd)
    trend <- all(is.finite(dd)) && all(diff(dd) <= 1e-12) && dd[length(dd)] < 1e-2
    return(list(verdict = if (trend) "sand_alle" else "falsk", basis = first$basis, lhs = NA, rhs = NA, se = 0,
                why = if (trend) "the distance between the distributions decreases to 0 as n grows (not a proof)" else "the distance does not tend to 0 as n grows", param = rows))
  }
  if (any(vs == "falsk")) {
    k <- which(vs == "falsk")[1]
    return(list(verdict = "falsk", basis = res[[k]]$basis, lhs = res[[k]]$lhs, rhs = res[[k]]$rhs,
                se = res[[k]]$se %||% 0,
                why = sprintf("modeksempel: falsk for %s%s", res[[k]]$pv, lim_txt), param = rows))
  }
  if (all(vs == "sand")) {
    pvs <- vapply(res, `[[`, "", "pv")
    shown <- if (length(pvs) > 8) sprintf("%s, … i alt %d kombinationer", paste(pvs[1:6], collapse = "; "),
                                          length(pvs)) else paste(pvs, collapse = "; ")
    return(list(verdict = "sand_alle", basis = first$basis, lhs = NA, rhs = NA, se = 0,
                why = sprintf("true for all values tried (%s). It is not a proof%s%s", shown, nf_txt, lim_txt),
                param = rows))
  }
  list(verdict = "tvivl", basis = first$basis, lhs = NA, rhs = NA, se = 0,
       why = paste0("not true for all values tried, see the table", lim_txt), param = rows)
}

MC_VERDICT_TXT <- c(sand = "certainly true", falsk = "certainly false", tvivl = "uncertain", ikke = "cannot be checked",
                    sand_alle = "true for all values tried", fejl = "cannot be read",
                    numfail = "cannot be computed precisely")

# Påstandene skrevet én pr. linje, evt. med nummer: "3: fraktil(Z, 0.5) == 0"
mc_parse_claims <- function(text) {
  L <- mc_lines(text)
  lapply(seq_along(L), function(i) {
    # Nummeret må være et tal eller et bogstav (opgave a, b, c …), fx "3:", "(3)", "a:" eller "b)"
    m <- regmatches(L[i], regexec("^\\(?([0-9]+|[a-zæøå])\\)?\\s*[:.)]\\s*(.*)$", L[i]))[[1]]
    if (length(m)) list(nr = m[2], txt = m[3]) else list(nr = as.character(i), txt = L[i])
  })
}

# Påstanden som TeX: E[g], Var(g), P(A | B), "eller" and"og", ~
mc_tex <- function(e) {
  if (!is.call(e)) return(to_tex(e))
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  bin <- c("==" = "=", "!=" = "\\ne", "<" = "<", "<=" = "\\le", ">" = ">", ">=" = "\\ge", "~" = "\\sim")
  if (f %in% names(bin) && length(a) == 2) return(paste(mc_tex(a[[1]]), bin[[f]], mc_tex(a[[2]])))
  if (f == "||") return(paste(mc_tex(a[[1]]), "\\text{ or }", mc_tex(a[[2]])))
  if (f %in% c("&&", "&")) return(paste(mc_tex(a[[1]]), "\\text{ and }", mc_tex(a[[2]])))
  if (f == "|") return(paste(mc_tex(a[[1]]), "\\mid", mc_tex(a[[2]])))
  if (f == "E") return(sprintf("E[%s]", mc_tex(a[[1]])))
  if (f %in% c("Var", "Cov")) return(sprintf("\\operatorname{%s}(%s)", f, paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "cor") return(sprintf("\\rho(%s)", paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "P") return(sprintf("P(%s)", mc_tex(a[[1]])))
  if (f == "mean_n") return(sprintf("\\bar %s_{%s}", mc_tex(a[[1]]), mc_tex(a[[2]])))
  # Fordelinger på højre side af ~
  dn <- c(chisq = "\\chi^2", bernoulli = "\\text{Bernoulli}", binomial = "\\text{Binomial}",
          geometric = "\\text{Geometric}", pascal = "\\text{Pascal}",
          poisson = "\\text{Poisson}", uniform = "\\text{Uniform}", exponential = "\\text{Exponential}",
          gamma = "\\text{Gamma}", n = "N", normal = "N", t = "t")
  if (tolower(f) %in% names(dn)) return(sprintf("%s(%s)", dn[[tolower(f)]], paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "set") return(sprintf("\\{%s\\}", paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "set_open") return(sprintf("\\{%s, \\ldots\\}", paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "interval") return(sprintf("(%s, %s)", mc_tex(a[[1]]), mc_tex(a[[2]])))
  # De interne danske navne skrives med de engelske ord, der står i påstanden
  shown <- c(fraktil = "quantile", median = "median", uafh = "independent", samme = "same distribution",
             kontinuert = "continuous", diskret = "discrete", R = "R", sd = "sd")
  if (f %in% names(shown)) {
    nm <- if (f %in% c("R", "sd", "median")) sprintf("\\operatorname{%s}", shown[[f]]) else sprintf("\\text{%s}", shown[[f]])
    return(sprintf("%s(%s)", nm, paste(vapply(a, mc_tex, ""), collapse = ", ")))
  }
  if (f %in% c("+", "-", "*", "/", "^", "(") || f %in% SAFE_FUNS) {
    # Erstat indre MC-kald med pladsholdere, så to_tex kan formatere resten
    holders <- list(); k <- 0
    rep_calls <- function(x) {
      if (!is.call(x)) return(x)
      g <- as.character(x[[1]])
      if (g %in% c(MC_QFUNS, "mean_n", "||", "&&", "|")) { k <<- k + 1; nm <- sprintf("zzmc%d", k); holders[[nm]] <<- mc_tex(x); return(as.symbol(nm)) }
      for (i in seq_along(x)[-1]) x[[i]] <- rep_calls(x[[i]])
      x
    }
    t <- to_tex(rep_calls(e))
    for (nm in names(holders)) t <- gsub(nm, holders[[nm]], t, fixed = TRUE)
    return(t)
  }
  to_tex(e)
}

# Hele tjekket ----------------------------------------------------------------------------------
solve_mc <- function(scenario, claims_txt, N = 1e6, seed = 1) {
  # "events: A, B, C" vælger motoren for hændelser (R/solvers_vaerktoej_mc_haendelser.R)
  if (mc_is_events(scenario)) return(solve_mc_events(scenario, claims_txt))
  # "markov:" vælger motoren for Markovkæder (R/solvers_vaerktoej_mc_markov.R)
  if (mc_is_markov(scenario)) return(solve_mc_markov(scenario, claims_txt))
  sp <- mc_parse_scenario(mc_greek(norm_math(scenario)))
  claims <- mc_parse_claims(mc_greek(norm_math(claims_txt)))
  if (!length(claims)) mc_stop("Write at least one statement.")
  t0 <- Sys.time()
  pnames <- names(sp$params)
  dist_params <- unique(unlist(lapply(sp$dists, function(d) intersect(all.vars(d), pnames))))
  undeclared <- setdiff(unique(unlist(lapply(sp$dists, function(d) setdiff(all.vars(d), c("x", "pi", "Inf"))))), pnames)
  if (length(undeclared)) mc_stop(sprintf("'%s' is used in a distribution, but is not a parameter. Write e.g. \"parameter %s > 0\".", undeclared[1], undeclared[1]))
  base <- if (!length(dist_params)) mc_build(sp)
  # Alle kombinationer af parameterværdier (byg fordelingerne én gang pr. kombination)
  combos <- if (length(pnames)) expand.grid(lapply(sp$params, function(k) PARAM_VALUES[[k]]), KEEP.OUT.ATTRS = FALSE) else NULL
  built <- list()
  get_sc <- function(i) {
    key <- as.character(i)
    if (is.null(built[[key]])) built[[key]] <<- list(sc = mc_build(sp, as.list(combos[i, , drop = FALSE])),
                                                   label = paste(sprintf("%s = %s", pnames, vapply(combos[i, , drop = FALSE], function(v) fmt_txt(v), "")), collapse = ", "))
    built[[key]]
  }
  ctx0 <- list(N = N, seed = seed)
  results <- list(); steps <- list(); rows <- list()
  sp_names <- c(names(sp$dists), unlist(lapply(sp$tables, `[[`, "vars")), names(sp$derived))
  # Variablene i påstanden, også dem i de afledte variable, den bruger (så s i U = s*X - Y afprøves med værdier)
  claim_vars <- function(e) {
    v <- all.vars(e)
    repeat {
      nv <- unique(c(v, unlist(lapply(sp$derived[intersect(v, names(sp$derived))], all.vars))))
      if (length(nv) == length(v)) return(v)
      v <- nv
    }
  }
  for (cl in claims) {
    r <- tryCatch({
      e <- tryCatch(mc_claim_lang(cl$txt),
                    error = function(err) mc_stop("cannot read the claim. Check brackets and signs such as == and <=."))
      used <- intersect(claim_vars(e), pnames)
      # Parametre i de fordelinger, påstanden bruger
      dep <- unique(c(used, unlist(lapply(sp$dists, function(d) intersect(all.vars(d), pnames)))))
      dep <- intersect(dep, pnames)
      unknown <- setdiff(all.vars(e), c(sp_names, pnames, "pi", "Inf", "x"))
      if (length(unknown)) mc_stop(sprintf("unknown variable %s. It must be in the scenario.", unknown[1]))
      if (!length(dep)) {
        lst <- list(list(sc = base, label = ""))
      } else {
        idx <- seq_len(nrow(combos))
        # Kun forskellige værdier af de parametre, der bruges
        keyv <- apply(combos[, dep, drop = FALSE], 1, paste, collapse = "|")
        idx <- idx[!duplicated(keyv)]
        lst <- lapply(idx, get_sc)
        attr(lst, "big") <- any(sp$params[dep] == "big")
        attr(lst, "bigp") <- dep[sp$params[dep] == "big"]
      }
      res <- mc_eval_claim(cl$txt, lst, ctx0)
      c(res, list(tex = mc_tex(e)))
    }, mc_uncheckable = function(err) list(verdict = "ikke", why = conditionMessage(err), basis = "", lhs = NA, rhs = NA, se = 0, tex = tryCatch(mc_tex(mc_claim_lang(cl$txt)), error = function(e) NULL)),
       mc_error = function(err) list(verdict = "fejl", why = conditionMessage(err), basis = "", lhs = NA, rhs = NA,
                                     se = 0, tex = NULL),
       error = function(err) list(verdict = "fejl", why = sprintf("the statement could not be computed (%s)", conditionMessage(err)), basis = "", lhs = NA, rhs = NA, se = 0, tex = NULL))
    r$nr <- cl$nr; r$txt <- cl$txt
    results[[length(results) + 1]] <- r
    num <- function(v) if (is.numeric(v) && length(v) == 1 && is.finite(v)) fmt_txt(v) else ""
    rows[[length(rows) + 1]] <- data.frame(check.names = FALSE, "Nr" = cl$nr, "Claim" = cl$txt,
                                           "Left" = num(r$lhs), "Right" = num(r$rhs),
                                           "± 4·SE" = if (isTRUE(r$se > 0)) fmt_txt(MC_Z * r$se) else "",
                                           "Dom" = MC_VERDICT_TXT[[r$verdict]], "Basis" = r$basis %||% "")
    vals <- if (is.numeric(r$lhs) && is.finite(r$lhs)) sprintf(" Left side \\(= %s\\), right side \\(= %s\\)%s.", fmt(r$lhs), fmt(r$rhs), if (isTRUE(r$se > 0)) sprintf(", uncertainty \\(\\pm %s\\)", fmt(MC_Z * r$se)) else "") else ""
    why <- if (nzchar(r$why %||% "")) paste0(" ", toupper(substr(r$why, 1, 1)), substring(r$why, 2), if (grepl("[.)]$", r$why)) "" else ".") else ""
    hint <- switch(r$verdict, tvivl = " Compute it exactly by hand, or increase N.", ikke = "", fejl = "", "")
    # Trinnenes nummer er listens; opgavens nummer skrives kun, når det er et andet
    pre <- if (cl$nr != as.character(length(steps) + 1)) sprintf("Statement (%s): ", cl$nr) else ""
    v_txt <- MC_VERDICT_TXT[[r$verdict]]
    if (!nzchar(pre)) v_txt <- paste0(toupper(substr(v_txt, 1, 1)), substring(v_txt, 2))
    steps[[length(steps) + 1]] <- step(sprintf("%s%s%s%s%s%s", pre, v_txt, if (nzchar(r$basis %||% "")) sprintf(" (%s).", r$basis) else ".", vals, why, hint), r$tex)
  }
  tab <- do.call(rbind, rows)
  attr(tab, "align") <- "left"
  pick <- function(v) { nrs <- vapply(results, `[[`, "", "nr")[vapply(results, `[[`, "", "verdict") %in% v]; if (length(nrs)) paste(sprintf("(%s)", nrs), collapse = ", ") else "none" }
  # Med en ukendt parameter er de sande udsagn "true for all values tried". Så vises "Certainly true" kun,
  # hvis nogle udsagn er sikkert sande, så svaret ikke ser ud til at være "none"
  vs_all <- vapply(results, `[[`, "", "verdict")
  answers <- if (any(vs_all == "sand") || !any(vs_all == "sand_alle"))
    list(answer("\\text{Certainly true}", sprintf("\\text{%s}", pick("sand")), rel = ":")) else list()
  if (any(vs_all == "sand_alle")) answers <- c(answers,
      list(answer("\\text{True for all values tried}", sprintf("\\text{%s}", pick("sand_alle")), rel = ":")))
  answers <- c(answers, list(answer("\\text{Certainly false}", sprintf("\\text{%s}", pick("falsk")), rel = ":")))
  if (any(vapply(results, `[[`, "", "verdict") %in% c("tvivl", "ikke", "fejl"))) {
    answers <- c(answers,
                 list(answer("\\text{Decide yourself}", sprintf("\\text{%s}", pick(c("tvivl", "ikke", "fejl"))), rel = ":")))
  }
  extra <- lapply(sp$tables, function(tb) list(title = sprintf("The joint table as read, with marginals: (%s, %s)", tb$vars[1], tb$vars[2]),
                                               df = mc_table_df(tb)))
  for (r in results) if (!is.null(r$param)) extra <- c(extra, list(list(title = sprintf("Statement (%s) for each parameter value", r$nr), df = r$param)))
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  res <- new_result(answers, steps, table = tab,
    notes = list(sprintf("Answer in the exam with the %s, e.g. \"%s\". Statements under \"Decide yourself\" must be assessed by hand. Simulations use seed %s and N = %s (%s seconds).",
                         if (any(vs_all == "sand_alle")) "certainly true ones and those true for all values tried" else "certainly true ones",
                         pick(c("sand", "sand_alle")), seed, mc_fmtN(N), fmt_txt(round(elapsed, 1)))),
    code = c(sprintf("set.seed(%s); N <- %s", seed, format(N, scientific = FALSE)),
             "# Simulate the variables in the scenario, e.g. x <- rnorm(N, 2, 3), and check a statement such as mean(x^2)"))
  res$mc <- results
  res$extra <- extra
  res$main <- 0
  res$table_caption <- "Each statement with the left and right side, the uncertainty (± 4·SE, only for simulation), the verdict and the basis. Exact engines never give \"uncertain\" because of uncertainty."
  res
}
