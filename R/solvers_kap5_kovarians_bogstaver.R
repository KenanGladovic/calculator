# Kovarians med bogstaver som parametre, fx X, Y ~ Exponential(λ): Cov(2X - Y, (X - Y)²) = 2/λ³ -------------
#
# solve_cov_letters() kaldes af solve_cov(), når et parameterfelt indeholder et bogstav. U og V er polynomier i
# x og y (mp_of), og momenterne er polynomier i parametrene (dist_moment i R/utils_dists.R). Kovariansen deles op
# med linearitet: Cov(U, V) = Σ uᵢ vⱼ Cov(Mᵢ, Nⱼ), hvor Mᵢ og Nⱼ er led som X og XY². Formlerne sammenlignes altid
# med talberegningen i solve_cov() for fem tilfældige, gyldige parameterværdier; passer de ikke, vises ingen formel.

# Et led som X^{2}Y ud fra eksponenterne, og produktet af middelværdier E[X^{2}]E[Y] (ens faktorer som potens)
mon_tex <- function(p, VARS) paste(vapply(which(p > 0), function(i) paste0(VARS[i], if (p[i] > 1) sprintf("^{%d}", p[i])), ""), collapse = "")
mean_factors <- function(ps) unlist(lapply(ps, function(p) sprintf("%d %d", which(p > 0), p[p > 0])))
fac_pow_tex <- function(x, wrap) {
  u <- unique(x); n <- vapply(u, function(s) sum(x == s), 0)
  ifelse(n > 1, sprintf(if (wrap) "\\left(%s\\right)^{%d}" else "%s^{%d}", u, n), u)
}

solve_cov_letters <- function(U_txt, V_txt, dists, value = "") {
  vars <- names(dists); VARS <- toupper(vars); nv <- length(vars)
  lang <- lapply(c(U = U_txt, V = V_txt), function(t) parse_safe(t, vars))
  L <- unique(unlist(lapply(dists, function(d) if (d$kind == "sym") unlist(lapply(d$E, all.vars)))))
  cond <- param_conditions(dists)
  vals <- read_param_values(value, L, cond)
  nums <- function(v) lapply(dists, function(d) if (d$kind == "sym") list(kind = "dist", dist = d$dist, P = param_values(d, v)) else d)
  poly <- tryCatch(lapply(lang, mp_of, vars = vars), error = function(e) NULL)
  if (is.null(poly)) {
    if (is.null(vals)) {
      k <- which(vapply(lang, function(e) is.null(tryCatch(mp_of(e, vars), error = function(x) NULL)), TRUE))[1]
      stop(sprintf("%s = %s is not a polynomial in %s, so the covariance cannot be written with letters here. Write a number in Value of the parameter, e.g. %s, and the page computes it as a number.",
                   names(lang)[k], c(U_txt, V_txt)[k], paste(vars, collapse = " and "), paste(sprintf("%s = 3", vapply(L, param_txt, "")), collapse = ", ")), call. = FALSE)
    }
    return(cov_by_integrals(lang, c(U_txt, V_txt), nums(vals), vals))
  }
  mU <- poly$U; mV <- poly$V
  # Navnene, som de er tastet: (X - Y)^2, ikke ganget ud
  up <- setNames(lapply(VARS, as.name), vars)
  tx <- vapply(lang, function(e) gsub("([XYZ]) \\\\cdot (?=[XYZ])", "\\1", gsub("\\{([XYZ])\\}", "\\1", to_tex(do.call(substitute, list(e, up)))), perl = TRUE), "")
  Ut <- tx[["U"]]; Vt <- tx[["V"]]
  cov_tex <- function(a, b) sprintf("\\operatorname{Cov}(%s,\\ %s)", a, b)
  facs <- param_factors(dists, L)
  show <- function(a) lp_tex(a, L, facs)
  in_prod <- function(a) { t <- show(a); if (length(lp_clean(a)) > 1 && grepl(" [+-] ", gsub("\\([^()]*\\)|\\{[^{}]*\\}", "", t)) || startsWith(t, "-")) sprintf("\\left(%s\\right)", t) else t }

  # Momenterne med bogstaver (husker de udregnede), og middelværdien af et polynomium
  PL <- lapply(dists, function(d) if (d$kind == "sym") lapply(d$E, function(e) if (is.numeric(e)) lp_clean(lp_num(e, L)) else mp_of(e, L, laurent = TRUE)))
  memo <- new.env()
  mom <- function(i, k) {
    key <- paste(i, k)
    if (is.null(memo[[key]])) {
      d <- dists[[i]]
      m <- if (d$kind == "sym") dist_moment(d$dist, PL[[i]], k) else lp_clean(lp_num(num_mom[[i]](k), L))
      memo[[key]] <- list(m)
    }
    memo[[key]][[1]]
  }
  num_mom <- lapply(dists, function(d) if (d$kind != "sym") moment_funs(list(d))[[1]])
  E_mon <- function(p) Reduce(mp_mul, lapply(which(p > 0), function(i) mom(i, p[i])), lp_num(1, L))
  E_poly <- function(m) lp_clean(Reduce(mp_add, lapply(names(m), function(k) lp_scale(E_mon(lp_exps(k)), m[[k]])), c()))
  minus <- function(a, b) lp_clean(mp_add(a, lp_scale(b, -1)))
  terms <- function(m) { m <- m[names(m) != mp_key(rep(0, nv))]; list(cf = unname(m), p = lapply(names(m), lp_exps)) }
  tU <- terms(mU); tV <- terms(mV); nU <- length(tU$cf); nV <- length(tV$cf)

  # Kovariansen mellem to led: 0, når de ikke har en variabel til fælles
  used <- character()
  cov_mon <- function(p, q) {
    a <- mon_tex(p, VARS); b <- mon_tex(q, VARS)
    if (!any(p > 0 & q > 0)) return(list(key = paste(a, b), tex = cov_tex(a, b), zero = TRUE, val = c(), a = a, b = b, p = p, q = q))
    f1 <- mean_factors(list(p + q)); f2 <- mean_factors(list(p, q)); used <<- union(used, c(f1, f2))
    name <- function(f) vapply(strsplit(f, " "), function(s) { i <- as.integer(s); sprintf("E[%s%s]", VARS[i[1]], if (i[2] > 1) sprintf("^{%d}", i[2]) else "") }, "")
    numb <- function(f) vapply(strsplit(f, " "), function(s) { i <- as.integer(s); in_prod(mom(i[1], i[2])) }, "")
    val <- minus(E_mon(p + q), mp_mul(E_mon(p), E_mon(q)))
    t <- cov_tex(a, b)
    list(key = paste(a, b), tex = t, zero = FALSE, val = val, a = a, b = b, p = p, q = q,
         line = sprintf("%s &= %s - %s \\\\ &= %s - %s = %s", t, paste(name(f1), collapse = "\\,"), paste(fac_pow_tex(name(f2), TRUE), collapse = "\\,"),
                        paste(numb(f1), collapse = " \\cdot "), paste(fac_pow_tex(numb(f2), TRUE), collapse = " \\cdot "), show(val)))
  }
  C <- lapply(seq_len(nU), function(i) lapply(seq_len(nV), function(j) cov_mon(tU$p[[i]], tV$p[[j]])))
  sub <- lapply(C, function(row) lp_clean(Reduce(mp_add, lapply(seq_len(nV), function(j) lp_scale(row[[j]]$val, tV$cf[j])), c())))
  cv <- lp_clean(Reduce(mp_add, lapply(seq_len(nU), function(i) lp_scale(sub[[i]], tU$cf[i])), c()))
  EU <- E_poly(mU); EV <- E_poly(mV)
  var_of <- function(m, e) minus(E_poly(mp_mul(m, m)), mp_mul(e, e))
  VU <- var_of(mU, EU); VV <- var_of(mV, EV)

  # Kontrol mod talberegningen. Uden fem gyldige sæt eller med en afvigelse vises ingen formel
  reference <- function(v) {
    m <- moment_funs(nums(v)); E <- function(x) mp_expect(x, m, VARS)$value
    e <- c(E(mU), E(mV)); s <- c(E(mp_mul(mU, mV)), E(mp_mul(mU, mU)), E(mp_mul(mV, mV)))
    list(val = c(s[1] - e[1] * e[2], s[2] - e[1]^2, s[3] - e[2]^2), scale = pmax(1, abs(s), c(abs(e[1] * e[2]), e[1]^2, e[2]^2)))
  }
  tests <- param_samples(L, cond, 5)
  for (v in tests) {
    ref <- reference(v); f <- vapply(list(cv, VU, VV), lp_eval, 0, vals = v)
    if (any(!is.finite(ref$val)) || any(abs(f - ref$val) > 1e-6 * ref$scale)) {
      stop("The formula does not match the computation with numbers, so it is not shown. Write numbers for the parameters instead.", call. = FALSE)
    }
  }

  # Besvarelsen, trin 1-5 ------------------------------------------------------------------------------
  # Et led i en sum: 2 · body, uden 1-taller
  co <- function(cf, body, dot = "") paste0(ifelse(abs(cf) == 1, "", paste0(vapply(abs(cf), val_tex, ""), dot)), body)
  lin <- function(cf, body, dot = "") signed_sum(cf, co(cf, body, dot))
  W <- if (nU > 1 && nV > 1) "W" else if (nV > 1) Vt else mon_tex(c(tV$p, list(rep(0, nv)))[[1]], VARS)
  Mt <- vapply(tU$p, mon_tex, "", VARS = VARS)
  used_w <- nU > 1 && nV > 1
  cells <- unlist(C, recursive = FALSE); cells <- cells[!duplicated(vapply(cells, `[[`, "", "key"))]
  zero <- Filter(function(x) x$zero, cells); rest <- Filter(function(x) !x$zero, cells)
  aligned <- function(x) sprintf("\\begin{aligned} %s \\end{aligned}", paste(x, collapse = " \\\\ "))
  names_of <- function(p, q) paste0("\\(", VARS[which(p > 0 | q > 0)], "\\)")
  lines <- list()
  say <- function(text, tex = NULL) lines[[length(lines) + 1]] <<- list(text = sprintf("%d. %s", length(lines) + 1, text), tex = tex)
  constant <- any(c(names(mU), names(mV)) == mp_key(rep(0, nv)))
  say(sprintf("Linearity %s: %s%s.", book_ref("kovarians"),
              paste(c(if (constant) "constants do not change the covariance", if (nU > 1 || nV > 1) "the covariance is split into terms" else if (!constant) "there is only one term"), collapse = ", and "),
              if (used_w) sprintf(", with \\(W = %s%s\\)", Vt, if (!identical(Vt, mp_tex(mV, VARS))) paste(" =", mp_tex(mV, VARS)) else "") else if (nV > 1 && !identical(Vt, mp_tex(mV, VARS))) sprintf(", with \\(%s = %s\\)", Vt, mp_tex(mV, VARS)) else ""),
      if (!nU || !nV) sprintf("%s = 0", cov_tex(Ut, Vt)) else aligned(c(
        if (nV < 2 || lin(tU$cf, cov_tex(Mt, W)) != cov_tex(Ut, Vt)) sprintf("%s &= %s", cov_tex(Ut, Vt), if (nV == 1) lin(c(outer(tU$cf, tV$cf)), cov_tex(Mt, W)) else lin(tU$cf, cov_tex(Mt, W))),
        if (nV > 1) vapply(seq_len(nU), function(i) sprintf("%s &= %s", cov_tex(Mt[i], W), lin(tV$cf, vapply(C[[i]], `[[`, "", "tex"))), ""))))
  say(if (length(zero)) {
    # Led med de samme variable på hver side får én fælles begrundelse
    grp <- vapply(zero, function(x) paste(sort(names_of(x$p, x$q)), collapse = " and "), "")
    paste(c(vapply(unique(grp), function(g) sprintf("\\(%s = 0\\), because %s are independent.", paste(vapply(zero[grp == g], `[[`, "", "tex"), collapse = " = "), g), ""),
            if (any(vapply(zero, function(x) any(x$p > 1) || any(x$q > 1) || sum(x$p > 0) > 1 || sum(x$q > 0) > 1, TRUE))) sprintf("Functions of different independent variables are also independent %s.", sheet_ref("saetning_a2"))), collapse = " ")
  } else "No terms are 0 because of independence.")
  ms <- sort(used)
  say(sprintf("The moments needed%s:", if (any(vapply(dists, function(d) d$dist %||% "" == "exponential", TRUE))) sprintf(" (\\(E[X^n] = n!/\\lambda^n\\) for an exponential variable, %s)", sub("^\\((.*)\\)$", "\\1", sheet_ref("gamma_fkt"))) else ""),
      if (length(ms)) paste(vapply(strsplit(ms, " "), function(s) { i <- as.integer(s); sprintf("E[%s%s] = %s", VARS[i[1]], if (i[2] > 1) sprintf("^{%d}", i[2]) else "", show(mom(i[1], i[2]))) }, ""), collapse = ",\\quad "))
  say(sprintf("Each term, with \\(\\operatorname{Cov}(M, N) = E[MN] - E[M]\\,E[N]\\)%s:", if (any(vapply(rest, function(x) any((x$p > 0) != (x$q > 0)) || sum(x$p > 0) > 1, TRUE)) && nv > 1) " and \\(E[X^iY^j] = E[X^i]\\,E[Y^j]\\)" else ""),
      if (length(rest)) aligned(vapply(rest, `[[`, "", "line")) else "0")
  # Et led med negativ værdi skrives med minus foran: 1/λ² - 1/λ²
  put <- function(cf, vals) {
    neg <- vapply(vals, function(v) length(v) > 0 && all(v < 0), TRUE); cf[neg] <- -cf[neg]; vals[neg] <- lapply(vals[neg], lp_scale, -1)
    k <- lengths(vals) > 0; if (any(k)) lin(cf[k], vapply(vals[k], in_prod, ""), " \\cdot ") else "0"
  }
  eq <- function(...) paste(unique(c(...)), collapse = " = ")
  say("Add the terms, and simplify:", if (!nU || !nV) "0" else aligned(c(
    if (nV > 1 && nU > 1) vapply(seq_len(nU), function(i) sprintf("%s &= %s", cov_tex(Mt[i], W), eq(put(tV$cf, lapply(C[[i]], `[[`, "val")), show(sub[[i]]))), ""),
    sprintf("%s &= %s", cov_tex(Ut, Vt), eq(if (nU > 1) put(tU$cf, sub) else put(tU$cf * tV$cf, lapply(C[[1]], `[[`, "val")), show(cv))))))
  cond_tex <- paste(vapply(cond, `[[`, "", "tex"), collapse = ",\\ ")
  dist_tex <- vapply(seq_len(nv), function(i) {
    d <- dists[[i]]
    sprintf("%s \\sim %s", VARS[i], if (d$kind == "liste") "\\text{own list}" else if (d$kind == "sym") dist_name_tex(d$dist, PL[[i]], function(m) lp_tex(m, L)) else dist_name_tex(d$dist, d$P))
  }, "")
  intro <- sprintf("\\(%s\\) independent%s.", paste(dist_tex, collapse = "\\), \\("), if (length(cond)) sprintf(", \\(%s\\)", cond_tex) else "")
  steps <- list(step(NULL, paper = list(intro = intro, lines = lines)))

  # Genvejen: X og Y har samme fordeling, og W er den samme, når de byttes om
  swap <- function(p) replace(p, 1:2, p[2:1])
  swap_m <- function(m) setNames(m, vapply(names(m), function(k) mp_key(swap(lp_exps(k))), ""))
  same_dist <- nv >= 2 && dists[[1]]$kind == "sym" && dists[[2]]$kind == "sym" && dists[[1]]$dist == dists[[2]]$dist && all(mapply(lp_same, PL[[1]], PL[[2]]))
  if (same_dist && nV >= 1 && nU == 2 && identical(swap(tU$p[[1]]), tU$p[[2]]) && lp_same(mV, swap_m(mV))) {
    w <- if (used_w) "W" else Vt
    steps <- c(steps, list(step(sprintf("Shortcut by symmetry: \\(X\\) and \\(Y\\) have the same distribution, and \\(%s\\) does not change when \\(X\\) and \\(Y\\) are swapped, so \\(%s = %s\\). Then only one of them has to be computed:", w, cov_tex(Mt[2], w), cov_tex(Mt[1], w)),
      sprintf("%s = (%s)\\,%s = %s", cov_tex(Ut, Vt), signed_sum(tU$cf, vapply(abs(tU$cf), val_tex, "")), cov_tex(Mt[1], w), eq(if (abs(sum(tU$cf)) > 1e-12) put(sum(tU$cf), list(sub[[1]])) else "0", show(cv))))))
  }
  if (same_dist && !length(cv) && nU && nV && lp_same(mU, swap_m(mU)) && lp_same(lp_scale(mV, -1), swap_m(mV))) {
    steps <- c(steps, list(step(sprintf("Shortcut by symmetry: when \\(X\\) and \\(Y\\) are swapped, \\(U = %s\\) is the same and \\(V = %s\\) changes sign. \\(X\\) and \\(Y\\) have the same distribution, so the covariance is minus itself, i.e. 0.", Ut, Vt))))
  }

  # Varianserne, korrelationen og middelværdierne --------------------------------------------------------
  VT <- function(t) sprintf("\\operatorname{Var}(%s)", t)
  one_E <- function(m) mp_expect(m, rep(list(function(k) 1), nv), VARS)$tex
  var_line <- function(m, t, e, val) {
    tt <- terms(m)
    if (mp_deg(m) <= 1 && length(tt$cf)) {
      i <- vapply(tt$p, function(p) which(p > 0), 0L); vx <- lapply(i, function(j) minus(mom(j, 2), mp_mul(mom(j, 1), mom(j, 1))))
      return(eq(VT(t), lin(tt$cf^2, VT(VARS[i])), put(tt$cf^2, vx), show(val)))
    }
    m2 <- mp_mul(m, m)
    sprintf("\\begin{aligned} E[(%s)^2] &= %s = %s \\\\ %s &= %s - %s = %s \\end{aligned}", t, one_E(m2), show(E_poly(m2)), VT(t), show(E_poly(m2)), if (length(e)) sprintf("\\left(%s\\right)^2", show(e)) else "0", show(val))
  }
  steps <- c(steps, list(
    step(sprintf("The expected values, term by term %s:", book_ref("linearitet")), sprintf("E[%s] = %s, \\qquad E[%s] = %s", Ut, show(EU), Vt, show(EV))),
    step(sprintf("The variance of \\(U\\)%s:", if (mp_deg(mU) <= 1) paste0(" (independent, ", sub("^\\(", "", book_ref("varians_sum"))) else ", \\(\\operatorname{Var}(U) = E[U^2] - (E[U])^2\\)"), var_line(mU, Ut, EU, VU)),
    step(sprintf("The variance of \\(V\\)%s:", if (mp_deg(mV) <= 1) paste0(" (independent, ", sub("^\\(", "", book_ref("varians_sum"))) else ", \\(\\operatorname{Var}(V) = E[V^2] - (E[V])^2\\)"), var_line(mV, Vt, EV, VV))))
  rho_lab <- sprintf("\\rho(%s,\\ %s)", Ut, Vt)
  rho <- cov_rho(cv, VU, VV, L)
  rho_ans <- NULL
  if (!is.null(rho)) {
    rho_ans <- if (is.null(rho$num)) answer(rho_lab, rho$tex) else answer(rho_lab, rho$num, exact = FALSE, exact_tex = rho$tex)
    steps <- c(steps, list(step(sprintf("The correlation %s%s:", book_ref("korrelation"), if (!is.null(rho$num)) ". The letters cancel" else ""),
      sprintf("%s = \\frac{\\operatorname{Cov}(U, V)}{\\sqrt{\\operatorname{Var}(U)\\operatorname{Var}(V)}} = \\frac{%s}{\\sqrt{%s \\cdot %s}} = %s", rho_lab, show(cv), in_prod(VU), in_prod(VV), rho$tex))))
  }

  # Kontrollen med λ = 1, og værdien fra feltet
  nice <- param_nice(L, cond, tests[[1]])
  steps <- c(steps, list(step(sprintf("Check, not needed in the answer: insert \\(%s\\) in the formula, and compare with the computation with numbers. The formula is also compared for five random valid values.", vals_tex(nice)),
    sprintf("%s = %s \\qquad (\\text{with numbers: } %s)", cov_tex(Ut, Vt), val_tex(snap(lp_eval(cv, nice), 1e-9)), val_tex(snap(reference(nice)$val[1], 1e-7))))))
  answers <- list(answer(cov_tex(Ut, Vt), show(cv)), if (length(cond)) answer("\\text{Holds for}", cond_tex, rel = ":"),
                  answer(VT(Ut), show(VU)), answer(VT(Vt), show(VV)), rho_ans, answer(sprintf("E[%s]", Ut), show(EU)), answer(sprintf("E[%s]", Vt), show(EV)))
  if (!is.null(vals)) {
    x <- snap(lp_eval(cv, vals), 1e-12)
    steps <- c(steps, list(step(sprintf("With \\(%s\\):", vals_tex(vals)), sprintf("%s = %s = %s", cov_tex(Ut, Vt), show(cv), val_tex(x)))))
    answers <- c(answers, list(answer(sprintf("%s\\Big|_{%s}", cov_tex(Ut, Vt), vals_tex(vals)), x)))
  }
  v0 <- vals %||% nice
  at <- paste(vapply(v0, rnum_code, ""), collapse = ", ")
  code <- c(sprintf("cov_uv <- function(%s) %s", paste(L, collapse = ", "), lp_r(cv, L)), sprintf("cov_uv(%s)   # %s", at, paste(sprintf("%s = %s", L, vapply(v0, rnum_code, "")), collapse = ", ")),
            cov_sim_code(dists, c(U_txt, V_txt), v0))
  res <- new_result(Filter(Negate(is.null), answers), steps, code = code)
  res$main <- 0
  res$formula <- list(letters = L, cov = cv, var_u = VU, var_v = VV)
  res
}

# Simulering til kontrol, med bogstaverne som variable
cov_sim_code <- function(dists, txt, vals) {
  sim <- vapply(names(dists), function(nm) {
    d <- dists[[nm]]
    if (d$kind == "liste") sprintf("%s <- sample(c(%s), N, replace = TRUE, prob = c(%s))", nm, paste(rnum(d$x), collapse = ", "), paste(rnum(d$p), collapse = ", "))
    else sprintf("%s <- %s", nm, DIST_SAMPLERS[[d$dist]]$code(if (d$kind == "sym") lapply(d$E, function(e) if (is.numeric(e)) e else paste(deparse(e), collapse = "")) else d$P))
  }, "")
  c("# Check by simulation", "set.seed(1); N <- 1e6", sprintf("%s <- %s", names(vals), vapply(vals, rnum_code, "")), unname(sim),
    sprintf("U <- %s; V <- %s", txt[1], txt[2]), "cov(U, V)   # close to the exact value")
}

# ρ = Cov/√(Var(U) Var(V)), når varianserne er ét led hver, så kvadratroden kan tages. Ellers NULL
cov_rho <- function(cv, VU, VV, L) {
  if (length(VU) != 1 || length(VV) != 1 || length(cv) > 1) return(NULL)
  if (!length(cv)) return(list(num = 0, tex = "0"))
  sq <- mp_mul(mp_mul(cv, cv), mp_inv(mp_mul(VU, VV))); p <- lp_exps(names(sq)); s <- sign(cv[[1]])
  if (all(p == 0)) {
    x <- s * sqrt(sq[[1]]); f <- as_fraction(x, 1000, 1e-12)
    return(list(num = x, tex = if (!is.null(f) || x == round(x)) val_tex(x) else sprintf("%s\\sqrt{%s}", if (s < 0) "-" else "", val_tex(sq[[1]]))))
  }
  if (all(p %% 2 == 0)) {
    k <- sqrt(sq[[1]]); f <- as_fraction(k, 1000, 1e-12)
    if (!is.null(f) || abs(k - round(k)) < 1e-12) return(list(tex = lp_tex(setNames(s * k, mp_key(p / 2)), L)))
  }
  list(tex = sprintf("%s\\sqrt{%s}", if (s < 0) "-" else "", lp_tex(sq, L)))
}

# U eller V er ikke et polynomium (fx exp(x)): Cov som tal ved integration (LOTUS), når parameteren har en værdi
cov_by_integrals <- function(lang, txt, dists, vals) {
  vars <- names(dists); VARS <- toupper(vars)
  E <- function(e, what) {
    in_e <- intersect(vars, all.vars(e))
    if (length(in_e) > 2) stop("With an expression that is not a polynomial, U·V may contain at most two variables.", call. = FALSE)
    inner <- function(left, env) {
      if (!length(left)) return(as.numeric(eval(e, env, SAFE_ENV)))
      d <- dists[[left[1]]]
      h <- function(x) vapply(x, function(xi) inner(left[-1], c(env, setNames(list(xi), left[1]))), 0)
      if (d$kind == "liste") sum(h(d$x) * d$p) else exact_expect(d$dist, d$P, h)
    }
    x <- tryCatch(inner(in_e, list()), error = function(err) NA)
    if (!is.finite(x)) stop(sprintf("E[%s] does not exist (or cannot be computed) for these values of the parameters.", what), call. = FALSE)
    x
  }
  e <- c(E(lang$U, "U"), E(lang$V, "V"), E(call("*", lang$U, lang$V), "UV")); cv <- e[3] - e[1] * e[2]
  up <- setNames(lapply(VARS, as.name), vars)
  t <- vapply(lang, function(x) to_tex(do.call(substitute, list(x, up))), "")
  lab <- sprintf("\\operatorname{Cov}(%s,\\ %s)", t[[1]], t[[2]])
  res <- new_result(list(answer(sprintf("%s\\Big|_{%s}", lab, vals_tex(vals)), cv, exact = FALSE)), list(
    step(sprintf("Not a polynomial, so there is no formula with letters here. The page computes with \\(%s\\), and the number only holds for that value. Covariance from the definition %s:", vals_tex(vals), book_ref("kovarians")), "\\operatorname{Cov}(U, V) = E[UV] - E[U]\\,E[V]"),
    step("The expected values are computed numerically (LOTUS):", sprintf("E[U] = %s, \\qquad E[V] = %s, \\qquad E[UV] = %s", fmt(e[1]), fmt(e[2]), fmt(e[3]))),
    step("Insert:", sprintf("%s = %s - %s \\cdot %s = %s", lab, fmt(e[3]), fmtp(e[1]), fmtp(e[2]), fmt(cv)))),
    code = cov_sim_code(dists, txt, vals))
  res$main <- 0
  res
}
