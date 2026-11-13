# Kovarians, varians af summer og loven om total varians ------------------------------------
#
# solve_cov(): Cov(U, V), Var(U), Var(V) og ρ(U, V) for udtryk i X og Y.
#   mode "tal": kendte Var(X), Var(Y), Cov(X, Y) (og evt. E[X], E[Y]). U og V skal være lineære,
#     og regnereglerne fra [IPSR] Lemma 5.3 og (5.21) bruges.
#   mode "fordelinger": X, Y (og evt. Z) er uafhængige med kendte fordelinger. U og V må være
#     polynomier, fx Cov(X - Y^2, X + Y^2) med N(0, 1) (Vinter 2021/22). E[XᵏYʲ] = E[Xᵏ]E[Yʲ].
# solve_total_var(): X følger en fordeling, og givet X = x følger Y en fordeling med parametre
#   i x. E[Y] = E[E[Y | X]] og Var(Y) = E[Var(Y | X)] + Var(E[Y | X]).

# Polynomier i flere variable: navngiven vektor, navnet er eksponenterne "i,j,k", værdien er koefficienten
mp_key <- function(p) paste(p, collapse = ",")
mp_const <- function(k, nv) setNames(k, mp_key(rep(0, nv)))
mp_clean <- function(a) { a <- a[abs(a) > 1e-14]; if (!length(a)) a <- c(); a }
mp_add <- function(a, b) {
  keys <- union(names(a), names(b))
  out <- vapply(keys, function(k) (if (k %in% names(a)) a[[k]] else 0) + (if (k %in% names(b)) b[[k]] else 0), 0)
  mp_clean(out)
}
mp_mul <- function(a, b) {
  out <- c()
  for (ka in names(a)) for (kb in names(b)) {
    k <- mp_key(as.integer(strsplit(ka, ",")[[1]]) + as.integer(strsplit(kb, ",")[[1]]))
    out <- mp_add(out, setNames(a[[ka]] * b[[kb]], k))
  }
  out
}
mp_of <- function(e, vars) {
  nv <- length(vars)
  e <- strip_paren(e)
  if (is.numeric(e)) return(mp_const(e, nv))
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (nm == "pi") return(mp_const(pi, nv))
    i <- match(nm, vars)
    if (is.na(i)) stop(sprintf("Ukendt navn '%s'.", nm), call. = FALSE)
    p <- rep(0, nv); p[i] <- 1
    return(setNames(1, mp_key(p)))
  }
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  rec <- function(x) mp_of(x, vars)
  num <- function(m) if (all(names(m) == mp_key(rep(0, nv)))) sum(m) else NULL
  switch(f,
    "+" = if (length(a) == 1) rec(a[[1]]) else mp_add(rec(a[[1]]), rec(a[[2]])),
    "-" = if (length(a) == 1) -rec(a[[1]]) else mp_add(rec(a[[1]]), -rec(a[[2]])),
    "*" = mp_mul(rec(a[[1]]), rec(a[[2]])),
    "/" = { d <- num(rec(a[[2]])); if (is.null(d) || d == 0) stop("Der må kun deles med et tal.", call. = FALSE); rec(a[[1]]) / d },
    "^" = {
      n <- num(rec(a[[2]]))
      if (is.null(n) || n < 0 || abs(n - round(n)) > 1e-12) stop("Potenser skal være hele tal ≥ 0, fx y^2.", call. = FALSE)
      out <- mp_const(1, nv); b <- rec(a[[1]])
      for (k in seq_len(round(n))) out <- mp_mul(out, b)
      out
    },
    stop(sprintf("U og V skal være polynomier i variablene (kun +, −, ·, / med tal og potenser). '%s' er ikke tilladt her.", f), call. = FALSE))
}
# Et tal i anden, med parentes om brøker og negative tal: (1/3)^2
sq_tex <- function(v) {
  t <- ptex(v)
  if (v < 0 || grepl("frac", t, fixed = TRUE)) sprintf("\\left(%s\\right)^2", t) else paste0(t, "^2")
}

mp_deg <- function(m) if (!length(m)) 0 else max(vapply(names(m), function(k) sum(as.integer(strsplit(k, ",")[[1]])), 0))

# Polynomiet som TeX med store bogstaver, fx "X^{2} - Y^{4}"
mp_tex <- function(m, VARS) {
  if (!length(m)) return("0")
  keys <- names(m)
  out <- ""
  for (k in keys) {
    p <- as.integer(strsplit(k, ",")[[1]]); cf <- m[[k]]
    mon <- paste(vapply(seq_along(p), function(i) if (p[i] == 0) "" else if (p[i] == 1) VARS[i] else sprintf("%s^{%d}", VARS[i], p[i]), ""), collapse = "")
    mag <- if (nzchar(mon) && abs(abs(cf) - 1) < 1e-12) "" else ptex(abs(cf))
    term <- paste0(mag, mon)
    out <- if (!nzchar(out)) paste0(if (cf < 0) "-" else "", term) else paste(out, if (cf < 0) "-" else "+", term)
  }
  out
}

# E[ ] af et polynomium ud fra momenterne E[X^k] (uafhængige variable). Giver list(value, tex)
mp_expect <- function(m, mom, VARS) {
  if (!length(m)) return(list(value = 0, tex = "0"))
  val <- 0; terms <- character()
  for (k in names(m)) {
    p <- as.integer(strsplit(k, ",")[[1]]); cf <- m[[k]]
    fac <- prod(vapply(seq_along(p), function(i) if (p[i] == 0) 1 else mom[[i]](p[i]), 0))
    val <- val + cf * fac
    mons <- vapply(seq_along(p), function(i) if (p[i] == 0) "" else if (p[i] == 1) sprintf("E[%s]", VARS[i]) else sprintf("E[%s^{%d}]", VARS[i], p[i]), "")
    mons <- mons[nzchar(mons)]
    body <- if (length(mons)) paste(mons, collapse = "") else ""
    mag <- if (nzchar(body) && abs(abs(cf) - 1) < 1e-12) "" else ptex(abs(cf))
    terms <- c(terms, paste0(if (cf < 0) "- " else if (length(terms)) "+ " else "", mag, body))
  }
  list(value = val, tex = paste(terms, collapse = " "))
}

# Lineær: U = a X + b Y + c. Giver c(c, a, b) eller NULL
mp_linear <- function(m, nv) {
  if (mp_deg(m) > 1) return(NULL)
  get <- function(p) { k <- mp_key(p); if (k %in% names(m)) m[[k]] else 0 }
  c(get(rep(0, nv)), vapply(seq_len(nv), function(i) { p <- rep(0, nv); p[i] <- 1; get(p) }, 0))
}

solve_cov <- function(U_txt, V_txt, mode = c("tal", "fordelinger"), VX = NA, VY = NA, CXY = 0, EX = NA, EY = NA, dists = list()) {
  mode <- match.arg(mode)
  vars <- if (mode == "tal") c("x", "y") else names(dists)
  VARS <- toupper(vars)
  pu <- function(t, w) tryCatch(parse_safe(t, vars), error = function(e) stop(sprintf("%s: %s", w, conditionMessage(e)), call. = FALSE))
  Ul <- pu(U_txt, "U"); Vl <- pu(V_txt, "V")
  mU <- mp_of(Ul, vars); mV <- mp_of(Vl, vars)
  Ut <- mp_tex(mU, VARS); Vt <- mp_tex(mV, VARS)
  steps <- list(); answers <- list(); code <- character()
  nv <- length(vars)

  if (mode == "tal") {
    if (is.na(VX) || is.na(VY)) stop("Skriv Var(X) og Var(Y).", call. = FALSE)
    if (VX < 0 || VY < 0) stop("En varians kan ikke være negativ.", call. = FALSE)
    if (CXY^2 > VX * VY + 1e-12) stop(sprintf("|Cov(X, Y)| kan højst være √(Var(X)Var(Y)) = %s (Cauchy–Schwarz). Tjek tallene.", fmt_txt(sqrt(VX * VY))), call. = FALSE)
    VXs <- c(VX, VY); Cm <- matrix(c(VX, CXY, CXY, VY), 2)
  } else {
    # Momenter og varianser ud fra fordelingerne (uafhængige)
    mom <- lapply(dists, function(d) {
      memo <- list()
      function(k) {
        key <- as.character(k)
        if (is.null(memo[[key]])) {
          v <- if (d$kind == "liste") sum(d$x^k * d$p) else exact_expect(d$dist, d$P, function(t) t^k)
          memo[[key]] <<- snap(v, 1e-9)
        }
        memo[[key]]
      }
    })
    VXs <- vapply(seq_len(nv), function(i) mom[[i]](2) - mom[[i]](1)^2, 0)
    Cm <- diag(VXs, nv)
    E <- function(m) mp_expect(m, mom, VARS)
    dn <- vapply(seq_len(nv), function(i) { d <- dists[[i]]; if (d$kind == "liste") "\\text{egen liste}" else dist_name_tex(d$dist, d$P) }, "")
    steps <- c(steps, list(step(sprintf("%s er uafhængige, så \\(\\operatorname{Cov} = 0\\) mellem dem. Funktioner af forskellige uafhængige variable, fx \\(X\\) og \\(Y^2\\), er også uafhængige %s, og \\(E[f(X)g(Y)] = E[f(X)]\\,E[g(Y)]\\) %s:",
                                        paste0("\\(", paste(VARS, collapse = ", "), "\\)"), sheet_ref("saetning_a2"), sheet_ref("uafh_generelt")),
      paste0(paste(sprintf("%s \\sim %s", VARS, dn), collapse = ",\\quad "), ",\\qquad E[X^iY^j] = E[X^i]\\,E[Y^j]"))))
  }
  lu <- mp_linear(mU, nv); lv <- mp_linear(mV, nv)
  if (mode == "tal" && (is.null(lu) || is.null(lv))) {
    stop("Med kendte tal skal U og V være lineære, fx 2*x - 5*y + 1. Til kvadrater som y^2: vælg Fordelinger.", call. = FALSE)
  }
  if (!is.null(lu) && !is.null(lv)) {
    a <- lu[-1]; b <- lv[-1]
    cv <- as.numeric(t(a) %*% Cm %*% b); VU <- as.numeric(t(a) %*% Cm %*% a); VV <- as.numeric(t(b) %*% Cm %*% b)
    ct <- function(coef) {
      # Led som "a c Var(X)" og "(ad + bc) Cov(X, Y)", kun de led der ikke er 0
      terms <- character()
      for (i in seq_len(nv)) if (abs(coef[i, i]) > 1e-14) terms <- c(terms, sprintf("%s \\cdot %s", fmtp(coef[i, i]), ptex(Cm[i, i])))
      if (nv == 2 && mode == "tal" && abs(coef[1, 2] + coef[2, 1]) > 1e-14) terms <- c(terms, sprintf("%s \\cdot %s", fmtp(coef[1, 2] + coef[2, 1]), fmtp(CXY)))
      if (!length(terms)) "0" else paste(terms, collapse = " + ")
    }
    generic <- if (nv == 2) "\\operatorname{Cov}(aX + bY + c,\\ dX + eY + f) = ad\\operatorname{Var}(X) + be\\operatorname{Var}(Y) + (ae + bd)\\operatorname{Cov}(X, Y)"
               else "\\operatorname{Cov}\\Big(\\sum a_i X_i,\\ \\sum b_j X_j\\Big) = \\sum_i a_i b_i \\operatorname{Var}(X_i) \\quad (\\text{uafhængige})"
    vnames <- paste(sprintf("\\operatorname{Var}(%s) = %s", VARS, vapply(VXs, ptex, "")), collapse = ",\\; ")
    if (mode == "tal") vnames <- paste0(vnames, ",\\; \\operatorname{Cov}(X, Y) = ", ptex(CXY))
    steps <- c(steps, list(
      step(sprintf("Regnereglerne for kovarians %s: konstanter forsvinder, kovariansen er lineær i hver plads, og \\(\\operatorname{Cov}(X, X) = \\operatorname{Var}(X)\\):", book_ref("kovarians")), generic),
      step("De kendte tal:", vnames),
      step("Sæt ind:", sprintf("\\operatorname{Cov}(%s,\\ %s) = %s = %s", Ut, Vt, ct(outer(a, b)), ptex(cv))),
      step(sprintf("Variansen af en sum %s, \\(\\operatorname{Var}(aX + bY) = a^2\\operatorname{Var}(X) + b^2\\operatorname{Var}(Y) + 2ab\\operatorname{Cov}(X, Y)\\):", book_ref("varians_sum")),
           sprintf("\\operatorname{Var}(%s) = %s = %s, \\qquad \\operatorname{Var}(%s) = %s = %s", Ut, ct(outer(a, a)), ptex(VU), Vt, ct(outer(b, b)), ptex(VV)))))
    code <- c(code, if (mode == "tal") c(sprintf("S <- matrix(c(%s, %s, %s, %s), 2)   # Var(X), Cov(X, Y); Cov(X, Y), Var(Y)", rnum(VX), rnum(CXY), rnum(CXY), rnum(VY)),
                                          sprintf("a <- c(%s); b <- c(%s)   # koefficienterne til X og Y i U og V", paste(rnum(a), collapse = ", "), paste(rnum(b), collapse = ", ")),
                                          "t(a) %*% S %*% b   # Cov(U, V)", "t(a) %*% S %*% a   # Var(U)"))
  } else {

    eU <- E(mU); eV <- E(mV); mUV <- mp_mul(mU, mV); eUV <- E(mUV)
    eU2 <- E(mp_mul(mU, mU)); eV2 <- E(mp_mul(mV, mV))
    cv <- eUV$value - eU$value * eV$value; VU <- eU2$value - eU$value^2; VV <- eV2$value - eV$value^2
    # De momenter, der bruges
    used <- unique(unlist(lapply(names(c(mUV, mp_mul(mU, mU), mp_mul(mV, mV))), function(k) {
      p <- as.integer(strsplit(k, ",")[[1]]); which_i <- which(p > 0); paste(which_i, p[which_i])
    })))
    mt <- vapply(sort(used), function(s) { iv <- as.integer(strsplit(s, " ")[[1]]); sprintf("E[%s%s] = %s", VARS[iv[1]], if (iv[2] == 1) "" else sprintf("^{%d}", iv[2]), ptex(mom[[iv[1]]](iv[2]))) }, "")
    steps <- c(steps, list(
      step(sprintf("Kovarians via definitionen %s:", book_ref("kovarians")), "\\operatorname{Cov}(U, V) = E[UV] - E[U]\\,E[V]"),
      step(paste0("Momenterne, der skal bruges (fra fordelingerne; fx er \\(E[X^2] = \\operatorname{Var}(X) + (E[X])^2\\)",
                  if (any(vapply(dists, function(d) identical(d$dist, "exponential"), logical(1))))
                    paste0(", og for \\(X \\sim \\text{Exponential}(\\lambda)\\) er \\(E[X^n] = n!/\\lambda^n\\) ", sheet_ref("gamma_fkt")),
                  "):"), paste(mt, collapse = ",\\quad ")),
      step("Middelværdien er lineær, så tag den led for led:",
           sprintf("\\begin{aligned} E[%s] &= %s = %s \\\\ E[%s] &= %s = %s \\end{aligned}", Ut, eU$tex, ptex(eU$value), Vt, eV$tex, ptex(eV$value))),
      step("Gang \\(UV\\) ud, og tag middelværdien led for led:",
           sprintf("\\begin{aligned} UV &= %s \\\\ E[UV] &= %s = %s \\end{aligned}", mp_tex(mUV, VARS), eUV$tex, ptex(eUV$value))),
      step("Sæt ind:", sprintf("\\operatorname{Cov}(%s,\\ %s) = %s - %s \\cdot %s = %s", Ut, Vt, ptex(eUV$value), fmtp(eU$value), fmtp(eV$value), ptex(cv))),
      step("Varianserne på samme måde, \\(\\operatorname{Var}(U) = E[U^2] - (E[U])^2\\):",
           sprintf("\\operatorname{Var}(%s) = %s - %s = %s, \\qquad \\operatorname{Var}(%s) = %s - %s = %s", Ut, ptex(eU2$value), sq_tex(eU$value), ptex(VU),
                   Vt, ptex(eV2$value), sq_tex(eV$value), ptex(VV)))))
  }
  if (mode == "fordelinger") {
    sim <- vapply(seq_len(nv), function(i) {
      d <- dists[[i]]
      if (d$kind == "liste") sprintf("%s <- sample(c(%s), N, replace = TRUE, prob = c(%s))", vars[i], paste(rnum(d$x), collapse = ", "), paste(rnum(d$p), collapse = ", "))
      else sprintf("%s <- %s", vars[i], DIST_SAMPLERS[[d$dist]]$code(d$P))
    }, "")
    code <- c("set.seed(1); N <- 1e6   # kontrol ved simulering", sim,
              sprintf("U <- %s; V <- %s", U_txt, V_txt), "cov(U, V)   # tæt på den eksakte værdi")
  }
  answers <- c(answers, list(answer(sprintf("\\operatorname{Cov}(%s,\\ %s)", Ut, Vt), cv),
                             answer(sprintf("\\operatorname{Var}(%s)", Ut), VU), answer(sprintf("\\operatorname{Var}(%s)", Vt), VV)))
  if (VU > 1e-14 && VV > 1e-14) {
    rho <- cv / sqrt(VU * VV)
    steps <- c(steps, list(step(sprintf("Korrelationen %s:", book_ref("korrelation")),
      sprintf("\\rho(%s,\\ %s) = \\frac{\\operatorname{Cov}(U, V)}{\\sqrt{\\operatorname{Var}(U)\\operatorname{Var}(V)}} = \\frac{%s}{\\sqrt{%s \\cdot %s}} = %s", Ut, Vt, ptex(cv), ptex(VU), ptex(VV), fmt(rho)))))
    answers <- c(answers, list(answer(sprintf("\\rho(%s,\\ %s)", Ut, Vt), rho, exact = FALSE, exact_tex = recognize_constant(rho))))
    sgn <- if (rho > 1e-12) "positivt korrelerede" else if (rho < -1e-12) "negativt korrelerede" else "ukorrelerede"
    steps <- c(steps, list(step(sprintf("Fortegnet: \\(U\\) og \\(V\\) er %s.", sgn))))
  }
  # Middelværdier, når de kan findes
  mean_known <- if (mode == "tal") !is.na(EX) && !is.na(EY) else TRUE
  if (mean_known) {
    EUv <- if (mode == "tal") sum(lu * c(1, EX, EY)) else E(mU)$value
    EVv <- if (mode == "tal") sum(lv * c(1, EX, EY)) else E(mV)$value
    if (mode == "tal") steps <- c(steps, list(step(sprintf("Middelværdien er lineær %s:", book_ref("linearitet")),
      sprintf("E[%s] = %s, \\qquad E[%s] = %s", Ut, ptex(EUv), Vt, ptex(EVv)))))
    answers <- c(answers, list(answer(sprintf("E[%s]", Ut), EUv), answer(sprintf("E[%s]", Vt), EVv)))
  }
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}

# Loven om total forventning og total varians -----------------------------------------------
# Betinget middelværdi og varians for hver fordeling, som udtryk i parametrene (bogens parametre)
COND_MOMENTS <- list(
  normal = function(e) list(m = e$mu, v = e$sigma2),
  poisson = function(e) list(m = e$lambda, v = e$lambda),
  exponential = function(e) list(m = call("/", 1, call("(", e$lambda)), v = call("/", 1, call("^", call("(", e$lambda), 2))),
  uniform = function(e) list(m = call("/", call("(", call("+", e$a, e$b)), 2), v = call("/", call("^", call("(", call("-", e$b, e$a)), 2), 12)),
  binomial = function(e) list(m = call("*", e$n, e$p), v = call("*", call("*", e$n, e$p), call("(", call("-", 1, e$p))))
)
COND_FORMULA_TEX <- list(
  normal = "N(\\mu, \\sigma^2):\\ E = \\mu,\\ \\operatorname{Var} = \\sigma^2",
  poisson = "\\text{Poisson}(\\lambda):\\ E = \\operatorname{Var} = \\lambda",
  exponential = "\\text{Exponential}(\\lambda):\\ E = 1/\\lambda,\\ \\operatorname{Var} = 1/\\lambda^2",
  uniform = "\\text{Uniform}(a, b):\\ E = \\tfrac{a + b}{2},\\ \\operatorname{Var} = \\tfrac{(b - a)^2}{12}",
  binomial = "\\text{Binomial}(n, p):\\ E = np,\\ \\operatorname{Var} = np(1 - p)")

nice_x <- function(e) tryCatch(with_var("x", ms_tex(ms_of(e, function(z) NA))), error = function(err) to_tex(e))

solve_total_var <- function(distX, PX, distY, y_exprs) {
  pars <- names(Y_GIVEN_X[[distY]]$params)
  missing <- pars[!nzchar(trimws(unlist(y_exprs[pars])))]
  if (length(missing)) stop(sprintf("Skriv parameteren %s for Y som udtryk i x, fx x.", paste(missing, collapse = ", ")), call. = FALSE)
  el <- lapply(setNames(pars, pars), function(nm) tryCatch(parse_safe(y_exprs[[nm]], "x"), error = function(e) stop(sprintf("%s: %s", nm, conditionMessage(e)), call. = FALSE)))
  cm <- COND_MOMENTS[[distY]](el)
  mf <- make_fun(deparse1(cm$m), "x"); vf <- make_fun(deparse1(cm$v), "x")
  EX <- exact_expect(distX, PX, function(t) t); VX <- exact_expect(distX, PX, function(t) t^2) - EX^2
  Em <- snap(exact_expect(distX, PX, mf), 1e-9); Em2 <- snap(exact_expect(distX, PX, function(t) mf(t)^2), 1e-9)
  Ev <- snap(exact_expect(distX, PX, vf), 1e-9)
  Vm <- Em2 - Em^2; VYv <- Ev + Vm
  mt <- nice_x(cm$m); vt <- nice_x(cm$v)
  up <- function(t) gsub("(?<![A-Za-z\\\\])x(?![A-Za-z])", "X", t, perl = TRUE)
  ytex <- if (distY == "normal") "N" else sprintf("\\text{%s}", sub("\\(.*", "", Y_GIVEN_X[[distY]]$label))
  ypar <- paste(vapply(pars, function(nm) to_tex(el[[nm]]), ""), collapse = ",\\ ")
  # E[m(X)] led for led, når m er et polynomium i x
  lin_E <- function(e, val) {
    m <- tryCatch(mp_of(e, "x"), error = function(err) NULL)
    if (is.null(m) || mp_deg(m) > 4) return(sprintf("E[%s] = %s", up(nice_x(e)), ptex(val)))
    mom <- list(function(k) snap(exact_expect(distX, PX, function(t) t^k), 1e-9))
    ex <- mp_expect(m, mom, "X")
    parts <- unique(c(sprintf("E[%s]", up(nice_x(e))), ex$tex, ptex(val)))
    paste(parts, collapse = " = ")
  }
  steps <- list(
    step("Modellen i to trin:", sprintf("X \\sim %s, \\qquad Y \\mid X = x \\sim %s(%s)", dist_name_tex(distX, PX), ytex, ypar)),
    step("Den betingede middelværdi og varians fås fra formlerne for fordelingen af \\(Y\\) givet \\(X = x\\):",
         sprintf("%s \\quad\\Rightarrow\\quad E[Y \\mid X = x] = %s, \\quad \\operatorname{Var}(Y \\mid X = x) = %s", COND_FORMULA_TEX[[distY]], mt, vt)),
    step(sprintf("Loven om total forventning %s: tag middelværdien af \\(E[Y \\mid X]\\) over \\(X\\). Brug \\(E[X] = %s\\) og \\(E[X^2] = \\operatorname{Var}(X) + (E[X])^2 = %s\\):",
                 book_ref("itereret"), ptex(EX), ptex(VX + EX^2)),
         sprintf("E[Y] = E\\big[E[Y \\mid X]\\big] = %s", lin_E(cm$m, Em))),
    step(sprintf("Loven om total varians %s, \\(\\operatorname{Var}(Y) = E[\\operatorname{Var}(Y \\mid X)] + \\operatorname{Var}(E[Y \\mid X])\\). Første led:", book_ref("total_varians")),
         lin_E(cm$v, Ev)),
    step("Andet led, variansen af \\(E[Y \\mid X]\\):",
         sprintf("\\operatorname{Var}(%s) = E[(%s)^2] - (E[%s])^2 = %s - %s = %s", up(mt), up(mt), up(mt), ptex(Em2), sq_tex(Em), ptex(Vm))),
    step("Læg de to led sammen:", sprintf("\\operatorname{Var}(Y) = %s + %s = %s", ptex(Ev), ptex(Vm), ptex(VYv))))
  answers <- list(answer("E[Y \\mid X]", up(mt)), answer("\\operatorname{Var}(Y \\mid X)", up(vt)),
                  answer("E[Y]", Em), answer("\\operatorname{Var}(Y)", VYv))
  code <- c("set.seed(1); N <- 1e6   # kontrol ved simulering i to trin",
            sprintf("x <- %s", DIST_SAMPLERS[[distX]]$code(PX)),
            sprintf("y <- %s   # én Y for hver x", Y_GIVEN_X[[distY]]$code(y_exprs)),
            "mean(y); var(y)   # tæt på E[Y] og Var(Y)")
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}
