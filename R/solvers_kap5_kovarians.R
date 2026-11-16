# Kovarians, varians af summer og loven om total varians ------------------------------------
#
# solve_cov(): Cov(U, V), Var(U), Var(V) og ρ(U, V) for udtryk i X og Y.
#   mode "tal": kendte Var(X), Var(Y), Cov(X, Y) (og evt. E[X], E[Y]). U og V skal være lineære,
#     og regnereglerne fra [IPSR] Lemma 5.3 og (5.21) bruges.
#   mode "fordelinger": X, Y (og evt. Z) er uafhængige med kendte fordelinger. U og V må være
#     polynomier, fx Cov(X - Y^2, X + Y^2) med N(0, 1) (Vinter 2021/22). E[XᵏYʲ] = E[Xᵏ]E[Yʲ].
# solve_total_var(): X følger en fordeling, og givet X = x følger Y en fordeling med parametre
#   i x. E[Y] = E[E[Y | X]] og Var(Y) = E[Var(Y | X)] + Var(E[Y | X]).

# Et tal i anden, med parentes om brøker og negative tal: (1/3)^2
sq_tex <- function(v) {
  t <- ptex(v)
  if (v < 0 || grepl("frac", t, fixed = TRUE)) sprintf("\\left(%s\\right)^2", t) else paste0(t, "^2")
}

solve_cov <- function(U_txt, V_txt, mode = c("tal", "fordelinger"), VX = NA, VY = NA, CXY = 0, EX = NA, EY = NA,
                      dists = list()) {
  mode <- match.arg(mode)
  vars <- if (mode == "tal") c("x", "y") else names(dists)
  VARS <- toupper(vars)
  pu <- function(t, w) tryCatch(parse_safe(t, vars),
                                error = function(e) stop(sprintf("%s: %s", w, conditionMessage(e)), call. = FALSE))
  Ul <- pu(U_txt, "U"); Vl <- pu(V_txt, "V")
  mU <- mp_of(Ul, vars); mV <- mp_of(Vl, vars)
  Ut <- mp_tex(mU, VARS); Vt <- mp_tex(mV, VARS)
  steps <- list(); answers <- list(); code <- character()
  nv <- length(vars)

  if (mode == "tal") {
    if (is.na(VX) || is.na(VY)) stop("Write Var(X) and Var(Y).", call. = FALSE)
    if (VX < 0 || VY < 0) stop("A variance cannot be negative.", call. = FALSE)
    if (CXY^2 > VX * VY + 1e-12) stop(sprintf("|Cov(X, Y)| can be at most √(Var(X)Var(Y)) = %s (Cauchy–Schwarz). Check the numbers.", fmt_txt(sqrt(VX * VY))), call. = FALSE)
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
    dn <- vapply(seq_len(nv), function(i) { d <- dists[[i]]; if (d$kind == "liste") "\\text{own list}" else dist_name_tex(d$dist, d$P) }, "")
    steps <- c(steps, list(step(sprintf("%s are independent, so \\(\\operatorname{Cov} = 0\\) between them. Functions of different independent variables, e.g. \\(X\\) and \\(Y^2\\), are also independent %s, and \\(E[f(X)g(Y)] = E[f(X)]\\,E[g(Y)]\\) %s:",
                                        paste0("\\(", paste(VARS, collapse = ", "), "\\)"), sheet_ref("saetning_a2"),
                                        sheet_ref("uafh_generelt")),
      paste0(paste(sprintf("%s \\sim %s", VARS, dn), collapse = ",\\quad "), ",\\qquad E[X^iY^j] = E[X^i]\\,E[Y^j]"))))
  }
  lu <- mp_linear(mU, nv); lv <- mp_linear(mV, nv)
  if (mode == "tal" && (is.null(lu) || is.null(lv))) {
    stop("With known numbers U and V must be linear, e.g. 2*x - 5*y + 1. For squares such as y^2: choose distributions.",
         call. = FALSE)
  }
  if (!is.null(lu) && !is.null(lv)) {
    a <- lu[-1]; b <- lv[-1]
    cv <- as.numeric(t(a) %*% Cm %*% b); VU <- as.numeric(t(a) %*% Cm %*% a); VV <- as.numeric(t(b) %*% Cm %*% b)
    ct <- function(coef) {
      # Led som "a c Var(X)" og "(ad + bc) Cov(X, Y)", kun de led der ikke er 0
      terms <- character()
      for (i in seq_len(nv)) if (abs(coef[i, i]) > 1e-14) terms <- c(terms, sprintf("%s \\cdot %s", fmtp(coef[i, i]), ptex(Cm[i, i])))
      if (nv == 2 && mode == "tal" && abs(coef[1, 2] + coef[2, 1]) > 1e-14) terms <- c(terms,
          sprintf("%s \\cdot %s", fmtp(coef[1, 2] + coef[2, 1]), fmtp(CXY)))
      if (!length(terms)) "0" else paste(terms, collapse = " + ")
    }
    generic <- if (nv == 2) "\\operatorname{Cov}(aX + bY + c,\\ dX + eY + f) = ad\\operatorname{Var}(X) + be\\operatorname{Var}(Y) + (ae + bd)\\operatorname{Cov}(X, Y)"
               else "\\operatorname{Cov}\\Big(\\sum a_i X_i,\\ \\sum b_j X_j\\Big) = \\sum_i a_i b_i \\operatorname{Var}(X_i) \\quad (\\text{independent})"
    vnames <- paste(sprintf("\\operatorname{Var}(%s) = %s", VARS, vapply(VXs, ptex, "")), collapse = ",\\; ")
    if (mode == "tal") vnames <- paste0(vnames, ",\\; \\operatorname{Cov}(X, Y) = ", ptex(CXY))
    steps <- c(steps, list(
      step(sprintf("The rules for covariance %s: constants vanish, the covariance is linear in each argument, and \\(\\operatorname{Cov}(X, X) = \\operatorname{Var}(X)\\):", book_ref("kovarians")), generic),
      step("The known numbers:", vnames),
      step("Insert:", sprintf("\\operatorname{Cov}(%s,\\ %s) = %s = %s", Ut, Vt, ct(outer(a, b)), ptex(cv))),
      step(sprintf("The variance of a sum %s, \\(\\operatorname{Var}(aX + bY) = a^2\\operatorname{Var}(X) + b^2\\operatorname{Var}(Y) + 2ab\\operatorname{Cov}(X, Y)\\):", book_ref("varians_sum")),
           sprintf("\\operatorname{Var}(%s) = %s = %s, \\qquad \\operatorname{Var}(%s) = %s = %s", Ut, ct(outer(a, a)),
                   ptex(VU), Vt, ct(outer(b, b)), ptex(VV)))))
    code <- c(code, if (mode == "tal") c(sprintf("S <- matrix(c(%s, %s, %s, %s), 2)   # Var(X), Cov(X, Y); Cov(X, Y), Var(Y)", rnum(VX), rnum(CXY), rnum(CXY), rnum(VY)),
                                          sprintf("a <- c(%s); b <- c(%s)   # the coefficients of X and Y in U and V",
                                                  paste(rnum(a), collapse = ", "), paste(rnum(b), collapse = ", ")),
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
      step(sprintf("Covariance from the definition %s:", book_ref("kovarians")),
           "\\operatorname{Cov}(U, V) = E[UV] - E[U]\\,E[V]"),
      step(paste0("The moments needed (from the distributions; e.g. \\(E[X^2] = \\operatorname{Var}(X) + (E[X])^2\\)",
                  if (any(vapply(dists, function(d) identical(d$dist, "exponential"), logical(1))))
                    paste0(", and for \\(X \\sim \\text{Exponential}(\\lambda)\\), \\(E[X^n] = n!/\\lambda^n\\)",
                           sheet_ref("gamma_fkt")),
                  "):"), paste(mt, collapse = ",\\quad ")),
      step("The expected value is linear, so take it term by term:",
           sprintf("\\begin{aligned} E[%s] &= %s = %s \\\\ E[%s] &= %s = %s \\end{aligned}", Ut, eU$tex, ptex(eU$value),
                   Vt, eV$tex, ptex(eV$value))),
      step("Expand \\(UV\\), and take the expected value term by term:",
           sprintf("\\begin{aligned} UV &= %s \\\\ E[UV] &= %s = %s \\end{aligned}", mp_tex(mUV, VARS), eUV$tex,
                   ptex(eUV$value))),
      step("Insert:", sprintf("\\operatorname{Cov}(%s,\\ %s) = %s - %s \\cdot %s = %s", Ut, Vt, ptex(eUV$value), fmtp(eU$value), fmtp(eV$value), ptex(cv))),
      step("The variances in the same way, \\(\\operatorname{Var}(U) = E[U^2] - (E[U])^2\\):",
           sprintf("\\operatorname{Var}(%s) = %s - %s = %s, \\qquad \\operatorname{Var}(%s) = %s - %s = %s", Ut,
                   ptex(eU2$value), sq_tex(eU$value), ptex(VU),
                   Vt, ptex(eV2$value), sq_tex(eV$value), ptex(VV)))))
  }
  if (mode == "fordelinger") {
    sim <- vapply(seq_len(nv), function(i) {
      d <- dists[[i]]
      if (d$kind == "liste") sprintf("%s <- sample(c(%s), N, replace = TRUE, prob = c(%s))", vars[i],
                                     paste(rnum(d$x), collapse = ", "), paste(rnum(d$p), collapse = ", "))
      else sprintf("%s <- %s", vars[i], DIST_SAMPLERS[[d$dist]]$code(d$P))
    }, "")
    code <- c("set.seed(1); N <- 1e6   # check by simulation", sim,
              sprintf("U <- %s; V <- %s", U_txt, V_txt), "cov(U, V)   # close to the exact value")
  }
  answers <- c(answers, list(answer(sprintf("\\operatorname{Cov}(%s,\\ %s)", Ut, Vt), cv),
                             answer(sprintf("\\operatorname{Var}(%s)", Ut), VU),
                             answer(sprintf("\\operatorname{Var}(%s)", Vt), VV)))
  if (VU > 1e-14 && VV > 1e-14) {
    rho <- cv / sqrt(VU * VV)
    steps <- c(steps, list(step(sprintf("The correlation %s:", book_ref("korrelation")),
      sprintf("\\rho(%s,\\ %s) = \\frac{\\operatorname{Cov}(U, V)}{\\sqrt{\\operatorname{Var}(U)\\operatorname{Var}(V)}} = \\frac{%s}{\\sqrt{%s \\cdot %s}} = %s", Ut, Vt, ptex(cv), ptex(VU), ptex(VV), fmt(rho)))))
    answers <- c(answers, list(answer(sprintf("\\rho(%s,\\ %s)", Ut, Vt), rho, exact = FALSE, exact_tex = recognize_constant(rho))))
    sgn <- if (rho > 1e-12) "positively correlated" else if (rho < -1e-12) "negatively correlated" else "uncorrelated"
    steps <- c(steps, list(step(sprintf("The sign: \\(U\\) and \\(V\\) are %s.", sgn))))
  }
  # Middelværdier, når de kan findes
  mean_known <- if (mode == "tal") !is.na(EX) && !is.na(EY) else TRUE
  if (mean_known) {
    EUv <- if (mode == "tal") sum(lu * c(1, EX, EY)) else E(mU)$value
    EVv <- if (mode == "tal") sum(lv * c(1, EX, EY)) else E(mV)$value
    if (mode == "tal") steps <- c(steps, list(step(sprintf("The expected value is linear %s:", book_ref("linearitet")),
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
  exponential = function(e) list(m = call("/", 1, call("(", e$lambda)),
                                 v = call("/", 1, call("^", call("(", e$lambda), 2))),
  uniform = function(e) list(m = call("/", call("(", call("+", e$a, e$b)), 2),
                             v = call("/", call("^", call("(", call("-", e$b, e$a)), 2), 12)),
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
  if (length(missing)) stop(sprintf("Write the parameter %s of Y as an expression in x, e.g. x.", paste(missing, collapse = ", ")), call. = FALSE)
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
    step("The model in two stages:",
         sprintf("X \\sim %s, \\qquad Y \\mid X = x \\sim %s(%s)", dist_name_tex(distX, PX), ytex, ypar)),
    step("The conditional expectation and variance follow from the formulas for the distribution of \\(Y\\) given \\(X = x\\):",
         sprintf("%s \\quad\\Rightarrow\\quad E[Y \\mid X = x] = %s, \\quad \\operatorname{Var}(Y \\mid X = x) = %s",
                 COND_FORMULA_TEX[[distY]], mt, vt)),
    step(sprintf("The law of total expectation %s: take the expected value of \\(E[Y \\mid X]\\) over \\(X\\). Use \\(E[X] = %s\\) and \\(E[X^2] = \\operatorname{Var}(X) + (E[X])^2 = %s\\):",
                 book_ref("itereret"), ptex(EX), ptex(VX + EX^2)),
         sprintf("E[Y] = E\\big[E[Y \\mid X]\\big] = %s", lin_E(cm$m, Em))),
    step(sprintf("The law of total variance %s, \\(\\operatorname{Var}(Y) = E[\\operatorname{Var}(Y \\mid X)] + \\operatorname{Var}(E[Y \\mid X])\\). First term:", book_ref("total_varians")),
         lin_E(cm$v, Ev)),
    step("Second term, the variance of \\(E[Y \\mid X]\\):",
         sprintf("\\operatorname{Var}(%s) = E[(%s)^2] - (E[%s])^2 = %s - %s = %s", up(mt), up(mt), up(mt), ptex(Em2),
                 sq_tex(Em), ptex(Vm))),
    step("Add the two terms:", sprintf("\\operatorname{Var}(Y) = %s + %s = %s", ptex(Ev), ptex(Vm), ptex(VYv))))
  answers <- list(answer("E[Y \\mid X]", up(mt)), answer("\\operatorname{Var}(Y \\mid X)", up(vt)),
                  answer("E[Y]", Em), answer("\\operatorname{Var}(Y)", VYv))
  code <- c("set.seed(1); N <- 1e6   # check by simulation in two stages",
            sprintf("x <- %s", DIST_SAMPLERS[[distX]]$code(PX)),
            sprintf("y <- %s   # one Y for each x", Y_GIVEN_X[[distY]]$code(y_exprs)),
            "mean(y); var(y)   # close to E[Y] and Var(Y)")
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}
