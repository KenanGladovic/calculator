# Loven om total forventning og total varians i hånden -------------------------------------------------------
#
# Fælles for siden Betinget forventning og total varians (solve_total_var, kap. 5) og Simulation i to trin
# (solve_mc_two_stage). X følger en standardfordeling, og givet X = x følger Y en fordeling med parametre i x.
# tv_derivation() giver trinnene a–e for E[Y] ("Write this on paper" = a–d), trinnene for Var(Y) og R-kode,
# der regner begge uden simulering. expect_hand() regner E[e(X)] i hånden, når det kan gøres med pensums
# metoder (linearitet med E[X] og E[X²], eller LOTUS med en stamfunktion), og siger det ellers.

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
# Middelværdien i ord, og hvilke parametre den bruger (resten nævnes som "not used for E[Y]")
COND_MEAN_WHY <- list(
  normal = list(txt = "The mean of \\(N(\\mu, \\sigma^2)\\) is \\(\\mu\\)", used = "mu"),
  poisson = list(txt = "The mean of \\(\\text{Poisson}(\\lambda)\\) is \\(\\lambda\\)", used = "lambda"),
  exponential = list(txt = "The mean of \\(\\text{Exponential}(\\lambda)\\) is \\(1/\\lambda\\)", used = "lambda"),
  uniform = list(txt = "The mean of \\(\\text{Uniform}(a, b)\\) is \\((a + b)/2\\)", used = c("a", "b")),
  binomial = list(txt = "The mean of \\(\\text{Binomial}(n, p)\\) is \\(np\\)", used = c("n", "p")))
COND_PAR_WORD <- c(sigma2 = "variance")

nice_x <- function(e) tryCatch(with_var("x", ms_tex(ms_of(e, function(z) NA))), error = function(err) to_tex(e))
# Et tal i anden med num_exact_tex (ingen gættede lange brøker): (1/3)^2, 4.32332^2
sq_exact_tex <- function(v) {
  t <- num_exact_tex(v)
  if (v < 0 || !grepl("^[0-9.]+$", t)) sprintf("\\left(%s\\right)^2", t) else paste0(t, "^2")
}

# x → X i TeX (E[Y | X = x] = x, dvs. E[Y | X] = X)
tv_up <- function(t) gsub("(?<![A-Za-z\\\\])x(?![A-Za-z])", "X", t, perl = TRUE)

# E[e(X)] led for led, når e er et polynomium af grad højst 2 i x: E[2X + 1] = 2E[X] + 1 = 2 · 1/2 + 1.
# E[X] og E[X²] = Var(X) + (E[X])² kommer fra fordelingens formler. NULL, hvis e ikke er et sådant polynomium.
poly_expect_hand <- function(dist, P, e) {
  m <- tryCatch(mp_of(e, "x"), error = function(err) NULL)
  if (is.null(m) || mp_deg(m) > 2) return(NULL)
  spec <- dist_spec(dist)
  EX <- snap(spec$mean(P), 1e-12); VX <- snap(spec$var(P), 1e-12); EX2 <- VX + EX^2
  mom <- function(k) c(1, EX, EX2)[k + 1]
  ex <- mp_expect(m, list(mom), "X")
  ins <- character()
  for (k in names(m)) {
    p <- as.integer(k); cf <- m[[k]]
    mag <- if (p > 0 && abs(abs(cf) - 1) < 1e-12) "" else num_exact_tex(abs(cf))
    mv <- num_exact_tex(mom(p))
    if (mom(p) < 0) mv <- sprintf("\\left(%s\\right)", mv)
    piece <- if (p == 0) mag else if (nzchar(mag)) paste(mag, "\\cdot", mv) else mv
    ins <- c(ins, paste0(if (cf < 0) "- " else if (length(ins)) "+ " else "", piece))
  }
  deg <- mp_deg(m)
  list(value = ex$value, deg = deg, lin = ex$tex, ins = paste(ins, collapse = " "),
       ex_tex = if (deg >= 1) spec$mean_tex(P),
       ex2_tex = if (deg >= 2) sprintf("E[X^2] = \\operatorname{Var}(X) + (E[X])^2 = %s + %s = %s", num_exact_tex(VX),
                                       sq_exact_tex(EX), num_exact_tex(EX2)))
}

# E[e(X)] i hånden. lhs: venstresiden i TeX (fx "E[Y]"), what: udtrykket i TeX med X (fx "X" eller "1/X").
# Giver list(value, exists, hand, poly, L, H, chain_poly, chain_lotus, text_lotus, sub) hvor
#   poly: linearitet (poly_expect_hand), H: LOTUS med stamfunktion (def_integral_hand), hand = poly eller H fandtes,
#   chain_lotus: LOTUS-kæden med den eksakte værdi, eller med den numeriske, og text_lotus siger hvilken
expect_hand <- function(dist, P, e, lhs, what) {
  L <- mc_lotus(dist, P, paste(deparse(e, width.cutoff = 500L), collapse = ""))
  poly <- poly_expect_hand(dist, P, e)
  H <- if (!L$disc && L$exists) def_integral_hand(L$integrand, L$lo, L$hi, L$value) else NULL
  lt <- if (L$disc) "" else sprintf("_{%s}^{%s}", mc_lim_tex(L$lo), mc_lim_tex(L$hi))
  ek <- if (L$disc) tv_up(gsub("(?<![A-Za-z\\\\])x(?![A-Za-z])", "k", nice_x(e), perl = TRUE)) else nice_x(e)
  ekp <- if (ek %in% c("x", "k")) ek else sprintf("\\left(%s\\right)", ek)
  gen <- if (L$disc) sprintf("\\sum_{k} %s P(X = k)", ekp) else sprintf("\\int%s %s f_X(x) \\, dx", lt, ekp)
  rhs <- if (L$disc) L$main else sub("^.*? = ", "", L$insert)
  val <- if (is.null(poly)) L$value else poly$value
  ex_t <- exact_tex_or_null(val)
  # Med stamfunktion: grænserne indsat. Kun linearitet: integralet står opstillet med værdien fra lineariteten.
  # Ellers: den numeriske værdi med ≈
  chain_lotus <- if (!is.null(H)) paste(c(lhs, gen, rhs, H$tex), collapse = " = ")
                 else if (!is.null(poly)) paste(c(lhs, gen, rhs, num_exact_tex(poly$value)), collapse = " = ")
                 else paste(paste(c(lhs, gen, rhs), collapse = " = "), "\\approx", fmt(L$value))
  text_lotus <- if (!is.null(H)) sprintf("An antiderivative is \\(G(x) = %s\\).", H$G_tex) else if (!is.null(poly)) NULL else if (L$disc) "No exact calculation by hand found. The value below is a numerical sum."
                else "No exact calculation by hand found. The value below is numerical integration."
  chain_poly <- if (!is.null(poly)) {
    if (identical(poly$lin, "E[X]")) paste(lhs, "=", poly$ex_tex)
    else paste(unique(c(lhs, sprintf("E[%s]", what), poly$lin, poly$ins, num_exact_tex(poly$value))), collapse = " = ")
  }
  list(value = val, exists = L$exists, hand = !is.null(poly) || !is.null(H), poly = poly, L = L, H = H,
       exact_tex = if (!is.null(poly) || !is.null(H)) ex_t, chain_poly = chain_poly, chain_lotus = chain_lotus,
       text_lotus = text_lotus,
       sub = if (!is.null(H) && length(H$steps)) list(summary = "The integration rules used", steps = H$steps))
}

# Trinnet med E[e(X)] som integral eller sum (LOTUS), med den eksakte udregning, når den findes
expect_lotus_step <- function(EH, intro) {
  if (!is.null(EH$text_lotus)) intro <- sub(":$", ".", intro)
  s <- step(paste(c(intro, EH$text_lotus), collapse = " "), EH$chain_lotus)
  if (!is.null(EH$sub)) s$sub <- EH$sub
  s
}

# Trinnet med E[e(X)] ved linearitet, med E[X] (og E[X²]) fra fordelingens formler
expect_poly_step <- function(EH, intro) {
  p <- EH$poly
  txt <- if (identical(p$lin, "E[X]") || p$deg == 0) intro
         else paste0(intro, " Use \\(", p$ex_tex, "\\)", if (p$deg >= 2) paste0(" and \\(", p$ex2_tex, "\\)"), ":")
  step(txt, EH$chain_poly)
}

tv_derivation <- function(distX, PX, distY, y_exprs) {
  pars <- names(Y_GIVEN_X[[distY]]$params)
  missing <- pars[!nzchar(trimws(unlist(y_exprs[pars])))]
  if (length(missing)) stop(sprintf("Write the parameter %s of Y as an expression in x, e.g. x.", paste(missing, collapse = ", ")), call. = FALSE)
  el <- lapply(setNames(pars, pars), function(nm) tryCatch(parse_safe(y_exprs[[nm]], "x"), error = function(e) stop(sprintf("%s: %s", nm, conditionMessage(e)), call. = FALSE)))
  cm <- COND_MOMENTS[[distY]](el)
  mf <- make_fun(deparse1(cm$m), "x"); vf <- make_fun(deparse1(cm$v), "x")
  # Tallene som før (solve_total_var's svar er uændrede)
  Em <- snap(exact_expect(distX, PX, mf), 1e-9); Em2 <- snap(exact_expect(distX, PX, function(t) mf(t)^2), 1e-9)
  Ev <- snap(exact_expect(distX, PX, vf), 1e-9)
  Vm <- Em2 - Em^2; VY <- Ev + Vm
  mt <- nice_x(cm$m); vt <- nice_x(cm$v); M <- tv_up(mt); V <- tv_up(vt)
  ytex <- if (distY == "normal") "N" else sprintf("\\text{%s}", sub("\\(.*", "", Y_GIVEN_X[[distY]]$label))
  ypar <- paste(vapply(pars, function(nm) to_tex(el[[nm]]), ""), collapse = ",\\ ")
  model_tex <- sprintf("X \\sim %s, \\qquad Y \\mid X = x \\sim %s(%s)", dist_name_tex(distX, PX), ytex, ypar)
  why <- COND_MEAN_WHY[[distY]]
  unused <- setdiff(pars, why$used)
  unused_txt <- vapply(unused, function(u) sprintf(" The %s \\(%s\\) is not used for \\(E[Y]\\).",
                                                   COND_PAR_WORD[[u]] %||% "parameter", to_tex(el[[u]])), "")
  cond_tex <- sprintf("E[Y \\mid X = x] = %s, \\quad \\text{i.e.} \\quad E[Y \\mid X] = %s", mt, M)

  EH <- expect_hand(distX, PX, cm$m, "E[Y]", M)
  Mp <- if (M == "X") M else sprintf("\\left(%s\\right)", M)
  sa <- step("(a) The model in two stages:", model_tex)
  sb <- step(paste0("(b) The conditional mean. ", why$txt, ".", paste(unused_txt, collapse = ""), " So:"), cond_tex)
  sc <- step(sprintf("(c) The law of total expectation %s: take the expected value of \\(E[Y \\mid X]\\) over \\(X\\):", book_ref("itereret")),
             sprintf("E[Y] = E\\big[E[Y \\mid X]\\big] = E[%s]", M))
  lot_intro <- if (EH$L$disc) sprintf("LOTUS %s: \\(X\\) is discrete, so it is a sum over the values of \\(X\\).", book_ref("lotus"))
               else sprintf("LOTUS %s with the limits from \\(R_X\\).", book_ref("kont_forv"))
  if (!is.null(EH$poly)) {
    sd <- expect_poly_step(EH, "(d) Insert the expected value from the formulas for the distribution of \\(X\\).")
    se <- expect_lotus_step(EH, paste("(e) The same as", if (EH$L$disc) "a sum" else "an integral", "as a check, with", lot_intro))
    e_steps <- list(sa, sb, sc, sd, se)
    paper <- list(sa, sb, sc, sd)
  } else {
    sd <- expect_lotus_step(EH, paste0("(d) There is no formula for \\(E[", M, "]\\) in the table of distributions, so use ", lot_intro))
    e_steps <- list(sa, sb, sc, sd)
    paper <- e_steps
  }
  paper_lines <- lapply(paper, function(s) list(text = s$text, tex = s$tex))

  # Varians: E[Var(Y | X)] + Var(E[Y | X])
  VH <- expect_hand(distX, PX, cm$v, sprintf("E[%s]", V), V)
  m2 <- call("^", call("(", cm$m), 2)
  M2H <- expect_hand(distX, PX, m2, sprintf("E[%s^2]", Mp), sprintf("%s^2", Mp))
  first <- if (!is.null(VH$poly)) expect_poly_step(VH, sprintf("First term, with \\(\\operatorname{Var}(Y \\mid X = x) = %s\\).", vt))
           else expect_lotus_step(VH, sprintf("First term, with \\(\\operatorname{Var}(Y \\mid X = x) = %s\\).", vt))
  second_tex <- if (identical(mt, "x")) dist_spec(distX)$var_tex(PX)
    else sprintf("\\operatorname{Var}(%s) = E[%s^2] - (E[%s])^2 = %s - %s = %s", M, Mp, M, num_exact_tex(Em2), sq_exact_tex(Em),
                 num_exact_tex(Vm))
  second <- c(if (!identical(mt, "x")) list(if (!is.null(M2H$poly)) expect_poly_step(M2H, sprintf("\\(E[%s^2]\\) for the second term.", Mp))
                                           else expect_lotus_step(M2H, sprintf("\\(E[%s^2]\\) for the second term:", Mp))),
              list(step("Second term, the variance of \\(E[Y \\mid X]\\):", second_tex)))
  v_steps <- c(list(step(sprintf("The law of total variance %s:", book_ref("total_varians")),
                         "\\operatorname{Var}(Y) = E[\\operatorname{Var}(Y \\mid X)] + \\operatorname{Var}(E[Y \\mid X])"),
                    first),
               second,
               list(step("Add the two terms:", sprintf("\\operatorname{Var}(Y) = %s + %s = %s", num_exact_tex(Ev), num_exact_tex(Vm),
                                                         num_exact_tex(VY)))))

  # R-kode uden simulering
  cE <- lotus_r_code(distX, PX, cm$m); cV <- lotus_r_code(distX, PX, cm$v); cM2 <- lotus_r_code(distX, PX, m2)
  kind <- if (EH$L$disc) "sum of E[Y | X = k] * P(X = k)" else "integral of E[Y | X = x] * f_X(x)"
  code_E <- c(paste("# E[Y] =", kind), cE$pre, sprintf("%s   # %s", cE$expr, fmt_txt(Em)))
  code_V <- c("# Var(Y) = E[Var(Y | X)] + Var(E[Y | X])", cE$pre,
              sprintf("EY <- %s", cE$expr), sprintf("EV <- %s   # E[Var(Y | X)]", cV$expr),
              sprintf("EM2 <- %s   # E[E[Y | X]^2]", cM2$expr), sprintf("EV + EM2 - EY^2   # %s", fmt_txt(VY)))
  list(EY = Em, VY = VY, Ev = Ev, Vm = Vm, mt = mt, vt = vt, M = M, V = V, model_tex = model_tex,
       e_steps = e_steps, paper_lines = paper_lines, v_steps = v_steps, code_E = code_E, code_V = code_V,
       hand = EH$hand, exact_tex = EH$exact_tex, exists = EH$exists,
       v_hand = VH$hand && (identical(mt, "x") || M2H$hand), v_exact_tex = exact_tex_or_null(VY))
}
