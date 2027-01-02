# Simulering (Monte Carlo) ------------------------------------------------------------
#
# Store tals lov: gennemsnittet af N uafhængige kopier af g(X) nærmer sig E[g(X)].
# Integraler: ∫_a^b g(x) dx = (b - a) · E[g(U)] med U ~ Uniform(a, b).
# set.seed() gør resultatet reproducerbart, så appen er deterministisk.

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
  g <- make_fun(g_expr, "x")
  set.seed(seed)
  x <- DIST_SAMPLERS[[dist]]$r(N, P)
  gx <- g(x)
  if (any(!is.finite(gx))) stop("g(x) gives infinite or invalid values for some of the simulated x.",
                                call. = FALSE)
  est <- mean(gx); s <- sd(gx); se <- s / sqrt(N)
  g_lang <- parse_safe(g_expr, "x")
  gX <- to_tex(str2lang(gsub("\\bx\\b", "X", g_expr, perl = TRUE)))
  name <- dist_name_tex(dist, P)

  # (2) Den eksakte værdi i hånden, (3) tjekket i R uden simulering
  EH <- expect_hand(dist, P, g_lang, "E[g(X)]", gX)
  g2 <- call("^", call("(", g_lang), 2)
  EH2 <- if (EH$exists) expect_hand(dist, P, g2, "E[g(X)^2]", sprintf("\\left(%s\\right)^2", gX))
  ex <- if (EH$exists) EH$value else NA
  exV <- if (EH$exists && is.finite(EH2$value)) EH2$value - ex^2 else NA
  lot_intro <- if (EH$L$disc) sprintf("\\(X\\) is discrete, so \\(E[g(X)]\\) is a sum %s, with \\(g(x) = %s\\):", book_ref("lotus"), to_tex(g_lang))
               else sprintf("LOTUS %s with \\(g(x) = %s\\) and the limits from \\(R_X\\):", book_ref("kont_forv"), to_tex(g_lang))
  if (!EH$exists) {
    ex_steps <- list(step(paste(lot_intro, sprintf("But \\(E[|g(X)|] = \\infty\\): the %s of \\(|g(x)|\\) times the %s diverges, so \\(E[g(X)]\\) does not exist, and there is no exact value. The law of large numbers requires a finite mean, so mean(Y) does not settle down as \\(N\\) grows.",
                                                  if (EH$L$disc) "sum" else "integral", if (EH$L$disc) "PMF" else "PDF")),
                          EH$L$general, heading = "Exact value by hand"))
  } else {
    ex_steps <- c(list(expect_lotus_step(EH, lot_intro)),
                  if (!is.null(EH$poly) && !identical(EH$poly$lin, "E[X]"))
                    list(expect_poly_step(EH, "The same with linearity and the formulas for the distribution of \\(X\\).")))
    ex_steps[[1]]$heading <- "Exact value by hand"
    c2 <- lotus_r_code(dist, P, g2); c1 <- lotus_r_code(dist, P, g_lang)
    vstep <- step("\\(\\operatorname{Var}(g(X)) = E[g(X)^2] - (E[g(X)])^2\\), with \\(E[g(X)^2]\\) from LOTUS:",
                  sprintf("\\operatorname{Var}(g(X)) = %s - %s = %s", num_exact_tex(EH2$value), sq_exact_tex(ex), num_exact_tex(exV)))
    ex_steps <- c(ex_steps, list(
      step(NULL, sub = list(summary = "Variance, only if the problem asks for it",
                            steps = list(expect_lotus_step(EH2, lot_intro), vstep,
                                         mc_check_step(c("# Var(g(X)) = E[g(X)^2] - (E[g(X)])^2", c1$pre,
                                                         sprintf("Eg <- %s", c1$expr), sprintf("Eg2 <- %s", c2$expr),
                                                         sprintf("Eg2 - Eg^2   # %s", fmt_txt(exV))),
                                                       "Check in R: the variance", EH$L$disc)))),
      mc_check_step(c(sprintf("# E[g(X)] = %s", if (EH$L$disc) "sum of g(k) * P(X = k)" else "integral of g(x) * f_X(x)"),
                      c1$pre, sprintf("%s   # %s", c1$expr, fmt_txt(ex))), "Check in R (no simulation)", EH$L$disc)))
  }

  sim_steps <- c(list(
    step(sprintf("Simulate \\(N = %s\\) independent values of \\(X\\), and compute \\(g(x)\\) for each:", mc_N_txt(N)),
         sprintf("X_1, \\ldots, X_N \\sim %s, \\quad g(x) = %s", name, to_tex(g_lang)),
         heading = "Simulation: law of large numbers and standard error"),
    step("The estimate is the mean:", tpl("\\hat{E}[g(X)] = \\frac{1}{N} \\sum_{i=1}^{N} g(X_i) = `e`", e = est)),
    step("The variance of \\(g(X)\\) is estimated by the sample variance:",
         tpl("\\widehat{\\operatorname{Var}}(g(X)) = s^2 = `v`", v = s^2)),
    lln_step(N, est, se, list(var = sprintf("g(X) = %s", gX), target = "E[g(X)]"))
  ), mc_summary_steps(est, se, N))

  code <- sd_code_nice(c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- %s", DIST_SAMPLERS[[dist]]$code(P)),
            sprintf("Y <- %s   # Y = g(X)", gsub("\\bx\\b", "X", g_expr)),
            "mean(Y)             # estimate of E[g(X)]",
            "var(Y)              # estimate of Var(g(X))",
            "sd(Y) / sqrt(N)     # standard error"))
  answers <- list(answer("\\hat{E}[g(X)]\\ (\\text{simulated})", est, exact = FALSE),
                  answer("\\widehat{\\operatorname{Var}}(g(X))\\ (\\text{simulated})", s^2, exact = FALSE),
                  answer("\\text{SE}", se, exact = FALSE))
  if (is.finite(ex)) answers <- c(answers, list(mc_exact_answer("E[g(X)]", ex, EH$hand)))
  if (is.finite(exV)) answers <- c(answers, list(mc_exact_answer("\\operatorname{Var}(g(X))", exV, EH$hand && EH2$hand)))

  res <- new_result(answers, c(ex_steps, sim_steps), code = code,
    notes = c(if (is.finite(ex)) list(mc_compare_note(est, ex, se, EH$hand)),
              list("The same seed gives the same numbers every time. Change the seed to see how much the estimate varies.")),
    plot_caption = c("<b>Running mean.</b> The curve shows the mean of the first \\(n\\) simulations. The dashed black line is the exact value. As \\(n\\) grows, the curve settles around it: that is the law of large numbers."),
    plot = running_mean_plot(gx, if (is.finite(ex)) ex else NA, "mean of g(X)"))
  res$code_first <- TRUE   # opgaven beder om R-koden, så den står lige under svaret
  res
}

# N som tekst med punktum som tusindtalsskilletegn (1.000.000)
mc_N_txt <- function(N) format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)

# Svaret med den eksakte værdi: "exact" med brøken (1/3 ≈ 0.333333), når den er regnet i hånden, ellers "numerical"
mc_exact_answer <- function(lab, v, hand) {
  if (hand) answer(paste0(lab, "\\ (\\text{exact})"), v, exact = FALSE, exact_tex = exact_tex_or_null(v))
  else answer(paste0(lab, "\\ (\\text{numerical})"), v, exact = FALSE)
}

# Sammenligningen på én linje: "Simulated 0.3281, exact 0.3333, difference 0.14 standard errors."
mc_compare_note <- function(est, ex, se, hand) {
  k <- abs(est - ex) / se
  paste0(sprintf("Simulated %s, %s %s, difference %s standard errors.", fmt_txt(signif(est, 4)),
                 if (hand) "exact" else "numerical", fmt_txt(signif(ex, 4)), fmt_txt(round(k, 2))),
         if (k > 4) " More than 4 standard errors almost never happens by chance: something is wrong in the simulation code or in the exact calculation.")
}

# Kodeblokken, der regner den eksakte værdi uden simulering (adskilt fra simuleringskoden)
mc_check_step <- function(code, title, disc = FALSE) {
  s <- step(paste(if (disc) "sum() over the values" else "integrate()",
                  "is a numerical check, not an exact calculation. Write the steps above in the exam."),
            heading = if (title == "Check in R (no simulation)") title)
  s$code <- code
  s$code_title <- title
  s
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
  g_lang <- parse_safe(g_expr, "x")
  gtex <- to_tex(g_lang)
  itex <- tpl("\\int_{`a`}^{`b`} `g` \\,dx", a = a, b = b, g = gtex)

  # (2) I hånden med en stamfunktion, (3) integrate() uden simulering
  ex_steps <- list()
  H <- NULL
  if (is.finite(ex)) {
    H <- def_integral_hand(g_lang, a, b, ex)
    s1 <- if (!is.null(H)) step(sprintf("Find an antiderivative with the rules from the overview of integration rules, \\(G(x) = %s\\), and insert the limits:", H$G_tex),
                                paste(itex, "=", H$tex))
          else step("No exact calculation by hand found. The value below is numerical integration.", paste(itex, "\\approx", fmt(ex)))
    s1$heading <- "Exact value by hand"
    if (!is.null(H) && length(H$steps)) s1$sub <- list(summary = "The integration rules used", steps = H$steps)
    ex_steps <- list(s1, mc_check_step(c("# The integral without simulation",
                                          sprintf("integrate(function(x) %s, %s, %s)$value   # %s", g_expr, rnum(a), rnum(b), fmt_txt(ex))),
                                        "Check in R (no simulation)"))
  }

  sim_steps <- c(list(
    step("Write the integral as an expected value. If \\(U \\sim \\text{Uniform}(a, b)\\), the PDF is \\(1/(b - a)\\), so:",
         tpl("\\int_{`a`}^{`b`} `g` \\,dx = (b - a) \\cdot E[g(U)] = `w` \\cdot E[g(U)]", a = a, b = b,
             g = gtex, w = w), heading = "Simulation: law of large numbers and standard error"),
    step(sprintf("Simulate \\(N = %s\\) uniform values, and take the mean:", mc_N_txt(N)),
         tpl("\\int \\approx `w` \\cdot \\frac{1}{N}\\sum_{i=1}^{N} g(U_i) = `w` \\cdot `m` = `e`", w = w,
             m = mean(gu), e = est)),
    lln_step(N, mean(gu), sd(gu) / sqrt(N),
             list(var = "g(U)\\text{ with }U \\sim \\text{Uniform}(a, b)", target = "E[g(U)]"))
  ), mc_summary_steps(est, se, N))

  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- runif(N, min = %s, max = %s)", rnum(a), rnum(b)),
            sprintf("Y <- %s", gsub("\\bx\\b", "X", g_expr)),
            if (a == 0 && b == 1) "mean(Y)                  # Monte Carlo estimate"
            else sprintf("(%s - %s) * mean(Y)          # Monte Carlo estimate", rnum(b), rnum(a)),
            if (a == 0 && b == 1) "sd(Y) / sqrt(N)          # standard error"
            else sprintf("(%s - %s) * sd(Y) / sqrt(N)  # standard error", rnum(b), rnum(a)))
  answers <- list(answer("\\text{MC estimate}\\ (\\text{simulated})", est, exact = FALSE), answer("\\text{SE}", se, exact = FALSE))
  if (is.finite(ex)) answers <- c(answers, list(mc_exact_answer(itex, ex, !is.null(H))))

  res <- new_result(answers, c(ex_steps, sim_steps), code = code,
    notes = c(if (is.finite(ex)) list(mc_compare_note(est, ex, se, !is.null(H))),
              list("The same seed gives the same numbers every time. Change the seed to see how much the estimate varies.")),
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

  # (2) E[Y] i hånden (trin a–e), Var(Y) foldet, (3) tjek i R uden simulering. Samme trin som Total varians
  tv <- tv_derivation(distX, PX, distY, y_exprs)
  ex_steps <- tv$e_steps
  ex_steps[[1]]$heading <- "Exact value by hand"
  ex_steps <- c(ex_steps, list(
    step(NULL, paper = list(intro = "E[Y] with the law of total expectation.", lines = tv$paper_lines)),
    step(NULL, sub = list(summary = "Variance, only if the problem asks for it",
                          steps = c(tv$v_steps, list(mc_check_step(tv$code_V, "Check in R: the variance", grepl("sum", tv$code_E[1])))))),
    mc_check_step(tv$code_E, "Check in R (no simulation)", grepl("sum", tv$code_E[1]))))

  ytex <- if (distY == "normal") "N" else sprintf("\\text{%s}", sub("\\(.*", "", Y_GIVEN_X[[distY]]$label))
  ypar <- paste(vapply(pars, function(nm) to_tex(str2lang(y_exprs[[nm]])), ""), collapse = ",\\ ")
  sim_steps <- c(list(
    step(sprintf("Simulate in two stages. First \\(N = %s\\) values of \\(X\\), then for each \\(x\\) one value of \\(Y\\) with the parameters \\(x\\) gives:", mc_N_txt(N)),
         sprintf("X_i \\sim %s, \\qquad Y_i \\mid X_i = x \\sim %s(%s)", dist_name_tex(distX, PX), ytex, ypar),
         heading = "Simulation: law of large numbers and standard error"),
    step("The estimate of \\(E[Y]\\) is the mean of the simulated \\(Y\\) values:",
         tpl("\\bar{Y} = \\frac{1}{N}\\sum_{i=1}^N Y_i = `e`", e = est)),
    lln_step(N, est, se, list(var = "Y", target = "E[Y]"))), mc_summary_steps(est, se, N))
  code <- sd_code_nice(c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("X <- %s", DIST_SAMPLERS[[distX]]$code(PX)),
            sprintf("Y <- %s   # one Y for each X", Y_GIVEN_X[[distY]]$code(lapply(y_exprs, function(e) gsub("\\bx\\b", "X", e)))),
            "mean(Y)              # estimate of E[Y]",
            "var(Y)               # estimate of Var(Y)"))
  answers <- list(answer("\\bar{Y}\\ (\\text{simulated})", est, exact = FALSE),
                  answer("\\widehat{\\operatorname{Var}}(Y)\\ (\\text{simulated})", s^2, exact = FALSE),
                  answer("\\text{SE}", se, exact = FALSE), mc_exact_answer("E[Y]", tv$EY, tv$hand),
                  mc_exact_answer("\\operatorname{Var}(Y)", tv$VY, tv$v_hand))
  res <- new_result(answers, c(ex_steps, sim_steps), code = code,
    notes = list(mc_compare_note(est, tv$EY, se, tv$hand),
                 "The same seed gives the same numbers every time. Change the seed to see how much the estimate varies."),
    plot_caption = "<b>Running mean</b> of \\(Y\\) after \\(n\\) simulations. The dashed black line is the exact \\(E[Y]\\).",
    plot = running_mean_plot(y, tv$EY, "mean of Y"))
  res$code_first <- TRUE
  res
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
