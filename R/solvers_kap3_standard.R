# Kapitel 3: Diskrete standardfordelinger ----------------------------------------
#
# Parametriseringen følger bogen (Pishro-Nik). Vigtigt: bogens Geometric og
# Pascal tæller ANTAL FORSØG, mens R's dgeom/dnbinom tæller ANTAL FIASKOER.
# Oversættelsen sker her, så R-koden altid giver bogens svar.

DISC_DISTS <- list(
  bernoulli = list(
    label = "Bernoulli(p)",
    about = "One trial that either succeeds (X = 1) or fails (X = 0). E.g. whether a throw of a die gives a six.",
    params = list(p = list(label = "p (probability of success)", default = "0.3", type = "prob")),
    support = function(P) c(0, 1),
    d = function(x, P) dbinom(x, 1, P$p),
    p = function(x, P) pbinom(x, 1, P$p),
    mean = function(P) P$p, var = function(P) P$p * (1 - P$p),
    pmf_tex = "P(X = k) = p^k (1-p)^{1-k}, \\quad k \\in \\{0, 1\\}",
    pmf_par = function(P, nt) sprintf("P(X = k) = %s^{k} %s^{1-k}", pow_base(P$p, nt), pow_base(1 - P$p, nt)),
    blk = function(k, P, nt) prod_lines(list(pmf_pow(P$p, k, nt), pmf_pow(1 - P$p, 1 - k, nt)), nt),
    kdesc = function(k, P) if (k == 1) "success" else "failure",
    mean_tex = function(P) tpl("E[X] = p = `m`", m = P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = p(1-p) = `p` \\cdot `q` = `v`", p = P$p, q = 1 - P$p,
                              v = P$p * (1 - P$p)),
    mean_r = c(code = "p", form = "p"), var_r = c(code = "p * (1 - p)", form = "p(1 - p)"),
    r_d = function(x, P) sprintf("dbinom(%s, size = 1, prob = %s)", x, rnum(P$p)),
    r_p = function(x, P) sprintf("pbinom(%s, size = 1, prob = %s)", x, rnum(P$p))
  ),
  binomial = list(
    label = "Binomial(n, p)",
    about = "X is the number of successes in n independent trials, each succeeding with probability p. E.g. the number of sixes in 10 throws.",
    params = list(n = list(label = "n (number of trials)", default = "10", type = "int"),
                  p = list(label = "p (probability of success)", default = "0.3", type = "prob")),
    support = function(P) c(0, P$n),
    d = function(x, P) dbinom(x, P$n, P$p),
    p = function(x, P) pbinom(x, P$n, P$p),
    mean = function(P) P$n * P$p, var = function(P) P$n * P$p * (1 - P$p),
    pmf_tex = "P(X = k) = \\binom{n}{k} p^k (1-p)^{n-k}, \\quad k = 0, 1, \\ldots, n",
    pmf_par = function(P, nt) sprintf("P(X = k) = \\binom{%s}{k} %s^{k} %s^{%s-k}", fmt(P$n), pow_base(P$p, nt),
                                      pow_base(1 - P$p, nt), fmt(P$n)),
    blk = function(k, P, nt) prod_lines(list(pmf_binom(P$n, k, nt), pmf_pow(P$p, k, nt), pmf_pow(1 - P$p, P$n - k, nt)), nt),
    kdesc = function(k, P) sprintf("%s success%s", fmt_txt(k), if (k == 1) "" else "es"),
    mean_tex = function(P) tpl("E[X] = np = `n` \\cdot `p` = `m`", n = P$n, p = P$p, m = P$n * P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = np(1-p) = `n` \\cdot `p` \\cdot `q` = `v`", n = P$n, p = P$p,
                              q = 1 - P$p, v = P$n * P$p * (1 - P$p)),
    mean_r = c(code = "n * p", form = "np"), var_r = c(code = "n * p * (1 - p)", form = "np(1 - p)"),
    r_d = function(x, P) sprintf("dbinom(%s, size = %s, prob = %s)", x, P$n, rnum(P$p)),
    r_p = function(x, P) sprintf("pbinom(%s, size = %s, prob = %s)", x, P$n, rnum(P$p))
  ),
  geometric = list(
    label = "Geometric(p) – number of trials until the first success",
    about = "X is the number of trials until the first success (the successful trial is counted), so X = 1, 2, 3, … E.g. the number of throws until the first six.",
    params = list(p = list(label = "p (probability of success)", default = "0.3", type = "prob")),
    support = function(P) c(1, Inf),
    d = function(x, P) dgeom(x - 1, P$p),
    p = function(x, P) pgeom(x - 1, P$p),
    mean = function(P) 1 / P$p, var = function(P) (1 - P$p) / P$p^2,
    pmf_tex = "P(X = k) = (1-p)^{k-1} p, \\quad k = 1, 2, 3, \\ldots",
    pmf_par = function(P, nt) sprintf("P(X = k) = %s^{k-1} \\cdot %s", pow_base(1 - P$p, nt), nt(P$p)),
    blk = function(k, P, nt) prod_lines(list(pmf_pow(1 - P$p, k - 1, nt), list(s = nt(P$p), v = P$p)), nt),
    kdesc = function(k, P) sprintf("first success on trial %s", fmt_txt(k)),
    cdf_closed = function(x, P) tpl("P(X \\le x) = 1 - (1-p)^{x} = 1 - `q`^{`x`}", q = 1 - P$p, x = x),
    mean_tex = function(P) tpl("E[X] = \\frac{1}{p} = \\frac{1}{`p`} = `m`", p = P$p, m = 1 / P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{1-p}{p^2} = \\frac{`q`}{`p`^2} = `v`", q = 1 - P$p,
                              p = P$p, v = (1 - P$p) / P$p^2),
    mean_r = c(code = "1 / p", form = "1/p"), var_r = c(code = "(1 - p) / p^2", form = "(1 - p)/p^2"),
    r_d = function(x, P) sprintf("dgeom(%s - 1, prob = %s)", x, rnum(P$p)),
    r_p = function(x, P) sprintf("pgeom(%s - 1, prob = %s)", x, rnum(P$p)),
    r_note = "R's dgeom() counts the number of failures before the first success. X in [IPSR] counts trials, so 1 is subtracted: P(X = x) = dgeom(x - 1, p)."
  ),
  pascal = list(
    label = "Pascal(m, p) – number of trials until the m-th success",
    about = "X is the number of trials until the m-th success, so X = m, m + 1, … Geometric is the case m = 1.",
    params = list(m = list(label = "m (number of successes)", default = "3", type = "int"),
                  p = list(label = "p (probability of success)", default = "0.3", type = "prob")),
    support = function(P) c(P$m, Inf),
    d = function(x, P) dnbinom(x - P$m, P$m, P$p),
    p = function(x, P) pnbinom(x - P$m, P$m, P$p),
    mean = function(P) P$m / P$p, var = function(P) P$m * (1 - P$p) / P$p^2,
    pmf_tex = "P(X = k) = \\binom{k-1}{m-1} p^m (1-p)^{k-m}, \\quad k = m, m+1, \\ldots",
    pmf_par = function(P, nt) sprintf("P(X = k) = \\binom{k-1}{%s} %s^{%s} %s^{k-%s}", fmt(P$m - 1), pow_base(P$p, nt),
                                      fmt(P$m), pow_base(1 - P$p, nt), fmt(P$m)),
    blk = function(k, P, nt) prod_lines(list(pmf_binom(k - 1, P$m - 1, nt), pmf_pow(P$p, P$m, nt), pmf_pow(1 - P$p, k - P$m, nt)), nt),
    kdesc = function(k, P) sprintf("success number %s on trial %s", fmt_txt(P$m), fmt_txt(k)),
    mean_tex = function(P) tpl("E[X] = \\frac{m}{p} = \\frac{`m`}{`p`} = `r`", m = P$m, p = P$p, r = P$m / P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{m(1-p)}{p^2} = \\frac{`m` \\cdot `q`}{`p`^2} = `v`",
                              m = P$m, q = 1 - P$p, p = P$p, v = P$m * (1 - P$p) / P$p^2),
    mean_r = c(code = "m / p", form = "m/p"), var_r = c(code = "m * (1 - p) / p^2", form = "m(1 - p)/p^2"),
    r_d = function(x, P) sprintf("dnbinom(%s - %s, size = %s, prob = %s)", x, P$m, P$m, rnum(P$p)),
    r_p = function(x, P) sprintf("pnbinom(%s - %s, size = %s, prob = %s)", x, P$m, P$m, rnum(P$p)),
    r_note = "R's dnbinom() counts the number of failures before the m-th success. X in [IPSR] counts trials, so m is subtracted: P(X = x) = dnbinom(x - m, m, p)."
  ),
  poisson = list(
    label = "Poisson(λ)",
    about = "X is the number of events in a fixed period of time, when they occur independently with average λ. E.g. the number of calls in an hour. Also approximates Binomial(n, p) with large n and small p, with λ = np.",
    params = list(lambda = list(label = "λ (average number)", default = "3", type = "pos")),
    support = function(P) c(0, Inf),
    d = function(x, P) dpois(x, P$lambda),
    p = function(x, P) ppois(x, P$lambda),
    mean = function(P) P$lambda, var = function(P) P$lambda,
    pmf_tex = "P(X = k) = \\frac{\\lambda^k}{k!} e^{-\\lambda}, \\quad k = 0, 1, 2, \\ldots",
    pmf_par = function(P, nt) sprintf("P(X = k) = \\frac{%s^{k}}{k!} e^{-%s}", pow_base(P$lambda, nt), nt(P$lambda)),
    # lambda^k, k! og e^{-lambda} hver for sig med værdien under
    blk = function(k, P, nt) {
      a <- pmf_pow(P$lambda, k, nt, always = TRUE); f <- factorial(k); e <- exp(-P$lambda)
      c(sprintf("\\frac{%s}{%s} \\cdot %s", a$s, pmf_ub(sprintf("%s!", fmt(k)), f, nt), pmf_ub(sprintf("e^{-%s}", nt(P$lambda)), e, fmt)),
        sprintf("\\frac{%s}{%s} \\cdot %s", nt(a$v), nt(f), fmt(e)))
    },
    kdesc = function(k, P) sprintf("%s event%s", fmt_txt(k), if (k == 1) "" else "s"),
    mean_tex = function(P) tpl("E[X] = \\lambda = `l`", l = P$lambda),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\lambda = `l`", l = P$lambda),
    mean_r = c(code = "lambda", form = "lambda"), var_r = c(code = "lambda", form = "lambda"),
    r_d = function(x, P) sprintf("dpois(%s, lambda = %s)", x, rnum(P$lambda)),
    r_p = function(x, P) sprintf("ppois(%s, lambda = %s)", x, rnum(P$lambda))
  )
)

# Kort begrundelse for hver model, så den kan skrives af, når opgaven siger
# "argumentér for, hvilken fordeling du vælger".
DISC_MODEL_WHY <- list(
  bernoulli = "Model: one trial with two outcomes, success (1) with probability \\(p\\) and failure (0). Hence Bernoulli.",
  binomial = "Model: a fixed number \\(n\\) of independent trials with the same probability \\(p\\) of success, and \\(X\\) counts the number of successes. Hence Binomial.",
  geometric = "Model: independent trials with the same probability \\(p\\) of success, and \\(X\\) counts the number of trials up to and including the first success. Hence Geometric.",
  pascal = "Model: independent trials with the same probability \\(p\\) of success, and \\(X\\) counts the number of trials up to and including the \\(m\\)-th success. Hence Pascal.",
  poisson = "Model: \\(X\\) counts the number of events in a fixed period of time, the events occur independently of each other, and the average \\(\\lambda\\) is known. Hence Poisson (also a good approximation to Binomial with large \\(n\\) and small \\(p\\), \\(\\lambda = np\\))."
)

DISC_QUERIES <- c(
  "P(X = x)" = "eq", "P(X ≤ x)" = "le", "P(X < x)" = "lt",
  "P(X ≥ x)" = "ge", "P(X > x)" = "gt", "Interval, e.g. P(a < X ≤ b)" = "between",
  "Quantile: smallest x with P(X ≤ x) ≥ q" = "quantile", "Whole PMF" = "pmf"
)

parse_params <- function(spec, raw) {
  P <- list()
  for (nm in names(spec$params)) {
    ps <- spec$params[[nm]]
    txt <- raw[[nm]]
    P[[nm]] <- switch(ps$type,
      prob = parse_prob(txt, nm),
      int = parse_int(txt, nm, min = 0),
      pos = { v <- parse_num(txt, nm); if (v <= 0) stop(sprintf("%s must be positive.", nm), call. = FALSE); v },
      num = parse_num(txt, nm)
    )
  }
  if (!is.null(P[["m"]]) && P[["m"]] < 1) stop("m must be at least 1.", call. = FALSE)
  if (!is.null(P[["k"]]) && !is.null(P[["b"]]) && P[["k"]] > P[["b"]] + P[["r"]]) stop("k cannot be larger than b + r.", call. = FALSE)
  P
}

# PMF'en trin for trin: én blok pr. k (30.12.2026) -----------------------------------
# nt formaterer et tal i mellemregningerne: brøk, når parametrene er skrevet som brøker, ellers decimaltal
num_fun <- function(frac) if (frac) val_tex else function(v) fmt(v)

# Grundtallet i en potens: en brøk står i parentes
pow_base <- function(b, nt) {
  s <- nt(b)
  if (grepl("frac", s, fixed = TRUE)) sprintf("\\left(%s\\right)", s) else s
}

# Faktor med sin værdi skrevet under
pmf_ub <- function(s, v, nt) sprintf("\\underbrace{%s}_{%s}", s, nt(v))

# Potensen b^e (værdien under, når den giver 1, eller altid) og binomialkoefficienten (altid værdien under)
pmf_pow <- function(b, e, nt, always = FALSE) {
  s <- sprintf("%s^{%s}", pow_base(b, nt), fmt(e))
  v <- b^e
  list(s = if (always || v == 1) pmf_ub(s, v, nt) else s, v = v)
}
pmf_binom <- function(a, b, nt) {
  v <- choose(a, b)
  list(s = pmf_ub(sprintf("\\binom{%s}{%s}", fmt(a), fmt(b)), v, nt), v = v)
}

# Faktorerne sat ind og deres værdier: c("f1 · f2 · f3", "v1 · v2 · v3")
prod_lines <- function(fs, nt) {
  c(paste(vapply(fs, `[[`, "", "s"), collapse = " \\cdot "),
    paste(vapply(fs, function(f) nt(f$v), ""), collapse = " \\cdot "))
}

# Facit: brøk og decimaltal i brøktilstand, ellers decimaltal
res_tex <- function(v, frac) {
  fr <- if (frac) frac_tex(v)
  if (is.null(fr)) return(fmt(v))
  paste(fr, if (abs(v * 1e4 - round(v * 1e4)) < 1e-8) "=" else "\\approx", fmt(v))
}

# Over 5 led: de to første, ... og det sidste
short_terms <- function(x) if (length(x) > 5) c(x[1:2], "\\dots", x[length(x)]) else x

pmf_block <- function(D, P, k, nt, frac) {
  step(sprintf("\\(k = %s\\) (%s):", fmt(k), D$kdesc(k, P)),
       paste(c(sprintf("P(X = %s)", fmt(k)), unique(c(D$blk(k, P, nt), res_tex(D$d(k, P), frac)))), collapse = " = "))
}

pmf_blocks <- function(D, P, ks, nt, frac, max_full = 5) {
  one <- function(k) pmf_block(D, P, k, nt, frac)
  n <- length(ks)
  if (n <= max_full) return(lapply(ks, one))
  c(lapply(ks[1:2], one),
    list(step(sprintf("\\(\\vdots\\) The same for \\(k = %s, \\ldots, %s\\).", fmt(ks[3]), fmt(ks[n - 1])))),
    list(one(ks[n])))
}

# Leddene i P(ev) som blokke og til sidst summen med tal
terms_steps <- function(D, P, ks, ev, nt, frac) {
  if (!length(ks)) return(list(step(sprintf("No values in \\(%s\\), so the probability is 0.", ev))))
  vals <- D$d(ks, P)
  s <- pmf_blocks(D, P, ks, nt, frac)
  if (length(ks) > 1) {
    s <- c(s, list(step("Add the terms:", paste(c(
      sprintf("P(%s)", ev), paste(short_terms(sprintf("P(X = %s)", fmt(ks))), collapse = " + "),
      paste(short_terms(vapply(vals, nt, "")), collapse = " + "), res_tex(sum(vals), frac)), collapse = " = "))))
  }
  if (length(ks) > 6) {
    s <- c(s, list(step(sprintf("The sum has %s terms, so in practice use the CDF \\(F(x) = P(X \\le x)\\) (in R: the p function). %s",
                                length(ks), book_ref("cdf")))))
    if (!is.null(D$cdf_closed) && ks[1] <= D$support(P)[1]) s <- c(s, list(step("Closed form:", D$cdf_closed(max(ks), P))))
  }
  s
}

# frac: parametrene er skrevet som brøker (modulet ser efter / i felterne). NULL: brøker, hvis p ikke er et kort decimaltal
solve_disc <- function(dist, P, query, x = NA, a = NA, b = NA, q = NA, a_strict = FALSE, b_strict = FALSE,
                       frac = NULL) {
  D <- DISC_DISTS[[dist]]
  PS <- std_sym(D)   # parametrene som navne i R-koden (n, p), se std_code()
  sup <- D$support(P)
  lo <- sup[1]
  Fx <- function(t) if (t < lo) 0 else D$p(t, P)
  frac <- frac %||% any(vapply(P, function(v) grepl("frac", ptex(v), fixed = TRUE), TRUE))
  nt <- num_fun(frac)
  rng <- function(a, b) if (b >= a) seq(a, b) else numeric(0)
  # P(X <= h) (upper = FALSE) eller P(X >= h) (upper = TRUE): leddene i hændelsen, eller i komplementet, hvis det har færre
  # led. lab er spørgsmålet, som det står i svaret
  sum_or_compl <- function(lab, h, upper, v, compl_text = "The complement has fewer terms, so use it:") {
    a <- if (upper) max(h, lo) else lo
    b <- if (upper) sup[2] else min(h, sup[2])
    ca <- if (upper) lo else h + 1
    cb <- if (upper) h - 1 else sup[2]
    n_ev <- max(0, b - a + 1); n_c <- max(0, cb - ca + 1)
    ev <- sprintf("X %s %s", if (upper) "\\ge" else "\\le", fmt(h))
    if (n_c < n_ev) {
      cev <- if (upper) sprintf("X \\le %s", fmt(h - 1)) else sprintf("X \\ge %s", fmt(h + 1))
      c(list(step(compl_text, sprintf("%s = 1 - P(%s)", lab, cev))),
        terms_steps(D, P, rng(ca, cb), cev, nt, frac),
        list(step(NULL, sprintf("%s = 1 - %s = %s", lab, fmt(1 - v), fmt(v)))))
    } else terms_steps(D, P, rng(a, b), ev, nt, frac)
  }
  # Første trin: en begrundelse for modellen, som kan skrives af ("argumentér for fordelingen")
  steps <- list(
    step(paste(DISC_MODEL_WHY[[dist]], book_ref("speciel_disk")), sprintf("X \\sim %s", dist_name_tex(dist, P))),
    step(paste("The probability mass function (PMF)", book_ref("pmf")) |> paste0(", first with letters, then with the parameters inserted:"),
         sprintf("\\begin{array}{l} %s \\\\ %s \\end{array}", D$pmf_tex, D$pmf_par(P, nt))))
  notes <- if (!is.null(D$r_note)) list(D$r_note) else NULL
  if (dist == "binomial") {
    notes <- c(notes, list(list(summary = "What is \\(\\binom{n}{k}\\)?",
                                text = "\\(\\binom{n}{k}\\) counts the ways to choose which \\(k\\) of the \\(n\\) trials succeed. It is not a fraction.")))
  }

  # Diskret fraktil: mindste x med F(x) >= q. Svaret bliver x, og resten beregnes som P(X <= x)
  if (query == "quantile") {
    if (is.na(q) || q <= 0 || q >= 1) stop("q must lie strictly between 0 and 1.", call. = FALSE)
    xq <- lo
    while (Fx(xq) < q - 1e-12 && xq - lo < 1e6) xq <- xq + 1
    r_q <- switch(dist,
      bernoulli = sprintf("qbinom(%s, size = 1, prob = p)", rnum(q)),
      binomial = sprintf("qbinom(%s, size = n, prob = p)", rnum(q)),
      geometric = sprintf("qgeom(%s, prob = p) + 1", rnum(q)),
      pascal = sprintf("qnbinom(%s, size = m, prob = p) + m", rnum(q)),
      poisson = sprintf("qpois(%s, lambda = lambda)", rnum(q)))
    steps <- c(steps, list(
      step("Go up through the values until the CDF reaches q for the first time. That value is the quantile:",
           tpl("F(`a`) = `fa` < `q` \\le F(`b`) = `fb` \\;\\Rightarrow\\; x = `b`",
               a = xq - 1, fa = Fx(xq - 1), q = q, b = xq, fb = Fx(xq)))))
    x <- xq
    query <- "le"
    q_ans <- answer(tpl("\\min\\{x : P(X \\le x) \\ge `q`\\}", q = q), xq)
    q_code <- sprintf("%s   # smallest x with F(x) >= %s", r_q, rnum(q))
  } else q_ans <- NULL

  if (!query %in% c("between", "pmf")) {
    if (is.na(x)) stop("Give x.", call. = FALSE)
    if (abs(x - round(x)) > 1e-9) notes <- c(notes, "x is not an integer. X only takes integer values, so it is rounded appropriately.")
  }
  fl <- floor(x + 1e-9); ce <- ceiling(x - 1e-9)

  res <- switch(query,
    eq = {
      k <- round(x)
      v <- if (abs(x - k) > 1e-9) 0 else D$d(k, P)
      steps <- c(steps, list(
        if (abs(x - k) > 1e-9) step(sprintf("\\(X\\) only takes integer values, so \\(P(X = %s) = 0\\).", fmt(x)))
        else if (k < lo || k > sup[2]) step(sprintf("\\(k = %s\\) is outside the range of \\(X\\), so \\(P(X = %s) = 0\\).", fmt(k), fmt(k)))
        else pmf_block(D, P, k, nt, frac)))
      list(lab = tpl("P(X = `x`)", x = x), v = v, code = D$r_d(round(x), PS),
           mark = if (v > 0) list(x = round(x), y0 = Fx(round(x) - 1), y1 = Fx(round(x))),
           cap = if (v > 0) sprintf("Thick black line: the jump at \\(x = %s\\), from \\(F(%s)\\) up to \\(F(%s)\\). The height of the jump is \\(P(X = %s)\\), exactly like the bar on the left.",
                         fmt_txt(round(x)), fmt_txt(round(x) - 1), fmt_txt(round(x)), fmt_txt(round(x))))
    },
    le = {
      v <- Fx(fl)
      steps <- c(steps, sum_or_compl(tpl("P(X \\le `x`)", x = x), fl, FALSE, v))
      list(lab = tpl("P(X \\le `x`)", x = x), v = v, code = D$r_p(fl, PS), mark = list(x = fl, y0 = 0, y1 = v),
           cap = sprintf("Thick black line: from 0 up to \\(F(%s)\\). The answer \\(P(X \\le %s)\\) is read directly as the height of the staircase at %s.",
                         fmt_txt(fl), fmt_txt(x), fmt_txt(fl)))
    },
    lt = {
      h <- ce - 1; v <- Fx(h)
      steps <- c(steps, list(step("X is integer-valued, so strictly less than x corresponds to at most x − 1:",
                                  tpl("P(X < `x`) = P(X \\le `h`)", x = x, h = h))),
                 sum_or_compl(tpl("P(X \\le `h`)", h = h), h, FALSE, v))
      list(lab = tpl("P(X < `x`)", x = x), v = v, code = D$r_p(h, PS), mark = list(x = h, y0 = 0, y1 = v),
           cap = sprintf("Thick black line: from 0 up to \\(F(%s)\\). Since X is integer-valued, \\(P(X < %s) = F(%s)\\).",
                         fmt_txt(h), fmt_txt(x), fmt_txt(h)))
    },
    ge = {
      h <- ce - 1; v <- 1 - Fx(h)
      steps <- c(steps, sum_or_compl(tpl("P(X \\ge `x`)", x = x), ce, TRUE, v,
                                     "Use the complement (especially when \\(X\\) can be arbitrarily large):"))
      list(lab = tpl("P(X \\ge `x`)", x = x), v = v,
           code = c(sprintf("1 - %s", D$r_p(h, PS)), sprintf("# or: %s", sub("\\)$", ", lower.tail = FALSE)", D$r_p(h, PS)))),
           mark = list(x = h, y0 = Fx(h), y1 = 1),
           cap = sprintf("Thick black line: from \\(F(%s)\\) up to 1. The length is \\(1 - F(%s) = P(X \\ge %s)\\).",
                         fmt_txt(h), fmt_txt(h), fmt_txt(x)))
    },
    gt = {
      v <- 1 - Fx(fl)
      steps <- c(steps, sum_or_compl(tpl("P(X > `x`)", x = x), fl + 1, TRUE, v, "Use the complement:"))
      list(lab = tpl("P(X > `x`)", x = x), v = v, code = sprintf("1 - %s", D$r_p(fl, PS)),
           mark = list(x = fl, y0 = Fx(fl), y1 = 1),
           cap = sprintf("Thick black line: from \\(F(%s)\\) up to 1. The length is \\(1 - F(%s) = P(X > %s)\\).",
                         fmt_txt(fl), fmt_txt(fl), fmt_txt(x)))
    },
    between = {
      if (is.na(a) || is.na(b)) stop("Give both a and b.", call. = FALSE)
      if (a > b) stop("a must be less than or equal to b.", call. = FALSE)
      # Mindste og største heltal i intervallet: a < X betyder X ≥ ⌊a⌋ + 1, X < b betyder X ≤ ⌈b⌉ − 1
      ac <- if (a_strict) floor(a + 1e-9) + 1 else ceiling(a - 1e-9)
      bf <- if (b_strict) ceiling(b - 1e-9) - 1 else floor(b + 1e-9)
      v <- if (bf >= ac) max(0, Fx(bf) - Fx(ac - 1)) else 0
      ra <- if (a_strict) "<" else "\\le"; rb <- if (b_strict) "<" else "\\le"
      ev <- tpl("`a` `ra` X `rb` `b`", a = a, b = b, ra = ra, rb = rb)
      if (a_strict || b_strict) {
        steps <- c(steps,
                   list(step("\\(X\\) only takes integer values. Rewrite the interval so that both limits are included (\\(\\le\\)):",
                                    tpl("P(`ev`) = P(`ac` \\le X \\le `bf`)", ev = ev, ac = ac, bf = bf))))
      }
      steps <- c(steps, list(step("Write as a difference of CDFs. Subtract F at the number just below the lowest value:",
                                  tpl("P(`ac` \\le X \\le `bf`) = F(`bf`) - F(`a1`) = `fb` - `fa` = `v`",
                                      ac = ac, bf = bf, a1 = ac - 1, fb = Fx(bf), fa = Fx(ac - 1), v = v))),
                 terms_steps(D, P, rng(max(ac, lo), min(bf, sup[2])), tpl("`a` \\le X \\le `b`", a = ac, b = bf), nt, frac))
      list(lab = sprintf("P(%s)", ev), v = v,
           code = sprintf("%s - %s", D$r_p(bf, PS), D$r_p(ac - 1, PS)),
           mark = if (bf >= ac) list(x = bf, y0 = Fx(ac - 1), y1 = Fx(bf)),
           cap = sprintf("Thick black line: from \\(F(%s)\\) up to \\(F(%s)\\). The length is \\(F(%s) - F(%s) = P(%s)\\). Note that \\(F(%s)\\) is subtracted, not \\(F(%s)\\), otherwise \\(P(X = %s)\\) is lost.",
                         fmt_txt(ac - 1), fmt_txt(bf), fmt_txt(bf), fmt_txt(ac - 1), ev,
                         fmt_txt(ac - 1), fmt_txt(ac), fmt_txt(ac)))
    },
    pmf = {
      fin <- is.finite(sup[2])
      ks <- if (fin) seq(lo, sup[2]) else lo + 0:2
      vals <- D$d(ks, P)
      steps <- c(steps, pmf_blocks(D, P, ks, nt, frac, max_full = 6), list(
        if (fin) step("Check: the probabilities sum to 1:",
                      paste(c("\\sum_k P(X = k)", paste(short_terms(vapply(vals, nt, "")), collapse = " + "), fmt(sum(vals))),
                            collapse = " = "))
        else step(sprintf("\\(X\\) takes infinitely many values \\(k = %s, %s, \\ldots\\), so the PMF cannot be listed in full. The table below gives \\(P(X = k)\\) for the first values.",
                          fmt(lo), fmt(lo + 1)))))
      shown <- if (length(ks) <= 6) ks else c(ks[1:2], ks[length(ks)])
      list(answers = lapply(shown, function(k) answer(sprintf("P(X = %s)", fmt(k)), D$d(k, P))),
           code = D$r_d(sprintf("%s:%s", lo, max(ks)), PS))
    }
  )

  m <- D$mean(P); vv <- D$var(P)
  steps <- c(steps, list(
    step(paste("Expected value", book_ref("forventning")) |> paste0(":"), D$mean_tex(P),
         heading = "Expected value and variance"),
    step(paste("Variance and standard deviation, only if the problem asks for it", book_ref("varians")) |> paste0(":"),
         paste0(D$var_tex(P), tpl(", \\quad \\sigma = \\sqrt{`v`} = `s`", v = vv, s = sqrt(vv))))
  ))

  # Tabel og plot
  hi_tab <- if (is.finite(sup[2])) sup[2] else {
    h <- lo; while (D$p(h, P) < 0.9999 && h - lo < 200) h <- h + 1; h
  }
  hi_tab <- max(hi_tab, if (!is.na(x) && is.finite(x)) min(fl, lo + 200) else lo)
  if (hi_tab - lo > 60) hi_tab <- lo + 60
  xs <- seq(lo, hi_tab)
  in_event <- switch(query, eq = xs == round(x), le = xs <= fl, lt = xs < x,
                     ge = xs >= x, gt = xs > x, pmf = rep(TRUE, length(xs)),
                     between = (if (a_strict) xs > a else xs >= a) & (if (b_strict) xs < b else xs <= b))
  tab <- data.frame(check.names = FALSE, x = xs, "P(X = x)" = D$d(xs, P), "P(X ≤ x)" = D$p(xs, P))

  r <- new_result(
    answers = c(if (!is.null(q_ans)) list(q_ans),
                if (query == "pmf") res$answers else list(answer(res$lab, res$v)),
                list(answer(std_form_label(D$mean_tex(P)), m), answer(std_form_label(D$var_tex(P)), vv),
                     answer("\\sigma_X", sqrt(vv), exact = FALSE))),
    steps = steps,
    code = std_code(D, P, res$code, res$lab, pre = if (!is.null(q_ans)) q_code),
    table = tab,
    notes = notes,
    plot_caption = c(
      "<b>Left: the probability mass function (PMF).</b> The height of a bar is \\(P(X = x)\\). The dark bars are the \\(x\\) values that make up the event, and the answer is the sum of their heights.",
      "<b>Right: the cumulative distribution function (CDF)</b> \\(F(x) = P(X \\le x)\\). It is a staircase, because \\(X\\) only takes integer values. A filled dot is the value at the point, an open dot is the value just before the jump, and each jump is as high as the bar on the left.",
      res$cap),
    plot = function() {
      par(mfrow = c(1, 2))
      h <- D$d(xs, P)
      plot(xs, h, type = "h", lwd = 6, lend = 1, col = ifelse(in_event, COL_INK, COL_FILL),
           xlab = "x", ylab = "P(X = x)", ylim = c(0, max(h) * 1.08), bty = "l", las = 1)
      abline(h = 0, col = COL_GRID)

      # CDF som trappefunktion: fyldt prik = F(x), åben prik = værdien lige før springet
      Fv <- D$p(xs, P)
      xl <- c(lo - 1, max(xs) + 1)
      plot(NA, xlim = xl, ylim = c(0, 1), xlab = "x", ylab = "F(x) = P(X ≤ x)", bty = "l", las = 1)
      abline(h = c(0, 1), col = COL_GRID)
      segments(c(xl[1], xs), c(0, Fv), c(xs, xl[2]), c(0, Fv), lwd = 2, col = COL_INK)
      cex <- if (length(xs) > 30) 0.5 else 0.8
      points(xs, c(0, head(Fv, -1)), pch = 21, bg = "white", col = COL_INK, cex = cex)
      points(xs, Fv, pch = 19, col = COL_INK, cex = cex)
      draw_cdf_marks(list(res$mark))
    }
  )
  # Hele PMF'en: flere svar, så intet hovedsvar
  if (query == "pmf") r$main <- 0
  r
}
