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
    pmf_tex = "P(X = x) = p^x (1-p)^{1-x}, \\quad x \\in \\{0, 1\\}",
    pmf_sub = function(x, P) tpl("`p`^{`x`}(1-`p`)^{`y`}", p = P$p, x = x, y = 1 - x),
    mean_tex = function(P) tpl("E[X] = p = `m`", m = P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = p(1-p) = `p` \\cdot `q` = `v`", p = P$p, q = 1 - P$p,
                              v = P$p * (1 - P$p)),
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
    pmf_tex = "P(X = x) = \\binom{n}{x} p^x (1-p)^{n-x}, \\quad x = 0, 1, \\ldots, n",
    pmf_sub = function(x, P) tpl("\\binom{`n`}{`x`} `p`^{`x`} \\cdot `q`^{`y`}", n = P$n, x = x, p = P$p, q = 1 - P$p,
                                 y = P$n - x),
    mean_tex = function(P) tpl("E[X] = np = `n` \\cdot `p` = `m`", n = P$n, p = P$p, m = P$n * P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = np(1-p) = `n` \\cdot `p` \\cdot `q` = `v`", n = P$n, p = P$p,
                              q = 1 - P$p, v = P$n * P$p * (1 - P$p)),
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
    pmf_tex = "P(X = x) = (1-p)^{x-1} p, \\quad x = 1, 2, 3, \\ldots",
    pmf_sub = function(x, P) tpl("`q`^{`y`} \\cdot `p`", q = 1 - P$p, y = x - 1, p = P$p),
    cdf_closed = function(x, P) tpl("P(X \\le x) = 1 - (1-p)^{x} = 1 - `q`^{`x`}", q = 1 - P$p, x = x),
    mean_tex = function(P) tpl("E[X] = \\frac{1}{p} = \\frac{1}{`p`} = `m`", p = P$p, m = 1 / P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{1-p}{p^2} = \\frac{`q`}{`p`^2} = `v`", q = 1 - P$p,
                              p = P$p, v = (1 - P$p) / P$p^2),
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
    pmf_tex = "P(X = x) = \\binom{x-1}{m-1} p^m (1-p)^{x-m}, \\quad x = m, m+1, \\ldots",
    pmf_sub = function(x, P) tpl("\\binom{`a`}{`b`} `p`^{`m`} \\cdot `q`^{`y`}", a = x - 1, b = P$m - 1, p = P$p,
                                 m = P$m, q = 1 - P$p, y = x - P$m),
    mean_tex = function(P) tpl("E[X] = \\frac{m}{p} = \\frac{`m`}{`p`} = `r`", m = P$m, p = P$p, r = P$m / P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{m(1-p)}{p^2} = \\frac{`m` \\cdot `q`}{`p`^2} = `v`",
                              m = P$m, q = 1 - P$p, p = P$p, v = P$m * (1 - P$p) / P$p^2),
    r_d = function(x, P) sprintf("dnbinom(%s - %s, size = %s, prob = %s)", x, P$m, P$m, rnum(P$p)),
    r_p = function(x, P) sprintf("pnbinom(%s - %s, size = %s, prob = %s)", x, P$m, P$m, rnum(P$p)),
    r_note = "R's dnbinom() counts the number of failures before the m-th success. X in [IPSR] counts trials, so m is subtracted: P(X = x) = dnbinom(x - m, m, p)."
  ),
  hypergeometric = list(
    label = "Hypergeometric(b, r, k)",
    about = "Draw k balls without replacement from an urn with b blue and r red. X is the number of blue. E.g. the number of women in a committee of 5 from a group.",
    params = list(b = list(label = "b (number of blue / 'successes' in total)", default = "10", type = "int"),
                  r = list(label = "r (number of red / others)", default = "15", type = "int"),
                  k = list(label = "k (number drawn)", default = "5", type = "int")),
    support = function(P) c(max(0, P$k - P$r), min(P$k, P$b)),
    d = function(x, P) dhyper(x, P$b, P$r, P$k),
    p = function(x, P) phyper(x, P$b, P$r, P$k),
    mean = function(P) P$k * P$b / (P$b + P$r),
    var = function(P) { N <- P$b + P$r; P$k * P$b * P$r * (N - P$k) / (N^2 * (N - 1)) },
    pmf_tex = "P(X = x) = \\frac{\\binom{b}{x}\\binom{r}{k-x}}{\\binom{b+r}{k}}",
    pmf_sub = function(x, P) tpl("\\frac{\\binom{`b`}{`x`}\\binom{`r`}{`y`}}{\\binom{`N`}{`k`}}", b = P$b, x = x,
                                 r = P$r, y = P$k - x, N = P$b + P$r, k = P$k),
    mean_tex = function(P) tpl("E[X] = \\frac{kb}{b+r} = \\frac{`k` \\cdot `b`}{`N`} = `m`", k = P$k, b = P$b,
                               N = P$b + P$r, m = P$k * P$b / (P$b + P$r)),
    var_tex = function(P) { N <- P$b + P$r
      tpl("\\operatorname{Var}(X) = \\frac{kbr(b+r-k)}{(b+r)^2(b+r-1)} = `v`",
          v = P$k * P$b * P$r * (N - P$k) / (N^2 * (N - 1))) },
    r_d = function(x, P) sprintf("dhyper(%s, m = %s, n = %s, k = %s)", x, P$b, P$r, P$k),
    r_p = function(x, P) sprintf("phyper(%s, m = %s, n = %s, k = %s)", x, P$b, P$r, P$k),
    r_note = "In R the parameters are called m = b (success elements), n = r (others) and k = number drawn."
  ),
  poisson = list(
    label = "Poisson(λ)",
    about = "X is the number of events in a fixed period of time, when they occur independently with average λ. E.g. the number of calls in an hour. Also approximates Binomial(n, p) with large n and small p, with λ = np.",
    params = list(lambda = list(label = "λ (average number)", default = "3", type = "pos")),
    support = function(P) c(0, Inf),
    d = function(x, P) dpois(x, P$lambda),
    p = function(x, P) ppois(x, P$lambda),
    mean = function(P) P$lambda, var = function(P) P$lambda,
    pmf_tex = "P(X = x) = \\frac{e^{-\\lambda}\\lambda^x}{x!}, \\quad x = 0, 1, 2, \\ldots",
    pmf_sub = function(x, P) tpl("\\frac{e^{-`l`} \\cdot `l`^{`x`}}{`x`!}", l = P$lambda, x = x),
    mean_tex = function(P) tpl("E[X] = \\lambda = `l`", l = P$lambda),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\lambda = `l`", l = P$lambda),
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
  hypergeometric = "Model: \\(k\\) draws without replacement from \\(b\\) blue and \\(r\\) red, and \\(X\\) counts the number of blue. The trials are not independent, so it is Hypergeometric and not Binomial.",
  poisson = "Model: \\(X\\) counts the number of events in a fixed period of time, the events occur independently of each other, and the average \\(\\lambda\\) is known. Hence Poisson (also a good approximation to Binomial with large \\(n\\) and small \\(p\\), \\(\\lambda = np\\))."
)

DISC_QUERIES <- c(
  "P(X = x)" = "eq", "P(X ≤ x)" = "le", "P(X < x)" = "lt",
  "P(X ≥ x)" = "ge", "P(X > x)" = "gt", "Interval, e.g. P(a < X ≤ b)" = "between",
  "Quantile: smallest x with P(X ≤ x) ≥ q" = "quantile"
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

# Led i en sum P(lo) + ... + P(hi), vist med tal hvis der er få
cum_steps <- function(D, P, lo, hi, what) {
  n <- hi - lo + 1
  if (n <= 0) return(list(step(sprintf("No values in \\(%s\\), so the probability is 0.", what))))
  if (n <= 6) {
    xs <- seq(lo, hi)
    vals <- D$d(xs, P)
    list(step(sprintf("Sum the PMF over \\(%s\\):", what),
              sprintf("\\sum_{x=%s}^{%s} P(X = x) = %s = %s", lo, hi,
                      paste(fmt(vals), collapse = " + "), fmt(sum(vals)))))
  } else {
    s <- list(step(sprintf("The sum over \\(%s\\) has %s terms, so use the CDF \\(F(x) = P(X \\le x)\\) (in R: the p function). %s", what, if (is.finite(n)) n else "infinitely many", book_ref("cdf"))))
    if (!is.null(D$cdf_closed) && lo <= D$support(P)[1]) s <- c(s, list(step("Closed form:", D$cdf_closed(hi, P))))
    s
  }
}

solve_disc <- function(dist, P, query, x = NA, a = NA, b = NA, q = NA, a_strict = FALSE, b_strict = FALSE) {
  D <- DISC_DISTS[[dist]]
  sup <- D$support(P)
  lo <- sup[1]
  Fx <- function(t) if (t < lo) 0 else D$p(t, P)
  # Første trin: en begrundelse for modellen, som kan skrives af ("argumentér for fordelingen")
  steps <- list(
    step(paste(DISC_MODEL_WHY[[dist]], book_ref("speciel_disk")), sprintf("X \\sim %s", dist_name_tex(dist, P))),
    step(paste("The probability mass function (PMF)", book_ref("pmf")) |> paste0(":"), D$pmf_tex))
  notes <- if (!is.null(D$r_note)) list(D$r_note) else NULL

  # Diskret fraktil: mindste x med F(x) >= q. Svaret bliver x, og resten beregnes som P(X <= x)
  if (query == "quantile") {
    if (is.na(q) || q <= 0 || q >= 1) stop("q must lie strictly between 0 and 1.", call. = FALSE)
    xq <- lo
    while (Fx(xq) < q - 1e-12 && xq - lo < 1e6) xq <- xq + 1
    r_q <- switch(dist,
      bernoulli = sprintf("qbinom(%s, size = 1, prob = %s)", rnum(q), rnum(P$p)),
      binomial = sprintf("qbinom(%s, size = %s, prob = %s)", rnum(q), P$n, rnum(P$p)),
      geometric = sprintf("qgeom(%s, prob = %s) + 1", rnum(q), rnum(P$p)),
      pascal = sprintf("qnbinom(%s, size = %s, prob = %s) + %s", rnum(q), P$m, rnum(P$p), P$m),
      hypergeometric = sprintf("qhyper(%s, m = %s, n = %s, k = %s)", rnum(q), P$b, P$r, P$k),
      poisson = sprintf("qpois(%s, lambda = %s)", rnum(q), rnum(P$lambda)))
    steps <- c(steps, list(
      step("Go up through the values until the CDF reaches q for the first time. That value is the quantile:",
           tpl("F(`a`) = `fa` < `q` \\le F(`b`) = `fb` \\;\\Rightarrow\\; x = `b`",
               a = xq - 1, fa = Fx(xq - 1), q = q, b = xq, fb = Fx(xq)))))
    x <- xq
    query <- "le"
    q_ans <- answer(tpl("\\min\\{x : P(X \\le x) \\ge `q`\\}", q = q), xq)
    q_code <- sprintf("%s   # smallest x with F(x) >= %s", r_q, rnum(q))
  } else q_ans <- NULL

  if (query != "between") {
    if (is.na(x)) stop("Give x.", call. = FALSE)
    if (abs(x - round(x)) > 1e-9) notes <- c(notes, "x is not an integer. X only takes integer values, so it is rounded appropriately.")
  }
  fl <- floor(x + 1e-9); ce <- ceiling(x - 1e-9)

  res <- switch(query,
    eq = {
      v <- if (abs(x - round(x)) > 1e-9) 0 else D$d(round(x), P)
      steps <- c(steps,
                 list(step("Insert x:", tpl("P(X = `x`) = `s` = `v`", x = x, s = D$pmf_sub(round(x), P), v = v))))
      list(lab = tpl("P(X = `x`)", x = x), v = v, code = D$r_d(round(x), P),
           mark = if (v > 0) list(x = round(x), y0 = Fx(round(x) - 1), y1 = Fx(round(x))),
           cap = if (v > 0) sprintf("Thick black line: the jump at \\(x = %s\\), from \\(F(%s)\\) up to \\(F(%s)\\). The height of the jump is \\(P(X = %s)\\), exactly like the bar on the left.",
                         fmt_txt(round(x)), fmt_txt(round(x) - 1), fmt_txt(round(x)), fmt_txt(round(x))))
    },
    le = {
      v <- Fx(fl)
      steps <- c(steps, cum_steps(D, P, lo, fl, tpl("x = `lo`, \\ldots, `h`", lo = lo, h = fl)))
      list(lab = tpl("P(X \\le `x`)", x = x), v = v, code = D$r_p(fl, P), mark = list(x = fl, y0 = 0, y1 = v),
           cap = sprintf("Thick black line: from 0 up to \\(F(%s)\\). The answer \\(P(X \\le %s)\\) is read directly as the height of the staircase at %s.",
                         fmt_txt(fl), fmt_txt(x), fmt_txt(fl)))
    },
    lt = {
      h <- ce - 1; v <- Fx(h)
      steps <- c(steps, list(step("X is integer-valued, so strictly less than x corresponds to at most x − 1:",
                                  tpl("P(X < `x`) = P(X \\le `h`)", x = x, h = h))),
                 cum_steps(D, P, lo, h, tpl("x = `lo`, \\ldots, `h`", lo = lo, h = h)))
      list(lab = tpl("P(X < `x`)", x = x), v = v, code = D$r_p(h, P), mark = list(x = h, y0 = 0, y1 = v),
           cap = sprintf("Thick black line: from 0 up to \\(F(%s)\\). Since X is integer-valued, \\(P(X < %s) = F(%s)\\).",
                         fmt_txt(h), fmt_txt(x), fmt_txt(h)))
    },
    ge = {
      h <- ce - 1; v <- 1 - Fx(h)
      steps <- c(steps, list(step("Use the complement (especially when \\(X\\) can be arbitrarily large):",
                                  tpl("P(X \\ge `x`) = 1 - P(X \\le `h`)", x = x, h = h))),
                 cum_steps(D, P, lo, h, tpl("x = `lo`, \\ldots, `h`", lo = lo, h = h)),
                 list(step(NULL, tpl("P(X \\ge `x`) = 1 - `f` = `v`", x = x, f = Fx(h), v = v))))
      list(lab = tpl("P(X \\ge `x`)", x = x), v = v,
           code = c(sprintf("1 - %s", D$r_p(h, P)), "# or with lower.tail = FALSE"),
           mark = list(x = h, y0 = Fx(h), y1 = 1),
           cap = sprintf("Thick black line: from \\(F(%s)\\) up to 1. The length is \\(1 - F(%s) = P(X \\ge %s)\\).",
                         fmt_txt(h), fmt_txt(h), fmt_txt(x)))
    },
    gt = {
      v <- 1 - Fx(fl)
      steps <- c(steps, list(step("Use the complement:", tpl("P(X > `x`) = 1 - P(X \\le `h`)", x = x, h = fl))),
                 cum_steps(D, P, lo, fl, tpl("x = `lo`, \\ldots, `h`", lo = lo, h = fl)),
                 list(step(NULL, tpl("P(X > `x`) = 1 - `f` = `v`", x = x, f = Fx(fl), v = v))))
      list(lab = tpl("P(X > `x`)", x = x), v = v, code = sprintf("1 - %s", D$r_p(fl, P)),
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
                 cum_steps(D, P, max(ac, lo), bf, tpl("x = `a`, \\ldots, `b`", a = max(ac, lo), b = bf)))
      list(lab = sprintf("P(%s)", ev), v = v,
           code = sprintf("%s - %s", D$r_p(bf, P), D$r_p(ac - 1, P)),
           mark = if (bf >= ac) list(x = bf, y0 = Fx(ac - 1), y1 = Fx(bf)),
           cap = sprintf("Thick black line: from \\(F(%s)\\) up to \\(F(%s)\\). The length is \\(F(%s) - F(%s) = P(%s)\\). Note that \\(F(%s)\\) is subtracted, not \\(F(%s)\\), otherwise \\(P(X = %s)\\) is lost.",
                         fmt_txt(ac - 1), fmt_txt(bf), fmt_txt(bf), fmt_txt(ac - 1), ev,
                         fmt_txt(ac - 1), fmt_txt(ac), fmt_txt(ac)))
    }
  )

  m <- D$mean(P); vv <- D$var(P)
  steps <- c(steps, list(
    step(paste("Expected value", book_ref("forventning")) |> paste0(":"), D$mean_tex(P)),
    step(paste("Variance and standard deviation", book_ref("varians")) |> paste0(":"),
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
                     ge = xs >= x, gt = xs > x,
                     between = (if (a_strict) xs > a else xs >= a) & (if (b_strict) xs < b else xs <= b))
  tab <- data.frame(check.names = FALSE, x = xs, "P(X = x)" = D$d(xs, P), "P(X ≤ x)" = D$p(xs, P))

  new_result(
    answers = c(if (!is.null(q_ans)) list(q_ans),
                list(answer(res$lab, res$v), answer("E[X]", m), answer("\\operatorname{Var}(X)", vv),
                     answer("\\sigma_X", sqrt(vv), exact = FALSE))),
    steps = steps,
    code = c(if (!is.null(q_ans)) q_code, res$code,
             sprintf("# E[X] = %s, Var(X) = %s", rnum(signif(m, 8)), rnum(signif(vv, 8)))),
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
}
