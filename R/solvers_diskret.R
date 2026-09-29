# Kapitel 3: Diskrete standardfordelinger ----------------------------------------
#
# Parametriseringen følger bogen (Pishro-Nik). Vigtigt: bogens Geometric og
# Pascal tæller ANTAL FORSØG, mens R's dgeom/dnbinom tæller ANTAL FIASKOER.
# Oversættelsen sker her, så R-koden altid giver bogens svar.

DISC_DISTS <- list(
  bernoulli = list(
    label = "Bernoulli(p)",
    params = list(p = list(label = "p (sandsynlighed for succes)", default = "0.3", type = "prob")),
    support = function(P) c(0, 1),
    d = function(x, P) dbinom(x, 1, P$p),
    p = function(x, P) pbinom(x, 1, P$p),
    mean = function(P) P$p, var = function(P) P$p * (1 - P$p),
    pmf_tex = "P(X = x) = p^x (1-p)^{1-x}, \\quad x \\in \\{0, 1\\}",
    pmf_sub = function(x, P) tpl("`p`^{`x`}(1-`p`)^{`y`}", p = P$p, x = x, y = 1 - x),
    mean_tex = function(P) tpl("E[X] = p = `m`", m = P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = p(1-p) = `p` \\cdot `q` = `v`", p = P$p, q = 1 - P$p, v = P$p * (1 - P$p)),
    r_d = function(x, P) sprintf("dbinom(%s, size = 1, prob = %s)", x, rnum(P$p)),
    r_p = function(x, P) sprintf("pbinom(%s, size = 1, prob = %s)", x, rnum(P$p))
  ),
  binomial = list(
    label = "Binomial(n, p)",
    params = list(n = list(label = "n (antal forsøg)", default = "10", type = "int"),
                  p = list(label = "p (sandsynlighed for succes)", default = "0.3", type = "prob")),
    support = function(P) c(0, P$n),
    d = function(x, P) dbinom(x, P$n, P$p),
    p = function(x, P) pbinom(x, P$n, P$p),
    mean = function(P) P$n * P$p, var = function(P) P$n * P$p * (1 - P$p),
    pmf_tex = "P(X = x) = \\binom{n}{x} p^x (1-p)^{n-x}, \\quad x = 0, 1, \\ldots, n",
    pmf_sub = function(x, P) tpl("\\binom{`n`}{`x`} `p`^{`x`} \\cdot `q`^{`y`}", n = P$n, x = x, p = P$p, q = 1 - P$p, y = P$n - x),
    mean_tex = function(P) tpl("E[X] = np = `n` \\cdot `p` = `m`", n = P$n, p = P$p, m = P$n * P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = np(1-p) = `n` \\cdot `p` \\cdot `q` = `v`", n = P$n, p = P$p, q = 1 - P$p, v = P$n * P$p * (1 - P$p)),
    r_d = function(x, P) sprintf("dbinom(%s, size = %s, prob = %s)", x, P$n, rnum(P$p)),
    r_p = function(x, P) sprintf("pbinom(%s, size = %s, prob = %s)", x, P$n, rnum(P$p))
  ),
  geometric = list(
    label = "Geometric(p) – antal forsøg til første succes",
    params = list(p = list(label = "p (sandsynlighed for succes)", default = "0.3", type = "prob")),
    support = function(P) c(1, Inf),
    d = function(x, P) dgeom(x - 1, P$p),
    p = function(x, P) pgeom(x - 1, P$p),
    mean = function(P) 1 / P$p, var = function(P) (1 - P$p) / P$p^2,
    pmf_tex = "P(X = x) = (1-p)^{x-1} p, \\quad x = 1, 2, 3, \\ldots",
    pmf_sub = function(x, P) tpl("`q`^{`y`} \\cdot `p`", q = 1 - P$p, y = x - 1, p = P$p),
    cdf_closed = function(x, P) tpl("P(X \\le x) = 1 - (1-p)^{x} = 1 - `q`^{`x`}", q = 1 - P$p, x = x),
    mean_tex = function(P) tpl("E[X] = \\frac{1}{p} = \\frac{1}{`p`} = `m`", p = P$p, m = 1 / P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{1-p}{p^2} = \\frac{`q`}{`p`^2} = `v`", q = 1 - P$p, p = P$p, v = (1 - P$p) / P$p^2),
    r_d = function(x, P) sprintf("dgeom(%s - 1, prob = %s)", x, rnum(P$p)),
    r_p = function(x, P) sprintf("pgeom(%s - 1, prob = %s)", x, rnum(P$p)),
    r_note = "R's dgeom() tæller antal fiaskoer før første succes. Bogens X tæller forsøg, så der trækkes 1 fra: P(X = x) = dgeom(x - 1, p)."
  ),
  pascal = list(
    label = "Pascal(m, p) – antal forsøg til m'te succes",
    params = list(m = list(label = "m (antal succeser)", default = "3", type = "int"),
                  p = list(label = "p (sandsynlighed for succes)", default = "0.3", type = "prob")),
    support = function(P) c(P$m, Inf),
    d = function(x, P) dnbinom(x - P$m, P$m, P$p),
    p = function(x, P) pnbinom(x - P$m, P$m, P$p),
    mean = function(P) P$m / P$p, var = function(P) P$m * (1 - P$p) / P$p^2,
    pmf_tex = "P(X = x) = \\binom{x-1}{m-1} p^m (1-p)^{x-m}, \\quad x = m, m+1, \\ldots",
    pmf_sub = function(x, P) tpl("\\binom{`a`}{`b`} `p`^{`m`} \\cdot `q`^{`y`}", a = x - 1, b = P$m - 1, p = P$p, m = P$m, q = 1 - P$p, y = x - P$m),
    mean_tex = function(P) tpl("E[X] = \\frac{m}{p} = \\frac{`m`}{`p`} = `r`", m = P$m, p = P$p, r = P$m / P$p),
    var_tex = function(P) tpl("\\operatorname{Var}(X) = \\frac{m(1-p)}{p^2} = \\frac{`m` \\cdot `q`}{`p`^2} = `v`", m = P$m, q = 1 - P$p, p = P$p, v = P$m * (1 - P$p) / P$p^2),
    r_d = function(x, P) sprintf("dnbinom(%s - %s, size = %s, prob = %s)", x, P$m, P$m, rnum(P$p)),
    r_p = function(x, P) sprintf("pnbinom(%s - %s, size = %s, prob = %s)", x, P$m, P$m, rnum(P$p)),
    r_note = "R's dnbinom() tæller antal fiaskoer før m'te succes. Bogens X tæller forsøg, så der trækkes m fra: P(X = x) = dnbinom(x - m, m, p)."
  ),
  hypergeometric = list(
    label = "Hypergeometric(b, r, k)",
    params = list(b = list(label = "b (antal blå / 'succes' i alt)", default = "10", type = "int"),
                  r = list(label = "r (antal røde / øvrige)", default = "15", type = "int"),
                  k = list(label = "k (antal udtrukne)", default = "5", type = "int")),
    support = function(P) c(max(0, P$k - P$r), min(P$k, P$b)),
    d = function(x, P) dhyper(x, P$b, P$r, P$k),
    p = function(x, P) phyper(x, P$b, P$r, P$k),
    mean = function(P) P$k * P$b / (P$b + P$r),
    var = function(P) { N <- P$b + P$r; P$k * P$b * P$r * (N - P$k) / (N^2 * (N - 1)) },
    pmf_tex = "P(X = x) = \\frac{\\binom{b}{x}\\binom{r}{k-x}}{\\binom{b+r}{k}}",
    pmf_sub = function(x, P) tpl("\\frac{\\binom{`b`}{`x`}\\binom{`r`}{`y`}}{\\binom{`N`}{`k`}}", b = P$b, x = x, r = P$r, y = P$k - x, N = P$b + P$r, k = P$k),
    mean_tex = function(P) tpl("E[X] = \\frac{kb}{b+r} = \\frac{`k` \\cdot `b`}{`N`} = `m`", k = P$k, b = P$b, N = P$b + P$r, m = P$k * P$b / (P$b + P$r)),
    var_tex = function(P) { N <- P$b + P$r
      tpl("\\operatorname{Var}(X) = \\frac{kbr(b+r-k)}{(b+r)^2(b+r-1)} = `v`", v = P$k * P$b * P$r * (N - P$k) / (N^2 * (N - 1))) },
    r_d = function(x, P) sprintf("dhyper(%s, m = %s, n = %s, k = %s)", x, P$b, P$r, P$k),
    r_p = function(x, P) sprintf("phyper(%s, m = %s, n = %s, k = %s)", x, P$b, P$r, P$k),
    r_note = "I R hedder parametrene m = b (succes-elementer), n = r (øvrige) og k = antal udtrukne."
  ),
  poisson = list(
    label = "Poisson(λ)",
    params = list(lambda = list(label = "λ (gennemsnitligt antal)", default = "3", type = "pos")),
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

DISC_QUERIES <- c(
  "P(X = x)" = "eq", "P(X ≤ x)" = "le", "P(X < x)" = "lt",
  "P(X ≥ x)" = "ge", "P(X > x)" = "gt", "P(a ≤ X ≤ b)" = "between"
)

parse_params <- function(spec, raw) {
  P <- list()
  for (nm in names(spec$params)) {
    ps <- spec$params[[nm]]
    txt <- raw[[nm]]
    P[[nm]] <- switch(ps$type,
      prob = parse_prob(txt, nm),
      int = parse_int(txt, nm, min = 0),
      pos = { v <- parse_num(txt, nm); if (v <= 0) stop(sprintf("%s skal være positiv.", nm), call. = FALSE); v },
      num = parse_num(txt, nm)
    )
  }
  if (!is.null(P[["m"]]) && P[["m"]] < 1) stop("m skal være mindst 1.", call. = FALSE)
  if (!is.null(P[["k"]]) && !is.null(P[["b"]]) && P[["k"]] > P[["b"]] + P[["r"]]) stop("k kan ikke være større end b + r.", call. = FALSE)
  P
}

# Led i en sum P(lo) + ... + P(hi), vist med tal hvis der er få
cum_steps <- function(D, P, lo, hi, what) {
  n <- hi - lo + 1
  if (n <= 0) return(list(step(sprintf("Ingen værdier i %s, så sandsynligheden er 0.", what))))
  if (n <= 6) {
    xs <- seq(lo, hi)
    vals <- D$d(xs, P)
    list(step(sprintf("Summér sandsynlighedsfunktionen over %s:", what),
              sprintf("\\sum_{x=%s}^{%s} P(X = x) = %s = %s", lo, hi,
                      paste(fmt(vals), collapse = " + "), fmt(sum(vals)))))
  } else {
    s <- list(step(sprintf("Summen over %s har %s led, så brug fordelingsfunktionen F(x) = P(X ≤ x) (i R: p-funktionen).", what, if (is.finite(n)) n else "uendeligt mange")))
    if (!is.null(D$cdf_closed) && lo <= D$support(P)[1]) s <- c(s, list(step("Lukket udtryk:", D$cdf_closed(hi, P))))
    s
  }
}

solve_disc <- function(dist, P, query, x = NA, a = NA, b = NA) {
  D <- DISC_DISTS[[dist]]
  sup <- D$support(P)
  lo <- sup[1]
  Fx <- function(t) if (t < lo) 0 else D$p(t, P)
  steps <- list(step("Sandsynlighedsfunktionen (PMF):", D$pmf_tex))
  notes <- if (!is.null(D$r_note)) list(D$r_note) else NULL

  if (query != "between") {
    if (is.na(x)) stop("Angiv x.", call. = FALSE)
    if (abs(x - round(x)) > 1e-9) notes <- c(notes, "x er ikke et heltal. X tager kun heltalsværdier, så der rundes passende.")
  }
  fl <- floor(x + 1e-9); ce <- ceiling(x - 1e-9)

  res <- switch(query,
    eq = {
      v <- if (abs(x - round(x)) > 1e-9) 0 else D$d(round(x), P)
      steps <- c(steps, list(step("Indsæt x:", tpl("P(X = `x`) = `s` = `v`", x = x, s = D$pmf_sub(round(x), P), v = v))))
      list(lab = tpl("P(X = `x`)", x = x), v = v, code = D$r_d(round(x), P))
    },
    le = {
      v <- Fx(fl)
      steps <- c(steps, cum_steps(D, P, lo, fl, tpl("x = `lo`, …, `h`", lo = lo, h = fl)))
      list(lab = tpl("P(X \\le `x`)", x = x), v = v, code = D$r_p(fl, P))
    },
    lt = {
      h <- ce - 1; v <- Fx(h)
      steps <- c(steps, list(step("X er heltallig, så strengt mindre end x svarer til højst x − 1:",
                                  tpl("P(X < `x`) = P(X \\le `h`)", x = x, h = h))),
                 cum_steps(D, P, lo, h, tpl("x = `lo`, …, `h`", lo = lo, h = h)))
      list(lab = tpl("P(X < `x`)", x = x), v = v, code = D$r_p(h, P))
    },
    ge = {
      h <- ce - 1; v <- 1 - Fx(h)
      steps <- c(steps, list(step("Brug komplementet (især når X kan blive vilkårligt stor):",
                                  tpl("P(X \\ge `x`) = 1 - P(X \\le `h`)", x = x, h = h))),
                 cum_steps(D, P, lo, h, tpl("x = `lo`, …, `h`", lo = lo, h = h)),
                 list(step(NULL, tpl("P(X \\ge `x`) = 1 - `f` = `v`", x = x, f = Fx(h), v = v))))
      list(lab = tpl("P(X \\ge `x`)", x = x), v = v,
           code = c(sprintf("1 - %s", D$r_p(h, P)), "# eller med lower.tail = FALSE"))
    },
    gt = {
      v <- 1 - Fx(fl)
      steps <- c(steps, list(step("Brug komplementet:", tpl("P(X > `x`) = 1 - P(X \\le `h`)", x = x, h = fl))),
                 cum_steps(D, P, lo, fl, tpl("x = `lo`, …, `h`", lo = lo, h = fl)),
                 list(step(NULL, tpl("P(X > `x`) = 1 - `f` = `v`", x = x, f = Fx(fl), v = v))))
      list(lab = tpl("P(X > `x`)", x = x), v = v, code = sprintf("1 - %s", D$r_p(fl, P)))
    },
    between = {
      if (is.na(a) || is.na(b)) stop("Angiv både a og b.", call. = FALSE)
      if (a > b) stop("a skal være mindre end eller lig med b.", call. = FALSE)
      ac <- ceiling(a - 1e-9); bf <- floor(b + 1e-9)
      v <- max(0, Fx(bf) - Fx(ac - 1))
      steps <- c(steps, list(step("Skriv som forskel af fordelingsfunktioner:",
                                  tpl("P(`a` \\le X \\le `b`) = P(X \\le `b`) - P(X \\le `a1`) = `fb` - `fa` = `v`",
                                      a = a, b = b, a1 = ac - 1, fb = Fx(bf), fa = Fx(ac - 1), v = v))),
                 cum_steps(D, P, max(ac, lo), bf, tpl("x = `a`, …, `b`", a = max(ac, lo), b = bf)))
      list(lab = tpl("P(`a` \\le X \\le `b`)", a = a, b = b), v = v,
           code = sprintf("%s - %s", D$r_p(bf, P), D$r_p(ac - 1, P)))
    }
  )

  m <- D$mean(P); vv <- D$var(P)
  steps <- c(steps, list(
    step("Middelværdi:", D$mean_tex(P)),
    step("Varians og spredning:", paste0(D$var_tex(P), tpl(", \\quad \\sigma = \\sqrt{`v`} = `s`", v = vv, s = sqrt(vv))))
  ))

  # Tabel og plot
  hi_tab <- if (is.finite(sup[2])) sup[2] else {
    h <- lo; while (D$p(h, P) < 0.9999 && h - lo < 200) h <- h + 1; h
  }
  hi_tab <- max(hi_tab, if (!is.na(x) && is.finite(x)) min(fl, lo + 200) else lo)
  if (hi_tab - lo > 60) hi_tab <- lo + 60
  xs <- seq(lo, hi_tab)
  in_event <- switch(query, eq = xs == round(x), le = xs <= fl, lt = xs < x,
                     ge = xs >= x, gt = xs > x, between = xs >= a & xs <= b)
  tab <- data.frame(check.names = FALSE, x = xs, "P(X = x)" = D$d(xs, P), "P(X ≤ x)" = D$p(xs, P))

  new_result(
    answers = list(answer(res$lab, res$v), answer("E[X]", m), answer("\\operatorname{Var}(X)", vv),
                   answer("\\sigma_X", sqrt(vv), exact = FALSE)),
    steps = steps,
    code = c(res$code, sprintf("# E[X] = %s, Var(X) = %s", rnum(signif(m, 8)), rnum(signif(vv, 8)))),
    table = tab,
    notes = notes,
    plot = function() {
      h <- D$d(xs, P)
      plot(xs, h, type = "h", lwd = 6, lend = 1, col = ifelse(in_event, COL_INK, COL_FILL),
           xlab = "x", ylab = "P(X = x)", ylim = c(0, max(h) * 1.08), bty = "l", las = 1)
      abline(h = 0, col = COL_GRID)
    }
  )
}
