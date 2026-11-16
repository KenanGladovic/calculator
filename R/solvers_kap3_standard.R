# Kapitel 3: Diskrete standardfordelinger ----------------------------------------
#
# Parametriseringen følger bogen (Pishro-Nik). Vigtigt: bogens Geometric og
# Pascal tæller ANTAL FORSØG, mens R's dgeom/dnbinom tæller ANTAL FIASKOER.
# Oversættelsen sker her, så R-koden altid giver bogens svar.

DISC_DISTS <- list(
  bernoulli = list(
    label = "Bernoulli(p)",
    about = "Ét forsøg, der enten lykkes (X = 1) eller mislykkes (X = 0). Fx om et kast med en terning giver en sekser.",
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
    about = "X er antallet af succeser i n uafhængige forsøg, som hver lykkes med sandsynlighed p. Fx antal seksere i 10 kast.",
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
    about = "X er antallet af forsøg, til den første succes kommer (det lykkede forsøg tælles med), så X = 1, 2, 3, … Fx antal kast, til den første sekser.",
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
    r_note = "R's dgeom() tæller antal fiaskoer før første succes. X i [IPSR] tæller forsøg, så der trækkes 1 fra: P(X = x) = dgeom(x - 1, p)."
  ),
  pascal = list(
    label = "Pascal(m, p) – number of trials until the m-th success",
    about = "X er antallet af forsøg, til den m'te succes kommer, så X = m, m + 1, … Geometric er tilfældet m = 1.",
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
    r_note = "R's dnbinom() tæller antal fiaskoer før m'te succes. X i [IPSR] tæller forsøg, så der trækkes m fra: P(X = x) = dnbinom(x - m, m, p)."
  ),
  hypergeometric = list(
    label = "Hypergeometric(b, r, k)",
    about = "Træk k kugler uden tilbagelægning fra en urne med b blå og r røde. X er antallet af blå. Fx antal kvinder i et udvalg på 5 fra en gruppe.",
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
    r_note = "I R hedder parametrene m = b (succes-elementer), n = r (øvrige) og k = antal udtrukne."
  ),
  poisson = list(
    label = "Poisson(λ)",
    about = "X er antallet af hændelser i et fast tidsrum, når de sker uafhængigt med gennemsnittet λ. Fx antal opkald på en time. Tilnærmer også Binomial(n, p) med stort n og lille p, med λ = np.",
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
  bernoulli = "Model: ét forsøg med to udfald, succes (1) med sandsynlighed \\(p\\) og fiasko (0). Derfor Bernoulli.",
  binomial = "Model: et fast antal \\(n\\) uafhængige forsøg med samme sandsynlighed \\(p\\) for succes, og \\(X\\) tæller antal succeser. Derfor Binomial.",
  geometric = "Model: uafhængige forsøg med samme sandsynlighed \\(p\\) for succes, og \\(X\\) tæller antal forsøg til og med første succes. Derfor Geometric.",
  pascal = "Model: uafhængige forsøg med samme sandsynlighed \\(p\\) for succes, og \\(X\\) tæller antal forsøg til og med den \\(m\\)\'te succes. Derfor Pascal.",
  hypergeometric = "Model: \\(k\\) udtrækninger uden tilbagelægning fra \\(b\\) blå og \\(r\\) røde, og \\(X\\) tæller antal blå. Forsøgene er ikke uafhængige, så det er Hypergeometric og ikke Binomial.",
  poisson = "Model: \\(X\\) tæller antal hændelser i et fast tidsrum, hændelserne sker uafhængigt af hinanden, og gennemsnittet \\(\\lambda\\) er kendt. Derfor Poisson (også en god tilnærmelse til Binomial med stort \\(n\\) og lille \\(p\\), \\(\\lambda = np\\))."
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
  if (n <= 0) return(list(step(sprintf("Ingen værdier i \\(%s\\), så sandsynligheden er 0.", what))))
  if (n <= 6) {
    xs <- seq(lo, hi)
    vals <- D$d(xs, P)
    list(step(sprintf("Summér sandsynlighedsfunktionen over \\(%s\\):", what),
              sprintf("\\sum_{x=%s}^{%s} P(X = x) = %s = %s", lo, hi,
                      paste(fmt(vals), collapse = " + "), fmt(sum(vals)))))
  } else {
    s <- list(step(sprintf("Summen over \\(%s\\) har %s led, så brug fordelingsfunktionen \\(F(x) = P(X \\le x)\\) (i R: p-funktionen). %s", what, if (is.finite(n)) n else "uendeligt mange", book_ref("cdf"))))
    if (!is.null(D$cdf_closed) && lo <= D$support(P)[1]) s <- c(s, list(step("Lukket udtryk:", D$cdf_closed(hi, P))))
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
    step(paste("Sandsynlighedsfunktionen (PMF)", book_ref("pmf")) |> paste0(":"), D$pmf_tex))
  notes <- if (!is.null(D$r_note)) list(D$r_note) else NULL

  # Diskret fraktil: mindste x med F(x) >= q. Svaret bliver x, og resten beregnes som P(X <= x)
  if (query == "quantile") {
    if (is.na(q) || q <= 0 || q >= 1) stop("q skal ligge strengt mellem 0 og 1.", call. = FALSE)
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
      step("Gå op gennem værdierne, til fordelingsfunktionen for første gang når q. Den værdi er fraktilen:",
           tpl("F(`a`) = `fa` < `q` \\le F(`b`) = `fb` \\;\\Rightarrow\\; x = `b`",
               a = xq - 1, fa = Fx(xq - 1), q = q, b = xq, fb = Fx(xq)))))
    x <- xq
    query <- "le"
    q_ans <- answer(tpl("\\min\\{x : P(X \\le x) \\ge `q`\\}", q = q), xq)
    q_code <- sprintf("%s   # mindste x med F(x) >= %s", r_q, rnum(q))
  } else q_ans <- NULL

  if (query != "between") {
    if (is.na(x)) stop("Angiv x.", call. = FALSE)
    if (abs(x - round(x)) > 1e-9) notes <- c(notes, "x er ikke et heltal. X tager kun heltalsværdier, så der rundes passende.")
  }
  fl <- floor(x + 1e-9); ce <- ceiling(x - 1e-9)

  res <- switch(query,
    eq = {
      v <- if (abs(x - round(x)) > 1e-9) 0 else D$d(round(x), P)
      steps <- c(steps,
                 list(step("Indsæt x:", tpl("P(X = `x`) = `s` = `v`", x = x, s = D$pmf_sub(round(x), P), v = v))))
      list(lab = tpl("P(X = `x`)", x = x), v = v, code = D$r_d(round(x), P),
           mark = if (v > 0) list(x = round(x), y0 = Fx(round(x) - 1), y1 = Fx(round(x))),
           cap = if (v > 0) sprintf("Tyk sort streg: springet i \\(x = %s\\), fra \\(F(%s)\\) op til \\(F(%s)\\). Springets højde er \\(P(X = %s)\\), præcis som stolpen til venstre.",
                         fmt_txt(round(x)), fmt_txt(round(x) - 1), fmt_txt(round(x)), fmt_txt(round(x))))
    },
    le = {
      v <- Fx(fl)
      steps <- c(steps, cum_steps(D, P, lo, fl, tpl("x = `lo`, \\ldots, `h`", lo = lo, h = fl)))
      list(lab = tpl("P(X \\le `x`)", x = x), v = v, code = D$r_p(fl, P), mark = list(x = fl, y0 = 0, y1 = v),
           cap = sprintf("Tyk sort streg: fra 0 op til \\(F(%s)\\). Svaret \\(P(X \\le %s)\\) aflæses direkte som trappens højde i %s.",
                         fmt_txt(fl), fmt_txt(x), fmt_txt(fl)))
    },
    lt = {
      h <- ce - 1; v <- Fx(h)
      steps <- c(steps, list(step("X er heltallig, så strengt mindre end x svarer til højst x − 1:",
                                  tpl("P(X < `x`) = P(X \\le `h`)", x = x, h = h))),
                 cum_steps(D, P, lo, h, tpl("x = `lo`, \\ldots, `h`", lo = lo, h = h)))
      list(lab = tpl("P(X < `x`)", x = x), v = v, code = D$r_p(h, P), mark = list(x = h, y0 = 0, y1 = v),
           cap = sprintf("Tyk sort streg: fra 0 op til \\(F(%s)\\). Da X er heltallig, er \\(P(X < %s) = F(%s)\\).",
                         fmt_txt(h), fmt_txt(x), fmt_txt(h)))
    },
    ge = {
      h <- ce - 1; v <- 1 - Fx(h)
      steps <- c(steps, list(step("Brug komplementet (især når \\(X\\) kan blive vilkårligt stor):",
                                  tpl("P(X \\ge `x`) = 1 - P(X \\le `h`)", x = x, h = h))),
                 cum_steps(D, P, lo, h, tpl("x = `lo`, \\ldots, `h`", lo = lo, h = h)),
                 list(step(NULL, tpl("P(X \\ge `x`) = 1 - `f` = `v`", x = x, f = Fx(h), v = v))))
      list(lab = tpl("P(X \\ge `x`)", x = x), v = v,
           code = c(sprintf("1 - %s", D$r_p(h, P)), "# eller med lower.tail = FALSE"),
           mark = list(x = h, y0 = Fx(h), y1 = 1),
           cap = sprintf("Tyk sort streg: fra \\(F(%s)\\) op til 1. Længden er \\(1 - F(%s) = P(X \\ge %s)\\).",
                         fmt_txt(h), fmt_txt(h), fmt_txt(x)))
    },
    gt = {
      v <- 1 - Fx(fl)
      steps <- c(steps, list(step("Brug komplementet:", tpl("P(X > `x`) = 1 - P(X \\le `h`)", x = x, h = fl))),
                 cum_steps(D, P, lo, fl, tpl("x = `lo`, \\ldots, `h`", lo = lo, h = fl)),
                 list(step(NULL, tpl("P(X > `x`) = 1 - `f` = `v`", x = x, f = Fx(fl), v = v))))
      list(lab = tpl("P(X > `x`)", x = x), v = v, code = sprintf("1 - %s", D$r_p(fl, P)),
           mark = list(x = fl, y0 = Fx(fl), y1 = 1),
           cap = sprintf("Tyk sort streg: fra \\(F(%s)\\) op til 1. Længden er \\(1 - F(%s) = P(X > %s)\\).",
                         fmt_txt(fl), fmt_txt(fl), fmt_txt(x)))
    },
    between = {
      if (is.na(a) || is.na(b)) stop("Angiv både a og b.", call. = FALSE)
      if (a > b) stop("a skal være mindre end eller lig med b.", call. = FALSE)
      # Mindste og største heltal i intervallet: a < X betyder X ≥ ⌊a⌋ + 1, X < b betyder X ≤ ⌈b⌉ − 1
      ac <- if (a_strict) floor(a + 1e-9) + 1 else ceiling(a - 1e-9)
      bf <- if (b_strict) ceiling(b - 1e-9) - 1 else floor(b + 1e-9)
      v <- if (bf >= ac) max(0, Fx(bf) - Fx(ac - 1)) else 0
      ra <- if (a_strict) "<" else "\\le"; rb <- if (b_strict) "<" else "\\le"
      ev <- tpl("`a` `ra` X `rb` `b`", a = a, b = b, ra = ra, rb = rb)
      if (a_strict || b_strict) {
        steps <- c(steps,
                   list(step("\\(X\\) tager kun heltal. Skriv intervallet om, så begge grænser er med (\\(\\le\\)):",
                                    tpl("P(`ev`) = P(`ac` \\le X \\le `bf`)", ev = ev, ac = ac, bf = bf))))
      }
      steps <- c(steps, list(step("Skriv som forskel af fordelingsfunktioner. Der trækkes F af tallet lige under den nederste værdi fra:",
                                  tpl("P(`ac` \\le X \\le `bf`) = F(`bf`) - F(`a1`) = `fb` - `fa` = `v`",
                                      ac = ac, bf = bf, a1 = ac - 1, fb = Fx(bf), fa = Fx(ac - 1), v = v))),
                 cum_steps(D, P, max(ac, lo), bf, tpl("x = `a`, \\ldots, `b`", a = max(ac, lo), b = bf)))
      list(lab = sprintf("P(%s)", ev), v = v,
           code = sprintf("%s - %s", D$r_p(bf, P), D$r_p(ac - 1, P)),
           mark = if (bf >= ac) list(x = bf, y0 = Fx(ac - 1), y1 = Fx(bf)),
           cap = sprintf("Tyk sort streg: fra \\(F(%s)\\) op til \\(F(%s)\\). Længden er \\(F(%s) - F(%s) = P(%s)\\). Bemærk at der trækkes \\(F(%s)\\) fra, ikke \\(F(%s)\\), ellers mister man \\(P(X = %s)\\).",
                         fmt_txt(ac - 1), fmt_txt(bf), fmt_txt(bf), fmt_txt(ac - 1), ev,
                         fmt_txt(ac - 1), fmt_txt(ac), fmt_txt(ac)))
    }
  )

  m <- D$mean(P); vv <- D$var(P)
  steps <- c(steps, list(
    step(paste("Middelværdi", book_ref("forventning")) |> paste0(":"), D$mean_tex(P)),
    step(paste("Varians og spredning", book_ref("varians")) |> paste0(":"),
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
      "<b>Venstre: sandsynlighedsfunktionen (PMF).</b> Stolpens højde er \\(P(X = x)\\). De mørke stolper er de \\(x\\)-værdier, hændelsen består af, og svaret er summen af deres højder.",
      "<b>Højre: fordelingsfunktionen (CDF)</b> \\(F(x) = P(X \\le x)\\). Den er en trappe, fordi \\(X\\) kun tager heltallige værdier. Fyldt prik er værdien i punktet, åben prik er værdien lige før springet, og hvert spring er lige så højt som stolpen til venstre.",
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
