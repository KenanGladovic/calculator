# Find λ eller p ud fra opgaveteksten ------------------------------------------------------
#
# Regnereglerne til boksen "Find λ / p from the problem text" på siderne Special distributions (kapitel 3 og 4).
# FIND_PARAMETER er den eneste kilde: for hver fordeling de valg, opgaveteksten kan give, med felter, formel, trin og
# kontrol. Modulet (R/mod_find_parameter.R) bygger valglisten og felterne ud fra tabellen.
# De andre parametre (m, n, α) læses fra sidens egne felter, så de kun tastes ét sted.

# Felterne: type "pos" (> 0), "int" (helt tal ≥ 1), "min1" (≥ 1), "open" (0 < q < 1), "prob" (0 < p ≤ 1),
# "pct" (0–100 %) og "check" (afkrydsning)
FIND_FIELDS <- list(
  A    = list(label = "Average number of events", ph = "e.g. 500", type = "pos"),
  span = list(label = "in a period of length", ph = "e.g. 1", type = "pos"),
  per  = list(label = "X counts in a period of length", ph = "e.g. 1/12", type = "pos"),
  w    = list(label = "The average", ph = "e.g. 2.5", type = "pos"),
  t    = list(label = "t", ph = "e.g. 2", type = "pos"),
  q    = list(label = "The probability q", ph = "e.g. 0.3 or 30%", type = "open"),
  med  = list(label = "The median", ph = "e.g. 3", type = "pos"),
  n    = list(label = "n (number of trials)", ph = "e.g. 1000", type = "int"),
  p    = list(label = "p (probability of success)", ph = "e.g. 0.002", type = "prob"),
  pct  = list(label = "The percentage", ph = "e.g. 3%", type = "pct"),
  k    = list(label = "k", ph = "e.g. 5", type = "min1"),
  fail = list(label = "The average counts failures before the success, not trials", type = "check")
)

# Fejl med navnet på det felt, den hører til ("" = ikke et felt i boksen)
find_stop <- function(field, msg) {
  stop(structure(class = c("find_error", "error", "condition"), list(message = msg, call = NULL, field = field)))
}

# Tal i trinnene: "= 0.4" eller "\approx 0.601986", når decimaltallet er afrundet
find_eq <- function(v) sprintf("%s %s", if (abs(signif(v, DIGITS) - v) < 1e-12 * abs(v)) "=" else "\\approx", fmt(v))

# Tidsenheden er fri tekst. Den står uden for formlerne, og backslash og $ fjernes, så den ikke kan blive til KaTeX
find_unit <- function(unit) {
  u <- trimws(gsub("[\\\\$]", "", unit %||% ""))
  one <- if (nchar(u) > 2) sub("s$", "", u) else u
  list(none = !nzchar(u),
       val = if (nzchar(u)) paste0(" ", u) else "",                      # 2.5 years
       per = if (nzchar(u)) paste(" per", one) else " per unit of time", # 0.4 per year
       # En periode: "1 year", "1/12 year", "2 years", eller "a period of length 2"
       span = function(x) if (!nzchar(u)) paste("a period of length", ptxt(x)) else paste(ptxt(x), if (x <= 1) one else u))
}

# Trin, flere valg deler ------------------------------------------------------------------
# v: tallene fra felterne, K: de kendte parametre, x: den fundne parameter, u: enheden (find_unit)
# calc giver tallet, den (valgfri) n/den til teksten "1/2.5", lines trinnene mellem formlen for E[X] og kontrollen.
# back regner oplysningen ud igen fra den fundne parameter (P), og want er det, opgaven gav
way <- function(label, fields, calc, lines, back, want, check, den = NULL, mean = TRUE, unit = FALSE, labels = list(),
                hint = NULL, limit = NULL, decimal = FALSE) {
  list(label = label, fields = fields, calc = calc, lines = lines, back = back, want = want, check = check, den = den,
       mean = mean, unit = unit, labels = labels, hint = hint, limit = limit, decimal = decimal)
}

# Kontrollen "E[X] = … , as in the problem" med fordelingstabellens egen formel (mean_tex)
check_mean <- function(v, K, P, D, u) sprintf("Check: \\(%s\\)%s, as in the problem.", D$mean_tex(P), u$val)
back_mean <- function(v, K, P, D) D$mean(P)
want_w <- function(v, K) v$w

SAME_UNIT <- "Use the same unit in both fields, e.g. 1 year and 1/12 year for a month."

# Alle fordelinger med p: en procent eller "one out of k"
P_WAYS <- list(
  percent = way("a percentage", "pct",
    calc = function(v, K) v$pct / 100,
    lines = function(v, K, x, u) sprintf("Percent means out of 100, so \\(p = \\frac{%s}{100} = %s\\).", fmt(v$pct), fmt(x)),
    back = function(v, K, P, D) 100 * P$p, want = function(v, K) v$pct,
    check = function(v, K, P, D, u) sprintf("Check: \\(100 \\cdot %s = %s\\) percent, as in the problem. Then \\(%s\\).", fmt(P$p), fmt(100 * P$p),
                                            D$mean_tex(P)),
    mean = FALSE, decimal = TRUE),
  oneof = way("one out of k, e.g. every fifth", "k",
    calc = function(v, K) 1 / v$k, den = function(v) v$k,
    lines = function(v, K, x, u) sprintf("One success out of \\(%s\\) on average, so \\(p = \\frac{1}{%s} %s\\).", fmt(v$k), fmt(v$k), find_eq(x)),
    back = function(v, K, P, D) 1 / P$p, want = function(v, K) v$k,
    check = function(v, K, P, D, u) sprintf("Check: \\(1/p = %s\\), as in the problem. Then \\(%s\\).", fmt(1 / P$p), D$mean_tex(P)),
    mean = FALSE)
)

# Geometric og Pascal tæller forsøg i [IPSR]. Tæller gennemsnittet fiaskoer, lægges de m succeser til (m = 1 for Geometric)
trials_way <- function(label, known_m) {
  m_of <- function(K) if (known_m) K$m else 1
  trials <- function(v, K) v$w + if (isTRUE(v$fail)) m_of(K) else 0
  way(label, c("w", "fail"),
    calc = function(v, K) m_of(K) / trials(v, K),
    den = function(v) if (!known_m) trials(v, NULL),
    limit = function(v, K) {
      if (!isTRUE(v$fail) && v$w < m_of(K)) {
        find_stop("w", sprintf("The average must be at least %s, because X counts trials.", if (known_m) paste(fmt_txt(K$m), "(m)") else "1"))
      }
    },
    lines = function(v, K, x, u) {
      E <- trials(v, K); m <- m_of(K)
      c(if (isTRUE(v$fail)) sprintf("X counts trials, so add the %s: \\(E[X] = %s + %s = %s\\).", if (known_m) "m successes" else "success itself",
                                    fmt(v$w), fmt(m), fmt(E)),
        sprintf("Set \\(%s/p = %s\\), so \\(p = \\frac{%s}{%s} %s\\).", fmt(m), fmt(E), fmt(m), fmt(E), find_eq(x)))
    },
    back = function(v, K, P, D) D$mean(P), want = trials,
    check = function(v, K, P, D, u) {
      if (!isTRUE(v$fail)) return(check_mean(v, K, P, D, list(val = " trials")))
      sprintf("Check: \\(%s\\) trials, i.e. \\(%s\\) failures, as in the problem.", D$mean_tex(P), fmt(D$mean(P) - m_of(K)))
    })
}

FIND_PARAMETER <- list(
  poisson = list(par = "lambda", name = "\\text{Poisson}(\\lambda)", ways = list(
    events = way("the average number of events in a period", c("A", "span", "per"), unit = TRUE, hint = SAME_UNIT,
      calc = function(v, K) v$A / v$span * v$per,
      lines = function(v, K, x, u) {
        if (v$span == v$per) {
          return(sprintf("The average is \\(%s\\) in %s, and X counts in the same period, so \\(\\lambda = %s\\).", fmt(v$A), u$span(v$span), fmt(x)))
        }
        sprintf("The periods differ, so convert: \\(%s\\) in %s is \\(\\lambda = %s \\cdot %s %s\\) in %s.", fmt(v$A), u$span(v$span),
                if (v$span == 1) fmt(v$A) else sprintf("\\frac{%s}{%s}", fmt(v$A), ptex(v$span)), ptex(v$per), find_eq(x), u$span(v$per))
      },
      back = function(v, K, P, D) D$mean(P) * v$span / v$per, want = function(v, K) v$A,
      check = function(v, K, P, D, u) {
        if (v$span == v$per) return(sprintf("Check: \\(%s\\) in %s, as in the problem.", D$mean_tex(P), u$span(v$per)))
        sprintf("Check: \\(%s\\) in %s gives \\(%s\\) in %s, as in the problem.", D$mean_tex(P), u$span(v$per),
                fmt(D$mean(P) * v$span / v$per), u$span(v$span))
      }),
    gap = way("the average time between events", c("w", "per"), unit = TRUE, hint = SAME_UNIT,
      labels = list(w = "The average time between events"),
      calc = function(v, K) v$per / v$w,
      lines = function(v, K, x, u) sprintf("X counts in %s, and there are \\(%s\\)%s between events on average, so \\(\\lambda = \\frac{%s}{%s} %s\\).",
                                           u$span(v$per), fmt(v$w), u$val, ptex(v$per), ptex(v$w), find_eq(x)),
      back = function(v, K, P, D) v$per / D$mean(P), want = want_w,
      check = function(v, K, P, D, u) sprintf("Check: \\(%s\\) events in %s, i.e. \\(%s\\)%s between events, as in the problem.", D$mean_tex(P),
                                              u$span(v$per), fmt(v$per / D$mean(P)), u$val)),
    binom = way("a Binomial with large n and small p", c("n", "p"),
      calc = function(v, K) v$n * v$p,
      lines = function(v, K, x, u) sprintf("\\(\\text{Binomial}(n, p)\\) has mean \\(np\\), so \\(\\lambda = np = %s \\cdot %s = %s\\). This is an approximation: \\(n\\) must be large and \\(p\\) small.",
                                           fmt(v$n), fmt(v$p), fmt(x)),
      back = function(v, K, P, D) D$mean(P), want = function(v, K) DISC_DISTS$binomial$mean(v),
      check = function(v, K, P, D, u) sprintf("Check: \\(%s\\), the same mean as \\(\\text{Binomial}(%s, %s)\\).", D$mean_tex(P), fmt(v$n), fmt(v$p))))),

  exponential = list(par = "lambda", name = "\\text{Exponential}(\\lambda)",
    note = "\\(\\lambda\\) is the rate, not the average. The average is \\(1/\\lambda\\).", ways = list(
    mean = way("the average waiting time", "w", unit = TRUE, labels = list(w = "The average waiting time"),
      calc = function(v, K) 1 / v$w, den = function(v) v$w,
      lines = function(v, K, x, u) sprintf("Set \\(1/\\lambda = %s\\), so \\(\\lambda = 1/%s %s\\)%s.", fmt(v$w), fmt(v$w), find_eq(x), u$per),
      back = back_mean, want = want_w, check = check_mean),
    events = way("the average number of events in a period", c("A", "span"), unit = TRUE,
      calc = function(v, K) v$A / v$span,
      lines = function(v, K, x, u) sprintf("\\(\\lambda\\) is the number of events per unit of time: \\(\\lambda = \\frac{%s}{%s} %s\\)%s.", fmt(v$A), ptex(v$span),
                                           find_eq(x), u$per),
      back = function(v, K, P, D) v$span / D$mean(P), want = function(v, K) v$A,
      check = function(v, K, P, D, u) sprintf("Check: \\(%s\\)%s between events gives \\(%s\\) events in %s, as in the problem.", D$mean_tex(P), u$val,
                                              fmt(v$span / D$mean(P)), u$span(v$span))),
    tail = way("a probability P(X > t) = q", c("t", "q"), unit = TRUE, mean = FALSE,
      calc = function(v, K) -log(v$q) / v$t,
      lines = function(v, K, x, u) c(sprintf("\\(P(X > t) = e^{-\\lambda t}\\), so \\(e^{-\\lambda \\cdot %s} = %s\\).", fmt(v$t), fmt(v$q)),
                                     sprintf("Take \\(\\ln\\) on both sides: \\(-\\lambda \\cdot %s = \\ln(%s)\\), so \\(\\lambda = -\\frac{\\ln(%s)}{%s} %s\\)%s.", fmt(v$t),
                                             fmt(v$q), fmt(v$q), fmt(v$t), find_eq(x), u$per)),
      back = function(v, K, P, D) 1 - D$p(v$t, P), want = function(v, K) v$q,
      check = function(v, K, P, D, u) sprintf("Check: \\(P(X > %s) = e^{-%s \\cdot %s} = %s\\), as in the problem. The average is \\(%s\\)%s.", fmt(v$t),
                                              fmt(P$lambda), fmt(v$t), fmt(1 - D$p(v$t, P)), D$mean_tex(P), u$val)),
    median = way("the median", "med", unit = TRUE, mean = FALSE,
      calc = function(v, K) log(2) / v$med,
      lines = function(v, K, x, u) c(sprintf("At the median \\(P(X > %s) = e^{-\\lambda \\cdot %s} = \\frac{1}{2}\\).", fmt(v$med), fmt(v$med)),
                                     sprintf("So \\(\\lambda \\cdot %s = \\ln(2)\\), and \\(\\lambda = \\frac{\\ln(2)}{%s} %s\\)%s.", fmt(v$med), fmt(v$med), find_eq(x),
                                             u$per)),
      back = function(v, K, P, D) D$q(0.5, P), want = function(v, K) v$med,
      check = function(v, K, P, D, u) sprintf("Check: the median is \\(\\frac{\\ln(2)}{%s} = %s\\)%s, as in the problem. The average is \\(%s\\)%s.",
                                              fmt(P$lambda), fmt(D$q(0.5, P)), u$val, D$mean_tex(P), u$val)))),

  gamma = list(par = "lambda", name = "\\text{Gamma}(\\alpha, \\lambda)",
    note = "\\(\\lambda\\) is the rate, not the average. The average is \\(\\alpha/\\lambda\\).", ways = list(
    mean = way("the average waiting time for event number α", "w", unit = TRUE, labels = list(w = "The average waiting time"),
      calc = function(v, K) K$alpha / v$w,
      lines = function(v, K, x, u) sprintf("Set \\(%s/\\lambda = %s\\), so \\(\\lambda = \\frac{%s}{%s} %s\\)%s.", fmt(K$alpha), fmt(v$w), fmt(K$alpha),
                                           fmt(v$w), find_eq(x), u$per),
      back = back_mean, want = want_w, check = check_mean),
    gap = way("the average time between events", "w", unit = TRUE, labels = list(w = "The average time between events"),
      calc = function(v, K) 1 / v$w, den = function(v) v$w,
      lines = function(v, K, x, u) sprintf("The time between events is \\(\\text{Exponential}(\\lambda)\\) with mean \\(1/\\lambda = %s\\), so \\(\\lambda = 1/%s %s\\)%s.",
                                           fmt(v$w), fmt(v$w), find_eq(x), u$per),
      back = function(v, K, P, D) D$mean(P) / K$alpha, want = want_w,
      check = function(v, K, P, D, u) sprintf("Check: \\(%s\\)%s for %s events is \\(%s\\)%s per event, as in the problem.", D$mean_tex(P), u$val,
                                              fmt_txt(K$alpha), fmt(D$mean(P) / K$alpha), u$val)))),

  geometric = list(par = "p", name = "\\text{Geometric}(p)", ways = c(
    list(mean = trials_way("the average number of trials until the first success", FALSE)),
    P_WAYS,
    list(tail = way("a probability P(X > k) = q", c("k", "q"), mean = FALSE,
      labels = list(k = "k (an integer)"),
      calc = function(v, K) 1 - v$q^(1 / v$k),
      limit = function(v, K) if (v$k != round(v$k)) find_stop("k", "k must be an integer, because X counts trials."),
      lines = function(v, K, x, u) c(sprintf("\\(X > %s\\) means that the first %s trials fail: \\((1 - p)^{%s} = %s\\).", fmt(v$k), fmt_txt(v$k), fmt(v$k), fmt(v$q)),
                                     sprintf("So \\(1 - p = %s^{1/%s}\\), and \\(p = 1 - %s^{1/%s} %s\\).", fmt(v$q), fmt(v$k), fmt(v$q), fmt(v$k), find_eq(x))),
      back = function(v, K, P, D) 1 - D$p(v$k, P), want = function(v, K) v$q,
      check = function(v, K, P, D, u) sprintf("Check: \\(P(X > %s) = %s^{%s} = %s\\), as in the problem. The average is \\(%s\\) trials.", fmt(v$k),
                                              fmt(1 - P$p), fmt(v$k), fmt(1 - D$p(v$k, P)), D$mean_tex(P)))))),

  pascal = list(par = "p", name = "\\text{Pascal}(m, p)", ways = c(
    list(mean = trials_way("the average number of trials until success number m", TRUE)), P_WAYS)),

  binomial = list(par = "p", name = "\\text{Binomial}(n, p)", ways = c(
    list(mean = way("the average number of successes", "w", labels = list(w = "The average number of successes"),
      calc = function(v, K) v$w / K$n,
      limit = function(v, K) if (v$w > K$n) find_stop("w", sprintf("The average cannot be larger than n = %s.", fmt_txt(K$n))),
      lines = function(v, K, x, u) sprintf("Set \\(%s \\cdot p = %s\\), so \\(p = \\frac{%s}{%s} %s\\).", fmt(K$n), fmt(v$w), fmt(v$w), fmt(K$n), find_eq(x)),
      back = back_mean, want = want_w, check = function(v, K, P, D, u) check_mean(v, K, P, D, list(val = " successes")))),
    P_WAYS,
    list(atleast = way("the probability of at least one success = q", "q", mean = FALSE,
      calc = function(v, K) 1 - (1 - v$q)^(1 / K$n),
      lines = function(v, K, x, u) c(sprintf("\\(P(X \\ge 1) = 1 - P(X = 0) = 1 - (1 - p)^{%s} = %s\\).", fmt(K$n), fmt(v$q)),
                                     sprintf("So \\((1 - p)^{%s} = %s\\), and \\(p = 1 - %s^{1/%s} %s\\).", fmt(K$n), fmt(1 - v$q), fmt(1 - v$q), fmt(K$n),
                                             find_eq(x))),
      back = function(v, K, P, D) 1 - D$d(0, P), want = function(v, K) v$q,
      check = function(v, K, P, D, u) sprintf("Check: \\(P(X \\ge 1) = 1 - %s^{%s} = %s\\), as in the problem. Then \\(%s\\).", fmt(1 - P$p), fmt(K$n),
                                              fmt(1 - D$d(0, P)), D$mean_tex(P)))))),

  bernoulli = list(par = "p", name = "\\text{Bernoulli}(p)", ways = P_WAYS)
)

find_dist <- function(dist) DISC_DISTS[[dist]] %||% CONT_DISTS[[dist]]
find_symbol <- function(par) if (par == "lambda") "λ" else par

# Læsning af felterne ----------------------------------------------------------------------
# Et udfyldt felt som tal, eller en fejl ved feltet. Tomt: NULL
find_field <- function(key, label, raw) {
  type <- FIND_FIELDS[[key]]$type
  if (type == "check") return(isTRUE(raw))
  if (is.null(raw) || !nzchar(trimws(raw))) return(NULL)
  pct <- grepl("%\\s*$", raw) && type %in% c("pct", "prob", "open")
  if (pct) raw <- sub("\\s*%\\s*$", "", raw)
  v <- tryCatch(parse_num(raw, label), error = function(e) find_stop(key, conditionMessage(e)))
  if (!is.finite(v)) find_stop(key, sprintf("%s must be a finite number.", label))
  if (pct && type != "pct") v <- v / 100
  if (v <= 0 && type != "open") find_stop(key, sprintf("%s must be greater than 0.", label))
  msg <- switch(type,
    int = if (abs(v - round(v)) > 1e-9) "must be an integer",
    min1 = if (v < 1) "must be at least 1",
    open = if (v <= 0 || v >= 1) "must be between 0 and 1",
    prob = if (v > 1) "must be at most 1",
    pct = if (v > 100) "must be at most 100")
  if (!is.null(msg)) find_stop(key, sprintf("%s %s.", label, msg))
  v
}

find_label <- function(w, key) w$labels[[key]] %||% FIND_FIELDS[[key]]$label

# Parameterteksten til sidens felt: et helt tal, 1/2.5, en pæn brøk eller et kort decimaltal, ellers ti cifre
find_par_text <- function(x, den = NULL, decimal = FALSE) {
  if (abs(x - round(x)) < 1e-10) return(rnum(round(x)))
  f <- as_fraction(x, 1000)
  if (decimal && nchar(rnum(x)) <= 10) return(rnum(x))
  if (!is.null(f) && f[1] == 1) { if (is.null(den) || nchar(rnum(den)) > 6) den <- f[2] }
  if (!is.null(den) && den > 1 && nchar(rnum(den)) <= 6) return(paste0("1/", rnum(den)))
  if (nchar(rnum(x)) <= 6) return(rnum(x))
  if (!is.null(f)) return(sprintf("%d/%d", as.integer(f[1]), as.integer(f[2])))
  rnum(signif(x, 11))
}

# Hele udregningen fra felternes tekst. raw: boksens felter, known: teksten i sidens parameterfelter (m, n, α).
# Giver NULL, når et felt er tomt, og en "find_error" ved ugyldigt input. Ellers
# list(par, value, text (til feltet), lines, note, got, want)
find_from_raw <- function(dist, way, raw, known = list(), unit = "") {
  F <- FIND_PARAMETER[[dist]]; W <- F$ways[[way]]; D <- find_dist(dist)
  v <- lapply(setNames(W$fields, W$fields), function(key) find_field(key, find_label(W, key), raw[[key]]))
  if (any(vapply(v, is.null, TRUE))) return(NULL)
  K <- list()
  for (nm in setdiff(names(D$params), F$par)) {
    ps <- D$params[[nm]]
    K[[nm]] <- tryCatch({
      x <- if (ps$type == "int") parse_int(known[[nm]] %||% "", nm, min = 1) else parse_num(known[[nm]] %||% "", nm)
      if (x <= 0) stop("must be positive")
      x
    }, error = function(e) find_stop("", sprintf("Write a valid number in the field %s above first.", sub(" .*", "", ps$label))))
  }
  if (!is.null(W$limit)) W$limit(v, K)
  x <- W$calc(v, K)
  P <- K; P[[F$par]] <- x
  u <- find_unit(unit)
  got <- W$back(v, K, P, D); want <- W$want(v, K)
  if (!is.finite(x) || x <= 0 || (F$par == "p" && x > 1) || abs(got - want) > 1e-8 * max(1, abs(want))) {
    find_stop("", "The parameter cannot be found from these numbers. Check them.")
  }
  list(par = F$par, value = x, text = find_par_text(x, if (!is.null(W$den)) W$den(v), W$decimal),
       lines = c(if (W$mean) sprintf("The mean of \\(%s\\) is \\(%s\\).", F$name, std_form_label(D$mean_tex(P))),
                 W$lines(v, K, x, u), W$check(v, K, P, D, u)),
       note = F$note, got = got, want = want)
}
