# Multiple choice-tjek: scenariet og motorerne ----------------------------------------------------
#
# Scenariet (variable, fordelinger, uafhængighed, afledte variable, parametre) læses og bygges
# til fordelingsobjekter. Hver størrelse (E, Var, P, …) regnes med den første motor, der kan:
#   1. opremsning: alle variable diskrete (haler under 1e-30 skæres af), den simultane PMF opstilles
#   2. analytisk: linearitet, polynomier med kendte momenter, faktorisering over uafhængige grupper
#      (Ugeseddel 8, Uafhængighed generelt), normal-lineære kombinationer, én eller to kontinuerte
#      variable ved numerisk integration
#   3. simulering: N udfald med fast seed, usikkerhed med 100 batches
# Påstandene og dommen ligger i R/solvers_vaerktoej_mc.R. Alle funktioner har præfikset mc_.

MC_BATCH <- 100

MC_ENUM_MAX <- 2e6 # højst så mange celler i den simultane PMF ved opremsning

mc_fmtN <- function(n) format(n, big.mark = ".", decimal.mark = ",", scientific = FALSE)

mc_stop <- function(msg) stop(structure(class = c("mc_error", "error", "condition"), list(message = msg, call = NULL)))

mc_uncheck <- function(msg) stop(structure(class = c("mc_uncheckable", "error", "condition"), list(message = msg, call = NULL)))

# Fordelinger -----------------------------------------------------------------------------------
# Et rv-objekt: disc, vals/probs (diskret, afskåret hale), d, p, q, r, lo, hi, mean, var, mom(k),
# name (TeX) og family/par (til normal-lineær og χ²-genkendelse)
mc_disc_rv <- function(name, dfun, lo, hi = Inf, family = NULL, par = NULL, center = NA, spread = NA) {
  if (is.finite(hi)) xs <- seq(lo, hi) else if (is.finite(center)) {
    # Massen ligger omkring middelværdien (fx Poisson(30000)), så vinduet lægges dér
    xs <- seq(max(lo, floor(center - 12 * spread - 30)), ceiling(center + 14 * spread + 60))
  } else {
    xs <- seq(lo, lo + 4999)
    pr <- dfun(xs)
    keep <- which(rev(cumsum(rev(pr))) > 1e-30)
    xs <- xs[seq_len(max(keep, 1))]
  }
  pr <- dfun(xs)
  keep <- pr > 0
  dropped <- xs[!keep]
  xs <- xs[keep]; pr <- pr[keep]
  rv <- mc_rv_from_pmf(name, xs, pr, family, par)
  # Punkter, hvis sandsynlighed er rundet ned til 0 (fx P(S = 0) for Binomial(1000, 0.99)).
  # Bruges til at opdage, når g er så stor dér, at summen ikke kan regnes præcist
  rv$dropped <- dropped
  # Uendelig værdimængde {lo, lo + 1, …}: vals er kun den del, der har målelig sandsynlighed
  if (!is.finite(hi)) rv$from <- lo
  rv
}

# Er g enorm i et punkt, hvis sandsynlighed er rundet ned til 0, kan opremsningen ikke stoles på:
# fx E[z^(2S − n)] med S ~ Binomial(1000, 0.99) og z = 0.01, hvor P(S = 10)·z^(−980) betyder meget.
# De andre variable sættes til deres midterste værdi
mc_check_dropped <- function(g, vs, sc) {
  for (v in vs) {
    rv <- sc$rvs[[v]]
    if (is.null(rv) || !length(rv$dropped)) next
    env <- setNames(lapply(vs, function(u) {
      if (u == v) return(rv$dropped)
      r2 <- sc$rvs[[u]]; val <- if (!is.null(r2$vals)) r2$vals[ceiling(length(r2$vals) / 2)] else 0
      rep(val, length(rv$dropped))
    }), vs)
    gd <- tryCatch(as.numeric(mc_eval(g, env)), error = function(e) NULL)
    if (!is.null(gd) && any(!is.finite(gd) | abs(gd) > 1e200)) mc_numfail()
  }
}

# Tallene er for store eller for små til at regne præcist med (afrunding i R)
mc_numfail <- function() stop(structure(class = c("mc_numfail", "error", "condition"),
  list(message = "the numbers are too large or too small to compute precisely", call = NULL)))

mc_rv_from_pmf <- function(name, xs, pr, family = NULL, par = NULL) {
  o <- order(xs); xs <- xs[o]; pr <- pr[o]
  cp <- cumsum(pr)
  list(disc = TRUE, vals = xs, probs = pr, name = name, family = family, par = par,
       d = function(x) vapply(x, function(t) { i <- which(abs(xs - t) < 1e-9); if (length(i)) pr[i[1]] else 0 }, 0),
       p = function(x) vapply(x, function(t) sum(pr[xs <= t + 1e-12]), 0),
       q = function(u) vapply(u, function(t) xs[which(cp >= t - 1e-12)[1]], 0),
       r = function(n) xs[sample.int(length(xs), n, replace = TRUE, prob = pr)],
       lo = min(xs), hi = max(xs), mean = sum(xs * pr), var = sum(xs^2 * pr) - sum(xs * pr)^2,
       mom = function(k) sum(xs^k * pr))
}

mc_cont_rv <- function(name, d, p, q, r, lo, hi, family = NULL, par = NULL, exact_mom = NULL) {
  # Eksakte momenter, når de kendes. Numerisk integration over (−∞, ∞) rammer ikke toppen, når
  # fordelingen er smal i forhold til sin placering (fx N(100, 4)), og giver så ~0
  mom <- function(k) {
    v <- if (!is.null(exact_mom)) exact_mom(k) else NA
    if (is.finite(v)) v else integ_or_inf(function(x) x^k * d(x), lo, hi)
  }
  m1 <- tryCatch(mom(1), error = function(e) NA); m2 <- tryCatch(mom(2), error = function(e) NA)
  list(disc = FALSE, name = name, family = family, par = par, d = d, p = p, q = q, r = r, lo = lo, hi = hi,
       mean = m1, var = m2 - m1^2, mom = mom)
}

# Eksakte momenter E[Xᵏ] for heltallige k ≥ 0 (ellers NA, så der integreres numerisk)
# Normal: E[Xᵏ] = μE[Xᵏ⁻¹] + (k − 1)σ²E[Xᵏ⁻²]. Gamma(α, λ): E[Xᵏ] = α(α + 1)⋯(α + k − 1)/λᵏ
mc_normal_mom <- function(m, s2) function(k) {
  if (k < 0 || k != round(k)) return(NA_real_)
  e <- c(1, m)
  if (k >= 2) for (j in 2:k) e[j + 1] <- m * e[j] + (j - 1) * s2 * e[j - 1]
  e[k + 1]
}

mc_gamma_mom <- function(a, l) function(k) if (k < 0 || k != round(k)) NA_real_ else if (k == 0) 1 else prod(a + 0:(k - 1)) / l^k

# Egen tæthed eller CDF på [a, b]. Simulering med invers CDF på et fint gitter (approxfun)
mc_custom_cont <- function(expr, a, b, is_cdf) {
  fl <- tryCatch(parse_safe(deparse1(expr), "x"),
                 error = function(e) mc_stop(sprintf("The distribution: %s", conditionMessage(e))))
  ev <- function(x) { r <- eval(fl, list2env(list(x = x), parent = baseenv())); if (length(r) == 1) rep(r, length(x)) else r }
  # Gitteret skal være endeligt: en uendelig grænse erstattes af et punkt, hvor resten af massen er under 1e-10
  tail_mass <- function(t, up) {
    if (is_cdf) return(if (up) 1 - ev(t) else ev(t))
    tryCatch(if (up) integrate(ev, t, Inf)$value else integrate(ev, -Inf, t)$value, error = function(e) 0)
  }
  far <- function(start, up) {
    t <- start; step <- 1
    for (i in 1:60) { if (abs(tail_mass(t, up)) < 1e-10) break; t <- t + if (up) step else -step; step <- step * 2 }
    t
  }
  ga <- if (is.finite(a)) a else far(if (is.finite(b)) b - 1 else 0, FALSE)
  gb <- if (is.finite(b)) b else far(if (is.finite(a)) a + 1 else 0, TRUE)
  g <- seq(ga, gb, length.out = 4001)
  if (is_cdf) {
    dfl <- tryCatch(D(fl, "x"), error = function(e) NULL)
    dens <- if (!is.null(dfl)) function(x) { r <- eval(dfl, list2env(list(x = x), parent = baseenv())); if (length(r) == 1) r <- rep(r, length(x)); ifelse(x >= a & x <= b, r, 0) }
            else function(x) { h <- 1e-6; ifelse(x >= a & x <= b, (ev(pmin(x + h, b)) - ev(pmax(x - h, a))) / (pmin(x + h, b) - pmax(x - h, a)), 0) }
    Fg <- ev(g)
    if (abs(Fg[1]) > 1e-6 || abs(Fg[length(Fg)] - 1) > 1e-6) mc_stop(sprintf("The CDF must be 0 at %s and 1 at %s.",
        fmt_txt(a), fmt_txt(b)))
  } else {
    dens <- function(x) ifelse(x >= a & x <= b, ev(x), 0)
    tot <- integrate(dens, a, b)$value
    if (abs(tot - 1) > 1e-6) mc_stop(sprintf("The PDF integrates to %s, not 1.", fmt_txt(tot)))
    Fg <- c(0, cumsum(vapply(2:length(g), function(i) integrate(dens, g[i - 1], g[i])$value, 0)))
  }
  Fg <- pmin(pmax(Fg, 0), 1)
  Fa <- approxfun(g, Fg, rule = 2)
  ok <- !duplicated(Fg)
  Qa <- approxfun(Fg[ok], g[ok], rule = 2, ties = mean)
  Fx <- if (is_cdf) function(x) ifelse(x < a, 0, ifelse(x > b, 1, ev(pmin(pmax(x, a), b)))) else Fa
  mc_cont_rv(sprintf("\\text{PDF on } [%s, %s]", fmt(a), fmt(b)), dens, Fx, Qa, function(n) Qa(runif(n)), a, b)
}

# Fordeling ud fra et kald som N(2, 9), Poisson(lambda) eller pmf(c(...), c(...)). env: parametre
mc_build_rv <- function(call, env = list()) {
  if (!is.call(call)) mc_stop("A distribution is written as a name with parameters, e.g. Poisson(2) or N(0, 1).")
  nm <- tolower(as.character(call[[1]]))
  args <- as.list(call)[-1]
  num <- function(i, what) {
    if (length(args) < i) mc_stop(sprintf("%s mangler parameteren %s.", as.character(call[[1]]), what))
    v <- tryCatch(eval(args[[i]], list2env(env, parent = baseenv())),
                  error = function(e) mc_stop(sprintf("Cannot read the parameter %s in %s.", what, deparse1(call))))
    if (!is.numeric(v)) mc_stop(sprintf("The parameter %s in %s must be a number.", what, deparse1(call)))
    v
  }
  nt <- function(t) dist_name_tex2(t)
  switch(nm,
    bernoulli = { p <- num(1, "p"); mc_disc_rv(sprintf("\\text{Bernoulli}(%s)", nt(p)), function(x) dbinom(x, 1, p), 0, 1) },
    binomial = { n <- num(1, "n"); p <- num(2, "p"); mc_disc_rv(sprintf("\\text{Binomial}(%s, %s)", nt(n), nt(p)), function(x) dbinom(x, n, p), 0, n) },
    geometric = { p <- num(1, "p"); mc_disc_rv(sprintf("\\text{Geometric}(%s)", nt(p)), function(x) dgeom(x - 1, p), 1) },
    pascal = { m <- num(1, "m"); p <- num(2, "p"); mc_disc_rv(sprintf("\\text{Pascal}(%s, %s)", nt(m), nt(p)), function(x) dnbinom(x - m, m, p), m) },
    poisson = { l <- num(1, "λ"); mc_disc_rv(sprintf("\\text{Poisson}(%s)", nt(l)), function(x) dpois(x, l), 0, family = "poisson", par = list(lambda = l), center = l, spread = sqrt(l)) },
    uniform = { a <- num(1, "a"); b <- num(2, "b"); if (a >= b) mc_stop("Uniform(a, b) requires a < b.")
      mc_cont_rv(sprintf("\\text{Uniform}(%s, %s)", nt(a), nt(b)), function(x) dunif(x, a, b),
                 function(x) punif(x, a, b), function(u) qunif(u, a, b), function(n) runif(n, a, b), a, b,
                 exact_mom = function(k) if (k == -1) NA else (b^(k + 1) - a^(k + 1)) / ((k + 1) * (b - a))) },
    exponential = { l <- num(1, "λ")
      mc_cont_rv(sprintf("\\text{Exponential}(%s)", nt(l)), function(x) dexp(x, l), function(x) pexp(x, l),
                 function(u) qexp(u, l), function(n) rexp(n, l), 0, Inf, "gamma", list(alpha = 1, lambda = l),
                 exact_mom = mc_gamma_mom(1, l)) },
    n = , normal = { m <- num(1, "μ"); s2 <- num(2, "σ²"); if (s2 <= 0) mc_stop("The variance in N(μ, σ²) must be positive.")
      mc_cont_rv(sprintf("N(%s, %s)", nt(m), nt(s2)), function(x) dnorm(x, m, sqrt(s2)),
                 function(x) pnorm(x, m, sqrt(s2)), function(u) qnorm(u, m, sqrt(s2)),
                 function(n) rnorm(n, m, sqrt(s2)), -Inf, Inf, "normal", list(mu = m, s2 = s2),
                 exact_mom = mc_normal_mom(m, s2)) },
    gamma = { a <- num(1, "α"); l <- num(2, "λ")
      mc_cont_rv(sprintf("\\text{Gamma}(%s, %s)", nt(a), nt(l)), function(x) dgamma(x, a, l), function(x) pgamma(x, a, l), function(u) qgamma(u, a, l), function(n) rgamma(n, a, l), 0, Inf, "gamma", list(alpha = a, lambda = l),
                 exact_mom = mc_gamma_mom(a, l)) },
    chisq = { k <- num(1, "the degrees of freedom")
      mc_cont_rv(sprintf("\\chi^2(%s)", nt(k)), function(x) dchisq(x, k), function(x) pchisq(x, k),
                 function(u) qchisq(u, k), function(n) rchisq(n, k), 0, Inf, "chisq", list(k = k),
                 exact_mom = mc_gamma_mom(k / 2, 1 / 2)) },
    t = { k <- num(1, "the degrees of freedom")
      mc_cont_rv(sprintf("t(%s)", nt(k)), function(x) stats::dt(x, k), function(x) stats::pt(x, k),
                 function(u) stats::qt(u, k), function(n) stats::rt(n, k), -Inf, Inf, "t", list(k = k)) },
    pmf = { x <- num(1, "the values"); p <- num(2, "the probabilities")
      if (length(x) != length(p) || any(p < 0) || abs(sum(p) - 1) > 1e-8) mc_stop("pmf(x, p): as many values as probabilities, and they must sum to 1.")
      mc_rv_from_pmf("\\text{own PMF}", x, p) },
    pdf = , cdf = { if (length(args) != 3) mc_stop(sprintf("%s(expression in x, a, b), e.g. pdf(3*x^2, 0, 1).", nm))
      # Parametre (fx theta) sættes ind i tætheden, før den læses
      fx <- if (length(env)) do.call(substitute, list(args[[1]], env)) else args[[1]]
      mc_custom_cont(fx, num(2, "a"), num(3, "b"), nm == "cdf") },
    mc_stop(sprintf("Unknown distribution '%s'. Use e.g. Bernoulli, Binomial, Geometric, Pascal, Poisson, Uniform, Exponential, N, Gamma, chisq, t, pmf, pdf or cdf.", as.character(call[[1]]))))
}

dist_name_tex2 <- function(v) if (is.numeric(v) && length(v) == 1) val_tex(v) else paste(v, collapse = ", ")

# Gennemsnittet af n uafhængige kopier af X, når fordelingen kendes eksakt (ellers NULL)
mc_mean_rv <- function(rv, n) {
  f <- rv$family
  if (identical(f, "poisson")) { l <- n * rv$par$lambda; s <- mc_disc_rv("", function(x) dpois(x, l), 0, center = l, spread = sqrt(l)); return(mc_rv_from_pmf(sprintf("\\bar X_{%s}", n), s$vals / n, s$probs)) }
  if (identical(f, "normal")) { m <- rv$par$mu; s2 <- rv$par$s2 / n
    return(mc_cont_rv("", function(x) dnorm(x, m, sqrt(s2)), function(x) pnorm(x, m, sqrt(s2)), function(u) qnorm(u, m, sqrt(s2)), function(k) rnorm(k, m, sqrt(s2)), -Inf, Inf, "normal", list(mu = m, s2 = s2))) }
  if (identical(f, "gamma")) { a <- n * rv$par$alpha; l <- n * rv$par$lambda
    return(mc_cont_rv("", function(x) dgamma(x, a, l), function(x) pgamma(x, a, l), function(u) qgamma(u, a, l),
                      function(k) rgamma(k, a, l), 0, Inf, "gamma", list(alpha = a, lambda = l))) }
  NULL
}

# Scenariet -------------------------------------------------------------------------------------
PARAM_VALUES <- list(pos = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 100), unit = c(0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99),
                     int = c(1, 2, 5, 10, 100, 1000), big = c(10, 100, 1000, 10000),
                     real = c(-100, -2, 0, 0.5, 3, 100))

# Græske bogstaver skrives som i opgaven (μ, σ, θ …) og læses som R-navne. π er ikke med: pi er konstanten
MC_GREEK <- c("μ" = "mu", "σ" = "sigma", "θ" = "theta", "λ" = "lambda", "α" = "alpha", "β" = "beta",
              "ρ" = "rho", "∈" = " in ", "ℝ" = "R")
mc_greek <- function(text) {
  if (!is.character(text)) return(text)
  for (k in names(MC_GREEK)) text <- gsub(k, MC_GREEK[[k]], text, fixed = TRUE)
  text
}

mc_lines <- function(text) {
  L <- trimws(strsplit(gsub("\r", "", text %||% ""), "\n", fixed = TRUE)[[1]])
  L[nzchar(L) & !startsWith(L, "#")]
}

# Simultan tabel skrevet som blok (29.12.2026). Første linje er y-værdierne, hver næste linje en
# x-værdi efterfulgt af sandsynlighederne. Blokken slutter ved første linje, der ikke kun er tal:
#   (X, Y) table:
#         -1    0    2
#   0     0.5   0    0.14
#   1     0.04  0.2  0.08
# Den oversættes til (X, Y) ~ table(x = c(...), y = c(...), p = c(...)), før scenariet læses.
MC_NUM_TOKEN <- "^[-+]?([0-9]+([.,][0-9]*)?|[.,][0-9]+)(/[0-9]+([.,][0-9]*)?)?$"
mc_row_tokens <- function(ln) {
  tk <- strsplit(trimws(ln), "[[:space:]]+")[[1]]
  tk[nzchar(tk)]
}
mc_is_num_row <- function(ln) {
  tk <- mc_row_tokens(ln)
  length(tk) > 0 && all(grepl(MC_NUM_TOKEN, tk))
}

mc_table_blocks <- function(text) {
  L <- strsplit(gsub("\r", "", text %||% ""), "\n", fixed = TRUE)[[1]]
  head_re <- "^\\s*\\(\\s*([A-Za-z]\\w*)\\s*,\\s*([A-Za-z]\\w*)\\s*\\)\\s*(~\\s*)?(table|tabel)\\s*:\\s*$"
  out <- character()
  i <- 1
  while (i <= length(L)) {
    m <- regmatches(L[i], regexec(head_re, L[i]))[[1]]
    if (!length(m)) {
      out <- c(out, L[i])
      i <- i + 1
      next
    }
    rows <- character()
    j <- i + 1
    # Tomme linjer og kommentarer inde i blokken springes over
    while (j <= length(L) && (mc_is_num_row(L[j]) || !nzchar(trimws(L[j])) || startsWith(trimws(L[j]), "#"))) {
      if (mc_is_num_row(L[j])) rows <- c(rows, L[j])
      j <- j + 1
    }
    out <- c(out, mc_table_line(m[2], m[3], rows))
    i <- j
  }
  paste(out, collapse = "\n")
}

# Blokke for CDF, PDF og stykkevise variable (30.12.2026) ---------------------------------------
# "X cdf:" eller "X pdf:" efterfulgt af linjer "formel, betingelse", og "Y = {" … "}" med linjer
# "værdi, betingelse". De oversættes til cdf(formel, lo, hi), pdf(formel, lo, hi), pmf(…) og ifelse(…),
# før scenariet læses. Giver list(text, info, blocks), hvor info er én linje pr. blok (hvad der blev læst) og
# blocks stykkerne (til visningen under feltet).
mc_scenario_blocks <- function(text) mc_piece_blocks(mc_table_blocks(text))

MC_OTHERWISE <- c("otherwise", "ellers", "else")

# Er linjen en ny sætning i scenariet (og ikke et stykke i en blok)?
mc_is_statement <- function(ln) {
  grepl("^\\s*([A-Za-z]\\w*\\s*(~|=[^=]|:)|parameter\\s|\\(|\\})", ln)
}

# "formel, betingelse" → c(formel, betingelse), delt ved det sidste komma uden for parenteser
mc_piece_split <- function(ln) {
  parts <- split_depth0(trimws(ln), ",")
  if (length(parts) < 2) return(NULL)
  c(trimws(paste(parts[-length(parts)], collapse = ",")), trimws(parts[length(parts)]))
}

# Betingelsen på x som et interval: "x <= 0", "0 < x < 2", "x > 0", "2 > x" eller otherwise
mc_cond_interval <- function(cond, hd) {
  c0 <- gsub("\\s+", "", cond)
  if (tolower(c0) %in% MC_OTHERWISE) return(list(other = TRUE))
  bad <- function() mc_stop(sprintf("%s: cannot read the condition '%s'. Write e.g. 0 < x < 2, x <= 0, x > 0 or otherwise.",
                                    hd, cond))
  ops <- regmatches(c0, gregexpr("<=|>=|<|>", c0))[[1]]
  parts <- strsplit(c0, "<=|>=|<|>")[[1]]
  if (length(parts) != length(ops) + 1 || !length(ops) || any(!nzchar(parts))) bad()
  isx <- tolower(parts) == "x"
  num <- function(t) tryCatch(parse_num(t, "the limit"), error = function(e) bad())
  out <- list(lo = -Inf, hi = Inf, lo_txt = "-Inf", hi_txt = "Inf", lo_in = FALSE, hi_in = FALSE)
  set <- function(o, side, t, incl) {
    o[[side]] <- num(t); o[[paste0(side, "_txt")]] <- t; o[[paste0(side, "_in")]] <- incl; o
  }
  up <- function(op) op %in% c("<", "<=")
  if (length(parts) == 2 && isx[1]) {
    out <- set(out, if (up(ops[1])) "hi" else "lo", parts[2], grepl("=", ops[1]))
  } else if (length(parts) == 2 && isx[2]) {
    out <- set(out, if (up(ops[1])) "lo" else "hi", parts[1], grepl("=", ops[1]))
  } else if (length(parts) == 3 && isx[2] && !any(isx[-2]) && up(ops[1]) == up(ops[2])) {
    if (up(ops[1])) { out <- set(out, "lo", parts[1], grepl("=", ops[1])); out <- set(out, "hi", parts[3], grepl("=", ops[2])) }
    else { out <- set(out, "hi", parts[1], grepl("=", ops[1])); out <- set(out, "lo", parts[3], grepl("=", ops[2])) }
  } else bad()
  if (out$lo >= out$hi) bad()
  out
}

mc_piece_blocks <- function(text) {
  L <- strsplit(gsub("\r", "", text %||% ""), "\n", fixed = TRUE)[[1]]
  head_fd <- "^\\s*([A-Za-z]\\w*)\\s*(~\\s*)?([cC][dD][fF]|[pP][dD][fF])\\s*:\\s*$"
  head_y <- "^\\s*([A-Za-z]\\w*)\\s*=\\s*\\{\\s*$"
  out <- character(); info <- character(); blocks <- list()
  i <- 1
  while (i <= length(L)) {
    m <- regmatches(L[i], regexec(head_fd, L[i]))[[1]]
    my <- regmatches(L[i], regexec(head_y, L[i]))[[1]]
    if (!length(m) && !length(my)) { out <- c(out, L[i]); i <- i + 1; next }
    rows <- list(); j <- i + 1
    if (length(m)) {
      # Stykkerne: linjer med "formel, betingelse", indtil en tom linje eller en ny sætning
      while (j <= length(L) && nzchar(trimws(L[j])) && !mc_is_statement(L[j])) {
        if (!startsWith(trimws(L[j]), "#")) {
          pc <- mc_piece_split(L[j])
          if (is.null(pc)) mc_stop(sprintf("%s %s: write each piece as 'formula, condition', e.g. x^3/8, 0 < x < 2.", m[2], tolower(m[4])))
          rows <- c(rows, list(pc))
        }
        j <- j + 1
      }
      r <- if (tolower(m[4]) == "cdf") mc_cdf_block(m[2], rows) else mc_pdf_block(m[2], rows)
    } else {
      while (j <= length(L) && trimws(L[j]) != "}") {
        if (nzchar(trimws(L[j])) && !startsWith(trimws(L[j]), "#")) {
          pc <- mc_piece_split(L[j])
          if (is.null(pc)) mc_stop(sprintf("%s = {: write each piece as 'value, condition', e.g. 1, X <= 1.", my[2]))
          rows <- c(rows, list(pc))
        }
        j <- j + 1
      }
      if (j > length(L)) mc_stop(sprintf("%s = {: the block must end with a line with only }.", my[2]))
      j <- j + 1
      r <- mc_derived_block(my[2], rows)
    }
    out <- c(out, r$line); info <- c(info, r$info)
    # Stykkerne gemmes, så visningen under feltet kan skrive dem som en gaffelforskrift
    blocks <- c(blocks, list(list(line = r$line, name = if (length(m)) m[2] else my[2],
                                  kind = if (length(m)) tolower(m[4]) else "derived", rows = rows)))
    i <- j
  }
  list(text = paste(out, collapse = "\n"), info = info, blocks = blocks)
}

# Y = { værdi, betingelse … } → Y = ifelse(b1, v1, ifelse(b2, v2, v3)). Det sidste stykke er "ellers"
mc_derived_block <- function(nm, rows) {
  hd <- sprintf("%s = {", nm)
  if (length(rows) < 2) mc_stop(sprintf("%s: write at least two pieces, e.g. 1, X <= 1 and 0, X > 1.", hd))
  oth <- vapply(rows, function(r) tolower(gsub("\\s+", "", r[2])) %in% MC_OTHERWISE, logical(1))
  if (any(oth[-length(oth)])) mc_stop(sprintf("%s: otherwise must be the last piece.", hd))
  e <- rows[[length(rows)]][1]
  for (k in rev(seq_len(length(rows) - 1))) e <- sprintf("ifelse(%s, %s, %s)", rows[[k]][2], rows[[k]][1], e)
  line <- sprintf("%s = %s", nm, e)
  list(line = line, info = sprintf("%s: piecewise → %s", nm, line))
}

# Stykkerne med intervaller, sorteret, og om formlen er en konstant
mc_pieces <- function(hd, rows) {
  pcs <- lapply(rows, function(r) {
    iv <- mc_cond_interval(r[2], hd)
    k <- tryCatch(parse_num(r[1], "value"), error = function(e) NA_real_)
    f <- tryCatch(make_fun(r[1], "x"), error = function(e) mc_stop(sprintf("%s: %s", hd, conditionMessage(e))))
    c(iv, list(f_txt = r[1], k = k, f = f))
  })
  oth <- vapply(pcs, function(p) isTRUE(p$other), logical(1))
  list(pcs = pcs[!oth][order(vapply(pcs[!oth], `[[`, 0, "lo"))], other = pcs[oth])
}

# Midterstykkerne som én formel: ifelse(x <= b1, f1, ifelse(x < b2, f2, f3))
mc_nested <- function(mid) {
  e <- mid[[length(mid)]]$f_txt
  for (k in rev(seq_len(length(mid) - 1))) {
    p <- mid[[k]]
    e <- sprintf("ifelse(x %s %s, %s, %s)", if (p$hi_in) "<=" else "<", p$hi_txt, p$f_txt, e)
  }
  e
}

# Et endeligt gitter i stykket (også når det er ubegrænset)
mc_piece_grid <- function(p, n = 400) {
  a <- if (is.finite(p$lo)) p$lo else if (is.finite(p$hi)) p$hi - 50 else -50
  b <- if (is.finite(p$hi)) p$hi else a + 50
  seq(a, b, length.out = n)
}

mc_cdf_block <- function(nm, rows) {
  hd <- sprintf("%s cdf", nm)
  P <- mc_pieces(hd, rows)
  if (length(P$other)) mc_stop(sprintf("%s: write every condition for a CDF explicitly (no otherwise).", hd))
  pcs <- P$pcs
  if (length(pcs) < 2) mc_stop(sprintf("%s: write at least two pieces, e.g. 0, x <= 0 and so on.", hd))
  for (k in seq_len(length(pcs) - 1)) if (abs(pcs[[k]]$hi - pcs[[k + 1]]$lo) > 1e-12) {
    mc_stop(sprintf("%s: the pieces must follow each other without gaps or overlaps (x = %s and x = %s).", hd,
                    pcs[[k]]$hi_txt, pcs[[k + 1]]$lo_txt))
  }
  if (is.finite(pcs[[1]]$lo) || is.finite(pcs[[length(pcs)]]$hi)) {
    mc_stop(sprintf("%s: the pieces must cover all x, from the bottom (e.g. x <= 0) to the top (e.g. x >= 2).", hd))
  }
  # Værdien i bunden og toppen: konstanten, eller formlen langt ude
  end_val <- function(p, x) if (!is.na(p$k)) p$k else p$f(x)
  bottom <- end_val(pcs[[1]], -1e6); top <- end_val(pcs[[length(pcs)]], 1e6)
  if (!is.finite(bottom) || abs(bottom) > 1e-6) mc_stop(sprintf("%s: a CDF must be 0 at the bottom, but it is %s there.", hd, fmt_txt(bottom)))
  if (!is.finite(top) || abs(top - 1) > 1e-6) mc_stop(sprintf("%s: a CDF must be 1 at the top, but it is %s there.", hd, fmt_txt(top)))
  ks <- vapply(pcs, `[[`, 0, "k")
  if (!anyNA(ks)) {
    # Kun konstanter: X er diskret, og springene er PMF'en
    if (any(diff(ks) < -1e-12)) mc_stop(sprintf("%s: a CDF must be increasing, but it goes down from %s to %s.", hd,
                                                fmt_txt(ks[which(diff(ks) < 0)[1]]), fmt_txt(ks[which(diff(ks) < 0)[1] + 1])))
    jumps <- diff(ks); pts <- vapply(pcs[-1], `[[`, "", "lo_txt")
    keep <- jumps > 1e-12
    line <- sprintf("%s ~ pmf(c(%s), c(%s))", nm, paste(pts[keep], collapse = ", "), paste(rnum(signif(jumps[keep], 12)), collapse = ", "))
    return(list(line = line, info = sprintf("%s: CDF with jumps only, so X is discrete → %s", nm, line)))
  }
  # Uden spring ved grænserne, og voksende i hvert stykke
  for (k in seq_len(length(pcs) - 1)) {
    b <- pcs[[k]]$hi
    l <- pcs[[k]]$f(b); r <- pcs[[k + 1]]$f(b)
    if (!is.finite(l) || !is.finite(r) || abs(l - r) > 1e-6) {
      mc_stop(sprintf("%s: the CDF jumps at x = %s (from %s to %s). A CDF with a PDF has no jumps. If X is discrete, write every piece as a constant (then it becomes a PMF).",
                      hd, pcs[[k]]$hi_txt, fmt_txt(l), fmt_txt(r)))
    }
  }
  for (p in pcs) if (is.na(p$k)) {
    g <- mc_piece_grid(p); v <- p$f(g)
    d <- which(diff(v) < -1e-9)
    if (length(d)) mc_stop(sprintf("%s: a CDF must be increasing, but F(%s) = %s > F(%s) = %s.", hd, fmt_txt(signif(g[d[1]], 4)),
                                   fmt_txt(v[d[1]]), fmt_txt(signif(g[d[1] + 1], 4)), fmt_txt(v[d[1] + 1])))
  }
  # Konstant 0 nederst og 1 øverst skæres af. Resten er formlen i cdf(formel, lo, hi)
  a <- 1; while (a < length(pcs) && isTRUE(pcs[[a]]$k == 0)) a <- a + 1
  b <- length(pcs); while (b > a && isTRUE(pcs[[b]]$k == 1)) b <- b - 1
  mid <- pcs[a:b]
  line <- sprintf("%s ~ cdf(%s, %s, %s)", nm, mc_nested(mid), mid[[1]]$lo_txt, mid[[length(mid)]]$hi_txt)
  list(line = line, info = sprintf("%s: CDF → %s", nm, line))
}

mc_pdf_block <- function(nm, rows) {
  hd <- sprintf("%s pdf", nm)
  P <- mc_pieces(hd, rows)
  for (o in P$other) if (!isTRUE(o$k == 0)) mc_stop(sprintf("%s: otherwise must be 0 for a PDF.", hd))
  pcs <- P$pcs
  nz <- which(!vapply(pcs, function(p) isTRUE(p$k == 0), logical(1)))
  if (!length(nz)) mc_stop(sprintf("%s: the PDF is 0 everywhere.", hd))
  mid <- pcs[min(nz):max(nz)]
  # Huller mellem stykkerne er 0
  if (length(mid) > 1) {
    full <- list(mid[[1]])
    for (k in 2:length(mid)) {
      if (mid[[k]]$lo > mid[[k - 1]]$hi + 1e-12) {
        full <- c(full, list(list(lo = mid[[k - 1]]$hi, hi = mid[[k]]$lo, lo_txt = mid[[k - 1]]$hi_txt, hi_txt = mid[[k]]$lo_txt,
                                  hi_in = FALSE, f_txt = "0", k = 0, f = function(x) 0 * x)))
      }
      full <- c(full, list(mid[[k]]))
    }
    mid <- full
  }
  for (p in mid) if (is.na(p$k) || p$k != 0) {
    g <- mc_piece_grid(p); g <- g[g > p$lo & g < p$hi | (!is.finite(p$lo) | !is.finite(p$hi))]
    v <- p$f(g)
    if (any(!is.finite(v))) next
    if (min(v) < -1e-9) {
      i <- which.min(v)
      mc_stop(sprintf("%s: a PDF cannot be negative, but f(%s) = %s.", hd, fmt_txt(signif(g[i], 4)), fmt_txt(signif(v[i], 6))))
    }
  }
  area <- sum(vapply(mid, function(p) {
    if (!is.na(p$k) && p$k == 0) return(0)
    tryCatch(integrate(function(x) p$f(x), p$lo, p$hi)$value, error = function(e) NA_real_)
  }, numeric(1)))
  if (!is.finite(area)) mc_stop(sprintf("%s: the area under the PDF cannot be computed. Is it finite?", hd))
  if (abs(area - 1) > 1e-6) {
    last <- mid[[length(mid)]]
    top <- if (is.finite(last$hi)) last$f(last$hi) else NA
    hint <- if (isTRUE(abs(top - 1) < 1e-6)) sprintf(" The formula is 1 at the top (x = %s), so it looks like a CDF. Did you mean cdf? Then write \"%s cdf:\".",
                                                    last$hi_txt, nm) else ""
    mc_stop(sprintf("%s: the area under the PDF is %s, not 1.%s", hd, fmt_txt(signif(area, 6)), hint))
  }
  line <- sprintf("%s ~ pdf(%s, %s, %s)", nm, mc_nested(mid), mid[[1]]$lo_txt, mid[[length(mid)]]$hi_txt)
  list(line = line, info = sprintf("%s: PDF → %s", nm, line))
}

# Én blok → den gamle syntaks på én linje, med klare fejl for rækker, negative tal og summen
mc_table_line <- function(a, b, rows) {
  hd <- sprintf("(%s, %s) table", a, b)
  if (length(rows) < 2) {
    mc_stop(sprintf("%s: write the y values on the first line under it, and then one line per x value: the x value followed by the probabilities.", hd))
  }
  tok <- lapply(rows, function(r) gsub(",", ".", mc_row_tokens(r), fixed = TRUE))
  ytok <- tok[[1]]
  xtok <- vapply(tok[-1], `[`, "", 1)
  ptok <- lapply(tok[-1], `[`, -1)
  ny <- length(ytok)
  for (k in seq_along(ptok)) if (length(ptok[[k]]) != ny) {
    n <- length(ptok[[k]])
    mc_stop(sprintf("%s: the row x = %s has %d number%s after the x value, but the first line has %d y values.",
                    hd, xtok[k], n, if (n == 1) "" else "s", ny))
  }
  num <- function(t, what) vapply(t, function(v) parse_num(v, what), numeric(1))
  xs <- num(xtok, "x"); ys <- num(ytok, "y")
  if (anyDuplicated(xs)) mc_stop(sprintf("%s: the value x = %s appears in two rows.", hd, fmt_txt(xs[duplicated(xs)][1])))
  if (anyDuplicated(ys)) mc_stop(sprintf("%s: the value y = %s appears twice in the first line.", hd, fmt_txt(ys[duplicated(ys)][1])))
  # Tallene læses med samme funktion som tabellen på siden Joint PMF
  P <- parse_joint_table(paste(vapply(ptok, paste, "", collapse = " "), collapse = "\n"), length(xs), ny)
  if (anyNA(P)) mc_stop(sprintf("%s: every cell must be a number.", hd))
  neg <- which(P < 0, arr.ind = TRUE)
  if (nrow(neg)) {
    mc_stop(sprintf("%s: the probability %s in the row x = %s is negative. Probabilities must be ≥ 0.",
                    hd, fmt_txt(P[neg[1, 1], neg[1, 2]]), xtok[neg[1, 1]]))
  }
  if (abs(sum(P) - 1) > 1e-8) {
    mc_stop(sprintf("%s: the probabilities sum to %s, not 1. Row sums: %s.", hd, fmt_txt(sum(P)),
                    paste(sprintf("x = %s: %s", xtok, fmt_txt(rowSums(P))), collapse = ", ")))
  }
  sprintf("(%s, %s) ~ table(x = c(%s), y = c(%s), p = c(%s))", a, b, paste(xtok, collapse = ", "),
          paste(ytok, collapse = ", "), paste(unlist(ptok), collapse = ", "))
}

# Den læste tabel med marginaler, så tastefejl kan ses (vises under resultatet)
mc_table_df <- function(tb) {
  cell <- function(v) vapply(v, function(z) {
    f <- as_fraction(z, max_den = 1000)
    if (!is.null(f) && nchar(fmt_txt(z)) > 6) sprintf("%d/%d", as.integer(f[1]), as.integer(f[2])) else fmt_txt(z)
  }, "")
  lx <- tolower(tb$vars[1]); ly <- tolower(tb$vars[2])
  body <- rbind(cbind(tb$p, rowSums(tb$p)), c(colSums(tb$p), sum(tb$p)))
  df <- as.data.frame(matrix(cell(c(body)), nrow = nrow(body)), stringsAsFactors = FALSE)
  df <- cbind(c(cell(tb$x), sprintf("P(%s = %s)", tb$vars[2], ly)), df, stringsAsFactors = FALSE)
  names(df) <- c(sprintf("%s \\ %s", lx, ly), cell(tb$y), sprintf("P(%s = %s)", tb$vars[1], lx))
  df
}

# Læser scenariet én gang (uden parameterværdier). Fordelingerne bygges med mc_build()
mc_parse_scenario <- function(text) {
  text <- mc_scenario_blocks(text)$text
  out <- list(dists = list(), tables = list(), derived = list(), indep = list(), params = list(), order = character())
  for (ln in mc_lines(text)) {
    if (grepl("^parameter\\s", ln)) {
      m <- regmatches(ln, regexec("^parameter\\s+([A-Za-z][A-Za-z0-9_]*)\\s*(.*)$", ln))[[1]]
      if (!length(m)) mc_stop(sprintf("Cannot read '%s'. Write e.g. parameter s > 0.", ln))
      rest <- gsub("\\s+", " ", trimws(m[3]))
      # Engelske og danske nøgleord: in/i, integer/heltal, large/stor, independent/uafhængige, table/tabel
      kind <- if (grepl("^(>|>=|≥) ?0$", rest)) "pos" else if (grepl("^(i|in) \\(0, ?1\\)$", rest)) "unit"
              else if (grepl("^(heltal|integer) ?(>=|≥) ?1$", rest)) "int" else if (grepl("^(stor|large)$", rest)) "big"
              else if (grepl("^((i|in) R|real|reel)$", rest)) "real"
              else mc_stop(sprintf("The parameter '%s': write '> 0', 'in (0, 1)', 'in R', 'integer >= 1' or 'large'.", m[2]))
      out$params[[m[2]]] <- kind
    } else if (grepl("^(uafh(æ|ae)ngige|independent)\\s*:", ln)) {
      nms <- trimws(strsplit(sub("^[^:]*:", "", ln), ",", fixed = TRUE)[[1]])
      out$indep <- c(out$indep, list(nms[nzchar(nms)]))
    } else if (grepl("^\\(\\s*[A-Za-z]\\w*\\s*,\\s*[A-Za-z]\\w*\\s*\\)\\s*~", ln)) {
      ln <- sub("~\\s*table\\(", "~ tabel(", ln)   # engelsk table(...) er det samme som tabel(...)
      m <- regmatches(ln, regexec("^\\(\\s*([A-Za-z]\\w*)\\s*,\\s*([A-Za-z]\\w*)\\s*\\)\\s*~\\s*tabel\\((.*)\\)\\s*$", ln))[[1]]
      if (!length(m)) mc_stop(sprintf("Cannot read '%s'. Write (X, Y) ~ table(x = c(...), y = c(...), p = c(...)).", ln))
      a <- tryCatch(eval(str2lang(sprintf("list(%s)", m[4])), baseenv()),
                    error = function(e) mc_stop(sprintf("Cannot read the table in '%s'.", ln)))
      if (is.null(a$x) || is.null(a$y) || is.null(a$p) || length(a$p) != length(a$x) * length(a$y)) {
        mc_stop("table(x = …, y = …, p = …): p must have one value for each cell, row by row (length of x times length of y).")
      }
      if (abs(sum(a$p) - 1) > 1e-8 || any(a$p < 0)) mc_stop("The probabilities in the table must be ≥ 0 and sum to 1.")
      out$tables[[length(out$tables) + 1]] <- list(vars = c(m[2], m[3]), x = a$x, y = a$y, p = matrix(a$p, nrow = length(a$x), byrow = TRUE))
      out$order <- c(out$order, m[2], m[3])
    } else if (grepl("^[A-Za-z]\\w*\\s*~", ln)) {
      m <- regmatches(ln, regexec("^([A-Za-z]\\w*)\\s*~\\s*(.*)$", ln))[[1]]
      e <- tryCatch(str2lang(m[3]), error = function(err) mc_stop(sprintf("Cannot read the distribution in '%s'.", ln)))
      out$dists[[m[2]]] <- e
      out$order <- c(out$order, m[2])
    } else if (grepl("^[A-Za-z]\\w*\\s*=[^=]", ln)) {
      m <- regmatches(ln, regexec("^([A-Za-z]\\w*)\\s*=\\s*(.*)$", ln))[[1]]
      # |Y| betyder abs(Y), men kun i definitioner: i P(A | B) betyder | "givet"
      rhs <- gsub("\\|([^|]+)\\|", "abs(\\1)", m[3])
      e <- tryCatch(str2lang(rhs), error = function(err) mc_stop(sprintf("Cannot read '%s'.", ln)))
      out$derived[[m[2]]] <- e
      out$order <- c(out$order, m[2])
    } else {
      mc_stop(sprintf("Cannot read the line '%s'. See \"How to write the scenario\".", ln))
    }
  }
  if (anyDuplicated(out$order)) mc_stop(sprintf("The variable %s is defined twice.", out$order[duplicated(out$order)][1]))
  # En afledt variabel må kun bruge variable med en fordeling, andre afledte variable og parametre
  known <- c(out$order, names(out$params), "pi", "Inf", "x")
  for (nm in names(out$derived)) {
    miss <- setdiff(all.vars(out$derived[[nm]]), known)
    if (length(miss)) mc_stop(sprintf("'%s' is used in %s, but has no distribution. Give it one, e.g. %s ~ N(0, 1), or write \"parameter %s > 0\" if it is a number.",
                                      miss[1], nm, miss[1], miss[1]))
  }
  for (g in out$indep) for (v in g) if (!v %in% c(names(out$dists), unlist(lapply(out$tables, `[[`, "vars")))) {
    mc_stop(sprintf("independent: '%s' is not a variable with a distribution.", v))
  }
  out
}

# Fordelingerne for én tildeling af parametrene
mc_build <- function(sp, pv = list()) {
  rvs <- lapply(sp$dists, mc_build_rv, env = pv)
  block_of <- setNames(names(rvs), names(rvs))
  for (i in seq_along(sp$tables)) {
    tb <- sp$tables[[i]]
    id <- paste0(".tabel", i)
    for (j in 1:2) {
      pm <- if (j == 1) rowSums(tb$p) else colSums(tb$p)
      xs <- if (j == 1) tb$x else tb$y
      rvs[[tb$vars[j]]] <- mc_rv_from_pmf("", xs[pm > 0], pm[pm > 0])
      block_of[[tb$vars[j]]] <- id
    }
  }
  list(sp = sp, pv = pv, rvs = rvs, block_of = block_of, cache = new.env())
}

# Hvilke grundvariable indgår (efter at afledte variable er sat ind)?
# sc er et bygget scenarie (mc_build). Afledte variable og parameterværdier sættes ind
mc_expand <- function(e, sc) {
  der <- sc$sp$derived
  for (i in 1:20) {
    nm <- intersect(all.vars(e), names(der))
    if (!length(nm)) break
    e <- do.call(substitute, list(e, lapply(der[nm], function(d) call("(", d))))
    if (i == 20) mc_stop("The derived variables refer to each other in a circle.")
  }
  if (length(sc$pv)) e <- do.call(substitute, list(e, lapply(sc$pv, function(v) v)))
  e
}

mc_vars <- function(e, sc) intersect(all.vars(e), names(sc$rvs))

# Er den fælles fordeling kendt? Alle blokke skal stå på samme "uafhængige:"-linje
mc_joint_ok <- function(vars, sc) {
  bl <- unique(unname(sc$block_of[vars]))
  if (length(bl) <= 1) return(TRUE)
  names_in <- function(g) unique(unname(sc$block_of[intersect(g, names(sc$block_of))]))
  any(vapply(sc$sp$indep, function(g) all(bl %in% names_in(g)), logical(1)))
}

mc_need_joint <- function(vars, sc) {
  if (!mc_joint_ok(vars, sc)) {
    mc_uncheck(sprintf("the joint distribution of %s is not given. Write \"independent: %s\" if they are independent, or compute by hand (e.g. with Bayes' rule).",
                       paste(vars, collapse = " and"), paste(vars, collapse = ", ")))
  }
}

# Udtryk gøres vektoriserede: min -> pmin, og/eller -> & og |
mc_vectorize <- function(e) {
  if (!is.call(e)) return(e)
  f <- as.character(e[[1]])
  if (f == "min") e[[1]] <- as.symbol("pmin")
  if (f == "max") e[[1]] <- as.symbol("pmax")
  if (f == "&&") e[[1]] <- as.symbol("&")
  if (f == "||") e[[1]] <- as.symbol("|")
  for (i in seq_along(e)[-1]) e[[i]] <- mc_vectorize(e[[i]])
  e
}

mc_eval <- function(e, env) {
  r <- suppressWarnings(eval(mc_vectorize(e), list2env(env, parent = baseenv())))
  n <- length(env[[1]] %||% 1)
  if (length(r) == 1 && n > 1) r <- rep(r, n)
  r
}

# Verdener: opremsning (exact) og simulering --------------------------------------------------------
mc_enum_world <- function(vars, sc) {
  if (!length(vars)) return(list(env = list(.one = 1), w = 1))
  bl <- unique(unname(sc$block_of[vars]))
  parts <- list()
  for (b in bl) {
    vs <- names(sc$block_of)[sc$block_of == b]
    if (startsWith(b, ".tabel")) {
      tb <- sc$sp$tables[[as.integer(sub(".tabel", "", b))]]
      g <- expand.grid(i = seq_along(tb$x), j = seq_along(tb$y))
      pr <- tb$p[cbind(g$i, g$j)]
      df <- setNames(data.frame(tb$x[g$i], tb$y[g$j]), tb$vars)
      parts[[b]] <- list(df = df[pr > 0, , drop = FALSE], p = pr[pr > 0])
    } else {
      rv <- sc$rvs[[vs]]
      if (!rv$disc) return(NULL)
      parts[[b]] <- list(df = setNames(data.frame(rv$vals), vs), p = rv$probs)
    }
  }
  if (prod(vapply(parts, function(p) length(p$p), 0)) > MC_ENUM_MAX) return(NULL)
  df <- parts[[1]]$df; w <- parts[[1]]$p
  for (k in seq_along(parts)[-1]) {
    idx <- expand.grid(a = seq_along(w), b = seq_along(parts[[k]]$p))
    df <- cbind(df[idx$a, , drop = FALSE], parts[[k]]$df[idx$b, , drop = FALSE])
    w <- w[idx$a] * parts[[k]]$p[idx$b]
  }
  list(env = as.list(df), w = w)
}

mc_sim_world <- function(vars, sc, N, seed) {
  env <- list()
  for (v in vars) {
    b <- sc$block_of[[v]]
    key <- paste(b, N, seed)
    if (is.null(sc$cache[[key]])) {
      set.seed(seed + sum(utf8ToInt(b)))
      if (startsWith(b, ".tabel")) {
        tb <- sc$sp$tables[[as.integer(sub(".tabel", "", b))]]
        g <- expand.grid(i = seq_along(tb$x), j = seq_along(tb$y))
        k <- sample.int(nrow(g), N, replace = TRUE, prob = tb$p[cbind(g$i, g$j)])
        sc$cache[[key]] <- setNames(list(tb$x[g$i[k]], tb$y[g$j[k]]), tb$vars)
      } else {
        sc$cache[[key]] <- setNames(list(sc$rvs[[v]]$r(N)), v)
      }
    }
    env[[v]] <- sc$cache[[key]][[v]]
  }
  list(env = env, batch = rep(seq_len(MC_BATCH), each = ceiling(N / MC_BATCH))[seq_len(N)])
}

# En størrelse: v = værdien, b = batch-estimater (NULL ved eksakt), basis = grundlag
Q <- function(v, b = NULL, basis = "exact") list(v = v, b = b, basis = basis)

mc_q_combine <- function(f, qs) {
  v <- do.call(f, lapply(qs, `[[`, "v"))
  has_b <- vapply(qs, function(q) !is.null(q$b), logical(1))
  b <- if (any(has_b)) do.call(mapply, c(list(FUN = f), lapply(qs, function(q) if (is.null(q$b)) rep(q$v, MC_BATCH) else q$b))) else NULL
  bases <- unique(vapply(qs, `[[`, "", "basis"))
  Q(v, b, mc_basis_join(bases))
}

mc_basis_join <- function(bases) {
  bases <- bases[nzchar(bases)]
  sim <- grep("^simulation", bases, value = TRUE)
  if (length(sim)) return(sim[1])
  num <- grep("numerical", bases, value = TRUE)
  if (length(num)) return(num[1])
  if (!length(bases)) "exact" else bases[1]
}

# Analytiske motorer ------------------------------------------------------------------------------
# Faktorer i et produkt (division bliver til en faktor med ^-1)
mc_factors <- function(e) {
  e <- strip_paren(e)
  if (is_fn(e, "*")) return(c(mc_factors(e[[2]]), mc_factors(e[[3]])))
  if (is_fn(e, "/")) return(c(mc_factors(e[[2]]), list(call("/", 1, call("(", e[[3]])))))
  list(e)
}

# Grupper af faktorer, der ikke deler variable (union-find på variablene)
mc_groups <- function(fs, sc) {
  vs <- lapply(fs, mc_vars, sc = sc)
  grp <- seq_along(fs)
  for (i in seq_along(fs)) for (j in seq_along(fs)) if (i < j && length(intersect(vs[[i]], vs[[j]]))) grp[grp == grp[j]] <- grp[i]
  # Variable fra samme tabel-blok hænger også sammen
  bl <- lapply(vs, function(v) unique(unname(sc$block_of[v])))
  for (i in seq_along(fs)) for (j in seq_along(fs)) if (i < j && length(intersect(bl[[i]], bl[[j]]))) grp[grp == grp[j]] <- grp[i]
  split(seq_along(fs), grp)
}

mc_prod <- function(fs) if (length(fs) == 1) fs[[1]] else Reduce(function(a, b) call("*", a, b), fs)

# E[g] eksakt uden opremsning, ellers NULL
mc_E_exact <- function(e, sc, depth = 0) {
  if (depth > 30) return(NULL)
  e <- strip_paren(e)
  vs <- mc_vars(e, sc)
  if (!length(vs)) { v <- tryCatch(eval(mc_vectorize(e), list2env(sc$pv, parent = baseenv())), error = function(err) NULL); return(if (is.numeric(v) && length(v) == 1) Q(v) else NULL) }
  # Linearitet
  if ((is_fn(e, "+") || is_fn(e, "-")) && length(e) == 3) {
    a <- mc_E_exact(e[[2]], sc, depth + 1); b <- mc_E_exact(e[[3]], sc, depth + 1)
    if (is.null(a) || is.null(b)) return(NULL)
    return(Q(if (is_fn(e, "+")) a$v + b$v else a$v - b$v, NULL, mc_basis_join(c(a$basis, b$basis))))
  }
  if (is_fn(e, "-") && length(e) == 2) { a <- mc_E_exact(e[[2]], sc, depth + 1); return(if (is.null(a)) NULL else Q(-a$v, NULL, a$basis)) }
  # Polynomium i uafhængige variable med kendte momenter
  m <- tryCatch(mp_of(e, vs), error = function(err) NULL)
  if (!is.null(m) && length(m) && mp_deg(m) > 1) {
    mom <- lapply(vs, function(v) { rv <- sc$rvs[[v]]; function(k) rv$mom(k) })
    if (length(unique(unname(sc$block_of[vs]))) == length(vs)) {
      r <- tryCatch(mp_expect(m, mom, vs)$value, error = function(err) NA)
      # Store led, der trækker hinanden ud (fx (X/σ)² med μ = 100, σ = 0.01), mister præcision.
      # Så springes kombinationen over (mc_numfail) i stedet for at give et falsk modeksempel
      scale <- tryCatch(sum(vapply(names(m), function(k) {
        p <- as.integer(strsplit(k, ",")[[1]])
        abs(m[[k]]) * prod(vapply(seq_along(p), function(i) if (p[i] == 0) 1 else abs(mom[[i]](p[i])), 0))
      }, 0)), error = function(err) NA)
      if (is.finite(r) && is.finite(scale) && scale * 1e-14 > 1e-10 * max(1, abs(r))) mc_numfail()
      if (is.finite(r)) return(Q(r, NULL, "exact: moments"))
    }
  }
  # Faktorisering over uafhængige grupper: E[f(X)g(Y)] = E[f(X)]E[g(Y)]
  fs <- mc_factors(e)
  if (length(fs) > 1) {
    gr <- mc_groups(fs, sc)
    if (length(gr) > 1) {
      parts <- lapply(gr, function(ix) mc_E_exact(mc_prod(fs[ix]), sc, depth + 1))
      if (any(vapply(parts, is.null, logical(1)))) return(NULL)
      return(Q(prod(vapply(parts, `[[`, 0, "v")), NULL,
               mc_basis_join(c("exact: independent factors", vapply(parts, `[[`, "", "basis")))))
    }
  }
  # Lineær i normalfordelte: E er lineær
  if (!is.null(m) && length(m) && mp_deg(m) <= 1) {
    lin <- mp_linear(m, length(vs))
    if (!is.null(lin)) {
      mus <- vapply(vs, function(v) sc$rvs[[v]]$mean, 0)
      if (all(is.finite(mus))) return(Q(lin[1] + sum(lin[-1] * mus), NULL, "exact: linearity"))
    }
  }
  # Én variabel: sum eller integral
  if (length(vs) == 1) {
    rv <- sc$rvs[[vs]]
    g <- function(x) mc_eval(e, setNames(list(x), vs))
    if (rv$disc) {
      if (length(rv$dropped)) { gd <- g(rv$dropped); if (any(!is.finite(gd) | abs(gd) > 1e200)) mc_numfail() }
      s <- sum(g(rv$vals) * rv$probs)
      if (!is.finite(s)) mc_numfail()
      return(Q(s, NULL, "exact: enumeration"))
    }
    v <- tryCatch(integ_or_inf(function(x) { r <- g(x) * rv$d(x); r[!is.finite(r) & rv$d(x) == 0] <- 0; r }, rv$lo, rv$hi), error = function(err) NA)
    if (is.finite(v)) return(Q(v, NULL, "exact (numerical integration)"))
    return(NULL)
  }
  # To kontinuerte uafhængige variable: dobbeltintegral
  if (length(vs) == 2 && !sc$rvs[[vs[1]]]$disc && !sc$rvs[[vs[2]]]$disc && length(unique(unname(sc$block_of[vs]))) == 2) {
    r1 <- sc$rvs[[vs[1]]]; r2 <- sc$rvs[[vs[2]]]
    inner <- function(y) vapply(y, function(t) integ_or_inf(function(x) { r <- mc_eval(e, setNames(list(x, rep(t, length(x))), vs)) * r1$d(x); r[r1$d(x) == 0] <- 0; r }, r1$lo, r1$hi), 0)
    v <- tryCatch(mc_integrate_split(function(y) inner(y) * r2$d(y), r2), error = function(err) NA)
    if (is.finite(v)) return(Q(v, NULL, "exact (numerical integration)"))
  }
  NULL
}

# Integral over en fordelings værdimængde, delt op i fraktiler (så spring i integranden fanges)
mc_integrate_split <- function(h, rv) {
  cuts <- unique(c(rv$lo, rv$q(c(1e-10, 0.001, 0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99, 0.999, 1 - 1e-10)), rv$hi))
  if (rv$lo < 0 && rv$hi > 0) cuts <- sort(unique(c(cuts, 0)))
  cuts <- sort(cuts[is.finite(cuts) | TRUE])
  s <- 0
  for (i in seq_len(length(cuts) - 1)) if (cuts[i + 1] > cuts[i]) s <- s + integrate(h, cuts[i], cuts[i + 1],
      rel.tol = 1e-10, subdivisions = 500L)$value
  s
}

# Er udtrykket lineært i uafhængige normalfordelte? Giver list(mu, s2) eller NULL
mc_normal_lin <- function(e, sc) {
  vs <- mc_vars(e, sc)
  if (!length(vs) || any(vapply(vs, function(v) !identical(sc$rvs[[v]]$family, "normal"), logical(1)))) return(NULL)
  if (length(unique(unname(sc$block_of[vs]))) != length(vs) || !mc_joint_ok(vs, sc)) return(NULL)
  m <- tryCatch(mp_of(e, vs), error = function(err) NULL)
  lin <- if (!is.null(m)) mp_linear(m, length(vs))
  if (is.null(lin)) return(NULL)
  mu <- lin[1] + sum(lin[-1] * vapply(vs, function(v) sc$rvs[[v]]$par$mu, 0))
  s2 <- sum(lin[-1]^2 * vapply(vs, function(v) sc$rvs[[v]]$par$s2, 0))
  list(mu = mu, s2 = s2)
}

# P(test(X)) for én kontinuert variabel: gitter i fraktilrummet (dækker også uendelig støtte),
# skift i hændelsen findes med bisektion, og sandsynligheden er summen af CDF-forskelle
mc_iv_prob <- function(rv, test, m = 2001) {
  u <- c(1e-13, seq(0, 1, length.out = m)[-c(1, m)], 1 - 1e-13)
  x <- unique(rv$q(u))
  if (is.finite(rv$lo)) x <- unique(c(rv$lo, x)); if (is.finite(rv$hi)) x <- unique(c(x, rv$hi))
  inside <- test(x); inside[is.na(inside)] <- FALSE
  mids <- (x[-1] + x[-length(x)]) / 2
  im <- test(mids); im[is.na(im)] <- FALSE
  # Skift mellem gitterpunkter: find grænsen præcist
  edge <- function(a, b, va) { for (k in 1:55) { mm <- (a + b) / 2; if (isTRUE(test(mm)) == va) a <- mm else b <- mm }; (a + b) / 2 }
  s <- 0
  cur_start <- if (is.finite(rv$lo)) rv$lo else -Inf
  cur <- im[1]
  for (i in seq_along(mids)) {
    if (im[i] != cur) {
      b <- edge(if (i > 1) mids[i - 1] else x[1], mids[i], cur)
      if (cur) s <- s + rv$p(b) - rv$p(cur_start)
      cur_start <- b; cur <- im[i]
    }
  }
  if (cur) s <- s + rv$p(if (is.finite(rv$hi)) rv$hi else Inf) - rv$p(cur_start)
  max(0, min(1, s))
}

# P(A) eksakt uden opremsning, ellers NULL
mc_P_exact <- function(A, sc) {
  A <- strip_paren(A)
  vs <- mc_vars(A, sc)
  if (!length(vs)) return(Q(as.numeric(isTRUE(eval(mc_vectorize(A), list2env(sc$pv, parent = baseenv()))))))
  # Og / eller over uafhængige grupper
  if ((is_fn(A, "&") || is_fn(A, "&&") || is_fn(A, "|") || is_fn(A, "||")) && length(A) == 3) {
    v1 <- mc_vars(A[[2]], sc); v2 <- mc_vars(A[[3]], sc)
    if (!length(intersect(unname(sc$block_of[v1]), unname(sc$block_of[v2])))) {
      a <- mc_P_exact(A[[2]], sc); b <- mc_P_exact(A[[3]], sc)
      if (!is.null(a) && !is.null(b)) {
        v <- if (is_fn(A, "&") || is_fn(A, "&&")) a$v * b$v else a$v + b$v - a$v * b$v
        return(Q(v, NULL, mc_basis_join(c("exact: independent events", a$basis, b$basis))))
      }
    }
  }
  # Lineært udtryk i normalfordelte sammenlignet med et tal
  if (as.character(A[[1]]) %in% c("<", "<=", ">", ">=")) {
    nl <- mc_normal_lin(call("-", A[[2]], A[[3]]), sc)
    if (!is.null(nl)) {
      pl <- pnorm(0, nl$mu, sqrt(nl$s2))
      return(Q(if (as.character(A[[1]]) %in% c("<", "<=")) pl else 1 - pl, NULL, "exact: normal"))
    }
  }
  # Én kontinuert variabel: intervaller
  if (length(vs) == 1 && !sc$rvs[[vs]]$disc) {
    rv <- sc$rvs[[vs]]
    if (!is.null(rv$simonly)) return(NULL)
    v <- tryCatch(mc_iv_prob(rv, function(x) as.logical(mc_eval(A, setNames(list(x), vs)))), error = function(err) NA)
    if (!is.finite(v)) return(NULL)
    return(Q(v, NULL, "exact: one variable"))
  }
  # To kontinuerte uafhængige variable
  if (length(vs) == 2 && all(vapply(vs, function(v) !sc$rvs[[v]]$disc, logical(1))) && length(unique(unname(sc$block_of[vs]))) == 2) {
    r1 <- sc$rvs[[vs[1]]]; r2 <- sc$rvs[[vs[2]]]
    if (!is.null(r1$simonly) || !is.null(r2$simonly)) return(NULL)
    inner <- function(y) vapply(y, function(t) mc_iv_prob(r1, function(x) as.logical(mc_eval(A, setNames(list(x, rep(t, length(x))), vs))), m = 401), 0)
    v <- tryCatch(mc_integrate_split(function(y) inner(y) * r2$d(y), r2), error = function(err) NA)
    if (is.finite(v)) return(Q(v, NULL, "exact (numerical integration)"))
  }
  NULL
}
