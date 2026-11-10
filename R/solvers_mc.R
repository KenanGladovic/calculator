# Multiple choice-tjek ---------------------------------------------------------------------------
#
# Se PLAN_multiple_choice.md. Kenan skriver et scenarie (variable, fordelinger, uafhængighed,
# afledte variable, parametre) og hvert udsagn som en kort påstand. Hver påstand får en dom på
# tre niveauer: "sand" (sikkert sand), "falsk" (sikkert falsk) eller "tvivl", plus "ikke"
# (kan ikke tjekkes, fx fordi den fælles fordeling mangler), "sand_alle" (sand for alle afprøvede
# parameterværdier, ikke et bevis) og "fejl" (udsagnet kan ikke læses).
#
# Motorer, i denne rækkefølge for hver størrelse (E, Var, P, …):
#   1. opremsning: alle variable diskrete (haler under 1e-30 skæres af), den simultane PMF opstilles
#   2. analytisk: linearitet, polynomier med kendte momenter, faktorisering over uafhængige grupper
#      (Ugeseddel 8, Uafhængighed generelt), normal-lineære kombinationer, én eller to kontinuerte
#      variable ved numerisk integration
#   3. simulering: N udfald med fast seed, usikkerhed med 100 batches
# Grundlaget står altid på resultatet. Alle funktioner har præfikset mc_.

MC_Z <- 4          # dommen bruger d ± 4·SE (10 udsagn pr. opgave)
MC_BATCH <- 100
MC_ENUM_MAX <- 2e6 # højst så mange celler i den simultane PMF ved opremsning
mc_fmtN <- function(n) format(n, big.mark = ".", decimal.mark = ",", scientific = FALSE)

mc_stop <- function(msg) stop(structure(class = c("mc_error", "error", "condition"), list(message = msg, call = NULL)))
mc_uncheck <- function(msg) stop(structure(class = c("mc_uncheckable", "error", "condition"), list(message = msg, call = NULL)))

# Dommen på tre niveauer ----------------------------------------------------------------------
# d = venstre − højre, se = usikkerheden på d (0 i de eksakte motorer), delta = tolerance
mc_verdict <- function(d, se, delta, op) {
  if (!is.finite(d)) return("tvivl")
  if (se == 0) {
    eq <- abs(d) <= delta
    ok <- switch(op, "==" = eq, "!=" = !eq, "<" = d < 0 && !eq, "<=" = d < 0 || eq, ">" = d > 0 && !eq, ">=" = d > 0 || eq)
    return(if (ok) "sand" else "falsk")
  }
  lo <- d - MC_Z * se; hi <- d + MC_Z * se
  inside <- lo >= -delta && hi <= delta
  outside <- hi < -delta || lo > delta
  switch(op,
    "==" = if (inside) "sand" else if (outside) "falsk" else "tvivl",
    "!=" = if (outside) "sand" else if (inside) "falsk" else "tvivl",
    "<" = , "<=" = if (hi < -delta) "sand" else if (lo > delta) "falsk" else "tvivl",
    ">" = , ">=" = if (lo > delta) "sand" else if (hi < -delta) "falsk" else "tvivl")
}

# Tolerancen ud fra hvordan påstanden er skrevet: et decimaltal med k decimaler er afrundet
mc_delta_txt <- function(txt) {
  m <- regmatches(txt, gregexpr("(?<![A-Za-z_])[0-9]+\\.([0-9]+)", txt, perl = TRUE))[[1]]
  if (!length(m)) return(NA_real_)
  k <- min(nchar(sub("^[0-9]+\\.", "", m)))
  0.5 * 10^-k
}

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
  list(message = "tallene er for store eller for små til at regne præcist med", call = NULL)))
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
  fl <- tryCatch(parse_safe(deparse1(expr), "x"), error = function(e) mc_stop(sprintf("Fordelingen: %s", conditionMessage(e))))
  ev <- function(x) { r <- eval(fl, list2env(list(x = x), parent = baseenv())); if (length(r) == 1) rep(r, length(x)) else r }
  g <- seq(a, b, length.out = 4001)
  if (is_cdf) {
    dfl <- tryCatch(D(fl, "x"), error = function(e) NULL)
    dens <- if (!is.null(dfl)) function(x) { r <- eval(dfl, list2env(list(x = x), parent = baseenv())); if (length(r) == 1) r <- rep(r, length(x)); ifelse(x >= a & x <= b, r, 0) }
            else function(x) { h <- 1e-6; ifelse(x >= a & x <= b, (ev(pmin(x + h, b)) - ev(pmax(x - h, a))) / (pmin(x + h, b) - pmax(x - h, a)), 0) }
    Fg <- ev(g)
    if (abs(Fg[1]) > 1e-6 || abs(Fg[length(Fg)] - 1) > 1e-6) mc_stop(sprintf("CDF'en skal være 0 i %s og 1 i %s.", fmt_txt(a), fmt_txt(b)))
  } else {
    dens <- function(x) ifelse(x >= a & x <= b, ev(x), 0)
    tot <- integrate(dens, a, b)$value
    if (abs(tot - 1) > 1e-6) mc_stop(sprintf("Tætheden integrerer til %s, ikke 1.", fmt_txt(tot)))
    Fg <- c(0, cumsum(vapply(2:length(g), function(i) integrate(dens, g[i - 1], g[i])$value, 0)))
  }
  Fg <- pmin(pmax(Fg, 0), 1)
  Fa <- approxfun(g, Fg, rule = 2)
  ok <- !duplicated(Fg)
  Qa <- approxfun(Fg[ok], g[ok], rule = 2, ties = mean)
  Fx <- if (is_cdf) function(x) ifelse(x < a, 0, ifelse(x > b, 1, ev(pmin(pmax(x, a), b)))) else Fa
  mc_cont_rv(sprintf("\\text{tæthed på } [%s, %s]", fmt(a), fmt(b)), dens, Fx, Qa, function(n) Qa(runif(n)), a, b)
}

# Fordeling ud fra et kald som N(2, 9), Poisson(lambda) eller pmf(c(...), c(...)). env: parametre
mc_build_rv <- function(call, env = list()) {
  if (!is.call(call)) mc_stop("En fordeling skrives som et navn med parametre, fx Poisson(2) eller N(0, 1).")
  nm <- tolower(as.character(call[[1]]))
  args <- as.list(call)[-1]
  num <- function(i, what) {
    if (length(args) < i) mc_stop(sprintf("%s mangler parameteren %s.", as.character(call[[1]]), what))
    v <- tryCatch(eval(args[[i]], list2env(env, parent = baseenv())), error = function(e) mc_stop(sprintf("Kan ikke læse parameteren %s i %s.", what, deparse1(call))))
    if (!is.numeric(v)) mc_stop(sprintf("Parameteren %s i %s skal være et tal.", what, deparse1(call)))
    v
  }
  nt <- function(t) dist_name_tex2(t)
  switch(nm,
    bernoulli = { p <- num(1, "p"); mc_disc_rv(sprintf("\\text{Bernoulli}(%s)", nt(p)), function(x) dbinom(x, 1, p), 0, 1) },
    binomial = { n <- num(1, "n"); p <- num(2, "p"); mc_disc_rv(sprintf("\\text{Binomial}(%s, %s)", nt(n), nt(p)), function(x) dbinom(x, n, p), 0, n) },
    geometric = { p <- num(1, "p"); mc_disc_rv(sprintf("\\text{Geometric}(%s)", nt(p)), function(x) dgeom(x - 1, p), 1) },
    pascal = { m <- num(1, "m"); p <- num(2, "p"); mc_disc_rv(sprintf("\\text{Pascal}(%s, %s)", nt(m), nt(p)), function(x) dnbinom(x - m, m, p), m) },
    hypergeometric = { b <- num(1, "b"); r <- num(2, "r"); k <- num(3, "k"); mc_disc_rv(sprintf("\\text{Hypergeometric}(%s, %s, %s)", b, r, k), function(x) dhyper(x, b, r, k), 0, k) },
    poisson = { l <- num(1, "λ"); mc_disc_rv(sprintf("\\text{Poisson}(%s)", nt(l)), function(x) dpois(x, l), 0, family = "poisson", par = list(lambda = l), center = l, spread = sqrt(l)) },
    uniform = { a <- num(1, "a"); b <- num(2, "b"); if (a >= b) mc_stop("Uniform(a, b) kræver a < b.")
      mc_cont_rv(sprintf("\\text{Uniform}(%s, %s)", nt(a), nt(b)), function(x) dunif(x, a, b), function(x) punif(x, a, b), function(u) qunif(u, a, b), function(n) runif(n, a, b), a, b,
                 exact_mom = function(k) if (k == -1) NA else (b^(k + 1) - a^(k + 1)) / ((k + 1) * (b - a))) },
    exponential = { l <- num(1, "λ")
      mc_cont_rv(sprintf("\\text{Exponential}(%s)", nt(l)), function(x) dexp(x, l), function(x) pexp(x, l), function(u) qexp(u, l), function(n) rexp(n, l), 0, Inf, "gamma", list(alpha = 1, lambda = l),
                 exact_mom = mc_gamma_mom(1, l)) },
    n = , normal = { m <- num(1, "μ"); s2 <- num(2, "σ²"); if (s2 <= 0) mc_stop("Variansen i N(μ, σ²) skal være positiv.")
      mc_cont_rv(sprintf("N(%s, %s)", nt(m), nt(s2)), function(x) dnorm(x, m, sqrt(s2)), function(x) pnorm(x, m, sqrt(s2)), function(u) qnorm(u, m, sqrt(s2)),
                 function(n) rnorm(n, m, sqrt(s2)), -Inf, Inf, "normal", list(mu = m, s2 = s2), exact_mom = mc_normal_mom(m, s2)) },
    gamma = { a <- num(1, "α"); l <- num(2, "λ")
      mc_cont_rv(sprintf("\\text{Gamma}(%s, %s)", nt(a), nt(l)), function(x) dgamma(x, a, l), function(x) pgamma(x, a, l), function(u) qgamma(u, a, l), function(n) rgamma(n, a, l), 0, Inf, "gamma", list(alpha = a, lambda = l),
                 exact_mom = mc_gamma_mom(a, l)) },
    chisq = { k <- num(1, "frihedsgrader")
      mc_cont_rv(sprintf("\\chi^2(%s)", nt(k)), function(x) dchisq(x, k), function(x) pchisq(x, k), function(u) qchisq(u, k), function(n) rchisq(n, k), 0, Inf, "chisq", list(k = k),
                 exact_mom = mc_gamma_mom(k / 2, 1 / 2)) },
    t = { k <- num(1, "frihedsgrader")
      mc_cont_rv(sprintf("t(%s)", nt(k)), function(x) stats::dt(x, k), function(x) stats::pt(x, k), function(u) stats::qt(u, k), function(n) stats::rt(n, k), -Inf, Inf, "t", list(k = k)) },
    pmf = { x <- num(1, "værdierne"); p <- num(2, "sandsynlighederne")
      if (length(x) != length(p) || any(p < 0) || abs(sum(p) - 1) > 1e-8) mc_stop("pmf(x, p): lige mange værdier og sandsynligheder, og de skal summere til 1.")
      mc_rv_from_pmf("\\text{egen PMF}", x, p) },
    pdf = , cdf = { if (length(args) != 3) mc_stop(sprintf("%s(udtryk i x, a, b), fx pdf(3*x^2, 0, 1).", nm))
      # Parametre (fx theta) sættes ind i tætheden, før den læses
      fx <- if (length(env)) do.call(substitute, list(args[[1]], env)) else args[[1]]
      mc_custom_cont(fx, num(2, "a"), num(3, "b"), nm == "cdf") },
    mc_stop(sprintf("Ukendt fordeling '%s'. Brug fx Bernoulli, Binomial, Geometric, Pascal, Hypergeometric, Poisson, Uniform, Exponential, N, Gamma, chisq, t, pmf, pdf eller cdf.", as.character(call[[1]]))))
}
dist_name_tex2 <- function(v) if (is.numeric(v) && length(v) == 1) val_tex(v) else paste(v, collapse = ", ")

# Gennemsnittet af n uafhængige kopier af X, når fordelingen kendes eksakt (ellers NULL)
mc_mean_rv <- function(rv, n) {
  f <- rv$family
  if (identical(f, "poisson")) { l <- n * rv$par$lambda; s <- mc_disc_rv("", function(x) dpois(x, l), 0, center = l, spread = sqrt(l)); return(mc_rv_from_pmf(sprintf("\\bar X_{%s}", n), s$vals / n, s$probs)) }
  if (identical(f, "normal")) { m <- rv$par$mu; s2 <- rv$par$s2 / n
    return(mc_cont_rv("", function(x) dnorm(x, m, sqrt(s2)), function(x) pnorm(x, m, sqrt(s2)), function(u) qnorm(u, m, sqrt(s2)), function(k) rnorm(k, m, sqrt(s2)), -Inf, Inf, "normal", list(mu = m, s2 = s2))) }
  if (identical(f, "gamma")) { a <- n * rv$par$alpha; l <- n * rv$par$lambda
    return(mc_cont_rv("", function(x) dgamma(x, a, l), function(x) pgamma(x, a, l), function(u) qgamma(u, a, l), function(k) rgamma(k, a, l), 0, Inf, "gamma", list(alpha = a, lambda = l))) }
  NULL
}

# Scenariet -------------------------------------------------------------------------------------
PARAM_VALUES <- list(pos = c(0.01, 0.1, 0.5, 1, 2, 5, 10, 100), unit = c(0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99),
                     int = c(1, 2, 5, 10, 100, 1000), big = c(10, 100, 1000, 10000))
PARAM_TEXT <- c(pos = "> 0", unit = "i (0, 1)", int = "heltal ≥ 1", big = "stor (n → ∞)")

mc_lines <- function(text) {
  L <- trimws(strsplit(gsub("\r", "", text %||% ""), "\n", fixed = TRUE)[[1]])
  L[nzchar(L) & !startsWith(L, "#")]
}

# Læser scenariet én gang (uden parameterværdier). Fordelingerne bygges med mc_build()
mc_parse_scenario <- function(text) {
  out <- list(dists = list(), tables = list(), derived = list(), indep = list(), params = list(), order = character())
  for (ln in mc_lines(text)) {
    if (grepl("^parameter\\s", ln)) {
      m <- regmatches(ln, regexec("^parameter\\s+([A-Za-z][A-Za-z0-9_]*)\\s*(.*)$", ln))[[1]]
      if (!length(m)) mc_stop(sprintf("Kan ikke læse '%s'. Skriv fx parameter s > 0.", ln))
      rest <- gsub("\\s+", " ", trimws(m[3]))
      kind <- if (grepl("^(>|>=|≥) ?0$", rest)) "pos" else if (grepl("^i \\(0, ?1\\)$", rest)) "unit"
              else if (grepl("^heltal ?(>=|≥) ?1$", rest)) "int" else if (grepl("^stor$", rest)) "big"
              else mc_stop(sprintf("Parameteren '%s': skriv '> 0', 'i (0, 1)', 'heltal >= 1' eller 'stor'.", m[2]))
      out$params[[m[2]]] <- kind
    } else if (grepl("^uafh(æ|ae)ngige\\s*:", ln)) {
      nms <- trimws(strsplit(sub("^[^:]*:", "", ln), ",", fixed = TRUE)[[1]])
      out$indep <- c(out$indep, list(nms[nzchar(nms)]))
    } else if (grepl("^\\(\\s*[A-Za-z]\\w*\\s*,\\s*[A-Za-z]\\w*\\s*\\)\\s*~", ln)) {
      m <- regmatches(ln, regexec("^\\(\\s*([A-Za-z]\\w*)\\s*,\\s*([A-Za-z]\\w*)\\s*\\)\\s*~\\s*tabel\\((.*)\\)\\s*$", ln))[[1]]
      if (!length(m)) mc_stop(sprintf("Kan ikke læse '%s'. Skriv (X, Y) ~ tabel(x = c(...), y = c(...), p = c(...)).", ln))
      a <- tryCatch(eval(str2lang(sprintf("list(%s)", m[4])), baseenv()), error = function(e) mc_stop(sprintf("Kan ikke læse tabellen i '%s'.", ln)))
      if (is.null(a$x) || is.null(a$y) || is.null(a$p) || length(a$p) != length(a$x) * length(a$y)) {
        mc_stop("tabel(x = …, y = …, p = …): p skal have én værdi for hver celle, rækkevis (længde x gange længde y).")
      }
      if (abs(sum(a$p) - 1) > 1e-8 || any(a$p < 0)) mc_stop("Sandsynlighederne i tabellen skal være ≥ 0 og summere til 1.")
      out$tables[[length(out$tables) + 1]] <- list(vars = c(m[2], m[3]), x = a$x, y = a$y, p = matrix(a$p, nrow = length(a$x), byrow = TRUE))
      out$order <- c(out$order, m[2], m[3])
    } else if (grepl("^[A-Za-z]\\w*\\s*~", ln)) {
      m <- regmatches(ln, regexec("^([A-Za-z]\\w*)\\s*~\\s*(.*)$", ln))[[1]]
      e <- tryCatch(str2lang(m[3]), error = function(err) mc_stop(sprintf("Kan ikke læse fordelingen i '%s'.", ln)))
      out$dists[[m[2]]] <- e
      out$order <- c(out$order, m[2])
    } else if (grepl("^[A-Za-z]\\w*\\s*=[^=]", ln)) {
      m <- regmatches(ln, regexec("^([A-Za-z]\\w*)\\s*=\\s*(.*)$", ln))[[1]]
      e <- tryCatch(str2lang(m[3]), error = function(err) mc_stop(sprintf("Kan ikke læse '%s'.", ln)))
      out$derived[[m[2]]] <- e
      out$order <- c(out$order, m[2])
    } else {
      mc_stop(sprintf("Kan ikke læse linjen '%s'. Se \"Sådan skrives scenariet\".", ln))
    }
  }
  if (anyDuplicated(out$order)) mc_stop(sprintf("Variablen %s er defineret to gange.", out$order[duplicated(out$order)][1]))
  for (g in out$indep) for (v in g) if (!v %in% c(names(out$dists), unlist(lapply(out$tables, `[[`, "vars")))) {
    mc_stop(sprintf("uafhængige: '%s' er ikke en variabel med en fordeling.", v))
  }
  out
}

# Fordelingerne for én tildeling af parametrene
mc_build <- function(sp, pv = list()) {
  rvs <- lapply(sp$dists, mc_build_rv, env = pv)
  blocks <- c(as.list(setNames(names(rvs), names(rvs))))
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
    if (i == 20) mc_stop("De afledte variable henviser til hinanden i ring.")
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
    mc_uncheck(sprintf("den fælles fordeling af %s er ikke givet. Skriv \"uafhængige: %s\", hvis de er uafhængige, eller regn i hånden (fx med Bayes).",
                       paste(vars, collapse = " og "), paste(vars, collapse = ", ")))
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
Q <- function(v, b = NULL, basis = "eksakt") list(v = v, b = b, basis = basis)
mc_q_combine <- function(f, qs) {
  v <- do.call(f, lapply(qs, `[[`, "v"))
  has_b <- vapply(qs, function(q) !is.null(q$b), logical(1))
  b <- if (any(has_b)) do.call(mapply, c(list(FUN = f), lapply(qs, function(q) if (is.null(q$b)) rep(q$v, MC_BATCH) else q$b))) else NULL
  bases <- unique(vapply(qs, `[[`, "", "basis"))
  Q(v, b, mc_basis_join(bases))
}
mc_basis_join <- function(bases) {
  bases <- bases[nzchar(bases)]
  sim <- grep("^simulering", bases, value = TRUE)
  if (length(sim)) return(sim[1])
  num <- grep("numerisk", bases, value = TRUE)
  if (length(num)) return(num[1])
  if (!length(bases)) "eksakt" else bases[1]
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
      if (is.finite(r)) return(Q(r, NULL, "eksakt: momenter"))
    }
  }
  # Faktorisering over uafhængige grupper: E[f(X)g(Y)] = E[f(X)]E[g(Y)]
  fs <- mc_factors(e)
  if (length(fs) > 1) {
    gr <- mc_groups(fs, sc)
    if (length(gr) > 1) {
      parts <- lapply(gr, function(ix) mc_E_exact(mc_prod(fs[ix]), sc, depth + 1))
      if (any(vapply(parts, is.null, logical(1)))) return(NULL)
      return(Q(prod(vapply(parts, `[[`, 0, "v")), NULL, mc_basis_join(c("eksakt: uafhængige faktorer", vapply(parts, `[[`, "", "basis")))))
    }
  }
  # Lineær i normalfordelte: E er lineær
  if (!is.null(m) && length(m) && mp_deg(m) <= 1) {
    lin <- mp_linear(m, length(vs))
    if (!is.null(lin)) {
      mus <- vapply(vs, function(v) sc$rvs[[v]]$mean, 0)
      if (all(is.finite(mus))) return(Q(lin[1] + sum(lin[-1] * mus), NULL, "eksakt: linearitet"))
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
      return(Q(s, NULL, "eksakt: opremsning"))
    }
    v <- tryCatch(integ_or_inf(function(x) { r <- g(x) * rv$d(x); r[!is.finite(r) & rv$d(x) == 0] <- 0; r }, rv$lo, rv$hi), error = function(err) NA)
    if (is.finite(v)) return(Q(v, NULL, "eksakt (numerisk integration)"))
    return(NULL)
  }
  # To kontinuerte uafhængige variable: dobbeltintegral
  if (length(vs) == 2 && !sc$rvs[[vs[1]]]$disc && !sc$rvs[[vs[2]]]$disc && length(unique(unname(sc$block_of[vs]))) == 2) {
    r1 <- sc$rvs[[vs[1]]]; r2 <- sc$rvs[[vs[2]]]
    inner <- function(y) vapply(y, function(t) integ_or_inf(function(x) { r <- mc_eval(e, setNames(list(x, rep(t, length(x))), vs)) * r1$d(x); r[r1$d(x) == 0] <- 0; r }, r1$lo, r1$hi), 0)
    v <- tryCatch(mc_integrate_split(function(y) inner(y) * r2$d(y), r2), error = function(err) NA)
    if (is.finite(v)) return(Q(v, NULL, "eksakt (numerisk integration)"))
  }
  NULL
}

# Integral over en fordelings værdimængde, delt op i fraktiler (så spring i integranden fanges)
mc_integrate_split <- function(h, rv) {
  cuts <- unique(c(rv$lo, rv$q(c(1e-10, 0.001, 0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99, 0.999, 1 - 1e-10)), rv$hi))
  if (rv$lo < 0 && rv$hi > 0) cuts <- sort(unique(c(cuts, 0)))
  cuts <- sort(cuts[is.finite(cuts) | TRUE])
  s <- 0
  for (i in seq_len(length(cuts) - 1)) if (cuts[i + 1] > cuts[i]) s <- s + integrate(h, cuts[i], cuts[i + 1], rel.tol = 1e-10, subdivisions = 500L)$value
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
  pts <- x; st <- im
  bounds <- c(); states <- c()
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
        return(Q(v, NULL, mc_basis_join(c("eksakt: uafhængige hændelser", a$basis, b$basis))))
      }
    }
  }
  # Lineært udtryk i normalfordelte sammenlignet med et tal
  if (as.character(A[[1]]) %in% c("<", "<=", ">", ">=") ) {
    nl <- mc_normal_lin(call("-", A[[2]], A[[3]]), sc)
    if (!is.null(nl)) {
      pl <- pnorm(0, nl$mu, sqrt(nl$s2))
      return(Q(if (as.character(A[[1]]) %in% c("<", "<=")) pl else 1 - pl, NULL, "eksakt: normalfordelt"))
    }
  }
  # Én kontinuert variabel: intervaller
  if (length(vs) == 1 && !sc$rvs[[vs]]$disc) {
    rv <- sc$rvs[[vs]]
    if (!is.null(rv$simonly)) return(NULL)
    v <- tryCatch(mc_iv_prob(rv, function(x) as.logical(mc_eval(A, setNames(list(x), vs)))), error = function(err) NA)
    if (!is.finite(v)) return(NULL)
    return(Q(v, NULL, "eksakt: én variabel"))
  }
  # To kontinuerte uafhængige variable
  if (length(vs) == 2 && all(vapply(vs, function(v) !sc$rvs[[v]]$disc, logical(1))) && length(unique(unname(sc$block_of[vs]))) == 2) {
    r1 <- sc$rvs[[vs[1]]]; r2 <- sc$rvs[[vs[2]]]
    if (!is.null(r1$simonly) || !is.null(r2$simonly)) return(NULL)
    inner <- function(y) vapply(y, function(t) mc_iv_prob(r1, function(x) as.logical(mc_eval(A, setNames(list(x, rep(t, length(x))), vs))), m = 401), 0)
    v <- tryCatch(mc_integrate_split(function(y) inner(y) * r2$d(y), r2), error = function(err) NA)
    if (is.finite(v)) return(Q(v, NULL, "eksakt (numerisk integration)"))
  }
  NULL
}

# Størrelser ------------------------------------------------------------------------------------
MC_QFUNS <- c("E", "Var", "sd", "Cov", "cor", "P", "fraktil", "median")

mc_ctx_world <- function(vars, ctx) {
  sc <- ctx$sc
  mc_need_joint(vars, sc)
  w <- mc_enum_world(vars, sc)
  if (!is.null(w)) return(c(w, list(kind = "enum")))
  c(mc_sim_world(vars, sc, ctx$N, ctx$seed), list(kind = "sim"))
}

# Middelværdi i en verden (vægtet eller simuleret med batches)
mc_wmean <- function(x, W) {
  if (W$kind == "enum") return(Q(sum(x * W$w), NULL, "eksakt: opremsning"))
  b <- vapply(split(x, W$batch), mean, 0)
  Q(mean(x), b, sprintf("simulering, N = %s", mc_fmtN(length(x))))
}

# Erstat mean_n(X, n) med en ny variabel med gennemsnittets fordeling
mc_sub_mean_n <- function(e, ctx) {
  if (!is.call(e)) return(e)
  if (is_fn(e, "mean_n")) {
    sc <- ctx$holder$sc
    v <- as.character(e[[2]]); n <- eval(e[[3]], list2env(sc$pv, parent = baseenv()))
    if (!v %in% names(sc$rvs)) mc_stop(sprintf("mean_n: '%s' skal være en variabel med en fordeling.", v))
    nm <- sprintf(".M_%s_%s", v, n)
    if (is.null(sc$rvs[[nm]])) {
      rv <- mc_mean_rv(sc$rvs[[v]], n)
      if (is.null(rv)) {
        # Ingen eksakt fordeling: simulér gennemsnit, højst ca. 1e7 træk i alt
        base <- sc$rvs[[v]]
        reps <- max(1000, min(1e5, floor(1e7 / n)))
        rv <- list(disc = FALSE, name = "", d = function(x) rep(NA_real_, length(x)), p = function(x) rep(NA_real_, length(x)),
                   q = function(u) rep(NA_real_, length(u)), lo = -Inf, hi = Inf, mean = NA, var = NA, mom = function(k) NA,
                   r = function(k) rowMeans(matrix(base$r(n * k), nrow = k)), simonly = reps)
      }
      sc$rvs[[nm]] <- rv; sc$block_of[[nm]] <- nm
      if (!length(sc$sp$indep)) sc$sp$indep <- list(character())
      for (k in seq_along(sc$sp$indep)) sc$sp$indep[[k]] <- c(sc$sp$indep[[k]], nm)
      ctx$holder$sc <- sc
    }
    return(as.symbol(nm))
  }
  for (i in seq_along(e)[-1]) e[[i]] <- mc_sub_mean_n(e[[i]], ctx)
  e
}

mc_quantity <- function(e, ctx) {
  sc <- ctx$holder$sc
  ctx$sc <- sc
  if (is.numeric(e)) return(Q(e))
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (nm %in% names(sc$pv)) return(Q(sc$pv[[nm]]))
    if (nm %in% c("pi", "Inf")) return(Q(eval(e)))
    if (nm %in% names(sc$rvs) || nm %in% names(sc$sp$derived)) mc_stop(sprintf("'%s' er en stokastisk variabel. Skriv fx E(%s) eller P(%s > 0).", nm, nm, nm))
    mc_stop(sprintf("ukendt navn '%s'.", nm))
  }
  f <- as.character(e[[1]])
  args <- as.list(e)[-1]
  if (f == "(") return(mc_quantity(args[[1]], ctx))
  if (!f %in% MC_QFUNS) {
    if (!f %in% SAFE_FUNS) mc_stop(sprintf("funktionen '%s' er ikke tilladt her.", f))
    qs <- lapply(args, mc_quantity, ctx = ctx)
    return(mc_q_combine(function(...) do.call(f, list(...)), qs))
  }
  prep <- function(g) mc_sub_mean_n(mc_expand(g, sc), ctx)
  sc2 <- function() ctx$holder$sc
  if (f == "E") {
    g <- prep(args[[1]]); s <- sc2()
    vs <- mc_vars(g, s); mc_need_joint(vs, s)
    W <- mc_enum_world(vs, s)
    if (!is.null(W)) {
      mc_check_dropped(g, vs, s)
      x <- mc_eval(g, W$env)
      if (!all(is.finite(x[W$w > 0]))) mc_numfail()
      return(mc_wmean(x, c(W, list(kind = "enum"))))
    }
    ex <- mc_E_exact(g, s); if (!is.null(ex)) return(ex)
    W <- c(mc_sim_world(vs, s, ctx$N, ctx$seed), list(kind = "sim"))
    return(mc_wmean(mc_eval(g, W$env), W))
  }
  if (f %in% c("Var", "sd")) {
    g <- args[[1]]
    q2 <- mc_quantity(call("E", call("^", call("(", g), 2)), ctx); q1 <- mc_quantity(call("E", g), ctx)
    r <- mc_q_combine(function(a, b) a - b^2, list(q2, q1))
    return(if (f == "sd") mc_q_combine(sqrt, list(r)) else r)
  }
  if (f %in% c("Cov", "cor")) {
    g <- args[[1]]; h <- args[[2]]
    if (!length(mc_vars(mc_expand(g, sc), sc)) || !length(mc_vars(mc_expand(h, sc), sc))) return(Q(0, NULL, "eksakt: konstant"))
    qgh <- mc_quantity(call("E", call("*", call("(", g), call("(", h))), ctx)
    cv <- mc_q_combine(function(a, b, c) a - b * c, list(qgh, mc_quantity(call("E", g), ctx), mc_quantity(call("E", h), ctx)))
    if (f == "Cov") return(cv)
    return(mc_q_combine(function(c, a, b) c / sqrt(a * b), list(cv, mc_quantity(call("Var", g), ctx), mc_quantity(call("Var", h), ctx))))
  }
  if (f == "P") {
    A <- strip_paren(args[[1]])
    if (is_fn(A, "|") && length(A) == 3) {
      AB <- call("&", call("(", A[[2]]), call("(", A[[3]]))
      num <- mc_quantity(call("P", AB), ctx); den <- mc_quantity(call("P", A[[3]]), ctx)
      if (den$v <= 0) mc_uncheck("betingelsen har sandsynlighed 0.")
      if (!is.null(den$b) && any(den$b * ctx$N / MC_BATCH < 30)) mc_uncheck("betingelsen er for sjælden i simuleringen. Regn den i hånden, eller øg N.")
      return(mc_q_combine(function(a, b) a / b, list(num, den)))
    }
    g <- prep(A); s <- sc2()
    vs <- mc_vars(g, s); mc_need_joint(vs, s)
    W <- mc_enum_world(vs, s)
    if (!is.null(W)) return(mc_wmean(as.numeric(mc_eval(g, W$env)), c(W, list(kind = "enum"))))
    ex <- mc_P_exact(g, s); if (!is.null(ex)) return(ex)
    W <- c(mc_sim_world(vs, s, ctx$N, ctx$seed), list(kind = "sim"))
    return(mc_wmean(as.numeric(mc_eval(g, W$env)), W))
  }
  if (f %in% c("fraktil", "median")) {
    g <- prep(args[[1]]); s <- sc2()
    q <- if (f == "median") 0.5 else as.numeric(mc_quantity(args[[2]], ctx)$v)
    vs <- mc_vars(g, s); mc_need_joint(vs, s)
    if (length(vs) == 1 && identical(strip_paren(g), as.symbol(vs))) return(Q(s$rvs[[vs]]$q(q), NULL, "eksakt: fraktil"))
    nl <- mc_normal_lin(g, s)
    if (!is.null(nl)) return(Q(qnorm(q, nl$mu, sqrt(nl$s2)), NULL, "eksakt: normalfordelt"))
    W <- mc_enum_world(vs, s)
    if (!is.null(W)) {
      x <- mc_eval(g, W$env); o <- order(x); cp <- cumsum(W$w[o])
      return(Q(x[o][which(cp >= q - 1e-12)[1]], NULL, "eksakt: opremsning"))
    }
    W <- mc_sim_world(vs, s, ctx$N, ctx$seed)
    x <- mc_eval(g, W$env)
    return(Q(quantile(x, q, names = FALSE), vapply(split(x, W$batch), quantile, 0, probs = q, names = FALSE), sprintf("simulering, N = %s", ctx$N)))
  }
}

# Fordelingen af et udtryk: eksakt PMF (diskret), normalfordelt, χ², eller NULL
mc_lhs_pmf <- function(g, ctx) {
  s <- ctx$holder$sc
  vs <- mc_vars(g, s); mc_need_joint(vs, s)
  W <- mc_enum_world(vs, s)
  if (is.null(W)) return(NULL)
  x <- round(mc_eval(g, W$env), 10)
  pm <- tapply(W$w, x, sum)
  list(x = as.numeric(names(pm)), p = as.numeric(pm))
}
mc_chisq_k <- function(g, s) {
  terms <- list(); stack <- list(strip_paren(g))
  while (length(stack)) {
    t <- strip_paren(stack[[1]]); stack <- stack[-1]
    if (is_fn(t, "+") && length(t) == 3) { stack <- c(stack, list(t[[2]], t[[3]])); next }
    terms <- c(terms, list(t))
  }
  used <- character()
  for (t in terms) {
    if (!is_fn(t, "^") || !isTRUE(all.equal(as_num(t[[3]]), 2))) return(NULL)
    nl <- mc_normal_lin(t[[2]], s)
    v <- mc_vars(t[[2]], s)
    if (is.null(nl) || length(v) != 1 || v %in% used || abs(nl$mu) > 1e-12 || abs(nl$s2 - 1) > 1e-12) return(NULL)
    used <- c(used, v)
  }
  if (!mc_joint_ok(used, s)) return(NULL)
  length(terms)
}

mc_dist_claim <- function(lhs, rhs, ctx) {
  s <- ctx$holder$sc
  g <- mc_sub_mean_n(mc_expand(lhs, s), ctx); s <- ctx$holder$sc
  C <- mc_build_rv(rhs, s$pv)
  vs <- mc_vars(g, s); mc_need_joint(vs, s)
  out <- function(verdict, basis, why, dist = NA) list(verdict = verdict, basis = basis, why = why, dist = dist)
  # 1. Opremsning
  pm <- mc_lhs_pmf(g, ctx)
  if (!is.null(pm)) {
    if (!C$disc) return(out("falsk", "eksakt: opremsning", "venstre side er diskret, men den påståede fordeling er kontinuert", 1))
    bad <- pm$x[pm$p > 1e-15 & C$d(pm$x) == 0]
    if (length(bad)) return(out("falsk", "eksakt: opremsning", sprintf("venstre side kan være %s, som ikke er i den påståede fordelings værdimængde", fmt_txt(bad[1])), max(pm$p[pm$x %in% bad])))
    xs <- sort(unique(c(pm$x, C$vals)))
    dd <- max(abs(vapply(xs, function(t) sum(pm$p[abs(pm$x - t) < 1e-9]), 0) - C$d(xs)))
    k <- which.max(abs(vapply(xs, function(t) sum(pm$p[abs(pm$x - t) < 1e-9]), 0) - C$d(xs)))
    return(out(if (dd < 1e-9) "sand" else "falsk", "eksakt: opremsning",
               if (dd < 1e-9) "PMF'erne er ens i alle punkter" else sprintf("PMF'erne er forskellige, fx i %s: %s mod %s", fmt_txt(xs[k]),
                                                                            fmt_txt(sum(pm$p[abs(pm$x - xs[k]) < 1e-9])), fmt_txt(C$d(xs[k]))), dd))
  }
  # 2. Normalfordelt
  nl <- mc_normal_lin(g, s)
  if (!is.null(nl)) {
    ok <- identical(C$family, "normal") && abs(C$par$mu - nl$mu) < 1e-9 && abs(C$par$s2 - nl$s2) < 1e-9
    return(out(if (ok) "sand" else "falsk", "eksakt: lineær kombination af uafhængige normalfordelte",
               sprintf("venstre side er \\(N(%s, %s)\\)", val_tex(nl$mu), val_tex(nl$s2)), if (ok) 0 else 1))
  }
  # 3. χ²: sum af k kvadrerede uafhængige standardnormale
  k <- mc_chisq_k(g, s)
  if (!is.null(k)) {
    ok <- identical(C$family, "chisq") && abs(C$par$k - k) < 1e-9
    return(out(if (ok) "sand" else "falsk", "eksakt: sum af kvadrerede uafhængige N(0, 1)", sprintf("venstre side er \\(\\chi^2(%d)\\)", k), if (ok) 0 else 1))
  }
  # 4. Momenter: forkert middelværdi eller varians betyder falsk
  E1 <- tryCatch(mc_E_exact(g, s), error = function(e) NULL); E2 <- tryCatch(mc_E_exact(call("^", call("(", g), 2), s), error = function(e) NULL)
  if (!is.null(E1) && is.finite(E1$v) && is.finite(C$mean) && abs(E1$v - C$mean) > 1e-7 * max(1, abs(C$mean))) {
    return(out("falsk", E1$basis, sprintf("\\(E = %s\\), men den påståede fordeling har \\(E = %s\\)", fmt(E1$v), fmt(C$mean)), abs(E1$v - C$mean)))
  }
  if (!is.null(E1) && !is.null(E2) && is.finite(E1$v) && is.finite(E2$v) && is.finite(C$var)) {
    V <- E2$v - E1$v^2
    if (abs(V - C$var) > 1e-7 * max(1, abs(C$var))) return(out("falsk", E2$basis, sprintf("\\(\\operatorname{Var} = %s\\), men den påståede fordeling har \\(\\operatorname{Var} = %s\\)", fmt(V), fmt(C$var)), abs(V - C$var)))
  }
  # 5. Én kontinuert variabel: CDF eller PMF i punkter
  if (length(vs) == 1 && !s$rvs[[vs]]$disc && is.null(s$rvs[[vs]]$simonly)) {
    if (C$disc) {
      pts <- C$vals[seq_len(min(60, length(C$vals)))]
      ph <- vapply(pts, function(t) { q <- mc_P_exact(call("==", g, t), s); if (is.null(q)) NA else q$v }, 0)
      if (all(is.finite(ph))) {
        dd <- max(abs(ph - C$d(pts)), 1 - sum(ph) - (1 - sum(C$d(pts))))
        return(out(if (dd < 1e-7) "sand" else "falsk", "eksakt: én variabel",
                   if (dd < 1e-7) "sandsynlighederne passer i alle punkter" else sprintf("fx \\(P(= %s) = %s\\) mod %s", fmt(pts[which.max(abs(ph - C$d(pts)))]), fmt(ph[which.max(abs(ph - C$d(pts)))]), fmt(C$d(pts)[which.max(abs(ph - C$d(pts)))])), dd))
      }
    } else {
      pts <- C$q(c(0.05, 0.15, 0.3, 0.45, 0.5, 0.6, 0.75, 0.9, 0.97))
      Fh <- vapply(pts, function(t) { q <- mc_P_exact(call("<=", g, t), s); if (is.null(q)) NA else q$v }, 0)
      if (all(is.finite(Fh))) {
        dd <- max(abs(Fh - C$p(pts)))
        return(out(if (dd < 1e-6) "sand" else "falsk", "eksakt: CDF i 9 punkter (én variabel)",
                   if (dd < 1e-6) "CDF'erne er ens i alle punkter, der er tjekket" else sprintf("CDF'erne er forskellige, fx \\(F(%s) = %s\\) mod %s", fmt(pts[which.max(abs(Fh - C$p(pts)))]), fmt(Fh[which.max(abs(Fh - C$p(pts)))]), fmt(C$p(pts)[which.max(abs(Fh - C$p(pts)))])), dd))
      }
    }
  }
  # 6. Simulering
  N <- if (length(vs) == 1 && !is.null(s$rvs[[vs]]$simonly)) s$rvs[[vs]]$simonly else ctx$N
  W <- mc_sim_world(vs, s, N, ctx$seed)
  x <- mc_eval(g, W$env)
  tol <- 0.005 + 2 / sqrt(N)
  sim_txt <- sprintf("simulering, N = %s", mc_fmtN(N))
  cmp <- sprintf("simuleret \\(E = %s,\\ \\operatorname{Var} = %s\\), påstået \\(E = %s,\\ \\operatorname{Var} = %s\\)", fmt(mean(x)), fmt(var(x)), fmt(C$mean), fmt(C$var))
  if (C$disc) {
    tb <- table(round(x, 10)) / N; xv <- as.numeric(names(tb))
    if (any(C$d(xv) == 0 & tb > 2 / sqrt(N))) return(out("falsk", sim_txt, paste("venstre side tager værdier uden for den påståede værdimængde.", cmp), 1))
    D <- max(abs(as.numeric(tb) - C$d(xv)))
  } else {
    xs <- sort(x)
    D <- max(abs(seq_len(N) / N - C$p(xs)), abs((seq_len(N) - 1) / N - C$p(xs)))
  }
  v <- if (D > tol) "falsk" else if (D + 2 / sqrt(N) <= 0.005) "sand" else "tvivl"
  out(v, sim_txt, sprintf("største afvigelse mellem fordelingerne \\(D = %s\\) (grænse %s). %s", fmt(round(D, 5)), fmt(round(tol, 4)), cmp), D)
}

# Prædikater: uafh, samme, kontinuert, diskret, og R(g) == ...
mc_predicate <- function(e, ctx, op = NULL, rhs = NULL) {
  s <- ctx$holder$sc
  f <- as.character(e[[1]])
  out <- function(verdict, basis, why) list(verdict = verdict, basis = basis, why = why)
  if (f == "uafh") {
    g <- mc_expand(e[[2]], s); h <- mc_expand(e[[3]], s)
    v1 <- mc_vars(g, s); v2 <- mc_vars(h, s)
    b1 <- unique(unname(s$block_of[v1])); b2 <- unique(unname(s$block_of[v2]))
    if (!length(intersect(b1, b2)) && mc_joint_ok(c(v1, v2), s)) return(out("sand", "Ugeseddel 9, Sætning A′", "funktioner af forskellige uafhængige variable er uafhængige"))
    vs <- unique(c(v1, v2)); mc_need_joint(vs, s)
    W <- mc_enum_world(vs, s)
    if (is.null(W)) return(out("tvivl", "", "kan kun afgøres i hånden for kontinuerte variable, der deler variable"))
    a <- round(mc_eval(g, W$env), 10); b <- round(mc_eval(h, W$env), 10)
    pa <- tapply(W$w, a, sum); pb <- tapply(W$w, b, sum)
    for (x in names(pa)) for (y in names(pb)) {
      pj <- sum(W$w[a == as.numeric(x) & b == as.numeric(y)])
      if (abs(pj - pa[[x]] * pb[[y]]) > 1e-10) return(out("falsk", "eksakt: opremsning", sprintf("fx \\(P(%s, %s) = %s \\ne %s \\cdot %s\\)", x, y, fmt(pj), fmt(pa[[x]]), fmt(pb[[y]]))))
    }
    return(out("sand", "eksakt: opremsning", "den simultane PMF er produktet af marginalerne i alle celler"))
  }
  if (f == "samme") {
    a <- e[[2]]; b <- e[[3]]
    pa <- mc_lhs_pmf(mc_sub_mean_n(mc_expand(a, s), ctx), ctx); pb <- mc_lhs_pmf(mc_sub_mean_n(mc_expand(b, s), ctx), ctx)
    if (!is.null(pa) && !is.null(pb)) {
      xs <- sort(unique(c(pa$x, pb$x)))
      fa <- vapply(xs, function(t) sum(pa$p[abs(pa$x - t) < 1e-9]), 0); fb <- vapply(xs, function(t) sum(pb$p[abs(pb$x - t) < 1e-9]), 0)
      d <- max(abs(fa - fb))
      return(out(if (d < 1e-9) "sand" else "falsk", "eksakt: opremsning", if (d < 1e-9) "PMF'erne er ens" else sprintf("PMF'erne er forskellige, fx i %s: %s mod %s", fmt_txt(xs[which.max(abs(fa - fb))]), fmt_txt(fa[which.max(abs(fa - fb))]), fmt_txt(fb[which.max(abs(fa - fb))]))))
    }
    na <- mc_normal_lin(mc_expand(a, s), s); nb <- mc_normal_lin(mc_expand(b, s), s)
    if (!is.null(na) && !is.null(nb)) {
      ok <- abs(na$mu - nb$mu) < 1e-9 && abs(na$s2 - nb$s2) < 1e-9
      return(out(if (ok) "sand" else "falsk", "eksakt: normalfordelt", sprintf("\\(N(%s, %s)\\) og \\(N(%s, %s)\\)", fmt(na$mu), fmt(na$s2), fmt(nb$mu), fmt(nb$s2))))
    }
    ma <- mc_quantity(call("E", a), ctx); mb <- mc_quantity(call("E", b), ctx)
    va <- mc_quantity(call("Var", a), ctx); vb <- mc_quantity(call("Var", b), ctx)
    if (is.null(ma$b) && is.null(mb$b) && abs(ma$v - mb$v) > 1e-7) return(out("falsk", ma$basis, sprintf("middelværdierne er forskellige: %s mod %s", fmt(ma$v), fmt(mb$v))))
    if (is.null(va$b) && is.null(vb$b) && abs(va$v - vb$v) > 1e-7) return(out("falsk", va$basis, sprintf("varianserne er forskellige: %s mod %s", fmt(va$v), fmt(vb$v))))
    return(out("tvivl", "", "samme middelværdi og varians, men fordelingerne kan stadig være forskellige. Tjek i hånden"))
  }
  if (f %in% c("kontinuert", "diskret")) {
    g <- mc_sub_mean_n(mc_expand(e[[2]], s), ctx); s <- ctx$holder$sc
    vs <- mc_vars(g, s)
    if (all(vapply(vs, function(v) s$rvs[[v]]$disc, logical(1)))) {
      return(out(if (f == "diskret") "sand" else "falsk", "eksakt", "alle variable i udtrykket er diskrete, så udtrykket er diskret"))
    }
    mc_need_joint(vs, s)
    if (length(vs) == 1 && identical(strip_paren(g), as.symbol(vs))) {
      return(out(if (f == "kontinuert") "sand" else "falsk", "eksakt", sprintf("%s har en tæthed", vs)))
    }
    W <- mc_sim_world(vs, s, min(ctx$N, 1e5), ctx$seed)
    x <- mc_eval(g, W$env); nu <- length(unique(round(x, 12)))
    if (nu >= 0.99 * length(x)) return(out(if (f == "kontinuert") "sand" else "falsk", "simulering, 100.000 udfald", "ingen gentagne værdier, så der er ingen punkter med positiv sandsynlighed"))
    if (nu <= 0.01 * length(x)) return(out(if (f == "diskret") "sand" else "falsk", "simulering, 100.000 udfald", sprintf("kun %d forskellige værdier", nu)))
    return(out("tvivl", "simulering", "både gentagne og forskellige værdier. Tjek i hånden, om der er punkter med positiv sandsynlighed"))
  }
  if (f == "R") {
    g <- mc_sub_mean_n(mc_expand(e[[2]], s), ctx); s <- ctx$holder$sc
    vs <- mc_vars(g, s); mc_need_joint(vs, s)
    if (is_fn(rhs, "set")) {
      want <- sort(as.numeric(eval(as.call(c(as.symbol("c"), as.list(rhs)[-1])), baseenv())))
      pm <- mc_lhs_pmf(g, ctx)
      if (is.null(pm)) return(out("falsk", "", "udtrykket er ikke diskret med endelig værdimængde"))
      got <- sort(pm$x[pm$p > 1e-15])
      ok <- length(got) == length(want) && all(abs(got - want) < 1e-9)
      return(out(if ((op == "==") == ok) "sand" else "falsk", "eksakt: opremsning", sprintf("\\(R = \\{%s\\}\\)", paste(fmt(got), collapse = ", "))))
    }
    if (is_fn(rhs, "interval")) {
      a <- eval(rhs[[2]], baseenv()); b <- eval(rhs[[3]], baseenv())
      if (length(vs) == 1 && !s$rvs[[vs]]$disc) {
        rv <- s$rvs[[vs]]
        lo <- if (is.finite(rv$lo)) rv$lo else rv$q(1e-12); hi <- if (is.finite(rv$hi)) rv$hi else rv$q(1 - 1e-12)
        xs <- seq(lo, hi, length.out = 20001); y <- mc_eval(g, setNames(list(xs), vs))
        glo <- min(y); ghi <- max(y)
        if (!is.finite(rv$lo) && identical(strip_paren(g), as.symbol(vs))) glo <- -Inf
        if (!is.finite(rv$hi) && identical(strip_paren(g), as.symbol(vs))) ghi <- Inf
        same <- function(u, v) (is.infinite(u) && is.infinite(v) && sign(u) == sign(v)) || (is.finite(u) && is.finite(v) && abs(u - v) < 1e-6 * max(1, abs(v)))
        ok <- same(glo, a) && same(ghi, b)
        return(out(if ((op == "==") == ok) "sand" else "falsk", "eksakt: én variabel", sprintf("værdimængden er fra %s til %s", fmt(glo), fmt(ghi))))
      }
      return(out("tvivl", "", "værdimængden kan kun findes for én kontinuert variabel"))
    }
    mc_stop("R(…) sammenlignes med {a, b, …} eller (a, b).")
  }
  mc_stop(sprintf("ukendt prædikat '%s'.", f))
}

# Én påstand ------------------------------------------------------------------------------------
mc_preprocess <- function(txt) {
  t <- trimws(txt)
  t <- gsub("≤", "<=", t, fixed = TRUE); t <- gsub("≥", ">=", t, fixed = TRUE); t <- gsub("≠", "!=", t, fixed = TRUE)
  t <- gsub("\\beller\\b", "||", t, perl = TRUE)
  t <- gsub("\\bog\\b", "&&", t, perl = TRUE)
  t <- gsub("\\{([^}]*)\\}", "set(\\1)", t, perl = TRUE)
  t <- sub("(R\\([^)]*\\)\\s*(==|!=)\\s*)\\(([^(),]+),([^()]+)\\)\\s*$", "\\1interval(\\3,\\4)", t, perl = TRUE)
  t
}

mc_eval_claim <- function(txt, sc_list, ctx0) {
  e <- tryCatch(str2lang(mc_preprocess(txt)), error = function(err) mc_stop("kan ikke læse påstanden. Tjek parenteser og tegn som == og <=."))
  f <- if (is.call(e)) as.character(e[[1]]) else ""
  eval_one <- function(sc) {
    ctx <- ctx0; ctx$holder <- new.env(); ctx$holder$sc <- sc
    if (f == "~") return(c(mc_dist_claim(e[[2]], e[[3]], ctx), list(lhs = NA, rhs = NA, se = 0)))
    if (f %in% c("uafh", "samme", "kontinuert", "diskret")) return(c(mc_predicate(e, ctx), list(lhs = NA, rhs = NA, se = 0, dist = NA)))
    if (f %in% c("==", "!=", "<", "<=", ">", ">=")) {
      if (is_fn(e[[2]], "R")) return(c(mc_predicate(e[[2]], ctx, f, e[[3]]), list(lhs = NA, rhs = NA, se = 0, dist = NA)))
      L <- mc_quantity(e[[2]], ctx); R <- mc_quantity(e[[3]], ctx)
      d <- mc_q_combine(function(a, b) a - b, list(L, R))
      if (!is.finite(d$v)) mc_numfail()
      se <-if (is.null(d$b)) 0 else sd(d$b) / sqrt(MC_BATCH)
      # Tolerancen kommer kun fra en side, der er et rent decimaltal (fx 0.57 eller 0.9)
      num_side <- Filter(function(z) is.numeric(z) || (is_fn(z, "-") && length(z) == 2 && is.numeric(z[[2]])), list(e[[2]], e[[3]]))
      dl <- if (length(num_side)) mc_delta_txt(deparse1(num_side[[1]])) else NA
      sim <- !is.null(d$b)
      num <- grepl("numerisk", d$basis)
      delta <- if (!is.na(dl)) dl else if (sim) 0.001 * max(1, abs(R$v)) else if (num) 1e-7 * max(1, abs(R$v)) else 1e-9 * max(1, abs(R$v))
      v <- mc_verdict(d$v, se, delta, f)
      return(list(verdict = v, basis = d$basis, why = "", lhs = L$v, rhs = R$v, se = se, dist = abs(d$v)))
    }
    mc_stop("en påstand skal være en sammenligning (==, <, …), en fordelingspåstand (~) eller et prædikat (uafh, samme, kontinuert, diskret).")
  }
  # Parametre: afprøv faste værdier
  numfail_one <- function(err) list(verdict = "tvivl", basis = "", why = sprintf("%s, så værdien kan ikke afgøres", conditionMessage(err)), lhs = NA, rhs = NA, se = 0, dist = NA)
  if (length(sc_list) == 1) return(c(tryCatch(eval_one(sc_list[[1]]$sc), mc_numfail = numfail_one), list(param = NULL)))
  res <- lapply(sc_list, function(x) tryCatch(c(eval_one(x$sc), list(pv = x$label)),
    mc_uncheckable = function(err) list(verdict = "ikke", why = conditionMessage(err), pv = x$label, basis = ""),
    mc_numfail = function(err) list(verdict = "numfail", why = conditionMessage(err), pv = x$label, basis = "", lhs = NA, rhs = NA)))
  vs <- vapply(res, `[[`, "", "verdict")
  # Kombinationer, hvor tallene er for store eller små til R, tæller hverken for eller imod
  nf <- vs == "numfail"
  nf_txt <- if (any(nf)) sprintf(". %d af %d kombinationer kunne ikke regnes præcist (tallene er for store eller for små til R) og er sprunget over", sum(nf), length(vs)) else ""
  if (any(nf) && !all(nf)) { res <- res[!nf]; vs <- vs[!nf] }
  big <- isTRUE(attr(sc_list, "big"))
  rows <- data.frame(check.names = FALSE, "Værdi" = vapply(res, `[[`, "", "pv"), "Dom" = MC_VERDICT_TXT[vs],
                     "Venstre" = vapply(res, function(r) if (is.numeric(r$lhs) && is.finite(r$lhs)) fmt_txt(r$lhs) else "", ""),
                     "Højre" = vapply(res, function(r) if (is.numeric(r$rhs) && is.finite(r$rhs)) fmt_txt(r$rhs) else "", ""))
  first <- res[[1]]
  if (big && f == "~") {
    dd <- vapply(res, function(r) as.numeric(r$dist %||% NA), 0)
    rows[["Afstand"]] <- fmt_txt(dd)
    trend <- all(is.finite(dd)) && all(diff(dd) <= 1e-12) && dd[length(dd)] < 1e-2
    return(list(verdict = if (trend) "sand_alle" else "falsk", basis = first$basis, lhs = NA, rhs = NA, se = 0,
                why = if (trend) "afstanden mellem fordelingerne falder mod 0, når n vokser (ikke et bevis)" else "afstanden går ikke mod 0, når n vokser", param = rows))
  }
  if (any(vs == "falsk")) {
    k <- which(vs == "falsk")[1]
    return(list(verdict = "falsk", basis = res[[k]]$basis, lhs = res[[k]]$lhs, rhs = res[[k]]$rhs, se = res[[k]]$se %||% 0,
                why = sprintf("modeksempel: falsk for %s", res[[k]]$pv), param = rows))
  }
  if (all(vs == "sand")) {
    pvs <- vapply(res, `[[`, "", "pv")
    shown <- if (length(pvs) > 8) sprintf("%s, … i alt %d kombinationer", paste(pvs[1:6], collapse = "; "), length(pvs)) else paste(pvs, collapse = "; ")
    return(list(verdict = "sand_alle", basis = first$basis, lhs = NA, rhs = NA, se = 0,
                why = sprintf("sand for alle afprøvede værdier (%s). Det er ikke et bevis%s", shown, nf_txt), param = rows))
  }
  list(verdict = "tvivl", basis = first$basis, lhs = NA, rhs = NA, se = 0, why = "ikke sand for alle afprøvede værdier, se tabellen", param = rows)
}

MC_VERDICT_TXT <- c(sand = "sikkert sand", falsk = "sikkert falsk", tvivl = "i tvivl", ikke = "kan ikke tjekkes",
                    sand_alle = "sand for alle afprøvede værdier", fejl = "kan ikke læses", numfail = "kan ikke regnes præcist")

# Påstandene skrevet én pr. linje, evt. med nummer: "3: fraktil(Z, 0.5) == 0"
mc_parse_claims <- function(text) {
  L <- mc_lines(text)
  lapply(seq_along(L), function(i) {
    # Nummeret må være et tal eller et bogstav (opgave a, b, c …), fx "3:", "(3)", "a:" eller "b)"
    m <- regmatches(L[i], regexec("^\\(?([0-9]+|[a-zæøå])\\)?\\s*[:.)]\\s*(.*)$", L[i]))[[1]]
    if (length(m)) list(nr = m[2], txt = m[3]) else list(nr = as.character(i), txt = L[i])
  })
}

# Påstanden som TeX: E[g], Var(g), P(A | B), "eller" og "og", ~
mc_tex <- function(e) {
  if (!is.call(e)) return(to_tex(e))
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  up <- function(t) t
  bin <- c("==" = "=", "!=" = "\\ne", "<" = "<", "<=" = "\\le", ">" = ">", ">=" = "\\ge", "~" = "\\sim")
  if (f %in% names(bin) && length(a) == 2) return(paste(mc_tex(a[[1]]), bin[[f]], mc_tex(a[[2]])))
  if (f == "||") return(paste(mc_tex(a[[1]]), "\\text{ eller }", mc_tex(a[[2]])))
  if (f %in% c("&&", "&")) return(paste(mc_tex(a[[1]]), "\\text{ og }", mc_tex(a[[2]])))
  if (f == "|") return(paste(mc_tex(a[[1]]), "\\mid", mc_tex(a[[2]])))
  if (f == "E") return(sprintf("E[%s]", mc_tex(a[[1]])))
  if (f %in% c("Var", "Cov")) return(sprintf("\\operatorname{%s}(%s)", f, paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "cor") return(sprintf("\\rho(%s)", paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "P") return(sprintf("P(%s)", mc_tex(a[[1]])))
  if (f == "mean_n") return(sprintf("\\bar %s_{%s}", mc_tex(a[[1]]), mc_tex(a[[2]])))
  # Fordelinger på højre side af ~
  dn <- c(chisq = "\\chi^2", bernoulli = "\\text{Bernoulli}", binomial = "\\text{Binomial}", geometric = "\\text{Geometric}", pascal = "\\text{Pascal}",
          poisson = "\\text{Poisson}", uniform = "\\text{Uniform}", exponential = "\\text{Exponential}", gamma = "\\text{Gamma}", n = "N", normal = "N", t = "t",
          hypergeometric = "\\text{Hypergeometric}")
  if (tolower(f) %in% names(dn)) return(sprintf("%s(%s)", dn[[tolower(f)]], paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "set") return(sprintf("\\{%s\\}", paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f == "interval") return(sprintf("(%s, %s)", mc_tex(a[[1]]), mc_tex(a[[2]])))
  if (f %in% c("fraktil", "median", "uafh", "samme", "kontinuert", "diskret", "R", "sd")) return(sprintf("\\text{%s}(%s)", f, paste(vapply(a, mc_tex, ""), collapse = ", ")))
  if (f %in% c("+", "-", "*", "/", "^", "(") || f %in% SAFE_FUNS) {
    # Erstat indre MC-kald med pladsholdere, så to_tex kan formatere resten
    holders <- list(); k <- 0
    rep_calls <- function(x) {
      if (!is.call(x)) return(x)
      g <- as.character(x[[1]])
      if (g %in% c(MC_QFUNS, "mean_n", "||", "&&", "|")) { k <<- k + 1; nm <- sprintf("zzmc%d", k); holders[[nm]] <<- mc_tex(x); return(as.symbol(nm)) }
      for (i in seq_along(x)[-1]) x[[i]] <- rep_calls(x[[i]])
      x
    }
    t <- to_tex(rep_calls(e))
    for (nm in names(holders)) t <- gsub(nm, holders[[nm]], t, fixed = TRUE)
    return(t)
  }
  to_tex(e)
}

# Hele tjekket ----------------------------------------------------------------------------------
solve_mc <- function(scenario, claims_txt, N = 1e6, seed = 1) {
  sp <- mc_parse_scenario(norm_math(scenario))
  claims <- mc_parse_claims(norm_math(claims_txt))
  if (!length(claims)) mc_stop("Skriv mindst ét udsagn.")
  t0 <- Sys.time()
  pnames <- names(sp$params)
  dist_params <- unique(unlist(lapply(sp$dists, function(d) intersect(all.vars(d), pnames))))
  undeclared <- setdiff(unique(unlist(lapply(sp$dists, function(d) setdiff(all.vars(d), c("x", "pi", "Inf"))))), pnames)
  if (length(undeclared)) mc_stop(sprintf("'%s' bruges i en fordeling, men er ikke en parameter. Skriv fx \"parameter %s > 0\".", undeclared[1], undeclared[1]))
  base <- if (!length(dist_params)) mc_build(sp)
  # Alle kombinationer af parameterværdier (byg fordelingerne én gang pr. kombination)
  combos <- if (length(pnames)) expand.grid(lapply(sp$params, function(k) PARAM_VALUES[[k]]), KEEP.OUT.ATTRS = FALSE) else NULL
  built <- list()
  get_sc <- function(i) {
    key <- as.character(i)
    if (is.null(built[[key]])) built[[key]] <<- list(sc = mc_build(sp, as.list(combos[i, , drop = FALSE])),
                                                   label = paste(sprintf("%s = %s", pnames, vapply(combos[i, , drop = FALSE], function(v) fmt_txt(v), "")), collapse = ", "))
    built[[key]]
  }
  ctx0 <- list(N = N, seed = seed)
  results <- list(); steps <- list(); rows <- list()
  sp_names <- c(names(sp$dists), unlist(lapply(sp$tables, `[[`, "vars")), names(sp$derived))
  for (cl in claims) {
    r <- tryCatch({
      e <- str2lang(mc_preprocess(cl$txt))
      used <- intersect(all.vars(e), pnames)
      # Parametre i de fordelinger, påstanden bruger
      dep <- unique(c(used, unlist(lapply(sp$dists, function(d) intersect(all.vars(d), pnames)))))
      dep <- intersect(dep, pnames)
      unknown <- setdiff(all.vars(e), c(sp_names, pnames, "pi", "Inf", "x"))
      if (length(unknown)) mc_stop(sprintf("ukendt variabel %s. Den skal stå i scenariet.", unknown[1]))
      if (!length(dep)) {
        lst <- list(list(sc = base, label = ""))
      } else {
        idx <- seq_len(nrow(combos))
        # Kun forskellige værdier af de parametre, der bruges
        keyv <- apply(combos[, dep, drop = FALSE], 1, paste, collapse = "|")
        idx <- idx[!duplicated(keyv)]
        lst <- lapply(idx, get_sc)
        attr(lst, "big") <- any(sp$params[dep] == "big")
      }
      res <- mc_eval_claim(cl$txt, lst, ctx0)
      c(res, list(tex = mc_tex(e)))
    }, mc_uncheckable = function(err) list(verdict = "ikke", why = conditionMessage(err), basis = "", lhs = NA, rhs = NA, se = 0, tex = tryCatch(mc_tex(str2lang(mc_preprocess(cl$txt))), error = function(e) NULL)),
       mc_error = function(err) list(verdict = "fejl", why = conditionMessage(err), basis = "", lhs = NA, rhs = NA, se = 0, tex = NULL),
       error = function(err) list(verdict = "fejl", why = sprintf("udsagnet kunne ikke regnes (%s)", conditionMessage(err)), basis = "", lhs = NA, rhs = NA, se = 0, tex = NULL))
    r$nr <- cl$nr; r$txt <- cl$txt
    results[[length(results) + 1]] <- r
    num <- function(v) if (is.numeric(v) && length(v) == 1 && is.finite(v)) fmt_txt(v) else ""
    rows[[length(rows) + 1]] <- data.frame(check.names = FALSE, "Nr" = cl$nr, "Påstand" = cl$txt, "Venstre" = num(r$lhs), "Højre" = num(r$rhs),
                                           "± 4·SE" = if (isTRUE(r$se > 0)) fmt_txt(MC_Z * r$se) else "", "Dom" = MC_VERDICT_TXT[[r$verdict]], "Grundlag" = r$basis %||% "")
    vals <- if (is.numeric(r$lhs) && is.finite(r$lhs)) sprintf(" Venstre side \\(= %s\\), højre side \\(= %s\\)%s.", fmt(r$lhs), fmt(r$rhs), if (isTRUE(r$se > 0)) sprintf(", usikkerhed \\(\\pm %s\\)", fmt(MC_Z * r$se)) else "") else ""
    why <- if (nzchar(r$why %||% "")) paste0(" ", toupper(substr(r$why, 1, 1)), substring(r$why, 2), if (grepl("[.)]$", r$why)) "" else ".") else ""
    hint <- switch(r$verdict, tvivl = " Regn den eksakt i hånden, eller øg N.", ikke = "", fejl = "", "")
    # Trinnenes nummer er listens; opgavens nummer skrives kun, når det er et andet
    pre <- if (cl$nr != as.character(length(steps) + 1)) sprintf("Udsagn (%s): ", cl$nr) else ""
    v_txt <- MC_VERDICT_TXT[[r$verdict]]
    if (!nzchar(pre)) v_txt <- paste0(toupper(substr(v_txt, 1, 1)), substring(v_txt, 2))
    steps[[length(steps) + 1]] <- step(sprintf("%s%s%s%s%s%s", pre, v_txt, if (nzchar(r$basis %||% "")) sprintf(" (%s).", r$basis) else ".", vals, why, hint), r$tex)
  }
  tab <- do.call(rbind, rows)
  attr(tab, "align") <- "left"
  pick <- function(v) { nrs <- vapply(results, `[[`, "", "nr")[vapply(results, `[[`, "", "verdict") %in% v]; if (length(nrs)) paste(sprintf("(%s)", nrs), collapse = ", ") else "ingen" }
  answers <- list(answer("\\text{Sikkert sande}", sprintf("\\text{%s}", pick("sand")), rel = ":"))
  if (any(vapply(results, `[[`, "", "verdict") == "sand_alle")) answers <- c(answers, list(answer("\\text{Sande for alle afprøvede værdier}", sprintf("\\text{%s}", pick("sand_alle")), rel = ":")))
  answers <- c(answers, list(answer("\\text{Sikkert falske}", sprintf("\\text{%s}", pick("falsk")), rel = ":")))
  if (any(vapply(results, `[[`, "", "verdict") %in% c("tvivl", "ikke", "fejl"))) {
    answers <- c(answers, list(answer("\\text{Afgør selv}", sprintf("\\text{%s}", pick(c("tvivl", "ikke", "fejl"))), rel = ":")))
  }
  extra <- list()
  for (r in results) if (!is.null(r$param)) extra <- c(extra, list(list(title = sprintf("Udsagn (%s) for hver parameterværdi", r$nr), df = r$param)))
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  res <- new_result(answers, steps, table = tab,
    notes = list(sprintf("Svar på eksamen med de sikkert sande, fx \"%s\". Udsagn under \"Afgør selv\" skal du vurdere i hånden. Simuleringer bruger seed %s og N = %s (%s sekunder).",
                         pick("sand"), seed, mc_fmtN(N), fmt_txt(round(elapsed, 1)))),
    code = c(sprintf("set.seed(%s); N <- %s", seed, format(N, scientific = FALSE)), "# Simuler variablene i scenariet, fx x <- rnorm(N, 2, 3), og tjek et udsagn som mean(x^2)"))
  res$mc <- results
  res$extra <- extra
  res$main <- 0
  res$table_caption <- "Hvert udsagn med venstre og højre side, usikkerheden (± 4·SE, kun ved simulering), dommen og grundlaget. Eksakte motorer giver aldrig \"i tvivl\" på grund af usikkerhed."
  res
}

# Svaret i eksamensformat (til tests)
ans_mc <- function(res) {
  nrs <- vapply(res$mc, `[[`, "", "nr")[vapply(res$mc, `[[`, "", "verdict") == "sand"]
  paste(sprintf("(%s)", nrs), collapse = ", ")
}
