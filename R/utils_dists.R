# Fælles hjælpere til fordelinger og hændelser ----------------------------------------
#
# Bruges af simulering, blandingsfordelinger og to uafhængige variable.
# Alle standardfordelinger samles her med deres simulations-funktion og R-kode,
# så parametriseringen følger bogen (Geometric og Pascal tæller forsøg).

DIST_SAMPLERS <- list(
  bernoulli = list(r = function(n, P) rbinom(n, 1, P$p), code = function(P) sprintf("rbinom(N, size = 1, prob = %s)", rnum(P$p))),
  binomial = list(r = function(n, P) rbinom(n, P$n, P$p), code = function(P) sprintf("rbinom(N, size = %s, prob = %s)", P$n, rnum(P$p))),
  geometric = list(r = function(n, P) rgeom(n, P$p) + 1, code = function(P) sprintf("rgeom(N, prob = %s) + 1   # + 1: [IPSR] tæller forsøg", rnum(P$p))),
  pascal = list(r = function(n, P) rnbinom(n, P$m, P$p) + P$m, code = function(P) sprintf("rnbinom(N, size = %s, prob = %s) + %s   # + m: [IPSR] tæller forsøg", P$m, rnum(P$p), P$m)),
  hypergeometric = list(r = function(n, P) rhyper(n, P$b, P$r, P$k), code = function(P) sprintf("rhyper(N, m = %s, n = %s, k = %s)", P$b, P$r, P$k)),
  poisson = list(r = function(n, P) rpois(n, P$lambda), code = function(P) sprintf("rpois(N, lambda = %s)", rnum(P$lambda))),
  uniform = list(r = function(n, P) runif(n, P$a, P$b), code = function(P) sprintf("runif(N, min = %s, max = %s)", rnum(P$a), rnum(P$b))),
  exponential = list(r = function(n, P) rexp(n, P$lambda), code = function(P) sprintf("rexp(N, rate = %s)", rnum(P$lambda))),
  normal = list(r = function(n, P) rnorm(n, P$mu, sqrt(P$sigma2)), code = function(P) sprintf("rnorm(N, mean = %s, sd = sqrt(%s))", rnum(P$mu), rnum(P$sigma2))),
  gamma = list(r = function(n, P) rgamma(n, P$alpha, P$lambda), code = function(P) sprintf("rgamma(N, shape = %s, rate = %s)", rnum(P$alpha), rnum(P$lambda)))
)

# R-kald for hver fordeling med BOGENS parametre (efter "Fordelinger i R" fra kurset).
# Én kilde til hjælpeteksterne og opslagstabellen, så de altid er ens.
# Geometric og Pascal: R tæller antal FIASKOER, bogen tæller antal FORSØG. Derfor
# x - 1 / x - m i CDF og PMF og + 1 / + m i fraktil og simulering.
R_FUNS <- list(
  bernoulli = list(name = "Bernoulli(p)", cdf = "pbinom(x, 1, p)", pdf = "dbinom(x, 1, p)", q = "qbinom(q, 1, p)", r = "rbinom(N, 1, p)"),
  binomial = list(name = "Binomial(n, p)", cdf = "pbinom(x, n, p)", pdf = "dbinom(x, n, p)", q = "qbinom(q, n, p)", r = "rbinom(N, n, p)"),
  geometric = list(name = "Geometric(p)", star = TRUE, cdf = "pgeom(x - 1, p)", pdf = "dgeom(x - 1, p)", q = "qgeom(q, p) + 1", r = "rgeom(N, p) + 1"),
  pascal = list(name = "Pascal(m, p)", star = TRUE, cdf = "pnbinom(x - m, m, p)", pdf = "dnbinom(x - m, m, p)", q = "qnbinom(q, m, p) + m", r = "rnbinom(N, m, p) + m"),
  hypergeometric = list(name = "Hypergeometric(b, r, k)", cdf = "phyper(x, b, r, k)", pdf = "dhyper(x, b, r, k)", q = "qhyper(q, b, r, k)", r = "rhyper(N, b, r, k)"),
  poisson = list(name = "Poisson(λ)", cdf = "ppois(x, λ)", pdf = "dpois(x, λ)", q = "qpois(q, λ)", r = "rpois(N, λ)"),
  uniform = list(name = "Uniform(a, b)", cdf = "punif(x, a, b)", pdf = "dunif(x, a, b)", q = "qunif(q, a, b)", r = "runif(N, a, b)"),
  exponential = list(name = "Exponential(λ)", cdf = "pexp(x, λ)", pdf = "dexp(x, λ)", q = "qexp(q, λ)", r = "rexp(N, λ)"),
  normal = list(name = "Normal N(μ, σ²)", cdf = "pnorm(x, μ, σ)", pdf = "dnorm(x, μ, σ)", q = "qnorm(q, μ, σ)", r = "rnorm(N, μ, σ)",
                note = "σ er spredningen. Kender du variansen σ², så skriv sqrt(σ²)."),
  gamma = list(name = "Gamma(α, λ)", cdf = "pgamma(x, α, λ)", pdf = "dgamma(x, α, λ)", q = "qgamma(q, α, λ)", r = "rgamma(N, α, λ)"),
  chisq = list(name = "χ²(fg)", cdf = "pchisq(x, fg)", pdf = "dchisq(x, fg)", q = "qchisq(q, fg)", r = "rchisq(N, fg)"),
  t = list(name = "t(fg)", cdf = "pt(x, fg)", pdf = "dt(x, fg)", q = "qt(q, fg)", r = "rt(N, fg)")
)

# R-kald til en hjælpetekst, fx "pgeom(x - 1, p)", med x erstattet af et tal, hvis det kendes
r_call <- function(dist, what, x = NULL) {
  f <- R_FUNS[[dist]][[what]]
  if (is.null(f)) return("")
  if (!is.null(x) && !identical(x, "x")) f <- sub("\\bx\\b", x, f, perl = TRUE)
  f
}

dist_spec <- function(dist) {
  if (!is.null(DISC_DISTS[[dist]])) return(c(DISC_DISTS[[dist]], kind = "disc"))
  if (!is.null(CONT_DISTS[[dist]])) return(c(CONT_DISTS[[dist]], kind = "cont"))
  stop("Ukendt fordeling.", call. = FALSE)
}

# Valg til selectInput, delt i diskrete og kontinuerte
dist_choices <- function(disc = TRUE, cont = TRUE) {
  out <- list()
  lab <- function(L) setNames(names(L), vapply(L, function(d) sub(" –.*", "", d$label), ""))
  if (disc) out[["Diskrete"]] <- lab(DISC_DISTS)
  if (cont) out[["Kontinuerte"]] <- lab(CONT_DISTS)
  out
}

# Parameternavne til en hjælpetekst, fx "n, p"
dist_param_names <- function(dist) paste(names(dist_spec(dist)$params), collapse = ", ")

# Parametre skrevet som en liste i fast rækkefølge, fx "10, 0.3" for Binomial(n, p)
parse_dist_params <- function(dist, text, what = "parametre") {
  spec <- dist_spec(dist)
  nm <- names(spec$params)
  parts <- trimws(if (grepl(";", text, fixed = TRUE)) strsplit(text, ";", fixed = TRUE)[[1]] else strsplit(text, ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  if (length(parts) != length(nm)) {
    stop(sprintf("%s: %s kræver %d tal (%s), fik %d.", what, sub(" –.*", "", spec$label), length(nm),
                 paste(nm, collapse = ", "), length(parts)), call. = FALSE)
  }
  parse_params(spec, setNames(as.list(parts), nm))
}

dist_name_tex <- function(dist, P) {
  spec <- dist_spec(dist)
  base <- sub("\\(.*", "", sub(" –.*", "", spec$label))
  if (dist == "normal") base <- "N"
  sprintf("\\text{%s}(%s)", base, paste(vapply(P, function(v) fmt(v), ""), collapse = ",\\ "))
}

# P(a ≤ X ≤ b). For diskrete variable er begge grænser med.
dist_interval_prob <- function(dist, P, a, b) {
  spec <- dist_spec(dist)
  if (spec$kind == "disc") {
    ac <- ceiling(a - 1e-9); bf <- floor(b + 1e-9)
    if (bf < ac) return(0)
    Fb <- if (is.infinite(bf)) 1 else spec$p(bf, P)
    Fa <- if (is.infinite(ac)) 0 else if (ac - 1 < spec$support(P)[1]) 0 else spec$p(ac - 1, P)
    max(0, Fb - Fa)
  } else {
    Fb <- if (is.infinite(b)) (if (b > 0) 1 else 0) else spec$p(b, P)
    Fa <- if (is.infinite(a)) (if (a > 0) 1 else 0) else spec$p(a, P)
    max(0, Fb - Fa)
  }
}

# Diskrete værdier med sandsynlighed, afskåret når resten er under tol
disc_values <- function(dist, P, tol = 1e-12, max_n = 2000) {
  spec <- DISC_DISTS[[dist]]
  sup <- spec$support(P)
  hi <- if (is.finite(sup[2])) sup[2] else {
    h <- sup[1]; while (1 - spec$p(h, P) > tol && h - sup[1] < max_n) h <- h + 1; h
  }
  xs <- seq(sup[1], hi)
  list(x = xs, p = spec$d(xs, P), cut = 1 - sum(spec$d(xs, P)))
}

# Funktion af flere variable, fx "x + y" med vars = c("x", "y"). Kaldes med en navngiven liste.
make_fun_vars <- function(text, vars, consts = list()) {
  e <- parse_safe(text, c(vars, names(consts)))
  function(vals) {
    env <- list2env(c(vals, consts), parent = baseenv())
    out <- eval(e, env)
    n <- length(vals[[1]])
    if (length(out) == 1 && n > 1) out <- rep(out, n)
    out
  }
}

# Hændelse som betingelse i x, fx "x > 1/2 & x < 3/4", omsat til intervaller i [lo, hi].
# Grænserne findes på et fint gitter og forfines med bisektion.
event_intervals <- function(cond_text, lo, hi, consts = list()) {
  ev <- make_fun_vars(cond_text, "x", consts)
  test <- function(x) {
    r <- ev(list(x = x))
    if (!is.logical(r)) stop(sprintf("'%s' skal være en betingelse, fx x > 1/2 eller x <= 1 | x >= 3.", cond_text), call. = FALSE)
    r
  }
  L <- if (is.finite(lo)) lo else -1e4
  H <- if (is.finite(hi)) hi else 1e4
  g <- seq(L, H, length.out = 20001)
  inside <- test(g)
  inside[is.na(inside)] <- FALSE
  refine <- function(i) {
    a <- g[i]; b <- g[i + 1]; va <- inside[i]
    for (k in 1:60) { m <- (a + b) / 2; if (isTRUE(test(m)) == va) a <- m else b <- m }
    (a + b) / 2
  }
  ch <- which(diff(inside) != 0)
  cuts <- vapply(ch, refine, numeric(1))
  # snap grænser til pæne tal (brøker)
  cuts <- vapply(cuts, function(v) { s <- snap(v, 1e-9); if (abs(s - v) < 1e-9) s else v }, numeric(1))
  starts <- c(if (inside[1]) lo, cuts[inside[ch + 1]])
  ends <- c(cuts[!inside[ch + 1]], if (inside[length(inside)]) hi)
  data.frame(from = starts, to = ends)
}

intervals_tex <- function(iv) {
  if (!nrow(iv)) return("\\emptyset")
  paste(sprintf("(%s, %s)", fmt(iv$from), fmt(iv$to)), collapse = " \\cup ")
}

# ∫ f over en samling intervaller
integ_intervals <- function(f, iv) {
  if (!nrow(iv)) return(0)
  sum(vapply(seq_len(nrow(iv)), function(i) if (iv$to[i] > iv$from[i]) integ(f, iv$from[i], iv$to[i]) else 0, numeric(1)))
}

# Snit af to intervalsamlinger
intersect_intervals <- function(A, B) {
  out <- data.frame(from = numeric(), to = numeric())
  for (i in seq_len(nrow(A))) for (j in seq_len(nrow(B))) {
    f <- max(A$from[i], B$from[j]); t <- min(A$to[i], B$to[j])
    if (t > f) out <- rbind(out, data.frame(from = f, to = t))
  }
  out
}
