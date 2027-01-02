# Fælles hjælpere til fordelinger og hændelser ----------------------------------------
#
# Bruges af simulering, blandingsfordelinger og to uafhængige variable.
# Alle standardfordelinger samles her med deres simulations-funktion og R-kode,
# så parametriseringen følger bogen (Geometric og Pascal tæller forsøg).

DIST_SAMPLERS <- list(
  bernoulli = list(r = function(n, P) rbinom(n, 1, P$p),
                   code = function(P) sprintf("rbinom(N, size = 1, prob = %s)", rnum(P$p))),
  binomial = list(r = function(n, P) rbinom(n, P$n, P$p),
                  code = function(P) sprintf("rbinom(N, size = %s, prob = %s)", P$n, rnum(P$p))),
  geometric = list(r = function(n, P) rgeom(n, P$p) + 1,
                   code = function(P) sprintf("rgeom(N, prob = %s) + 1   # + 1: [IPSR] counts trials", rnum(P$p))),
  pascal = list(r = function(n, P) rnbinom(n, P$m, P$p) + P$m,
                code = function(P) sprintf("rnbinom(N, size = %s, prob = %s) + %s   # + m: [IPSR] counts trials", P$m,
                                           rnum(P$p), P$m)),
  poisson = list(r = function(n, P) rpois(n, P$lambda),
                 code = function(P) sprintf("rpois(N, lambda = %s)", rnum(P$lambda))),
  uniform = list(r = function(n, P) runif(n, P$a, P$b),
                 code = function(P) sprintf("runif(N, min = %s, max = %s)", rnum(P$a), rnum(P$b))),
  exponential = list(r = function(n, P) rexp(n, P$lambda),
                     code = function(P) sprintf("rexp(N, rate = %s)", rnum(P$lambda))),
  normal = list(r = function(n, P) rnorm(n, P$mu, sqrt(P$sigma2)),
                code = function(P) sprintf("rnorm(N, mean = %s, sd = sqrt(%s))", rnum(P$mu), rnum(P$sigma2))),
  gamma = list(r = function(n, P) rgamma(n, P$alpha, P$lambda),
               code = function(P) sprintf("rgamma(N, shape = %s, rate = %s)", rnum(P$alpha), rnum(P$lambda)))
)

# Momenterne E[X^k] som polynomier i parametrene (P: hver parameter som polynomium, se R/motor_parametre.R).
# De diskrete går over de faktorielle momenter E[W(W - 1)···(W - j + 1)], som har en enkel formel, og
# E[W^k] = Σ_j S(k, j) E[W(W - 1)···(W - j + 1)] med Stirlingtallene S(k, j). Geometric og Pascal: W = X - 1 og
# W = X - m er antallet af fiaskoer.
DIST_MOMENTS <- local({
  nv <- function(P) length(strsplit(names(P[[1]])[1], ",")[[1]])
  num <- function(P, k) mp_const(k, nv(P))
  pow <- function(a, n, P) lp_pow(a, n, nv(P))
  plus <- function(a, k, P) if (k == 0) a else mp_add(a, num(P, k))
  prod_of <- function(fs, P) Reduce(mp_mul, fs, num(P, 1))
  total <- function(ts) Reduce(mp_add, ts, c())
  stirling <- function(k, j) sum((-1)^(j - 0:j) * choose(j, 0:j) * (0:j)^k) / factorial(j)
  from_fac <- function(k, fac, P) if (k == 0) num(P, 1) else total(lapply(seq_len(k), function(j) lp_scale(fac(j), round(stirling(k, j)))))
  # E[(W + c)^k] ud fra E[W^i]
  shifted <- function(k, c0, fac, P) total(lapply(0:k, function(i) lp_scale(mp_mul(pow(c0, k - i, P), from_fac(i, fac, P)), choose(k, i))))
  odds <- function(P) mp_mul(plus(lp_scale(P$p, -1), 1, P), mp_inv(P$p))   # (1 - p)/p
  one_term <- function(m) if (length(m) != 1) stop("With letters this distribution needs p and λ as a number, a letter or a product, e.g. p or 2*lambda, not a sum.", call. = FALSE) else m
  list(
    bernoulli = function(P, k) P$p,
    binomial = function(P, k) from_fac(k, function(j) mp_mul(prod_of(lapply(seq_len(j) - 1, function(i) plus(P$n, -i, P)), P), pow(P$p, j, P)), P),
    geometric = function(P, k) { one_term(P$p); shifted(k, num(P, 1), function(j) lp_scale(pow(odds(P), j, P), factorial(j)), P) },
    pascal = function(P, k) {
      one_term(P$p)
      shifted(k, P$m, function(j) mp_mul(prod_of(lapply(seq_len(j) - 1, function(i) plus(P$m, i, P)), P), pow(odds(P), j, P)), P)
    },
    poisson = function(P, k) from_fac(k, function(j) pow(P$lambda, j, P), P),
    # (b^(k+1) - a^(k+1))/((k + 1)(b - a)) = (b^k + b^(k-1)a + ... + a^k)/(k + 1)
    uniform = function(P, k) lp_scale(total(lapply(0:k, function(i) mp_mul(pow(P$a, i, P), pow(P$b, k - i, P)))), 1 / (k + 1)),
    exponential = function(P, k) lp_scale(pow(mp_inv(one_term(P$lambda)), k, P), factorial(k)),
    # Σ over de lige potenser af Z: k!/(j! (k - 2j)! 2^j) μ^(k - 2j) σ^(2j)
    normal = function(P, k) total(lapply(0:(k %/% 2), function(j)
      lp_scale(mp_mul(pow(P$mu, k - 2 * j, P), pow(P$sigma2, j, P)), factorial(k) / (factorial(j) * factorial(k - 2 * j) * 2^j)))),
    gamma = function(P, k) mp_mul(prod_of(lapply(seq_len(k) - 1, function(i) plus(P$alpha, i, P)), P), pow(mp_inv(one_term(P$lambda)), k, P))
  )
})
MOMENT_MAX <- 12   # højeste potens, der regnes med bogstaver
dist_moment <- function(dist, P, k) {
  if (k > MOMENT_MAX) stop(sprintf("With letters the page computes with powers up to %d.", MOMENT_MAX), call. = FALSE)
  # Parameteren 0 (fx Uniform(0, b)) er det tomme polynomium; den får ét led igen, så antallet af bogstaver kendes
  nv <- max(vapply(P, function(m) if (length(m)) length(strsplit(names(m)[1], ",")[[1]]) else 0L, 0L))
  lp_clean(DIST_MOMENTS[[dist]](lapply(P, function(m) if (length(m)) m else mp_const(0, nv)), k))
}

# R-kald for hver fordeling med BOGENS parametre (efter "Fordelinger i R" fra kurset).
# Én kilde til hjælpeteksterne og opslagstabellen, så de altid er ens.
# Geometric og Pascal: R tæller antal FIASKOER, bogen tæller antal FORSØG. Derfor
# x - 1 / x - m i CDF og PMF og + 1 / + m i fraktil og simulering.
R_FUNS <- list(
  bernoulli = list(name = "Bernoulli(p)", cdf = "pbinom(x, 1, p)", pdf = "dbinom(x, 1, p)", q = "qbinom(q, 1, p)",
                   r = "rbinom(N, 1, p)"),
  binomial = list(name = "Binomial(n, p)", cdf = "pbinom(x, n, p)", pdf = "dbinom(x, n, p)", q = "qbinom(q, n, p)",
                  r = "rbinom(N, n, p)"),
  geometric = list(name = "Geometric(p)", star = TRUE, cdf = "pgeom(x - 1, p)", pdf = "dgeom(x - 1, p)",
                   q = "qgeom(q, p) + 1", r = "rgeom(N, p) + 1"),
  pascal = list(name = "Pascal(m, p)", star = TRUE, cdf = "pnbinom(x - m, m, p)", pdf = "dnbinom(x - m, m, p)",
                q = "qnbinom(q, m, p) + m", r = "rnbinom(N, m, p) + m"),
  poisson = list(name = "Poisson(λ)", cdf = "ppois(x, λ)", pdf = "dpois(x, λ)", q = "qpois(q, λ)", r = "rpois(N, λ)"),
  uniform = list(name = "Uniform(a, b)", cdf = "punif(x, a, b)", pdf = "dunif(x, a, b)", q = "qunif(q, a, b)",
                 r = "runif(N, a, b)"),
  exponential = list(name = "Exponential(λ)", cdf = "pexp(x, λ)", pdf = "dexp(x, λ)", q = "qexp(q, λ)",
                     r = "rexp(N, λ)"),
  normal = list(name = "Normal N(μ, σ²)", cdf = "pnorm(x, μ, σ)", pdf = "dnorm(x, μ, σ)", q = "qnorm(q, μ, σ)",
                r = "rnorm(N, μ, σ)",
                note = "σ is the standard deviation. If you know the variance σ², write sqrt(σ²)."),
  gamma = list(name = "Gamma(α, λ)", cdf = "pgamma(x, α, λ)", pdf = "dgamma(x, α, λ)", q = "qgamma(q, α, λ)",
               r = "rgamma(N, α, λ)"),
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
  stop("Unknown distribution.", call. = FALSE)
}

# Valg til selectInput, delt i diskrete og kontinuerte
dist_choices <- function(disc = TRUE, cont = TRUE) {
  out <- list()
  lab <- function(L) setNames(names(L), vapply(L, function(d) sub(" –.*", "", d$label), ""))
  if (disc) out[["Discrete"]] <- lab(DISC_DISTS)
  if (cont) out[["Continuous"]] <- lab(CONT_DISTS)
  out
}

# num: hvordan tallene skrives (val_tex giver brøker som \\frac{1}{3})
dist_name_tex <- function(dist, P, num = fmt) {
  spec <- dist_spec(dist)
  base <- sub("\\(.*", "", sub(" –.*", "", spec$label))
  if (dist == "normal") base <- "N"
  sprintf("\\text{%s}(%s)", base, paste(vapply(P, function(v) num(v), ""), collapse = ",\\ "))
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

# Simulering i to trin: først X, derefter Y givet X = x --------------------------------
# Eksempel (Vinter 2024/25, opg. 10): X ~ Exponential(3), og givet X = x er Y ~ N(x, 1).
# Parametrene for Y skrives som udtryk i x. Eksakt: E[Y] = E[E[Y | X]] og
# Var(Y) = E[Var(Y | X)] + Var(E[Y | X]) (loven om total forventning og varians).
Y_GIVEN_X <- list(
  normal = list(label = "Normal N(μ, σ²)", params = c(mu = "μ", sigma2 = "σ² = Var(Y | X = x)"),
                code = function(e) sprintf("rnorm(N, mean = %s, sd = sqrt(%s))", e[["mu"]], e[["sigma2"]])),
  poisson = list(label = "Poisson(λ)", params = c(lambda = "λ"),
                 code = function(e) sprintf("rpois(N, lambda = %s)", e[["lambda"]])),
  exponential = list(label = "Exponential(λ)", params = c(lambda = "λ (rate)"),
                     code = function(e) sprintf("rexp(N, rate = %s)", e[["lambda"]])),
  uniform = list(label = "Uniform(a, b)", params = c(a = "a", b = "b"),
                 code = function(e) sprintf("runif(N, min = %s, max = %s)", e[["a"]], e[["b"]])),
  binomial = list(label = "Binomial(n, p)", params = c(n = "n", p = "p"),
                  code = function(e) sprintf("rbinom(N, size = %s, prob = %s)", e[["n"]], e[["p"]]))
)

# Startværdier for Y's parametre, fx Y | X ~ N(x, 1) (Vinter 2024/25)
Y_GIVEN_X_DEFAULTS <- list(normal = c(mu = "x", sigma2 = "1"), poisson = c(lambda = "x"),
                           exponential = c(lambda = "1/x"),
                           uniform = c(a = "0", b = "x"), binomial = c(n = "10", p = "x"))

# R-kode til siderne for standardfordelinger (kap. 3 og 4) -----------------------------------
# Parametrene står som variable med bogens navne (n <- 28; p <- 0.14), og sandsynligheden, E[X]
# og Var(X) regnes med dem, så formlen kan ses i koden: n * p  # E[X] = np = 3.92.
# D er en række i DISC_DISTS eller CONT_DISTS med mean_r og var_r = c(code = …, form = …).
std_par_code <- function(D, P) {
  nm <- names(D$params)
  paste(sprintf("%s <- %s", nm, vapply(P[nm], rnum_code, "")), collapse = "; ")
}

# Parametrene som navne, så D$r_p(x, std_sym(D)) giver pbinom(6, size = n, prob = p)
std_sym <- function(D) setNames(as.list(names(D$params)), names(D$params))

# Hele koden: parametrene, sandsynligheden med spørgsmålet som kommentar (lab i TeX), E[X] og Var(X).
# Kommentarerne til de tre udtryk står under hinanden. pre: linjer lige efter parametrene (fraktilen)
std_code <- function(D, P, prob_code, lab, pre = NULL) {
  val <- function(x) rnum(signif(x, 6))
  exprs <- c(if (length(prob_code)) prob_code[1], D$mean_r[["code"]], D$var_r[["code"]])
  cmts <- c(if (length(prob_code)) if (is.null(lab)) "" else paste("#", tex_plain(lab)),
            sprintf("# E[X] = %s = %s", D$mean_r[["form"]], val(D$mean(P))),
            sprintf("# Var(X) = %s = %s", D$var_r[["form"]], val(D$var(P))))
  w <- max(nchar(exprs))
  lines <- ifelse(nzchar(cmts), paste0(formatC(exprs, width = -w), "   ", cmts), exprs)
  np <- length(prob_code)
  c(std_par_code(D, P), pre, if (np) c(lines[1], prob_code[-1]), lines[(np > 0) + 1:2])
}

# Et TeX-label som almindelig tekst til en kommentar i R-koden: P(X \ge 7) → P(X >= 7)
tex_plain <- function(s) {
  for (r in list(c("le", "<="), c("ge", ">="), c("mid", "|"))) s <- gsub(sprintf("\\\\%s(?![a-z])", r[1]), r[2], s, perl = TRUE)
  gsub("\\s+", " ", gsub("_\\{([^}]*)\\}", "_\\1", s))
}

# "E[X] = np" ud fra mean_tex: formlen uden de indsatte tal, til svarets label
std_form_label <- function(tex) paste(strsplit(tex, " = ", fixed = TRUE)[[1]][1:2], collapse = " = ")
