# Parametre som bogstaver: læsning, polynomier med negative potenser og visning ---------------------------
#
# Et felt som λ, 2*lambda eller 1/θ bliver til et polynomium i bogstaverne, hvor potenserne må være negative, fx
# 2/λ³ = c("-3" = 2). Det er samme form som polynomierne i R/motor_polynomier.R (mp_*), så mp_add og mp_mul
# bruges uændret, og mp_of(…, laurent = TRUE) tillader division med ét led. Momenterne i DIST_MOMENTS
# (R/utils_dists.R) har alle denne form. Bruges af Kovarians (R/solvers_kap5_kovarians_bogstaver.R).

PARAM_GREEK <- c("λ" = "lambda", "θ" = "theta", "μ" = "mu", "σ" = "sigma", "α" = "alpha", "β" = "beta")
PARAM_NAME <- "^(lambda|theta|mu|sigma|alpha|beta|[abcdkmnpqrst])[0-9]?$"
PARAM_HINT <- "A parameter is a number, a letter (λ or lambda, theta, mu, sigma2, p, a, b …) or a simple expression such as 2*lambda or 1/theta."

# λ → lambda, λ₁ → lambda1. σ² er ét bogstav, sigma2, fordi variansen er parameteren
param_norm <- function(txt) {
  txt <- norm_math(txt)
  for (g in names(PARAM_GREEK)) txt <- gsub(g, PARAM_GREEK[[g]], txt, fixed = TRUE)
  gsub("\\bsigma\\s*\\^\\s*2\\b", "sigma2", chartr("₀₁₂₃₄₅₆₇₈₉", "0123456789", txt), perl = TRUE)
}

# Står der bogstaver i feltet? (et navn, der ikke er en funktion eller en konstant som pi)
param_has_letter <- function(txt) {
  w <- regmatches(txt, gregexpr("[A-Za-z][A-Za-z0-9_.]*(?!\\s*\\(|[A-Za-z0-9_.])", txt, perl = TRUE))[[1]]
  length(setdiff(w, c(SAFE_CONSTS, SAFE_FUNS[nchar(SAFE_FUNS) > 1], "e", grep("^[eE][0-9]", w, value = TRUE)))) > 0 || any(w %in% c("beta"))
}

# Udtrykket som R-sprog, kun med tilladte bogstaver. Intet bliver kørt
param_expr <- function(txt, what) {
  bad <- function(m) stop(sprintf("%s: %s %s", what, m, PARAM_HINT), call. = FALSE)
  w <- unique(regmatches(txt, gregexpr("[A-Za-z][A-Za-z0-9_.]*", txt))[[1]])
  e <- tryCatch(parse_safe(txt, grep(PARAM_NAME, w, value = TRUE)), error = function(err) bad(sub(" Allowed variables:.*$", "", conditionMessage(err))))
  tryCatch(mp_of(e, all.vars(e), laurent = TRUE), error = function(err) bad(sprintf("'%s' cannot be used with letters.", txt)))
  e
}

# En fordeling ud fra felternes tekst. letters = TRUE: et felt må indeholde bogstaver, og så er resultatet
# list(kind = "sym", dist, E = udtrykkene). Med tal overalt er det list(kind = "dist", dist, P) som altid
read_dist <- function(dist, raw, letters = FALSE, spec = dist_spec(dist)) {
  txt <- if (letters) lapply(raw, function(t) if (is.character(t)) param_norm(t) else t)
  sym <- vapply(txt, function(t) is.character(t) && param_has_letter(t), TRUE)
  if (!any(sym)) return(list(kind = "dist", dist = dist, P = parse_params(spec, raw)))
  E <- lapply(setNames(names(spec$params), names(spec$params)), function(nm) {
    if (sym[[nm]]) param_expr(txt[[nm]], spec$params[[nm]]$label) else parse_params(list(params = spec$params[nm]), raw[nm])[[1]]
  })
  list(kind = "sym", dist = dist, E = E)
}

# Regning -----------------------------------------------------------------------------------------------

lp_num <- function(k, L) mp_const(k, length(L))
lp_scale <- function(a, k) if (k == 0) c() else a * k
lp_pow <- function(a, n, nv) Reduce(mp_mul, rep(list(a), n), mp_const(1, nv))
lp_exps <- function(k) as.integer(strsplit(k, ",")[[1]])
# Små afrundingsfejl væk, så led, der går ud med hinanden, forsvinder
lp_clean <- function(a) {
  if (!length(a)) return(c())
  a <- vapply(a, snap, 0, tol = 1e-10)
  a <- a[abs(a) > 1e-10]
  if (length(a)) a else c()
}
lp_eval <- function(a, vals) sum(vapply(names(a), function(k) a[[k]] * prod(unlist(vals)^lp_exps(k)), 0))
lp_same <- function(a, b) !length(lp_clean(mp_add(a, lp_scale(b, -1))))

# Visning ------------------------------------------------------------------------------------------------

param_tex <- function(l, k = 1) {
  if (l == "sigma2") return(sprintf("\\sigma^{%d}", 2 * k))
  base <- sub("[0-9]$", "", l); i <- sub("^[a-z]+", "", l)
  paste0(if (base %in% PARAM_GREEK) paste0("\\", base) else base, if (nzchar(i)) sprintf("_{%s}", i), if (k != 1) sprintf("^{%d}", k))
}
param_txt <- function(l) if (l == "sigma2") "σ²" else { g <- match(sub("[0-9]$", "", l), PARAM_GREEK); if (is.na(g)) l else sub("^[a-z]+", names(PARAM_GREEK)[g], l) }

# Leddene, ordnet efter samlet grad og derefter største potens af første bogstav (a² + ab + b²). Begynder summen med minus, flyttes et positivt led frem
lp_order <- function(a) {
  E <- do.call(rbind, lapply(names(a), lp_exps))
  a <- a[do.call(order, c(list(rowSums(E)), lapply(seq_len(ncol(E)), function(j) -abs(E[, j]))))]
  if (a[1] < 0 && any(a > 0)) a <- c(a[which(a > 0)[1]], a[-which(a > 0)[1]])
  a
}
frac_parts <- function(v) { f <- as_fraction(abs(v)); if (is.null(f)) c(abs(v), 1) else f }
# Ét led uden fortegn: brøken med de positive potenser i tælleren og de negative i nævneren
lp_mono_tex <- function(cf, p, L, top = "") {
  f <- frac_parts(cf); part <- function(i, s) vapply(i, function(j) param_tex(L[j], s * p[j]), "")
  # Et bogstavnavn som \mu skal skilles fra et følgende bogstav: \mu a, men \mu\sigma
  glue <- function(x) Reduce(function(l, r) paste0(l, if (grepl("\\\\[a-z]+$", l) && grepl("^[a-z]", r)) " ", r), x, "")
  num <- glue(c(if (f[1] != 1) fmt(f[1]), part(which(p > 0), 1), top)); den <- glue(c(if (f[2] != 1) fmt(f[2]), part(which(p < 0), -1)))
  if (!nzchar(num)) num <- "1"
  if (nzchar(den)) sprintf("\\frac{%s}{%s}", num, den) else num
}
signed_sum <- function(cf, body) {
  if (!length(cf)) return("0")
  paste(c(paste0(if (cf[1] < 0) "-", body[1]), paste(ifelse(cf[-1] < 0, "-", "+"), body[-1])[seq_along(cf[-1])]), collapse = " ")
}
# facs: faktorer, der sættes uden for, når de går op, fx (1 - p) og (b - a) (se param_factors)
lp_tex <- function(a, L, facs = list()) {
  a <- lp_clean(a)
  if (!length(a)) return("0")
  a <- lp_order(a)
  plain <- function(a) signed_sum(a, vapply(names(a), function(k) lp_mono_tex(a[[k]], lp_exps(k), L), ""))
  # Har alle led den samme nævner, skrives én brøk: (a + b)/2
  joined <- function(a) {
    E <- lapply(names(a), lp_exps); q <- vapply(a, function(v) frac_parts(v)[2], 0)
    low <- unique(lapply(E, pmin, 0)); d <- if (length(unique(q)) == 1 && length(low) == 1) setNames(1 / q[[1]], mp_key(low[[1]]))
    if (length(a) == 1 || is.null(d) || (q[[1]] == 1 && all(low[[1]] == 0))) return(plain(a))
    sub("^\\\\frac\\{1\\}", paste0("\\\\frac{", gsub("\\", "\\\\", plain(mp_mul(a, mp_inv(d))), fixed = TRUE), "}"), plain(d))
  }
  if (length(a) == 1 || !length(facs)) return(joined(a))
  lo <- apply(do.call(rbind, lapply(names(a), lp_exps)), 2, min)
  shift <- function(a, by) setNames(a, vapply(names(a), function(k) mp_key(lp_exps(k) + by), ""))
  rest <- shift(a, -lo); top <- ""
  for (f in facs) {
    n <- 0
    while (length(rest) > 1 && !is.null(q <- lp_divide(rest, f))) { rest <- lp_clean(q); n <- n + 1 }
    if (n) top <- paste0(top, sprintf("(%s)", f$tex), if (n > 1) sprintf("^{%d}", n))
  }
  if (!nzchar(top)) return(joined(a))
  # Resten med hele tal i parentesen og brøken udenfor
  rest <- lp_order(rest)
  F <- vapply(rest, frac_parts, c(0, 0)); den <- Reduce(function(x, y) x * y / gcd(x, y), F[2, ])
  k <- sign(rest[[1]]) * int_gcd(round(rest * den)) / den
  if (length(rest) > 1) top <- paste0(top, sprintf("(%s)", plain(rest / k))) else lo <- lo + lp_exps(names(rest))
  # (1 - p) alene skrives uden parentes
  if (abs(k) == 1 && !any(lo > 0) && length(rest) == 1 && grepl("^\\([^()]*\\)$", top)) top <- gsub("^\\(|\\)$", "", top)
  paste0(if (k < 0) "-", lp_mono_tex(k, lo, L, top))
}
# a/(f$lead - f$root) som polynomium i bogstavet f$t, eller NULL, når divisionen ikke går op
lp_divide <- function(a, f) {
  nv <- length(lp_exps(names(a)[1])); q <- c()
  repeat {
    d <- vapply(names(a), function(k) lp_exps(k)[f$t], 0L)
    if (!length(a)) return(q)
    if (max(d) < 1) return(NULL)
    top <- a[d == max(d)]
    down <- mp_mul(top, setNames(f$sign, mp_key(replace(integer(nv), f$t, -1L))))
    q <- mp_add(q, down); a <- lp_clean(mp_add(a, lp_scale(mp_mul(down, f$poly), -1)))
  }
}
# Faktorerne, der er naturlige for fordelingerne: 1 - p for en sandsynlighed og b - a for Uniform(a, b)
param_factors <- function(dists, L) {
  one <- function(e) if (length(w <- all.vars(e)) == 1) match(w, L) else NA
  out <- list()
  for (d in Filter(function(d) d$kind == "sym", dists)) {
    p <- one(d$E[["p"]] %||% 0)
    if (!is.na(p)) out[[L[p]]] <- list(t = p, sign = -1, poly = mp_of(call("-", 1, as.name(L[p])), L), tex = sprintf("1 - %s", param_tex(L[p])))
    if (d$dist == "uniform" && is.symbol(d$E$a) && is.symbol(d$E$b) && !identical(d$E$a, d$E$b)) {
      a <- as.character(d$E$a); b <- as.character(d$E$b)
      out[[paste(a, b)]] <- list(t = match(b, L), sign = 1, poly = mp_of(call("-", as.name(b), as.name(a)), L), tex = sprintf("%s - %s", param_tex(b), param_tex(a)))
    }
  }
  unname(out)
}
# Som R-kode: 2/lambda^3, b^3/12, 4/(lambda^2*theta)
lp_r <- function(a, L) {
  a <- lp_clean(a)
  if (!length(a)) return("0")
  a <- lp_order(a)
  body <- vapply(names(a), function(k) {
    p <- lp_exps(k); f <- frac_parts(a[[k]])
    part <- function(i, s) vapply(i, function(j) paste0(L[j], if (s * p[j] != 1) paste0("^", s * p[j])), "")
    num <- c(if (f[1] != 1) rnum(f[1]), part(which(p > 0), 1)); den <- c(if (f[2] != 1) rnum(f[2]), part(which(p < 0), -1))
    paste0(if (length(num)) paste(num, collapse = "*") else "1", if (length(den)) sprintf(if (length(den) > 1) "/(%s)" else "/%s", paste(den, collapse = "*")))
  }, "")
  signed_sum(a, body)
}

# Gyldige værdier -----------------------------------------------------------------------------------------

# Parametrene i fordelingen med tal sat ind for bogstaverne
param_values <- function(d, vals) lapply(d$E, function(e) as.numeric(eval(e, as.list(vals), baseenv())))
# Betingelserne på bogstaverne: list(tex, txt, ok = funktion af værdierne). Kun felter med bogstaver
param_conditions <- function(dists) {
  out <- list()
  add <- function(tex, txt, ok) if (!tex %in% vapply(out, `[[`, "", "tex")) out[[length(out) + 1]] <<- list(tex = tex, txt = txt, ok = ok)
  for (d in Filter(function(d) d$kind == "sym", dists)) local({
    d0 <- d; spec <- dist_spec(d$dist)
    for (nm in names(d$E)) local({
      n0 <- nm; e <- d0$E[[nm]]; L <- all.vars(e)
      if (!length(L)) return()
      m <- mp_of(e, L, laurent = TRUE); val <- function(v) param_values(d0, v)[[n0]]
      # Et positivt tal gange et enkelt bogstav (evt. 1/θ): betingelsen skrives for bogstavet selv
      simple <- length(L) == 1 && length(m) == 1 && m > 0 && lp_exps(names(m)) %in% c(-1, 1)
      x <- if (simple && !(spec$params[[nm]]$type %in% c("prob", "int") && !is.symbol(e))) c(param_tex(L), param_txt(L)) else c(lp_tex(m, L), paste(deparse(e), collapse = ""))
      switch(spec$params[[nm]]$type,
        prob = add(sprintf("0 < %s < 1", x[1]), sprintf("0 < %s < 1", x[2]), function(v) val(v) > 0 && val(v) < 1),
        pos = add(sprintf("%s > 0", x[1]), sprintf("%s > 0", x[2]), function(v) val(v) > 0),
        int = add(sprintf("%s \\in \\{1, 2, \\ldots\\}", x[1]), sprintf("%s = 1, 2, …", x[2]), function(v) val(v) >= 1 && val(v) == round(val(v))))
    })
    if (d0$dist == "uniform") {
      s <- function(e) if (is.numeric(e)) c(fmt(e), fmt_txt(e)) else c(lp_tex(mp_of(e, all.vars(e), laurent = TRUE), all.vars(e)), paste(deparse(e), collapse = ""))
      a <- s(d0$E$a); b <- s(d0$E$b)
      ok <- function(v) { q <- param_values(d0, v); q$a < q$b }
      # b - a = kθ med k > 0: betingelsen er θ > 0
      L <- unique(unlist(lapply(d0$E, all.vars))); w <- lp_clean(mp_of(call("-", d0$E$b, d0$E$a), L, laurent = TRUE))
      if (length(L) == 1 && length(w) == 1 && w > 0 && names(w) == "1") add(sprintf("%s > 0", param_tex(L)), sprintf("%s > 0", param_txt(L)), ok)
      else add(sprintf("%s < %s", a[1], b[1]), sprintf("%s < %s", a[2], b[2]), ok)
    }
  })
  out
}
params_ok <- function(cond, vals) all(vapply(cond, function(x) isTRUE(x$ok(vals)), TRUE))

# n tilfældige, gyldige værdisæt (samme hver gang: appen er deterministisk, og sidens øvrige tilfældige tal røres ikke)
param_samples <- function(L, cond, n = 5) {
  old <- get0(".Random.seed", globalenv(), inherits = FALSE)
  on.exit(if (is.null(old)) suppressWarnings(rm(".Random.seed", envir = globalenv())) else assign(".Random.seed", old, globalenv()))
  set.seed(1)
  out <- list()
  for (i in seq_len(20000)) {
    draw <- function(l) switch(sample(3, 1), runif(1, 0.05, 0.95), runif(1, 0.3, 3), sample(6, 1))
    v <- setNames(lapply(L, draw), L)
    if (params_ok(cond, v)) out[[length(out) + 1]] <- v
    if (length(out) == n) return(out)
  }
  stop(sprintf("There are no valid values of the parameters: %s is needed.", paste(vapply(cond, `[[`, "", "txt"), collapse = ", ")), call. = FALSE)
}
# Et pænt værdisæt til kontrollen: 1, når det er gyldigt (λ = 1), ellers fx p = 1/2 eller n = 2
param_nice <- function(L, cond, fallback) {
  for (t in list(1, 0.5, 2)) for (shift in c(0, 1)) {
    v <- setNames(lapply(seq_along(L), function(i) t + shift * (i - 1)), L)
    if (params_ok(cond, v)) return(v)
  }
  fallback
}
# Feltet "Value of the parameter": "λ = 2", "lambda = 2, theta = 3" eller kun tallet, når der er ét bogstav
read_param_values <- function(txt, L, cond) {
  txt <- param_norm(trimws(txt %||% ""))
  if (!nzchar(txt)) return(NULL)
  if (!grepl("=", txt, fixed = TRUE) && length(L) == 1) txt <- paste(L, "=", txt)
  kv <- lapply(Filter(nzchar, trimws(strsplit(txt, "[;,]")[[1]])), function(p) trimws(strsplit(p, "=", fixed = TRUE)[[1]]))
  if (any(lengths(kv) != 2)) stop("Value of the parameter: write e.g. λ = 2, or λ = 2, θ = 3.", call. = FALSE)
  nm <- vapply(kv, `[[`, "", 1)
  if (length(u <- setdiff(nm, L))) stop(sprintf("Value of the parameter: %s is not a parameter here.", u[1]), call. = FALSE)
  if (length(u <- setdiff(L, nm))) stop(sprintf("Value of the parameter: write a value for %s too.", paste(vapply(u, param_txt, ""), collapse = " and ")), call. = FALSE)
  v <- lapply(kv[match(L, nm)], function(p) parse_num(p[2], sprintf("The value of %s", param_txt(p[1]))))
  names(v) <- L
  if (!params_ok(cond, v)) stop(sprintf("Value of the parameter: %s is needed.", paste(vapply(cond, `[[`, "", "txt"), collapse = ", ")), call. = FALSE)
  v
}
vals_tex <- function(v) paste(sprintf("%s = %s", vapply(names(v), param_tex, ""), vapply(v, val_tex, "")), collapse = ",\\ ")
