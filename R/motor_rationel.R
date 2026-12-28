# Symbolsk regning i én parameter (fx p) i base R ---------------------------------------------------
#
# Bruges af Markovkæder, når overgangsmatricen indeholder en parameter. To slags objekter:
#   ip: et polynomium med heltalskoefficienter, som en vektor fra laveste grad, fx 1 + p + p² = c(1, 1, 1)
#   rp: et polynomium med brøkkoefficienter, list(c = ip, d = positivt heltal), dvs. c(p)/d
# Brøker af polynomier (rf = list(n = ip, d = ip)) er løsningerne af ligningssystemer. De findes med
# Cramers regel, hvor determinanterne regnes med Bareiss' algoritme (alle divisioner går op), og
# forkortes med største fælles divisor (pseudo-rester). Alt regnes eksakt med heltal, så længe tallene
# er under 2^52; ellers gives en fejl, og siden regner kun med tal. Faktoriseringen finder pᵏ og
# faktorer med rationale rødder (a + bp); resten står som ét polynomium.

RP_MAX <- 2^52

# Heltalspolynomier --------------------------------------------------------------------------------

ip_trim <- function(x) {
  x[abs(x) < 0.5] <- 0
  while (length(x) > 1 && x[length(x)] == 0) x <- x[-length(x)]
  if (any(abs(x) > RP_MAX)) stop("The numbers are too large to compute exactly with the parameter.", call. = FALSE)
  x
}
ip_deg <- function(x) if (all(x == 0)) -1L else length(ip_trim(x)) - 1L
ip_lc <- function(x) { x <- ip_trim(x); x[length(x)] }
ip_is_zero <- function(x) all(x == 0)
ip_add <- function(a, b) {
  n <- max(length(a), length(b))
  ip_trim(c(a, rep(0, n - length(a))) + c(b, rep(0, n - length(b))))
}
ip_neg <- function(a) -a
ip_sub <- function(a, b) ip_add(a, -b)
ip_mul <- function(a, b) {
  out <- rep(0, length(a) + length(b) - 1)
  for (i in seq_along(a)) if (a[i] != 0) out[i:(i + length(b) - 1)] <- out[i:(i + length(b) - 1)] + a[i] * b
  ip_trim(out)
}
int_gcd <- function(v) {
  v <- abs(v[v != 0])
  if (!length(v)) return(0)
  Reduce(gcd, v)
}
ip_content <- function(x) int_gcd(x)
ip_prim <- function(x) {
  x <- ip_trim(x)
  if (ip_is_zero(x)) return(0)
  x <- x / ip_content(x)
  if (ip_lc(x) < 0) -x else x
}
ip_eval <- function(x, v) sum(x * v^(seq_along(x) - 1))

# a/b, når divisionen går op (fx i Bareiss og efter en fælles divisor). Ellers en fejl
ip_divexact <- function(a, b) {
  a <- ip_trim(a); b <- ip_trim(b)
  if (ip_is_zero(b)) stop("Division by the zero polynomial.", call. = FALSE)
  da <- ip_deg(a); db <- ip_deg(b)
  if (da < db) { if (ip_is_zero(a)) return(0); stop("Polynomial division does not go up.", call. = FALSE) }
  q <- rep(0, da - db + 1); r <- a
  for (k in (da - db):0) {
    co <- r[k + db + 1] / b[db + 1]
    if (abs(co - round(co)) > 1e-9) stop("Polynomial division does not go up.", call. = FALSE)
    co <- round(co); q[k + 1] <- co
    if (co != 0) r[(k + 1):(k + db + 1)] <- r[(k + 1):(k + db + 1)] - co * b
  }
  if (!ip_is_zero(ip_trim(r))) stop("Polynomial division does not go up.", call. = FALSE)
  ip_trim(q)
}

# Pseudo-resten af a ved division med b (ganget op, så alt forbliver heltal), gjort primitiv
ip_prem <- function(a, b) {
  a <- ip_trim(a); b <- ip_trim(b); db <- ip_deg(b)
  while (!ip_is_zero(a) && ip_deg(a) >= db) {
    k <- ip_deg(a) - db
    a <- ip_sub(a * ip_lc(b), c(rep(0, k), b * ip_lc(a)))
    if (!ip_is_zero(a)) a <- ip_trim(a / ip_content(a))
  }
  a
}
ip_gcd <- function(a, b) {
  a <- ip_prim(a); b <- ip_prim(b)
  if (ip_is_zero(a)) return(b)
  if (ip_is_zero(b)) return(a)
  while (!ip_is_zero(b)) { r <- ip_prem(a, b); a <- b; b <- if (ip_is_zero(r)) 0 else ip_prim(r) }
  ip_prim(a)
}

# Polynomiet som TeX, fra laveste grad: 1 + p + p^{2}, 1 - 2p
ip_tex <- function(x, v) {
  x <- ip_trim(x)
  terms <- character()
  for (i in seq_along(x)) {
    co <- x[i]; if (co == 0) next
    k <- i - 1
    mono <- if (k == 0) "" else if (k == 1) v else sprintf("%s^{%d}", v, k)
    a <- abs(co)
    body <- if (k == 0) fmt(a) else if (a == 1) mono else paste0(fmt(a), mono)
    terms <- c(terms, if (!length(terms)) (if (co < 0) paste0("-", body) else body) else paste(if (co < 0) "-" else "+", body))
  }
  if (!length(terms)) "0" else paste(terms, collapse = " ")
}

# Polynomiet som R-kode, fx 1 + p + p^2
ip_r <- function(x, v) {
  t <- ip_tex(x, v)
  t <- gsub("\\^\\{([0-9]+)\\}", "^\\1", t)
  gsub("([0-9])([a-zA-Z])", "\\1*\\2", t)
}

# Faktorisering: fortegn og tal, pᵏ, lineære faktorer a + bp med rationale rødder (med multiplicitet) og en rest
ip_factor <- function(x) {
  x <- ip_trim(x)
  if (ip_is_zero(x)) return(list(k = 0, pk = 0, lin = list(), rest = 0))
  cst <- ip_content(x) * sign(ip_lc(x)); x <- x / cst
  pk <- 0
  while (length(x) > 1 && x[1] == 0) { x <- x[-1]; pk <- pk + 1 }
  divisors <- function(n) { n <- abs(n); if (n == 0) return(1); d <- seq_len(min(n, 10000)); d[n %% d == 0] }
  lin <- list()
  repeat {
    d <- ip_deg(x); if (d < 1) break
    found <- FALSE
    for (u in divisors(x[1])) for (w in divisors(x[d + 1])) for (s in c(1, -1)) {
      # Rod p = s·u/w: w^d f(s u / w) = Σ c_i (s u)^i w^(d−i)
      if (!found && sum(x * (s * u)^(0:d) * w^(d - 0:d)) == 0) {
        f <- c(-s * u, w)                       # w p − s u
        x <- ip_divexact(x, f)
        if (f[1] < 0) { f <- -f; cst <- -cst }  # skrevet med positivt konstantled: 1 − p
        lin[[length(lin) + 1]] <- f
        found <- TRUE
      }
    }
    if (!found) break
  }
  if (x[1] < 0) { x <- -x; cst <- -cst }
  list(k = cst, pk = pk, lin = lin, rest = x)
}

# Faktoriseret form som TeX, fx 2p(1 - p)(1 + p)
ip_factor_tex <- function(x, v) {
  f <- ip_factor(x)
  if (identical(f$k, 0)) return("0")
  parts <- character()
  if (f$pk == 1) parts <- c(parts, v) else if (f$pk > 1) parts <- c(parts, sprintf("%s^{%d}", v, f$pk))
  keys <- vapply(f$lin, function(l) paste(l, collapse = ","), "")
  for (kk in unique(keys)) {
    m <- sum(keys == kk); l <- f$lin[[match(kk, keys)]]
    parts <- c(parts, sprintf("(%s)%s", ip_tex(l, v), if (m > 1) sprintf("^{%d}", m) else ""))
  }
  rest <- ip_trim(f$rest)
  if (!(length(rest) == 1 && rest == 1)) {
    parts <- c(parts, if (length(parts) || abs(f$k) != 1) sprintf("(%s)", ip_tex(rest, v)) else ip_tex(rest, v))
  }
  k <- abs(f$k)
  lead <- if (!length(parts)) fmt(k) else if (k == 1) "" else fmt(k)
  # En enkelt faktor uden andet står uden parentes: 1 + p + p^{2}, 1 + 2p
  if (length(parts) == 1 && k == 1 && f$pk == 0 && grepl("^\\(.*\\)$", parts) && !grepl(")(", parts, fixed = TRUE)) {
    parts <- sub("^\\((.*)\\)$", "\\1", parts)
  }
  paste0(if (f$k < 0) "-" else "", lead, paste(parts, collapse = ""))
}

# Polynomier med brøkkoefficienter (rp) ------------------------------------------------------------

rp_norm <- function(x) {
  cc <- ip_trim(x$c); d <- x$d
  if (d < 0) { cc <- -cc; d <- -d }
  if (ip_is_zero(cc)) return(list(c = 0, d = 1))
  g <- gcd(ip_content(cc), d)
  list(c = cc / g, d = d / g)
}
rp_const <- function(q) {
  if (abs(q - round(q)) < 1e-12) return(list(c = round(q), d = 1))
  f <- as_fraction(q, 100000, 1e-12)
  if (is.null(f)) stop(sprintf("The number %s cannot be written as a fraction, so it cannot be used with the parameter.", fmt_txt(q)), call. = FALSE)
  rp_norm(list(c = f[1], d = f[2]))
}
rp_var <- function() list(c = c(0, 1), d = 1)
rp_add <- function(a, b) rp_norm(list(c = ip_add(a$c * b$d, b$c * a$d), d = a$d * b$d))
rp_sub <- function(a, b) rp_add(a, list(c = -b$c, d = b$d))
rp_mul <- function(a, b) rp_norm(list(c = ip_mul(a$c, b$c), d = a$d * b$d))
rp_is_zero <- function(a) ip_is_zero(a$c)
rp_eval <- function(a, v) ip_eval(a$c, v) / a$d
rp_is_const <- function(a) ip_deg(a$c) <= 0

# Et udtryk (fx (1-p)/2, p^2, 2*p*(1-p)) som polynomium i v. Kun division med tal
rp_of <- function(e, v) {
  if (is.numeric(e)) return(rp_const(e))
  if (is.symbol(e)) {
    if (identical(as.character(e), v)) return(rp_var())
    stop(sprintf("Only the parameter %s may be a letter in the matrix.", v), call. = FALSE)
  }
  f <- as.character(e[[1]])
  args <- as.list(e)[-1]
  switch(f,
    "(" = rp_of(args[[1]], v),
    "+" = if (length(args) == 1) rp_of(args[[1]], v) else rp_add(rp_of(args[[1]], v), rp_of(args[[2]], v)),
    "-" = if (length(args) == 1) rp_sub(rp_const(0), rp_of(args[[1]], v)) else rp_sub(rp_of(args[[1]], v), rp_of(args[[2]], v)),
    "*" = rp_mul(rp_of(args[[1]], v), rp_of(args[[2]], v)),
    "/" = {
      den <- rp_of(args[[2]], v)
      if (!rp_is_const(den) || rp_is_zero(den)) stop(sprintf("A probability with %s must be a polynomial in %s (divide only by numbers).", v, v), call. = FALSE)
      rp_mul(rp_of(args[[1]], v), list(c = den$d, d = den$c[1]) |> rp_norm())
    },
    "^" = {
      k <- args[[2]]
      if (!is.numeric(k) || k < 0 || k != round(k)) stop(sprintf("A power of %s must be a whole number, e.g. %s^2 (a polynomial).", v, v), call. = FALSE)
      out <- rp_const(1); b <- rp_of(args[[1]], v)
      for (i in seq_len(k)) out <- rp_mul(out, b)
      out
    },
    stop(sprintf("A probability with %s must be a polynomial in %s, e.g. 1 - p or p^2/2.", v, v), call. = FALSE))
}

# rp som TeX, fx \frac{1}{2} - \frac{1}{2}p
rp_tex <- function(a, v) {
  a <- rp_norm(a)
  if (a$d == 1) return(ip_tex(a$c, v))
  terms <- character()
  for (i in seq_along(a$c)) {
    co <- a$c[i]; if (co == 0) next
    k <- i - 1
    mono <- if (k == 0) "" else if (k == 1) v else sprintf("%s^{%d}", v, k)
    g <- gcd(abs(co), a$d); nn <- abs(co) / g; dd <- a$d / g
    num <- if (dd == 1) (if (nn == 1 && k > 0) "" else fmt(nn)) else sprintf("\\frac{%s}{%s}", fmt(nn), fmt(dd))
    body <- paste0(num, mono)
    terms <- c(terms, if (!length(terms)) (if (co < 0) paste0("-", body) else body) else paste(if (co < 0) "-" else "+", body))
  }
  paste(terms, collapse = " ")
}
# Som koefficient foran en ukendt: (1 - p)\,t_0, p\,t_1, \frac{1}{2}\,t_2
rp_coef_tex <- function(a, v) {
  t <- rp_tex(a, v)
  n_terms <- sum(a$c != 0)
  if (n_terms > 1) sprintf("(%s)", t) else t
}

# Brøker af polynomier (rf) og ligningssystemer ---------------------------------------------------

rf_reduce <- function(n, d) {
  g <- ip_gcd(n, d)
  if (!(length(g) == 1 && g == 1) && !ip_is_zero(g)) { n <- ip_divexact(n, g); d <- ip_divexact(d, g) }
  if (ip_lc(d) < 0) { n <- -n; d <- -d }
  k <- gcd(ip_content(n), ip_content(d))
  if (k > 1) { n <- n / k; d <- d / k }
  list(n = ip_trim(n), d = ip_trim(d))
}
rf_eval <- function(f, v) ip_eval(f$n, v) / ip_eval(f$d, v)
rf_inv <- function(f) rf_reduce(f$d, f$n)
rf_expanded_tex <- function(f, v) {
  if (length(f$d) == 1 && f$d == 1) return(ip_tex(f$n, v))
  sprintf("\\frac{%s}{%s}", ip_tex(f$n, v), ip_tex(f$d, v))
}
rf_tex <- function(f, v) {
  if (length(f$d) == 1 && f$d == 1) return(ip_factor_tex(f$n, v))
  n <- ip_factor_tex(f$n, v)
  neg <- startsWith(n, "-")
  sprintf("%s\\frac{%s}{%s}", if (neg) "-" else "", sub("^-", "", n), ip_factor_tex(f$d, v))
}

# Determinanten af en kvadratisk matrix af heltalspolynomier (liste-matrix) med Bareiss' algoritme
ip_det <- function(M) {
  n <- nrow(M)
  if (n == 0) return(1)
  sgn <- 1; prev <- 1
  for (k in seq_len(n - 1)) {
    if (ip_is_zero(M[[k, k]])) {
      sw <- which(vapply((k + 1):n, function(i) !ip_is_zero(M[[i, k]]), logical(1)))
      if (!length(sw)) return(0)
      i2 <- k + sw[1]
      tmp <- M[k, ]; M[k, ] <- M[i2, ]; M[i2, ] <- tmp; sgn <- -sgn
    }
    for (i in (k + 1):n) for (j in (k + 1):n) {
      M[[i, j]] <- ip_divexact(ip_sub(ip_mul(M[[i, j]], M[[k, k]]), ip_mul(M[[i, k]], M[[k, j]])), prev)
    }
    prev <- M[[k, k]]
  }
  ip_trim(sgn * M[[n, n]])
}

# Løs A x = b, hvor A er en liste-matrix og b en liste af rp. Rækkerne ganges først med fællesnævneren,
# så alt er heltalspolynomier. Giver list(sol = liste af rf (forkortet), raw = liste af rf (uforkortet))
rp_solve <- function(A, b) {
  n <- length(b)
  M <- matrix(list(), n, n); B <- vector("list", n)
  for (i in seq_len(n)) {
    L <- Reduce(function(x, y) x * y / gcd(x, y), c(vapply(seq_len(n), function(j) A[[i, j]]$d, 0), b[[i]]$d))
    for (j in seq_len(n)) M[[i, j]] <- ip_trim(A[[i, j]]$c * (L / A[[i, j]]$d))
    B[[i]] <- ip_trim(b[[i]]$c * (L / b[[i]]$d))
  }
  D <- ip_det(M)
  if (ip_is_zero(D)) stop("The system of equations has no unique solution for a general value of the parameter.", call. = FALSE)
  raw <- lapply(seq_len(n), function(j) { Mj <- M; for (i in seq_len(n)) Mj[[i, j]] <- B[[i]]; list(n = ip_det(Mj), d = D) })
  list(sol = lapply(raw, function(f) rf_reduce(f$n, f$d)), raw = raw)
}

# En formel som TeX med værdien sat ind for v, fx \frac{1 + \left(\frac{1}{2}\right) + …}{…}. v erstattes kun som
# selvstændigt bogstav (ikke inde i \frac)
rf_subst_tex <- function(tex, v, value) {
  rep <- sprintf("\\left(%s\\right)", val_tex(value))
  rep <- gsub("\\", "\\\\", rep, fixed = TRUE)   # backslash skal fordobles i en erstatning
  gsub(sprintf("(?<![\\\\a-zA-Z])%s(?![a-zA-Z])", v), rep, tex, perl = TRUE)
}
