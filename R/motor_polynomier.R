# Polynomier i flere stokastiske variable og deres middelværdi ------------------------------
#
# Bruges til Cov og Var af udtryk som X - Y^2 (kapitel 5), til estimatorer (kapitel 8) og i
# multiple choice-tjekket. For uafhængige variable er E[XᵏYʲ] = E[Xᵏ]E[Yʲ], så middelværdien
# af et polynomium kan regnes eksakt ud fra momenterne E[Xᵏ].

# Polynomier i flere variable: navngiven vektor, navnet er eksponenterne "i,j,k", værdien er koefficienten
mp_key <- function(p) paste(p, collapse = ",")

mp_const <- function(k, nv) setNames(k, mp_key(rep(0, nv)))

mp_clean <- function(a) { a <- a[abs(a) > 1e-14]; if (!length(a)) a <- c(); a }

mp_add <- function(a, b) {
  keys <- union(names(a), names(b))
  out <- vapply(keys, function(k) (if (k %in% names(a)) a[[k]] else 0) + (if (k %in% names(b)) b[[k]] else 0), 0)
  mp_clean(out)
}

mp_mul <- function(a, b) {
  out <- c()
  for (ka in names(a)) for (kb in names(b)) {
    k <- mp_key(as.integer(strsplit(ka, ",")[[1]]) + as.integer(strsplit(kb, ",")[[1]]))
    out <- mp_add(out, setNames(a[[ka]] * b[[kb]], k))
  }
  out
}

# laurent = TRUE: potenserne må være negative, og der må divideres med ét led, fx 2/lambda^3 (R/motor_parametre.R)
mp_inv <- function(m) setNames(1 / m[[1]], mp_key(-as.integer(strsplit(names(m), ",")[[1]])))
mp_of <- function(e, vars, laurent = FALSE) {
  nv <- length(vars)
  e <- strip_paren(e)
  if (is.numeric(e)) return(mp_const(e, nv))
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (nm == "pi") return(mp_const(pi, nv))
    i <- match(nm, vars)
    if (is.na(i)) stop(sprintf("Unknown name '%s'.", nm), call. = FALSE)
    p <- rep(0, nv); p[i] <- 1
    return(setNames(1, mp_key(p)))
  }
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  rec <- function(x) mp_of(x, vars, laurent)
  num <- function(m) if (all(names(m) == mp_key(rep(0, nv)))) sum(m) else NULL
  switch(f,
    "+" = if (length(a) == 1) rec(a[[1]]) else mp_add(rec(a[[1]]), rec(a[[2]])),
    "-" = if (length(a) == 1) -rec(a[[1]]) else mp_add(rec(a[[1]]), -rec(a[[2]])),
    "*" = mp_mul(rec(a[[1]]), rec(a[[2]])),
    "/" = {
      if (laurent && length(d <- rec(a[[2]])) == 1) return(mp_mul(rec(a[[1]]), mp_inv(d)))
      d <- num(rec(a[[2]])); if (is.null(d) || d == 0) stop("You may only divide by a number.", call. = FALSE)
      rec(a[[1]]) / d
    },
    "^" = {
      n <- num(rec(a[[2]]))
      if (laurent && !is.null(n) && n < 0 && n == round(n) && length(b <- rec(a[[1]])) == 1) return(Reduce(mp_mul, rep(list(mp_inv(b)), -n)))
      if (is.null(n) || n < 0 || abs(n - round(n)) > 1e-12) stop("Powers must be integers ≥ 0, e.g. y^2.", call. = FALSE)
      out <- mp_const(1, nv); b <- rec(a[[1]])
      for (k in seq_len(round(n))) out <- mp_mul(out, b)
      out
    },
    stop(sprintf("U and V must be polynomials in the variables (only +, −, ·, / with numbers and powers). '%s' is not allowed here.", f), call. = FALSE))
}

mp_deg <- function(m) if (!length(m)) 0 else max(vapply(names(m), function(k) sum(as.integer(strsplit(k, ",")[[1]])), 0))

# Polynomiet som TeX med store bogstaver, fx "X^{2} - Y^{4}"
mp_tex <- function(m, VARS) {
  if (!length(m)) return("0")
  keys <- names(m)
  out <- ""
  for (k in keys) {
    p <- as.integer(strsplit(k, ",")[[1]]); cf <- m[[k]]
    mon <- paste(vapply(seq_along(p), function(i) if (p[i] == 0) "" else if (p[i] == 1) VARS[i] else sprintf("%s^{%d}", VARS[i], p[i]), ""), collapse = "")
    mag <- if (nzchar(mon) && abs(abs(cf) - 1) < 1e-12) "" else ptex(abs(cf))
    term <- paste0(mag, mon)
    out <- if (!nzchar(out)) paste0(if (cf < 0) "-" else "", term) else paste(out, if (cf < 0) "-" else "+", term)
  }
  out
}

# E[ ] af et polynomium ud fra momenterne E[X^k] (uafhængige variable). Giver list(value, tex)
mp_expect <- function(m, mom, VARS) {
  if (!length(m)) return(list(value = 0, tex = "0"))
  val <- 0; terms <- character()
  for (k in names(m)) {
    p <- as.integer(strsplit(k, ",")[[1]]); cf <- m[[k]]
    fac <- prod(vapply(seq_along(p), function(i) if (p[i] == 0) 1 else mom[[i]](p[i]), 0))
    val <- val + cf * fac
    mons <- vapply(seq_along(p), function(i) if (p[i] == 0) "" else if (p[i] == 1) sprintf("E[%s]", VARS[i]) else sprintf("E[%s^{%d}]", VARS[i], p[i]), "")
    mons <- mons[nzchar(mons)]
    body <- if (length(mons)) paste(mons, collapse = "") else ""
    mag <- if (nzchar(body) && abs(abs(cf) - 1) < 1e-12) "" else ptex(abs(cf))
    terms <- c(terms, paste0(if (cf < 0) "- " else if (length(terms)) "+ " else "", mag, body))
  }
  list(value = val, tex = paste(terms, collapse = " "))
}

# Lineær: U = a X + b Y + c. Giver c(c, a, b) eller NULL
mp_linear <- function(m, nv) {
  if (mp_deg(m) > 1) return(NULL)
  get <- function(p) { k <- mp_key(p); if (k %in% names(m)) m[[k]] else 0 }
  c(get(rep(0, nv)), vapply(seq_len(nv), function(i) { p <- rep(0, nv); p[i] <- 1; get(p) }, 0))
}
