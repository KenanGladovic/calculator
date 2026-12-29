# Numeriske hjælpere --------------------------------------------------------------------------
#
# Numerisk integration med pæne fejlbeskeder, og hændelser i x omsat til intervaller
# (fx "x > 1/2 & x < 3/4" -> (1/2, 3/4)), så P(A) kan regnes som et integral.

# Skiftepunkter for en stykkevis PDF. Mens de er sat, deler integ() integralet op ved dem, så
# integrate() aldrig skal integrere hen over et spring. Sættes med local_integ_breaks() i en solver
INTEG_STATE <- new.env()
INTEG_STATE$breaks <- numeric()
local_integ_breaks <- function(br, envir = parent.frame()) {
  old <- INTEG_STATE$breaks
  INTEG_STATE$breaks <- br
  do.call(on.exit, list(substitute(INTEG_STATE$breaks <- old, list(old = old)), add = TRUE), envir = envir)
}

integ <- function(f, lo, hi) {
  br <- INTEG_STATE$breaks
  br <- br[br > lo & br < hi]
  if (length(br)) {
    ends <- c(lo, sort(unique(br)), hi)
    return(sum(vapply(seq_along(ends)[-1], function(i) integ1(f, ends[i - 1], ends[i]), numeric(1))))
  }
  integ1(f, lo, hi)
}

integ1 <- function(f, lo, hi) {
  r <- tryCatch(integrate(f, lo, hi, subdivisions = 2000L, rel.tol = 1e-10),
                error = function(e) stop(sprintf("The integral could not be computed numerically (%s).", conditionMessage(e)),
                                         call. = FALSE))
  r$value
}

# Momenter kan være uendelige, fx E[Y] for Y = 1 + 1/X. Så vises ∞ i stedet for en fejl.
# Langt ude i halen kan g(x)·f(x) give Inf·0 = NaN (fx e^{2x}·3e^{-3x}); de punkter tæller som 0.
integ_or_inf <- function(f, lo, hi) {
  h <- function(x) { v <- f(x); v[is.nan(v)] <- 0; v }
  tryCatch(integ(h, lo, hi), error = function(e) Inf)
}

# Hændelse som betingelse i x, fx "x > 1/2 & x < 3/4", omsat til intervaller i [lo, hi].
# Grænserne findes på et fint gitter og forfines med bisektion.
event_intervals <- function(cond_text, lo, hi, consts = list()) {
  ev <- make_fun_vars(cond_text, "x", consts)
  test <- function(x) {
    r <- ev(list(x = x))
    if (!is.logical(r)) stop(sprintf("'%s' must be a condition, e.g. x > 1/2 or x <= 1 | x >= 3.", cond_text),
                             call. = FALSE)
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
  sum(vapply(seq_len(nrow(iv)), function(i) if (iv$to[i] > iv$from[i]) integ(f, iv$from[i], iv$to[i]) else 0,
             numeric(1)))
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

# Knæk i |·|: nulpunkterne for argumentet til hver abs() i udtrykkene, inde i (lo, hi).
# Bruges til at dele integraler op, hvor |x| skifter regel (fx ved x = 0 for abs(x))
abs_breaks <- function(exprs, lo, hi, consts = list()) {
  args <- list()
  walk <- function(e) {
    if (!is.call(e)) return()
    if (identical(e[[1]], as.name("abs"))) args[[length(args) + 1]] <<- e[[2]]
    for (k in as.list(e)[-1]) walk(k)
  }
  for (e in exprs) walk(if (is.character(e)) str2lang(e) else e)
  L <- if (is.finite(lo)) lo else -50; H <- if (is.finite(hi)) hi else 50
  xs <- seq(L, H, length.out = 2001)
  out <- numeric()
  for (a in args) {
    g <- make_fun(paste(deparse(a), collapse = ""), "x", consts)
    y <- suppressWarnings(g(xs))
    if (length(y) == 1) y <- rep(y, length(xs))
    out <- c(out, xs[which(y == 0)])
    i <- which(is.finite(y[-1]) & is.finite(y[-length(y)]) & y[-1] * y[-length(y)] < 0)
    out <- c(out, vapply(i, function(k) uniroot(g, c(xs[k], xs[k + 1]), tol = 1e-12)$root, numeric(1)))
  }
  out <- vapply(out, snap, numeric(1))
  sort(unique(out[out > lo & out < hi]))
}
