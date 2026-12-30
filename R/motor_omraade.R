# Områder i planen og itererede integraler ------------------------------------------------
#
# Et område skrives som på eksamen, fx "0 <= y <= x <= 1" eller "x^2 + y^2 <= 1, x >= 0, y >= 0".
# Kæder af uligheder deles op i enkelte uligheder (atomer). Komma, & og "og" betyder "og".
#
# region_pieces() finder grænserne for den indre variabel som funktion af den ydre, sådan som
# man gør i hånden:
#   1. Isolér den indre variabel i hver ulighed (sym_inverse, ét trin ad gangen).
#   2. Ved hver værdi af den ydre variabel er den nedre grænse den største af de nedre grænser
#      og den øvre den mindste af de øvre.
#   3. Hvor to grænser skærer hinanden, skifter det, hvilken der er aktiv. Der deles området op.
# Resultatet er en liste af stykker list(a, b, lo, hi): a ≤ ydre ≤ b og lo(ydre) ≤ indre ≤ hi(ydre).
# Kan en ulighed ikke isoleres, giver region_pieces() NULL, og der regnes kun numerisk.
#
# iter_integral() integrerer et udtryk over stykkerne, indefra og ud, med reglerne fra
# Integraler (ms_integrate). Resultatet tjekkes altid med integrate().

region_norm <- function(text) {
  t <- trimws(text %||% "")
  t <- gsub("≤", "<=", t, fixed = TRUE)
  t <- gsub("≥", ">=", t, fixed = TRUE)
  t <- gsub("&&", "&", t, fixed = TRUE)
  t <- gsub("\\bog\\b", "&", t, perl = TRUE)
  t
}

# Del tekst ved et tegn, men kun uden for parenteser
split_depth0 <- function(text, chars) {
  out <- character(); cur <- ""; depth <- 0
  for (ch in strsplit(text, "")[[1]]) {
    if (ch == "(") depth <- depth + 1
    if (ch == ")") depth <- depth - 1
    if (depth == 0 && ch %in% chars) { out <- c(out, cur); cur <- "" } else cur <- paste0(cur, ch)
  }
  c(out, cur)
}

region_atoms <- function(text, what = "The region") {
  t <- region_norm(text)
  if (!nzchar(t)) stop(sprintf("%s is empty. Write e.g. 0 <= y <= x <= 1.", what), call. = FALSE)
  parts <- trimws(split_depth0(t, c("&", ",")))
  parts <- parts[nzchar(parts)]
  atoms <- list()
  for (p in parts) {
    if (grepl("==|!=|\\|", p)) stop(sprintf("%s: use only <, <=, > and >= (and commas between conditions), not '%s'.", what, p), call. = FALSE)
    ops <- regmatches(p, gregexpr("<=|>=|<|>", p))[[1]]
    sides <- trimws(strsplit(p, "<=|>=|<|>", perl = TRUE)[[1]])
    if (!length(ops) || length(sides) != length(ops) + 1 || any(!nzchar(sides))) {
      stop(sprintf("%s: '%s' must be an inequality, e.g. 0 <= y <= x.", what, p), call. = FALSE)
    }
    ex <- lapply(sides, function(s) tryCatch(parse_safe(s, c("x", "y")), error = function(e) stop(sprintf("%s: %s", what, conditionMessage(e)), call. = FALSE)))
    for (i in seq_along(ops)) atoms <- c(atoms, list(list(l = ex[[i]], op = ops[i], r = ex[[i + 1]])))
  }
  atoms
}

atom_eval <- function(at, x, y) {
  env <- list2env(list(x = x, y = y), parent = baseenv())
  l <- suppressWarnings(eval(at$l, env)); r <- suppressWarnings(eval(at$r, env))
  out <- switch(at$op, "<" = l < r, "<=" = l <= r, ">" = l > r, ">=" = l >= r)
  n <- max(length(x), length(y))
  if (length(out) == 1 && n > 1) out <- rep(out, n)
  out[is.na(out)] <- FALSE
  out
}

region_test <- function(atoms) function(x, y) {
  n <- max(length(x), length(y))
  ok <- rep(TRUE, n)
  for (at in atoms) ok <- ok & atom_eval(at, x, y)
  ok
}

# Uligheder som TeX, i den rækkefølge de blev skrevet. En kæde som 0 <= y <= x <= 1 skrives igen som en kæde
atoms_tex <- function(atoms) {
  op <- c("<" = "<", "<=" = "\\le", ">" = ">", ">=" = "\\ge")
  out <- character()
  for (i in seq_along(atoms)) {
    a <- atoms[[i]]
    chained <- i > 1 && identical(atoms[[i - 1]]$r, a$l)
    if (chained) out[length(out)] <- paste(out[length(out)], op[[a$op]], bound_tex(a$r))
    else out <- c(out, paste(bound_tex(a$l), op[[a$op]], bound_tex(a$r)))
  }
  paste(out, collapse = ",\\; ")
}

# (a)^(1/2) vises som √a, og parenteser om enkeltled fjernes
pretty_bound <- function(e) {
  e <- strip_paren(e)
  if (!is.call(e)) return(e)
  if (is_fn(e, "^") && isTRUE(all.equal(as_num(e[[3]]), 0.5))) return(call("sqrt", pretty_bound(e[[2]])))
  for (i in seq_along(e)[-1]) e[[i]] <- pretty_bound(e[[i]])
  if (is_fn(e, "sqrt")) e[[2]] <- strip_paren(e[[2]])
  # (p/q)/x skrives p/(qx), fx 1/(2x)
  if (is_fn(e, "/") && length(e) == 3) {
    n <- as_num(e[[2]]); r <- if (!is.null(n)) rat(n)
    if (!is.null(r) && r[2] != 1 && !is.null(as_num(e[[2]])) && is.null(as_num(e[[3]]))) {
      return(call("/", r[1], call("*", r[2], e[[3]])))
    }
  }
  e
}

ev_at <- function(e, w, t) {
  if (is.numeric(e)) return(rep(e, length(t)))
  v <- suppressWarnings(tryCatch(eval(e, list2env(setNames(list(t), w), parent = baseenv())),
                                 error = function(err) rep(NA_real_, length(t))))
  if (length(v) == 1) v <- rep(v, length(t))
  v <- as.numeric(v)
  v[!is.finite(v)] <- NA
  v
}

# Alle tal i udtrykkene, så søgeintervallet kan vælges stort nok
expr_numbers <- function(e) {
  if (is.numeric(e)) return(abs(e))
  if (is.call(e)) return(unlist(lapply(as.list(e)[-1], expr_numbers)))
  numeric()
}

# Grænse til TeX: tal som brøk eller kendt konstant, ellers udtrykket
bound_tex <- function(e) {
  if (is.numeric(e)) {
    if (is.infinite(e)) return(if (e > 0) "\\infty" else "-\\infty")
    rc <- recognize_constant(e)
    return(if (is.null(rc)) fmt(e) else rc)
  }
  if ("sqrt" %in% all.names(e)) return(to_tex(e))
  vs <- all.vars(e)
  tryCatch(show_tex(e, if (length(vs)) vs[1] else "x"), error = function(err) to_tex(e))
}

region_pieces <- function(atoms, v, w) {
  test <- region_test(atoms)
  tst <- function(vv, ww) if (v == "y") test(ww, vv) else test(vv, ww)
  cands <- list(); outer <- list()
  for (i in seq_along(atoms)) {
    at <- atoms[[i]]
    hl <- has_var(at$l, v); hr <- has_var(at$r, v)
    if (!hl && !hr) { outer <- c(outer, list(at)); next }
    cs <- tryCatch(if (hl && !hr) sym_inverse(at$l, v, start = at$r) else if (hr && !hl) sym_inverse(at$r, v, start = at$l)
                   else sym_inverse(call("-", at$l, at$r), v, start = 0), error = function(e) list())
    if (!length(cs)) return(NULL)
    for (cd in cs) cands <- c(cands, list(list(atom = i, h = pretty_bound(cd$h))))
  }
  outer_ok <- function(t) {
    ok <- rep(TRUE, length(t))
    for (at in outer) ok <- ok & (if (v == "y") atom_eval(at, t, 0) else atom_eval(at, 0, t))
    ok
  }
  nums <- unlist(lapply(atoms, function(a) c(expr_numbers(a$l), expr_numbers(a$r))))
  R <- max(20, 4 * max(c(0, nums[is.finite(nums)])))
  grid <- sort(unique(c(seq(-R, R, length.out = 8001), seq(-3, 3, by = 0.0025))))
  K <- length(cands)
  H <- matrix(vapply(cands, function(cd) ev_at(cd$h, w, grid), numeric(length(grid))), ncol = K)
  OK <- outer_ok(grid)

  # Skift: hvor to grænser skærer, hvor en grænse holder op med at findes, og hvor en ydre betingelse skifter
  bisect <- function(fn, a, b) {
    fa <- fn(a)
    for (k in 1:60) { m <- (a + b) / 2; if (identical(fn(m), fa)) a <- m else b <- m }
    (a + b) / 2
  }
  brk <- numeric()
  if (K >= 2) for (k in 1:(K - 1)) for (m in (k + 1):K) {
    d <- H[, k] - H[, m]
    s <- which(!is.na(d[-1]) & !is.na(d[-length(d)]) & sign(d[-1]) * sign(d[-length(d)]) < 0)
    hk <- cands[[k]]$h; hm <- cands[[m]]$h
    for (i in s) brk <- c(brk, tryCatch(uniroot(function(t) ev_at(hk, w, t) - ev_at(hm, w, t), c(grid[i], grid[i + 1]), tol = 1e-13)$root, error = function(e) NA))
    brk <- c(brk, grid[which(d == 0)])
  }
  for (k in seq_len(K)) {
    fin <- !is.na(H[, k])
    hk <- cands[[k]]$h
    for (i in which(diff(fin) != 0)) brk <- c(brk, bisect(function(t) !is.na(ev_at(hk, w, t)), grid[i], grid[i + 1]))
  }
  for (i in which(diff(OK) != 0)) brk <- c(brk, bisect(outer_ok, grid[i], grid[i + 1]))
  brk <- brk[is.finite(brk)]
  brk <- vapply(brk, function(b) { s <- snap(b, 1e-8); if (abs(s - b) < 1e-8) s else b }, numeric(1))
  brk <- sort(unique(round(brk, 10)))
  edges <- c(-R, brk[brk > -R & brk < R], R)

  pieces <- list()
  for (i in seq_len(length(edges) - 1)) {
    a <- edges[i]; b <- edges[i + 1]
    if (b - a < 1e-9) next
    t <- (a + b) / 2
    if (!outer_ok(t)) next
    # Snittet ved fast ydre værdi t: grænserne deler den indre akse i stykker. Test midten af
    # hvert stykke. Ét sammenhængende stykke giver én nedre og én øvre grænse
    hv <- vapply(seq_len(K), function(k) ev_at(cands[[k]]$h, w, t), numeric(1))
    idx <- which(!is.na(hv))
    idx <- idx[order(hv[idx])]
    pts <- hv[idx]
    keep <- c(TRUE, diff(pts) > 1e-12)
    idx <- idx[keep]; pts <- pts[keep]
    if (!length(pts)) next
    span <- max(1, diff(range(pts)))
    mids <- c(pts[1] - span, if (length(pts) > 1) (pts[-1] + pts[-length(pts)]) / 2, pts[length(pts)] + span)
    ins <- tst(mids, rep(t, length(mids)))
    if (!any(ins)) next
    run <- which(ins)
    if (any(diff(run) != 1)) return(NULL)        # forening af flere intervaller
    il <- if (run[1] == 1) 0 else idx[run[1] - 1]
    iu <- if (run[length(run)] == length(mids)) 0 else idx[run[length(run)]]
    key <- paste(il, iu)
    np <- length(pieces)
    if (np && pieces[[np]]$key == key && abs(pieces[[np]]$b - a) < 1e-12) {
      pieces[[np]]$b <- b
    } else {
      pieces[[np + 1]] <- list(a = a, b = b, key = key,
                               lo = if (il) cands[[il]]$h else -Inf, hi = if (iu) cands[[iu]]$h else Inf)
    }
  }
  # Stykker der når kanten af søgeintervallet, går til ±∞
  for (k in seq_along(pieces)) {
    if (pieces[[k]]$a <= -R) pieces[[k]]$a <- -Inf
    if (pieces[[k]]$b >= R) pieces[[k]]$b <- Inf
    pieces[[k]]$key <- NULL
  }
  pieces
}

# Området skrevet som et af stykkerne: {a ≤ w ≤ b, lo ≤ v ≤ hi}
piece_tex <- function(pc, v, w) {
  rel_a <- if (is.finite(pc$a)) "\\le" else "<"; rel_b <- if (is.finite(pc$b)) "\\le" else "<"
  rel_l <- if (is.numeric(pc$lo) && is.infinite(pc$lo)) "<" else "\\le"
  rel_h <- if (is.numeric(pc$hi) && is.infinite(pc$hi)) "<" else "\\le"
  sprintf("%s %s %s %s %s,\\; %s %s %s %s %s", bound_tex(pc$a), rel_a, w, rel_b, bound_tex(pc$b),
          bound_tex(pc$lo), rel_l, v, rel_h, bound_tex(pc$hi))
}

pieces_tex <- function(pcs, v, w, name = "D") {
  if (length(pcs) == 1) return(sprintf("%s = \\{(x, y) : %s\\}", name, piece_tex(pcs[[1]], v, w)))
  # Navnet i krøllede parenteser, så R_{XY} kan få et nummer: {R_{XY}}_1
  rows <- vapply(seq_along(pcs),
                 function(k) sprintf("{%s}_%d &= \\{(x, y) : %s\\}", name, k, piece_tex(pcs[[k]], v, w)), "")
  sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))
}

# Hvor grænserne for den indre variabel mødes: ved hvert endepunkt t af et stykke sammenlignes grænserne
# fra de stykker, der støder op til t. To forskellige grænser med samme værdi i t skærer hinanden dér.
# Giver list(list(h1, h2, t = c(...), pts = list(c(x, y), ...))), én pr. par af grænser.
piece_meets <- function(pcs, v, w) {
  ts <- unique(unlist(lapply(pcs, function(pc) c(pc$a, pc$b))))
  ts <- ts[is.finite(ts)]
  out <- list()
  for (t in sort(ts)) {
    bs <- list()
    for (pc in pcs) if (isTRUE(abs(pc$a - t) < 1e-12) || isTRUE(abs(pc$b - t) < 1e-12)) bs <- c(bs, list(pc$lo, pc$hi))
    bs <- Filter(function(h) !(is.numeric(h) && is.infinite(h)), bs)
    bs <- bs[!duplicated(vapply(bs, deparse1, ""))]
    if (length(bs) < 2) next
    for (i in 1:(length(bs) - 1)) for (j in (i + 1):length(bs)) {
      hi_ <- bs[[i]]; hj <- bs[[j]]
      if (is.numeric(hi_) && is.numeric(hj)) next
      vi <- ev_at(hi_, w, t); vj <- ev_at(hj, w, t)
      if (is.na(vi) || is.na(vj) || abs(vi - vj) > 1e-9 * max(1, abs(vi))) next
      # Kurven først, tallet sidst: "2x^2 = x", "x^2 = 1"
      if (is.numeric(hi_)) { tmp <- hi_; hi_ <- hj; hj <- tmp }
      key <- paste(sort(c(deparse1(hi_), deparse1(hj))), collapse = "|")
      pt <- if (v == "y") c(t, snap(vi)) else c(snap(vi), t)
      k <- Position(function(m) m$key == key, out)
      if (is.na(k)) out[[length(out) + 1]] <- list(key = key, h1 = hi_, h2 = hj, t = t, pts = list(pt))
      else if (!any(abs(out[[k]]$t - t) < 1e-12)) { out[[k]]$t <- c(out[[k]]$t, t); out[[k]]$pts <- c(out[[k]]$pts, list(pt)) }
    }
  }
  out
}

# Et punkt som TeX, fx \left(\frac{1}{2}, \frac{1}{2}\right)

# Ligningerne for skæringspunkterne, ét par grænser pr. linje
meets_tex <- function(meets, v, w) {
  rows <- vapply(meets, function(m) {
    sols <- paste(vapply(m$t, function(t) sprintf("%s = %s", w, val_tex(t)), ""), collapse = " \\text{ or } ")
    pts <- paste(vapply(m$pts, point_tex, ""), collapse = " \\text{ and } ")
    sprintf("%s &= %s &&\\Rightarrow\\; %s, \\quad %s", bound_tex(m$h1), bound_tex(m$h2), sols, pts)
  }, "")
  sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))
}

# Monomierne i F, når den variable v går mod ±∞. Led, der går mod 0, forsvinder. Går et led
# ikke mod 0, er integralet ikke endeligt med reglerne her, og der gives NULL.
ms_limit <- function(F, v, s, w) {
  keep <- list()
  for (m in F) {
    e <- with_var(v, mono_expr(m))
    if (!has_var(e, v)) { keep <- c(keep, list(m)); next }
    tw <- c(0.3, 0.7, 1.3, 2.1)
    vals <- vapply(c(60, 240), function(big) {
      env <- list2env(c(setNames(list(s * big), v), if (!is.null(w)) setNames(list(tw), w)), parent = baseenv())
      max(abs(suppressWarnings(eval(e, env))))
    }, numeric(1))
    if (!all(is.finite(vals)) || vals[2] > 1e-12) return(NULL)
  }
  if (!length(keep)) return(list(mono(0)))
  ex <- with_var(v, ms_expr(keep))
  if (is.null(w)) return(list(mono(as.numeric(eval(ex, baseenv())))))
  with_var(w, ms_of(ex, function(z) NA))
}

ms_bound <- function(F, v, bound, w) {
  if (is.numeric(bound) && is.infinite(bound)) return(ms_limit(F, v, sign(bound), w))
  if (is.null(w)) {
    val <- eval(do.call(substitute, list(with_var(v, ms_expr(F)), setNames(list(bound), v))), baseenv())
    return(list(mono(val)))
  }
  ms_at(F, v, bound, w)
}

ms_value <- function(ms) {
  ex <- ms_expr(ms)
  as.numeric(suppressWarnings(eval(ex, baseenv())))
}

ms_is_zero <- function(ms) all(vapply(ms, function(m) abs(m$k) < 1e-15, logical(1)))
ms_tex0 <- function(ms, v) if (ms_is_zero(ms)) "0" else with_var(v, ms_tex(ms))
paren_tex <- function(ms, v) {
  t <- ms_tex0(ms, v)
  if (length(ms) > 1) sprintf("\\left(%s\\right)", t) else t
}

# Numerisk integral over ét stykke
piece_num <- function(fxy, v, w, pc) {
  lo_f <- function(t) ev_at(pc$lo, w, t); hi_f <- function(t) ev_at(pc$hi, w, t)
  fv <- function(o, i) if (v == "y") fxy(o, i) else fxy(i, o)
  # Knæk i integranden (fx pmin(x, y)) kan give "roundoff error" ved høj præcision. Så prøves
  # igen med lavere præcision, og ellers gives en dansk fejl i stedet for R's egen
  integ_safe <- function(fn, lo, hi) {
    for (tol in c(1e-10, 1e-7, 1e-5)) {
      v <- tryCatch(integrate(fn, lo, hi, rel.tol = tol, subdivisions = 1000L)$value, error = function(e) NULL)
      if (!is.null(v)) return(v)
    }
    stop("The integral could not be computed numerically. Does the integrand have a kink (e.g. pmin or abs)? Then split the region where the kink is (e.g. y < x and y > x). Or does the integral diverge?", call. = FALSE)
  }
  inner <- function(t) {
    l <- lo_f(t); h <- hi_f(t)
    if (is.na(l) || is.na(h) || h <= l) return(0)
    integ_safe(function(i) fv(rep(t, length(i)), i), l, h)
  }
  integ_safe(function(o) vapply(o, inner, numeric(1)), pc$a, pc$b)
}

# Indre integral symbolsk for ét stykke: A(w) = ∫_lo^hi f dv. Giver list(A, F, rules) eller NULL
inner_sym <- function(fl, v, w, pc) {
  msf <- tryCatch(with_var(v, ms_of(fl, function(z) NA)), error = function(e) NULL)
  if (is.null(msf)) return(NULL)
  inner <- tryCatch(ms_integrate(msf, v), error = function(e) NULL)
  if (is.null(inner)) return(NULL)
  up <- tryCatch(ms_bound(inner$F, v, pc$hi, w), error = function(e) NULL)
  dn <- tryCatch(ms_bound(inner$F, v, pc$lo, w), error = function(e) NULL)
  if (is.null(up) || is.null(dn)) return(NULL)
  A <- tryCatch(with_var(w, ms_add(up, ms_neg(dn))), error = function(e) NULL)
  if (is.null(A)) return(NULL)
  if (!length(A)) A <- list(mono(0))
  list(A = A, F = inner$F, rules = inner$rules, msf = msf)
}

# Boksen "Write this on paper" (30.12.2026) -----------------------------------------------------
# Monomierne skrevet med de positive led først: 1/2 - 1/2 x^4, ikke -1/2 x^4 + 1/2
pos_first_tex <- function(ms, v) {
  if (ms_is_zero(ms)) return("0")
  ms <- ms[order(vapply(ms, function(m) m$k < 0, logical(1)))]
  ts <- vapply(ms, function(m) with_var(v, ms_tex(list(m))), "")
  out <- ts[1]
  for (t in ts[-1]) out <- if (startsWith(t, "-")) paste(out, "-", substring(t, 2)) else paste(out, "+", t)
  out
}
paren_pos <- function(ms, v) {
  t <- pos_first_tex(ms, v)
  if (length(ms) > 1) sprintf("\\left(%s\\right)", t) else t
}

# Tal som led i en sum: positive først, 0 udelades, fx "\frac{1}{2} - \frac{1}{10}"
terms_sum_tex <- function(vals) {
  vals <- vals[abs(vals) > 1e-15]
  if (!length(vals)) return("0")
  vals <- vals[order(vals < 0)]
  ct <- function(x) recognize_constant(x) %||% fmt(x)
  out <- ct(vals[1])
  for (x in vals[-1]) out <- paste(out, if (x < 0) "-" else "+", ct(abs(x)))
  out
}

# Grænserne sat ind i stamfunktionen F (i w) led for led: F(b) - F(a), hvor F(a) udelades, når den er 0
inserted_tex <- function(F, w, a, b) {
  vb <- vapply(F, function(m) ms_value(ms_bound(list(m), w, b, NULL)), numeric(1))
  va <- vapply(F, function(m) ms_value(ms_bound(list(m), w, a, NULL)), numeric(1))
  if (!all(is.finite(c(vb, va)))) return(NULL)
  tb <- terms_sum_tex(vb)
  if (all(abs(va) < 1e-15)) return(tb)
  # Parentes om en sum eller et negativt tal, så "0 - -1/2" bliver "0 - (-1/2)"
  wrap <- function(t, v) if (sum(abs(v) > 1e-15) > 1 || startsWith(t, "-")) sprintf("\\left(%s\\right)", t) else t
  paste(wrap(tb, vb), "-", wrap(terms_sum_tex(va), va))
}

# Sætningen om grænserne øverst i boksen. Mødes den nedre og øvre grænse for v i et endepunkt for w,
# forklares endepunktet: "x^2 <= 1 requires x <= 1"
limits_sentence <- function(pc, v, w, meets, k = NULL) {
  lo <- bound_tex(pc$lo); hi <- bound_tex(pc$hi)
  key <- paste(sort(c(deparse1(pc$lo), deparse1(pc$hi))), collapse = "|")
  at_a <- FALSE; at_b <- FALSE
  # "0 <= x requires x >= 0" siger ikke noget: grænserne er w selv og et tal
  trivial <- (identical(pc$lo, as.symbol(w)) && is.numeric(pc$hi)) || (identical(pc$hi, as.symbol(w)) && is.numeric(pc$lo))
  if (!trivial) for (m in meets) if (identical(m$key, key)) {
    at_a <- at_a || any(abs(m$t - pc$a) < 1e-12); at_b <- at_b || any(abs(m$t - pc$b) < 1e-12)
  }
  cond <- if (at_a && at_b) sprintf("%s \\le %s \\le %s", bound_tex(pc$a), w, bound_tex(pc$b))
          else if (at_b) sprintf("%s \\le %s", w, bound_tex(pc$b)) else if (at_a) sprintf("%s \\ge %s", w, bound_tex(pc$a))
  req <- if (!is.null(cond)) sprintf("\\(%s \\le %s\\) requires \\(%s\\)", lo, hi, cond) else character()
  sprintf("%sFor fixed \\(%s\\), \\(%s\\) runs from \\(%s\\) to \\(%s\\). %s\\(%s\\) runs from \\(%s\\) to \\(%s\\).",
          if (!is.null(k)) sprintf("Piece %d: ", k) else "", w, v, lo, hi,
          if (length(req)) paste0("Since ", req, ", ") else "Then ", w,
          bound_tex(pc$a), bound_tex(pc$b))
}

# ∫∫ over stykkerne af fl (sprog-udtryk i x og y). label er venstresiden i TeX, fx "P(X < Y)".
# Giver list(value, exact (TeX eller NULL), steps, sym)
iter_integral <- function(fl, pcs, v, w, label, fxy = NULL) {
  if (is.null(fxy)) {
    fxy <- function(x, y) {
      r <- suppressWarnings(eval(fl, list2env(list(x = x, y = y), parent = baseenv())))
      if (length(r) == 1) r <- rep(r, max(length(x), length(y)))
      r
    }
  }
  is_sum <- tryCatch(length(with_var(v, ms_of(fl, function(z) NA))) > 1, error = function(e) FALSE)
  ftex <- tryCatch(with_var(v, ms_tex(ms_of(fl, function(z) NA))), error = function(e) to_tex(fl))
  fint <- if (is_sum) sprintf("\\left(%s\\right)", ftex) else ftex
  nums <- vapply(pcs, function(pc) piece_num(fxy, v, w, pc), numeric(1))
  V <- sum(nums)
  if (!length(pcs)) {
    return(list(value = 0, exact = "0", sym = TRUE,
                steps = list(step("The region is empty, so the integral is 0.", sprintf("%s = 0", label)))))
  }
  setup <- paste(vapply(pcs, function(pc) sprintf("\\int_{%s}^{%s} \\int_{%s}^{%s} %s \\,d%s\\,d%s",
                                                  bound_tex(pc$a), bound_tex(pc$b), bound_tex(pc$lo), bound_tex(pc$hi),
                                                  fint, v, w), ""),
                 collapse = " + ")
  steps <- list(step(sprintf("Insert the limits: \\(%s\\) outermost and \\(%s\\) innermost%s:", w, v,
                             if (length(pcs) > 1) sprintf(", one integral for each of the %d pieces", length(pcs)) else ""),
                     sprintf("%s = %s", label, setup)))
  sym <- TRUE; vals <- numeric(); exacts <- character()
  # Kæden til boksen: fem led pr. stykke (opstilling, indre stamfunktion, indre resultat, ydre stamfunktion,
  # grænserne sat ind) og reglerne til "Why?"
  chain <- list(); rules_in <- character(); rules_out <- character()
  for (k in seq_along(pcs)) {
    pc <- pcs[[k]]
    is_ <- inner_sym(fl, v, w, pc)
    if (is.null(is_)) { sym <- FALSE; break }
    rules_in <- union(rules_in, is_$rules)
    ab <- sprintf("\\int_{%s}^{%s}", bound_tex(pc$a), bound_tex(pc$b))
    s1 <- sprintf("%s \\int_{%s}^{%s} %s \\,d%s\\,d%s", ab, bound_tex(pc$lo), bound_tex(pc$hi), fint, v, w)
    s2 <- sprintf("%s \\Big[ %s \\Big]_{%s = %s}^{%s = %s} \\,d%s", ab, with_var(v, ms_tex(is_$F)), v, bound_tex(pc$lo), v,
                  bound_tex(pc$hi), w)
    Atex <- ms_tex0(is_$A, w)
    steps <- c(steps, list(step(
      sprintf("%sInner integral: integrate in \\(%s\\), while \\(%s\\) is held fixed. Use %s, and insert the limits:",
              if (length(pcs) > 1) sprintf("Piece %d. ", k) else "", v, w, int_rules_text(is_$rules, v)),
      sprintf("\\int_{%s}^{%s} %s\\,d%s = \\Big[ %s \\Big]_{%s = %s}^{%s = %s} = %s",
              bound_tex(pc$lo), bound_tex(pc$hi), fint, v, with_var(v, ms_tex(is_$F)), v, bound_tex(pc$lo), v,
              bound_tex(pc$hi), Atex))))
    if (ms_is_zero(is_$A)) {
      vals <- c(vals, 0); exacts <- c(exacts, "0"); chain[[k]] <- c(s1, s2, "0", "0", "0"); next
    }
    outer <- tryCatch(ms_integrate(is_$A, w), error = function(e) NULL)
    if (is.null(outer)) {
      # Gang parenteser ud, fx (1 - x^2)^2, og prøv igen
      Ae <- tryCatch({ SYMV$expand <- TRUE; on.exit(SYMV$expand <- FALSE, add = TRUE); with_var(w, ms_of(with_var(w, ms_expr(is_$A)), function(z) NA)) },
                     error = function(e) NULL)
      SYMV$expand <- FALSE
      outer <- if (!is.null(Ae)) tryCatch(ms_integrate(Ae, w), error = function(e) NULL)
      if (!is.null(outer)) is_$A <- Ae
    }
    if (is.null(outer)) { sym <- FALSE; break }
    Gb <- tryCatch(ms_value(ms_bound(outer$F, w, pc$b, NULL)), error = function(e) NA)
    Ga <- tryCatch(ms_value(ms_bound(outer$F, w, pc$a, NULL)), error = function(e) NA)
    val <- Gb - Ga
    if (!is.finite(val) || abs(val - nums[k]) > 1e-7 * max(1, abs(nums[k]))) { sym <- FALSE; break }
    ex <- recognize_constant(val) %||% fmt(val)
    rules_out <- union(rules_out, outer$rules)
    ins <- tryCatch(inserted_tex(outer$F, w, pc$a, pc$b), error = function(e) NULL) %||%
      sprintf("%s - \\left(%s\\right)", recognize_constant(Gb) %||% fmt(Gb), recognize_constant(Ga) %||% fmt(Ga))
    # Stykkerne lægges sammen, så kun et led, der starter med minus, skal i parentes
    if (k > 1 && startsWith(ins, "-")) ins <- sprintf("\\left(%s\\right)", ins)
    chain[[k]] <- c(s1, s2, sprintf("%s %s \\,d%s", ab, paren_pos(is_$A, w), w),
                    sprintf("\\Big[ %s \\Big]_{%s}^{%s}", pos_first_tex(outer$F, w), bound_tex(pc$a), bound_tex(pc$b)), ins)
    steps <- c(steps, list(step(
      sprintf("Outer integral: integrate in \\(%s\\) with %s:", w, int_rules_text(outer$rules, w)),
      sprintf("\\int_{%s}^{%s} %s\\,d%s = \\Big[ %s \\Big]_{%s}^{%s} = %s - \\left(%s\\right) = %s",
              bound_tex(pc$a), bound_tex(pc$b), paren_tex(is_$A, w), w, with_var(w, ms_tex(outer$F)),
              bound_tex(pc$a), bound_tex(pc$b), recognize_constant(Gb) %||% fmt(Gb),
              recognize_constant(Ga) %||% fmt(Ga), ex))))
    vals <- c(vals, val); exacts <- c(exacts, ex)
  }
  exact <- NULL
  if (sym) {
    exact <- recognize_constant(V) %||% NULL
    if (length(pcs) > 1) {
      steps <- c(steps, list(step("Add the pieces:", sprintf("%s = %s = %s", label, paste(exacts, collapse = " + "), exact %||% fmt(V)))))
    }
  } else {
    steps <- c(steps, list(step(
      "The rules (\\(\\int v^n\\,dv\\), \\(\\int e^{av}\\,dv\\) and constants) do not go all the way here. The value is found numerically; compute the last integral by hand, e.g. with substitution or polar coordinates.")))
    exact <- recognize_constant(V)
  }
  steps <- c(steps, list(step("Check with numerical integration (integrate() twice, from the inside out):", tpl("`l` = `v`", l = label, v = V))))
  list(value = V, exact = exact, steps = steps, sym = sym, paper = paper_lines(chain, sym, label, setup, V, exact, v, w,
                                                                                 rules_in, rules_out, pcs))
}

# Linjerne i boksen: venstresiden én gang, derefter "= …" flugtende under hinanden (\phantom), og reglerne
# under "Why?" i stedet for i kæden
paper_lines <- function(chain, sym, label, setup, V, exact, v, w, rules_in, rules_out, pcs) {
  dec <- fmt(V)
  final <- if (!is.null(exact) && !identical(exact, dec)) sprintf("%s \\quad \\left(= %s\\right)", dec, exact) else dec
  ph <- sprintf("\\phantom{%s} = ", label)
  if (!sym || length(chain) != length(pcs)) {
    return(list(list(tex = sprintf("%s = %s", label, setup)),
                list(tex = paste0(ph, final), why = "The integration rules do not go all the way here, so the value is found numerically. Compute the last integral by hand, e.g. with substitution.")))
  }
  stage <- function(i) paste(vapply(chain, `[`, "", i), collapse = " + ")
  a <- vapply(pcs, function(pc) bound_tex(pc$a), ""); b <- vapply(pcs, function(pc) bound_tex(pc$b), "")
  lo <- vapply(pcs, function(pc) bound_tex(pc$lo), ""); hi <- vapply(pcs, function(pc) bound_tex(pc$hi), "")
  one <- length(pcs) == 1
  whys <- c(NA,
            sprintf("Inner integral in \\(%s\\), with \\(%s\\) held fixed: %s.", v, w, int_rules_text(rules_in, v)),
            if (one) sprintf("Insert \\(%s = %s\\) and \\(%s = %s\\), and subtract.", v, hi, v, lo)
            else sprintf("Insert the limits for \\(%s\\) in each piece, and subtract.", v),
            sprintf("Outer integral in \\(%s\\): %s.", w, int_rules_text(rules_out, w)),
            if (one) sprintf("Insert \\(%s = %s\\) and \\(%s = %s\\), and subtract.", w, b, w, a)
            else sprintf("Insert the limits for \\(%s\\) in each piece, and subtract.", w))
  out <- list(list(tex = sprintf("%s = %s", label, stage(1))))
  prev <- stage(1)
  for (i in 2:5) {
    st <- stage(i)
    if (identical(st, prev)) next
    out <- c(out, list(list(tex = paste0(ph, st), why = whys[i])))
    prev <- st
  }
  c(out, list(list(tex = paste0(ph, final), why = "The result as a decimal, with the exact value in brackets.")))
}

# Udtryk som TeX, som i hånden (x^2 y^2, ikke {x}^{2} · {y}^{2}). Ganges et produkt ud ved
# forenklingen, fx (x + 1) ln(x), vises brugerens egen form i stedet, så man genkender den.
show_tex <- function(e, v) {
  e <- strip_paren(e)
  ms <- tryCatch(with_var(v, ms_of(e, function(z) NA)), error = function(err) NULL)
  if (is.null(ms) || (length(ms) > 1 && !is_fn(e, "+") && !is_fn(e, "-"))) return(to_tex(e))
  with_var(v, ms_tex(ms))
}

# Integration af en sum af monomier i variablen v (de andre symboler er konstanter) ----------
# Regler: konstant, ∫ vⁿ dv = vⁿ⁺¹/(n + 1), ∫ 1/v dv = ln v og ∫ e^{av + b} dv = e^{av + b}/a.
# Giver list(F, rules) eller NULL, hvis et led ikke passer til reglerne.
ms_integrate <- function(ms, v) with_var(v, {
  rules <- character()
  out <- list()
  vsym <- as.symbol(v)
  for (m in ms) {
    # e^{…} afhænger kun af v, hvis eksponenten indeholder v (e^{-x} er en konstant, når der integreres i y)
    has_v <- vapply(m$f, function(fc) if (is.null(fc$base)) slin_has_y(fc[["e"]]) else !fac_free(fc), logical(1))
    if (!any(has_v)) {
      rules <- c(rules, "konst")
      out <- c(out, list(mono_mul(m, atom(vsym))))
      next
    }
    if (sum(has_v) != 1) return(NULL)
    key <- names(m$f)[has_v]
    fc <- m$f[[key]]
    rest <- mono(m$k, m$f[!has_v])
    if (!is.null(fc$base) && identical(fc$base, vsym) && slin_is_const(fc[["e"]])) {
      n <- slin_c(fc[["e"]])
      if (abs(n + 1) < 1e-12) {
        rules <- c(rules, "ln")
        out <- c(out, list(mono_mul(rest, atom(call("log", vsym)))))
      } else {
        rules <- c(rules, "pot")
        out <- c(out, list(mono_mul(mono(1 / (n + 1)), mono_mul(rest, atom(vsym, c(. = n + 1))))))
      }
      next
    }
    if (is.null(fc$base)) {
      # e^{lin}: koefficienten til v skal være uden v
      e <- fc[["e"]]
      a <- numeric()
      for (k in names(e)) {
        if (k == ".") next
        parts <- strsplit(k, " * ", fixed = TRUE)[[1]]
        nv <- sum(parts == v)
        if (nv > 1) return(NULL)
        if (nv == 1) {
          others <- parts[parts != v]
          a <- slin_add(a, setNames(e[[k]], if (length(others)) prod_key(others) else "."))
        } else if (has_var(str2lang(k), v)) return(NULL)
      }
      if (!length(a)) return(NULL)
      rules <- c(rules, "exp")
      div <- if (slin_is_const(a)) mono(1 / slin_c(a)) else if (length(a) == 1) {
        mono(1 / a[[1]], setNames(list(list(base = str2lang(names(a)), e = c(. = -1))), names(a)))
      } else atom(slin_to_expr(a), c(. = -1))
      out <- c(out, list(mono_mul(m, div)))
      next
    }
    return(NULL)
  }
  list(F = ms_combine(out), rules = unique(rules))
})

INT_RULE_TEX <- c(
  konst = "\\(\\int k\\,dv = kv\\)",
  pot = "\\(\\int v^n\\,dv = \\frac{v^{n+1}}{n+1}\\)",
  ln = "\\(\\int \\frac{1}{v}\\,dv = \\ln v\\)",
  exp = "\\(\\int e^{av}\\,dv = \\frac{e^{av}}{a}\\)")

int_rules_text <- function(r, v) {
  s <- gsub("v", v, unname(INT_RULE_TEX[intersect(names(INT_RULE_TEX), r)]), fixed = TRUE)
  if (length(s) <= 1) s else paste(paste(s[-length(s)], collapse = ", "), "and", s[length(s)])
}

# Sæt v = grænse ind i F og forenkl i variablen w (den ydre variabel, eller ingen)
ms_at <- function(F, v, bound, w) {
  e <- do.call(substitute, list(ms_expr(F), setNames(list(call("(", bound)), v)))
  with_var(w, ms_of(e, function(z) NA))
}

# Plot af områder (bruges af Tegn mængde og Simultan tæthed) -----------------------------------

# Randkurven som kort tekst til plottet, fx "y = 2x²" eller "x² + y² = 1"
curve_label <- function(at) {
  lab <- function(e) {
    s <- paste(deparse(e), collapse = "")
    s <- gsub(" ", "", s, fixed = TRUE)
    s <- gsub("^2", "²", s, fixed = TRUE); s <- gsub("^3", "³", s, fixed = TRUE)
    s <- gsub("([0-9])\\*([a-z(])", "\\1\\2", s, perl = TRUE)
    s <- gsub("*", "·", s, fixed = TRUE)
    s <- gsub("sqrt", "√", s, fixed = TRUE)
    s <- gsub("([+-])", " \\1 ", s, perl = TRUE)
    s <- gsub("^ - ", "−", s, perl = TRUE)
    gsub("-", "−", s, fixed = TRUE)
  }
  # Står y (eller x) alene på den ene side, skrives den først
  for (v in c("y", "x")) {
    if (is.symbol(at$l) && as.character(at$l) == v && !has_var(at$r, v)) return(paste(v, "=", lab(at$r)))
    if (is.symbol(at$r) && as.character(at$r) == v && !has_var(at$l, v)) return(paste(v, "=", lab(at$l)))
  }
  if (!has_var(at$l, "y") && !has_var(at$l, "x")) return(paste(lab(at$r), "=", lab(at$l)))
  paste(lab(at$l), "=", lab(at$r))
}

# Hjørner: endepunkterne af grænserne i hvert stykke (kun endelige)
region_corners <- function(pcs, v, w) {
  pts <- list()
  for (pc in pcs) for (t in c(pc$a, pc$b)) {
    if (!is.finite(t)) next
    for (b in list(pc$lo, pc$hi)) {
      val <- ev_at(b, w, t)
      if (is.na(val) || !is.finite(val)) next
      p <- if (w == "x") c(t, val) else c(val, t)
      pts[[length(pts) + 1]] <- vapply(p, function(u) snap(u, 1e-8), 0)
    }
  }
  if (!length(pts)) return(matrix(numeric(), 0, 2))
  m <- unique(round(do.call(rbind, pts), 9))
  m[order(m[, 1], m[, 2]), , drop = FALSE]
}

point_tex <- function(p) sprintf("(%s, %s)", bound_tex(p[1]), bound_tex(p[2]))
# frac = TRUE: altid brøk (1/2), som i mellemregningerne. Ellers korte decimaltal som i tabeller
point_txt <- function(p, frac = FALSE) {
  tx <- function(t) {
    f <- if (frac && is.finite(t)) as_fraction(t, 1000, 1e-10)
    if (is.null(f)) ptxt(t) else if (f[2] == 1) as.character(f[1]) else sprintf("%d/%d", f[1], f[2])
  }
  sprintf("(%s, %s)", tx(p[1]), tx(p[2]))
}

# Randkurven l = r for én ulighed, tegnet på gitteret xs × ys, med navn ved kurven (fx "y = 2x²")
draw_boundary <- function(at, xs, ys, lty, col) {
  n1 <- length(xs); n2 <- length(ys)
  gx <- rep(xs, n2); gy <- rep(ys, each = n1)
  env <- list2env(list(x = gx, y = gy), parent = baseenv())
  d <- suppressWarnings(eval(at$l, env)) - suppressWarnings(eval(at$r, env))
  if (length(d) == 1) d <- rep(d, length(gx))
  cl <- tryCatch(contourLines(xs, ys, matrix(d, n1, n2), levels = 0), error = function(e) list())
  if (!length(cl)) return(invisible())
  for (ln in cl) lines(ln$x, ln$y, col = col, lwd = 2, lty = lty)
  longest <- cl[[which.max(vapply(cl, function(l) length(l$x), 0))]]
  k <- max(1, round(0.62 * length(longest$x)))
  text(longest$x[k], longest$y[k], curve_label(at), pos = 4, offset = 0.4, cex = 0.8, col = col, font = 3)
}

# Et områdes navn i det punkt, der har flest naboer i området (ligger godt inde, også i smalle områder).
# hit, gx og gy er gitterpunkterne som vektorer
region_label <- function(hit, gx, gy, txt, col) {
  i <- which(hit)
  if (!length(i)) return(invisible())
  r <- 0.08 * max(diff(range(gx)), diff(range(gy)))
  # Kun et udsnit af punkterne, så det er hurtigt (batteri)
  cand <- i[unique(round(seq(1, length(i), length.out = min(400, length(i)))))]
  sub <- seq(1, length(gx), by = max(1, length(gx) %/% 5000))
  hx <- gx[sub][hit[sub]]; hy <- gy[sub][hit[sub]]
  sc <- vapply(cand, function(j) sum(abs(hx - gx[j]) < r & abs(hy - gy[j]) < r), 0)
  i <- cand
  j <- i[which.max(sc)]
  text(gx[j], gy[j], txt, font = 2, col = col, cex = 1.1)
}
