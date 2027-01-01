# Multiple choice-tjek: udsagn om hændelser med kun nogle sandsynligheder kendt (Sommer 2025, Opg 4) -----------
#
# Scenariet starter med "events: A, B, C". k hændelser (højst 4) giver 2^k atomer (A ∩ Bᶜ ∩ C …) med
# sandsynligheder p ≥ 0, sum 1. Hver hændelse er en logisk vektor over atomerne, og forudsætningerne er lineære
# bånd på p. Min og max af et lineært udtryk findes eksakt i hjørnerne af polytopen (basisløsninger med combn
# og qr.solve, slackvariable til uligheder). Ingen simulering, ingen ny pakke, og brugerens tekst evalueres aldrig:
# den parses og gennemgås som kaldstræ med en hvidliste.
#
# Tom mængde og nulmængde er ikke det samme: et atom med p = 0 kan være ikke-tomt, medmindre "all outcomes
# positive" er antaget. Et udsagn er "sand", hvis det NØDVENDIGVIS gælder, "ikke_noedv", hvis det gælder i nogle
# tilfælde, "falsk", hvis det aldrig gælder, og "tvivl", hvis motoren ikke kan afgøre det (fx uafhængighed,
# når ingen af de to sandsynligheder er fast).

MCE_TOL <- 1e-9
MCE_MAX_COMBOS <- 3e5

mce_stop <- function(...) mc_stop(sprintf(...))

# Er scenariet et hændelses-scenarie? (linjen "events:" eller "hændelser:")
mc_is_events <- function(scenario) any(grepl("^\\s*(events|hændelser|haendelser)\\s*:", mc_lines(norm_math(scenario %||% "")),
                                             ignore.case = TRUE))

# Teksten → R-syntaks, der kun parses. "and" uden for parenteser binder udsagn sammen (&&), inde i P() er det ∩
mce_translate <- function(txt) {
  t <- norm_math(txt)
  rep <- c("∪" = " %or% ", "∩" = " %and% ", "∅" = " empty ", "⊆" = " %subset% ", "⊂" = " %subset% ", "ᶜ" = "^c",
           "¬" = "!", "\\" = " %minus% ")
  for (k in names(rep)) t <- gsub(k, rep[[k]], t, fixed = TRUE)
  t <- gsub("all outcomes positive|alle udfald positive|P\\(\\{x\\}\\)\\s*>\\s*0 for all x", " allpos() ", t, ignore.case = TRUE)
  t <- gsub("(?<!%)\\b(or|eller)\\b(?!%)", " %or% ", t, perl = TRUE)
  t <- gsub("(?<!%)\\bsubset\\b(?!%)(?!\\s*\\()", " %subset% ", t, perl = TRUE)
  t <- gsub("\\b(not|ikke)\\b", " ! ", t)
  # Et enkelt = er lighed
  t <- gsub("(?<![<>!=])=(?!=)", "==", t, perl = TRUE)
  # "and"/"og": && på øverste niveau, ellers ∩
  ch <- strsplit(t, "")[[1]]
  depth <- cumsum(ch == "(") - cumsum(ch == ")")
  out <- t
  for (w in c("and", "og")) {
    m <- gregexpr(sprintf("(?<!%%)\\b%s\\b(?!%%)", w), out, perl = TRUE)[[1]]
    if (m[1] < 0) next
    for (pos in rev(as.integer(m))) {
      chs <- strsplit(out, "")[[1]]
      d <- sum(chs[seq_len(pos - 1)] == "(") - sum(chs[seq_len(pos - 1)] == ")")
      rpl <- if (d == 0) " && " else " %and% "
      out <- paste0(substr(out, 1, pos - 1), rpl, substr(out, pos + nchar(w), nchar(out)))
    }
  }
  out
}

mce_parse <- function(txt) {
  t <- trimws(txt)
  m <- regmatches(t, regexec("^(if|hvis)\\s+(.*?)\\s+(then|så)\\s+(.*)$", t, ignore.case = TRUE))[[1]]
  if (length(m)) {
    return(call("if_then", mce_parse(m[3]), mce_parse(m[5])))
  }
  tr <- mce_translate(t)
  e <- tryCatch(str2lang(tr), error = function(err) mce_stop("cannot read '%s'. Check the brackets.", txt))
  mce_check(e)
  e
}

MCE_FUNS <- c("P", "%or%", "%and%", "%minus%", "%subset%", "&&", "&", "|", "!", "-", "+", "*", "/", "^", "(", "==", "!=", "<",
              "<=", ">", ">=", "union", "intersect", "disjoint", "partition", "independent", "allpos", "if_then")
mce_check <- function(e) {
  if (!is.call(e)) return(invisible())
  if (!is.symbol(e[[1]])) mce_stop("the statement uses a construction this page does not read.")
  f <- as.character(e[[1]])
  if (!f %in% MCE_FUNS) mce_stop("%s() is not allowed for events. Use P(), or, and, not, -, subset, disjoint(), independent(), partition().", f)
  for (a in as.list(e)[-1]) mce_check(a)
  invisible()
}

# Atomerne ---------------------------------------------------------------------------------------
mce_atoms <- function(ev) {
  k <- length(ev)
  M <- as.matrix(expand.grid(rep(list(c(TRUE, FALSE)), k)))
  colnames(M) <- ev
  M
}
mce_atom_txt <- function(M, i, tex = FALSE) {
  parts <- vapply(colnames(M), function(nm) if (M[i, nm]) nm else if (tex) paste0(nm, "^c") else paste0(nm, "ᶜ"), "")
  paste(parts, collapse = if (tex) " \\cap " else " ∩ ")
}

# En hændelse som logisk vektor over atomerne
mce_set <- function(e, M) {
  n <- nrow(M)
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (nm %in% colnames(M)) return(M[, nm])
    if (nm %in% c("empty", "Ø")) return(rep(FALSE, n))
    if (nm %in% c("S", "Omega", "Ω")) return(rep(TRUE, n))
    mce_stop("unknown event %s. Declare it on the line events:.", nm)
  }
  if (!is.call(e)) mce_stop("'%s' is not an event.", paste(deparse(e), collapse = ""))
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  switch(f,
    "(" = mce_set(a[[1]], M),
    "%or%" = , "union" = Reduce(`|`, lapply(a, mce_set, M)),
    "%and%" = , "&" = , "intersect" = Reduce(`&`, lapply(a, mce_set, M)),
    "%minus%" = , "-" = { if (length(a) != 2) mce_stop("write A - B for the difference."); mce_set(a[[1]], M) & !mce_set(a[[2]], M) },
    "!" = !mce_set(a[[1]], M),
    "^" = { if (!identical(a[[2]], quote(c))) mce_stop("write the complement as A^c."); !mce_set(a[[1]], M) },
    mce_stop("'%s' is not an event.", paste(deparse(e), collapse = "")))
}

# Er udtrykket en hændelse (ingen P(), tal eller sammenligninger)?
mce_is_set <- function(e, M) {
  if (is.symbol(e)) return(as.character(e) %in% c(colnames(M), "empty", "S", "Omega"))
  if (!is.call(e)) return(FALSE)
  f <- as.character(e[[1]])
  if (f == "-" && length(e) == 3) return(mce_is_set(e[[2]], M) && mce_is_set(e[[3]], M))
  f %in% c("(", "%or%", "%and%", "%minus%", "union", "intersect", "!", "^") &&
    all(vapply(as.list(e)[-1], function(x) identical(x, quote(c)) || mce_is_set(x, M), TRUE))
}

# Et lineært udtryk i P(...): list(a = koefficienter over atomerne, c = konstant)
mce_lin <- function(e, M) {
  n <- nrow(M)
  if (is.numeric(e)) return(list(a = rep(0, n), c = e))
  if (is.symbol(e) && as.character(e) %in% c("pi")) return(list(a = rep(0, n), c = pi))
  if (!is.call(e)) mce_stop("'%s' is not a probability. Write P(%s).", paste(deparse(e), collapse = ""), paste(deparse(e), collapse = ""))
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  if (f == "P") {
    if (is.call(a[[1]]) && identical(a[[1]][[1]], as.symbol("|"))) mce_stop("P(A | B) can only be compared with a number, e.g. P(A | B) == 0.5.")
    return(list(a = as.numeric(mce_set(a[[1]], M)), c = 0))
  }
  if (f == "(") return(mce_lin(a[[1]], M))
  if (f %in% c("+", "-")) {
    if (length(a) == 1) { x <- mce_lin(a[[1]], M); return(if (f == "-") list(a = -x$a, c = -x$c) else x) }
    x <- mce_lin(a[[1]], M); y <- mce_lin(a[[2]], M); s <- if (f == "-") -1 else 1
    return(list(a = x$a + s * y$a, c = x$c + s * y$c))
  }
  if (f %in% c("*", "/")) {
    x <- mce_lin(a[[1]], M); y <- mce_lin(a[[2]], M)
    if (f == "/") { if (any(y$a != 0)) mce_stop("divide only by numbers."); return(list(a = x$a / y$c, c = x$c / y$c)) }
    if (any(x$a != 0) && any(y$a != 0)) mce_stop("a product of two probabilities is not linear. Use independent(A, B).")
    if (any(x$a != 0)) return(list(a = x$a * y$c, c = x$c * y$c))
    return(list(a = y$a * x$c, c = y$c * x$c))
  }
  if (f == "^" && is.numeric(a[[2]])) { x <- mce_lin(a[[1]], M); if (any(x$a != 0)) mce_stop("powers of probabilities are not linear."); return(list(a = x$a, c = x$c^a[[2]])) }
  mce_stop("'%s' cannot be read as a probability.", paste(deparse(e), collapse = ""))
}

# Båndene: list(M, eq = liste af list(a, b) med a·p = b, le = a·p ≤ b, empty = atomer tvunget tomme, allpos)
mce_state <- function(M) list(M = M, eq = list(list(a = rep(1, nrow(M)), b = 1)), le = list(), empty = rep(FALSE, nrow(M)), allpos = FALSE,
                              indep = list())

# Hjørnerne (atomernes sandsynligheder). NULL, hvis båndene er umulige
mce_vertices <- function(S) {
  free <- which(!S$empty)
  n <- length(free)
  eqA <- do.call(rbind, lapply(S$eq, function(r) r$a[free])); eqb <- vapply(S$eq, `[[`, 0, "b")
  ns <- length(S$le)
  leA <- if (ns) do.call(rbind, lapply(S$le, function(r) r$a[free])) else matrix(0, 0, n)
  leb <- if (ns) vapply(S$le, `[[`, 0, "b") else numeric()
  A <- rbind(cbind(eqA, matrix(0, nrow(eqA), ns)), cbind(leA, diag(1, ns, ns)))
  b <- c(eqb, leb)
  nv <- ncol(A)
  q <- qr(t(A))
  keep <- sort(q$pivot[seq_len(q$rank)])
  Ar <- A[keep, , drop = FALSE]; br <- b[keep]
  m <- nrow(Ar)
  if (choose(nv, m) > MCE_MAX_COMBOS) mce_stop("too many constraints to check exactly. Use at most 4 events and fewer inequalities.")
  cmb <- combn(nv, m)
  V <- list()
  for (j in seq_len(ncol(cmb))) {
    B <- cmb[, j]
    qb <- qr(Ar[, B, drop = FALSE])
    if (qb$rank < m) next
    zb <- qr.coef(qb, br)
    if (any(zb < -MCE_TOL)) next
    z <- numeric(nv); z[B] <- pmax(zb, 0)
    if (max(abs(A %*% z - b)) > 1e-7) next
    p <- numeric(nrow(S$M)); p[free] <- z[seq_len(n)]
    V[[length(V) + 1]] <- round(p, 12)
  }
  if (!length(V)) return(NULL)
  unique(do.call(rbind, V))
}

mce_range <- function(a, V) { v <- as.vector(V %*% a); c(min(v), max(v)) }

# Tilføj et udsagn som forudsætning (scenariets linjer og "if"-delen)
mce_add <- function(S, e) {
  M <- S$M
  if (!is.call(e)) mce_stop("'%s' cannot be used as an assumption.", paste(deparse(e), collapse = ""))
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  if (f == "(") return(mce_add(S, a[[1]]))
  if (f == "&&") return(mce_add(mce_add(S, a[[1]]), a[[2]]))
  if (f == "allpos") { S$allpos <- TRUE; return(S) }
  set_empty <- function(S, D) { S$empty <- S$empty | D; S }
  if (f == "%subset%") return(set_empty(S, mce_set(a[[1]], M) & !mce_set(a[[2]], M)))
  if (f == "disjoint") return(set_empty(S, Reduce(`|`, combn(seq_along(a), 2, function(ij) mce_set(a[[ij[1]]], M) & mce_set(a[[ij[2]]], M), simplify = FALSE))))
  if (f == "partition") return(set_empty(S, mce_partition_bad(a, M)))
  if (f == "independent") { S$indep <- c(S$indep, list(vapply(a, function(x) paste(deparse(x), collapse = ""), ""))); return(S) }
  if (f %in% c("==", "!=") && mce_is_set(a[[1]], M) && mce_is_set(a[[2]], M)) {
    if (f == "!=") mce_stop("'A != B' cannot be used as an assumption.")
    return(set_empty(S, xor(mce_set(a[[1]], M), mce_set(a[[2]], M))))
  }
  if (f %in% c("==", "<=", "<", ">=", ">")) {
    L <- mce_cmp_lin(a[[1]], a[[2]], M)
    if (!is.null(L$cond)) S$le <- c(S$le, list(list(a = -L$cond, b = 0)))   # P(B) ≥ 0 (altid sandt, men gør betingelsen synlig)
    r <- list(a = L$a, b = -L$c)
    if (f == "==") S$eq <- c(S$eq, list(r))
    else if (f %in% c("<=", "<")) S$le <- c(S$le, list(r))
    else S$le <- c(S$le, list(list(a = -r$a, b = -r$b)))
    return(S)
  }
  mce_stop("'%s' cannot be used as an assumption.", paste(deparse(e), collapse = ""))
}

# Venstre minus højre som lineært udtryk. P(A | B) mod et tal c: P(A ∩ B) − c·P(B) (kræver P(B) > 0)
mce_cmp_lin <- function(l, r, M) {
  is_cond <- function(x) is.call(x) && identical(x[[1]], as.symbol("P")) && is.call(x[[2]]) && identical(x[[2]][[1]], as.symbol("|"))
  if (is_cond(l) || is_cond(r)) {
    if (is_cond(r)) { tmp <- l; l <- r; r <- tmp; flip <- TRUE } else flip <- FALSE
    c0 <- mce_lin(r, M)
    if (any(c0$a != 0)) mce_stop("P(A | B) can only be compared with a number, e.g. P(A | B) == 0.5.")
    A <- mce_set(l[[2]][[2]], M); B <- mce_set(l[[2]][[3]], M)
    a <- as.numeric(A & B) - c0$c * as.numeric(B)
    out <- list(a = if (flip) -a else a, c = 0, cond = as.numeric(B))
    return(out)
  }
  x <- mce_lin(l, M); y <- mce_lin(r, M)
  list(a = x$a - y$a, c = x$c - y$c)
}

# Atomer, der skal være tomme, for at A₁, …, Aₘ er en partition: parvise snit og resten af S
mce_partition_bad <- function(a, M) {
  sets <- lapply(a, mce_set, M)
  bad <- !Reduce(`|`, sets)
  if (length(sets) > 1) for (ij in combn(seq_along(sets), 2, simplify = FALSE)) bad <- bad | (sets[[ij[1]]] & sets[[ij[2]]])
  bad
}

# Uafhængighed i scenariet: P(∩ af en delmængde) = produktet for hver delmængde med mindst to hændelser. Det er
# lineært, når alle undtagen én af sandsynlighederne er faste under de øvrige forudsætninger
mce_apply_indep <- function(S) {
  pending <- S$indep
  S$indep <- list()
  V <- mce_vertices(S)
  if (is.null(V) || !length(pending)) return(list(S = S, V = V))
  for (nm in pending) {
    subs <- unlist(lapply(2:length(nm), function(k) combn(nm, k, simplify = FALSE)), recursive = FALSE)
    for (sub in subs) {
      sets <- lapply(sub, function(x) mce_set(str2lang(x), S$M))
      rg <- lapply(sets, function(s) mce_range(as.numeric(s), V))
      fixed <- vapply(rg, function(r) r[2] - r[1] < MCE_TOL, TRUE)
      if (sum(!fixed) > 1) mce_stop("independent: %s needs all but one of the probabilities to be known.", paste(nm, collapse = ", "))
      prodf <- prod(vapply(rg[fixed], `[`, 0, 1))
      inter <- as.numeric(Reduce(`&`, sets))
      S$eq <- c(S$eq, list(if (any(!fixed)) list(a = inter - prodf * as.numeric(sets[[which(!fixed)]]), b = 0)
                           else list(a = inter, b = prodf)))
    }
  }
  list(S = S, V = mce_vertices(S))
}

mce_fmt <- function(v) fmt_txt(snap(v, 1e-9))

# "P(A ∪ B ∪ C) can be anything from 0.75 to 1" eller "P(A − B) = 0.55 in all cases"
mce_range_txt <- function(lhs_tex, lo, hi) {
  if (hi - lo < MCE_TOL) sprintf("\\(%s = %s\\) in all cases", lhs_tex, mce_fmt(lo))
  else sprintf("\\(%s\\) can be anything from %s to %s", lhs_tex, mce_fmt(lo), mce_fmt(hi))
}

# Et modeksempel: atomerne med positiv sandsynlighed i hjørnet p
mce_cex <- function(p, M) {
  nz <- which(p > MCE_TOL)
  sprintf("Counterexample: %s, all other atoms 0.", paste(vapply(nz, function(i) sprintf("\\(P(%s) = %s\\)", mce_atom_txt(M, i, TRUE), mce_fmt(p[i])), ""),
                                                            collapse = ", "))
}

# Udsagnet som TeX
mce_tex <- function(e) {
  if (is.symbol(e)) { nm <- as.character(e); return(switch(nm, empty = "\\emptyset", Omega = "S", nm)) }
  if (is.numeric(e)) return(fmt(e))
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  bin <- c("%or%" = "\\cup", "%and%" = "\\cap", "&" = "\\cap", "%minus%" = "-", "%subset%" = "\\subseteq", "==" = "=", "!=" = "\\ne",
           "<=" = "\\le", "<" = "<", ">=" = "\\ge", ">" = ">", "|" = "\\mid", "+" = "+", "*" = "\\cdot", "/" = "/")
  if (f == "-" && length(a) == 2) return(paste(mce_tex(a[[1]]), "-", mce_tex(a[[2]])))
  if (f == "-") return(paste0("-", mce_tex(a[[1]])))
  if (f %in% names(bin)) return(paste(mce_tex(a[[1]]), bin[[f]], mce_tex(a[[2]])))
  switch(f,
    "(" = sprintf("(%s)", mce_tex(a[[1]])),
    "P" = sprintf("P(%s)", mce_tex(a[[1]])),
    "^" = sprintf("%s^c", if (is.symbol(a[[1]])) mce_tex(a[[1]]) else sprintf("(%s)", mce_tex(a[[1]]))),
    "!" = sprintf("\\text{not } %s", mce_tex(a[[1]])),
    "&&" = paste(mce_tex(a[[1]]), "\\text{ and }", mce_tex(a[[2]])),
    "union" = paste(vapply(a, mce_tex, ""), collapse = " \\cup "),
    "intersect" = paste(vapply(a, mce_tex, ""), collapse = " \\cap "),
    "allpos" = "P(\\{x\\}) > 0 \\text{ for all } x \\in S",
    "if_then" = sprintf("\\text{if } %s \\text{, then } %s", mce_tex(a[[1]]), mce_tex(a[[2]])),
    sprintf("\\text{%s}(%s)", f, paste(vapply(a, mce_tex, ""), collapse = ", ")))
}

# Afgør et udsagn: nec = gælder nødvendigvis, poss = kan gælde (NA = ukendt), why = begrundelsen
mce_eval <- function(e, S, V) {
  M <- S$M
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  if (f == "(") return(mce_eval(a[[1]], S, V))
  maxp <- apply(V, 2, max)
  must_empty <- S$empty | (S$allpos & maxp <= MCE_TOL)
  rngD <- function(D) mce_range(as.numeric(D), V)
  # D skal være tom (subset, disjoint, == empty, partition) eller ikke-tom
  want_empty <- function(D, what) {
    nec <- all(must_empty[D])
    r <- rngD(D)
    poss <- r[1] <= MCE_TOL
    why <- if (nec) sprintf("%s contains only atoms that are empty by the assumptions.", what)
      else {
        i <- which(D & !must_empty)[1]
        pi <- V[which.max(V[, i]), ]
        if (r[2] <= MCE_TOL) sprintf("%s has probability 0, but it can be non-empty: the atom \\(%s\\) can contain an outcome with probability 0 (assume \"all outcomes positive\" to exclude that).", what, mce_atom_txt(M, i, TRUE))
        else if (r[1] > MCE_TOL && r[2] - r[1] < MCE_TOL) sprintf("%s has probability %s in all cases, so it is never empty.", what, mce_fmt(r[1]))
        else if (r[1] > MCE_TOL) sprintf("%s has probability from %s to %s, so it is never empty.", what, mce_fmt(r[1]), mce_fmt(r[2]))
        else sprintf("%s has probability from %s to %s, so it is not necessarily empty. %s", what, mce_fmt(r[1]), mce_fmt(r[2]), mce_cex(V[which.max(as.vector(V %*% as.numeric(D))), ], M))
      }
    list(nec = nec, poss = poss, why = why)
  }
  want_nonempty <- function(D, what) {
    r <- rngD(D)
    nec <- r[1] > MCE_TOL
    poss <- !all(must_empty[D])
    why <- if (nec) sprintf("%s has probability at least %s > 0, so it is not empty.", what, mce_fmt(r[1]))
      else if (!poss) sprintf("%s is empty by the assumptions.", what)
      else sprintf("%s has probability from %s to %s, and it can be empty. %s", what, mce_fmt(r[1]), mce_fmt(r[2]), mce_cex(V[which.min(as.vector(V %*% as.numeric(D))), ], M))
    list(nec = nec, poss = poss, why = why)
  }
  neg <- function(r) list(nec = if (is.na(r$poss)) NA else !r$poss, poss = if (is.na(r$nec)) NA else !r$nec, why = r$why)
  set_pred <- function(f, a, negate) {
    D <- switch(f,
      "%subset%" = mce_set(a[[1]], M) & !mce_set(a[[2]], M),
      "disjoint" = Reduce(`|`, combn(seq_along(a), 2, function(ij) mce_set(a[[ij[1]]], M) & mce_set(a[[ij[2]]], M), simplify = FALSE)),
      "partition" = mce_partition_bad(a, M),
      "==" = xor(mce_set(a[[1]], M), mce_set(a[[2]], M)))
    what <- switch(f, "%subset%" = sprintf("\\(%s - %s\\)", mce_tex(a[[1]]), mce_tex(a[[2]])),
                   "disjoint" = sprintf("\\(%s\\)", paste(vapply(a, mce_tex, ""), collapse = " \\cap ")),
                   "partition" = "the overlaps and the part outside the union",
                   "==" = if (identical(a[[2]], quote(empty))) sprintf("\\(%s\\)", mce_tex(a[[1]])) else
                     sprintf("the symmetric difference of \\(%s\\) and \\(%s\\)", mce_tex(a[[1]]), mce_tex(a[[2]])))
    if (negate) want_nonempty(D, what) else want_empty(D, what)
  }
  if (f %in% c("%subset%", "disjoint", "partition")) return(set_pred(f, a, FALSE))
  if (f %in% c("==", "!=") && mce_is_set(a[[1]], M) && mce_is_set(a[[2]], M)) return(set_pred("==", a, f == "!="))
  if (f == "!") {
    inner <- a[[1]]
    while (is.call(inner) && identical(inner[[1]], as.symbol("("))) inner <- inner[[2]]
    g <- as.character(inner[[1]]); b <- as.list(inner)[-1]
    if (g %in% c("%subset%", "disjoint", "partition")) return(set_pred(g, b, TRUE))
    if (g %in% c("==", "!=") && mce_is_set(b[[1]], M) && mce_is_set(b[[2]], M)) return(set_pred("==", b, g == "=="))
    return(neg(mce_eval(inner, S, V)))
  }
  if (f == "&&") {
    x <- mce_eval(a[[1]], S, V); y <- mce_eval(a[[2]], S, V)
    return(list(nec = x$nec && y$nec, poss = if (isFALSE(x$poss) || isFALSE(y$poss)) FALSE else NA, why = paste(x$why, y$why)))
  }
  if (f == "if_then") {
    S2 <- mce_add(S, a[[1]])
    A2 <- mce_apply_indep(S2)
    if (is.null(A2$V)) return(list(nec = TRUE, poss = TRUE, why = "The condition can never hold under the assumptions, so the statement is vacuously true."))
    r <- mce_eval(a[[2]], A2$S, A2$V)
    r$why <- paste("Under the condition:", r$why)
    return(r)
  }
  if (f == "independent") {
    X <- mce_set(a[[1]], M); Y <- mce_set(a[[2]], M)
    rx <- rngD(X); ry <- rngD(Y)
    g <- function(p) sum(p[X & Y]) - sum(p[X]) * sum(p[Y])
    lin_case <- function(fixed_v, other) {
      d <- as.numeric(X & Y) - fixed_v * as.numeric(other)
      r <- mce_range(d, V)
      nec <- abs(r[1]) <= MCE_TOL && abs(r[2]) <= MCE_TOL
      lhs <- sprintf("P(%s \\cap %s) - P(%s)P(%s)", mce_tex(a[[1]]), mce_tex(a[[2]]), mce_tex(a[[1]]), mce_tex(a[[2]]))
      why <- paste0(mce_range_txt(lhs, r[1], r[2]), if (nec) ", so it is always 0." else if (r[2] - r[1] < MCE_TOL) ", so it is never 0." else
                      paste0(", so it is not always 0. ", mce_cex(V[which.max(abs(as.vector(V %*% d))), ], M)))
      list(nec = nec, poss = r[1] <= MCE_TOL && r[2] >= -MCE_TOL, why = why)
    }
    if (rx[2] - rx[1] < MCE_TOL) return(lin_case(rx[1], Y))
    if (ry[2] - ry[1] < MCE_TOL) return(lin_case(ry[1], X))
    pts <- rbind(V, if (nrow(V) > 1) t(combn(nrow(V), 2, function(ij) (V[ij[1], ] + V[ij[2], ]) / 2)))
    gv <- apply(pts, 1, g)
    if (any(abs(gv) > MCE_TOL)) {
      poss <- if (any(abs(gv) <= MCE_TOL) || (any(gv > 0) && any(gv < 0))) TRUE else NA
      return(list(nec = FALSE, poss = poss, why = paste("\\(P(A \\cap B) \\ne P(A)P(B)\\) in some cases.", mce_cex(pts[which.max(abs(gv)), ], M))))
    }
    return(list(nec = NA, poss = TRUE, why = "Independence is not linear here, and no counterexample was found."))
  }
  if (f %in% c("==", "!=", "<=", "<", ">=", ">")) {
    L <- mce_cmp_lin(a[[1]], a[[2]], M)
    if (!is.null(L$cond)) {
      rb <- mce_range(L$cond, V)
      if (rb[1] <= MCE_TOL) return(list(nec = NA, poss = NA, why = "The condition can have probability 0, so the conditional probability is not always defined."))
    }
    r <- mce_range(L$a, V) + L$c
    tol <- MCE_TOL
    nec <- switch(f, "==" = abs(r[1]) <= tol && abs(r[2]) <= tol, "!=" = r[1] > tol || r[2] < -tol,
                  "<=" = r[2] <= tol, "<" = r[2] < -tol, ">=" = r[1] >= -tol, ">" = r[1] > tol)
    poss <- switch(f, "==" = r[1] <= tol && r[2] >= -tol, "!=" = !(abs(r[1]) <= tol && abs(r[2]) <= tol),
                   "<=" = r[1] <= tol, "<" = r[1] < -tol, ">=" = r[2] >= -tol, ">" = r[2] > tol)
    # Begrundelsen med venstre sides interval, når højre side er et tal
    rhs <- mce_lin(if (is.null(L$cond)) a[[2]] else 0, M)
    const_rhs <- is.null(L$cond) && all(rhs$a == 0)
    lhs_tex <- if (const_rhs) mce_tex(a[[1]]) else if (!is.null(L$cond)) {
      sprintf("P(%s) - %s P(%s)", mce_tex(call("%and%", a[[1]][[2]][[2]], a[[1]][[2]][[3]])), mce_tex(a[[2]]), mce_tex(a[[1]][[2]][[3]]))
    } else sprintf("%s - (%s)", mce_tex(a[[1]]), mce_tex(a[[2]]))
    shift <- if (const_rhs) rhs$c else 0
    claim_tex <- mce_tex(e)
    verdict_txt <- if (nec) "always holds" else if (poss) "is not certain" else "never holds"
    why <- sprintf("%s, so \\(%s\\) %s.", mce_range_txt(lhs_tex, r[1] + shift, r[2] + shift), claim_tex, verdict_txt)
    if (!nec && r[2] - r[1] > tol) {
      bad <- switch(f, "==" = if (abs(r[2]) > abs(r[1])) which.max(V %*% L$a) else which.min(V %*% L$a), "!=" = 1,
                    "<=" = , "<" = which.max(V %*% L$a), ">=" = , ">" = which.min(V %*% L$a))
      why <- paste(why, mce_cex(V[bad, ], M))
    }
    return(list(nec = nec, poss = poss, why = why))
  }
  if (f == "allpos") mce_stop("\"all outcomes positive\" is an assumption. Use it in the scenario or after if.")
  mce_stop("'%s' cannot be read as a statement.", paste(deparse(e), collapse = ""))
}

# Læs scenariet: hændelserne, forudsætningerne og hjørnerne
mce_scenario <- function(scenario) {
  L <- mc_lines(norm_math(scenario))
  evl <- grep("^\\s*(events|hændelser|haendelser)\\s*:", L, ignore.case = TRUE)
  ev <- trimws(strsplit(sub("^[^:]*:", "", L[evl[1]]), "[,;[:space:]]+")[[1]])
  ev <- ev[nzchar(ev)]
  if (!length(ev)) mce_stop("write the events after events:, e.g. events: A, B, C.")
  if (length(ev) > 4) mce_stop("at most 4 events (16 atoms).")
  if (any(!grepl("^[A-Z][A-Za-z0-9_]*$", ev))) mce_stop("the events must be names starting with a capital letter, e.g. A, B, C.")
  if (any(ev %in% c("P", "S"))) mce_stop("P and S cannot be used as event names.")
  M <- mce_atoms(ev)
  S <- mce_state(M)
  for (ln in L[-evl[1]]) {
    if (grepl("^\\s*(independent|uafhængige|uafhaengige)\\s*:", ln, ignore.case = TRUE)) {
      nm <- trimws(strsplit(sub("^[^:]*:", "", ln), "[,;[:space:]]+")[[1]]); nm <- nm[nzchar(nm)]
      if (length(nm) < 2 || any(!nm %in% ev)) mce_stop("write independent: A, B with declared events.")
      S$indep <- c(S$indep, list(nm))
      next
    }
    if (grepl("~", ln)) mce_stop("events: cannot be combined with random variables (%s).", ln)
    e <- tryCatch(mce_parse(ln), mc_error = function(err) mce_stop("Check the scenario, line '%s': %s", ln, conditionMessage(err)))
    S <- tryCatch(mce_add(S, e), mc_error = function(err) mce_stop("Check the scenario, line '%s': %s", ln, conditionMessage(err)))
  }
  A <- mce_apply_indep(S)
  if (is.null(A$V)) mce_stop("The scenario is impossible: no probabilities satisfy all the assumptions. Check the numbers (e.g. P(A ∩ B) cannot exceed P(A)).")
  A
}

# Interval for et lineært udtryk under scenariet (bruges af testene og noten)
mc_events_range <- function(scenario, expr) {
  A <- mce_scenario(scenario)
  L <- mce_lin(mce_parse(expr), A$S$M)
  mce_range(L$a, A$V) + L$c
}

MCE_VERDICT_TXT <- c(sand = "necessarily true", ikke_noedv = "not necessarily true", falsk = "certainly false", tvivl = "uncertain",
                     fejl = "cannot be read")

solve_mc_events <- function(scenario, claims_txt) {
  A <- mce_scenario(scenario)
  S <- A$S; V <- A$V; M <- S$M
  claims <- mc_parse_claims(norm_math(claims_txt))
  if (!length(claims)) mc_stop("Write at least one statement.")
  results <- list(); steps <- list(); rows <- list()
  for (cl in claims) {
    r <- tryCatch({
      e <- mce_parse(cl$txt)
      ev <- mce_eval(e, S, V)
      verdict <- if (is.na(ev$nec)) "tvivl" else if (ev$nec) "sand" else if (isFALSE(ev$poss)) "falsk" else "ikke_noedv"
      list(verdict = verdict, why = ev$why, tex = mce_tex(e))
    }, mc_error = function(err) list(verdict = "fejl", why = conditionMessage(err), tex = NULL))
    r$nr <- cl$nr; r$txt <- cl$txt
    results[[length(results) + 1]] <- r
    v_txt <- MCE_VERDICT_TXT[[r$verdict]]
    why <- paste0(toupper(substr(r$why, 1, 1)), substring(r$why, 2))
    steps[[length(steps) + 1]] <- step(sprintf("(%s) %s%s. %s", cl$nr, toupper(substr(v_txt, 1, 1)), substring(v_txt, 2), why), r$tex)
    rows[[length(rows) + 1]] <- data.frame(check.names = FALSE, "Nr" = cl$nr, "Claim" = cl$txt, "Verdict" = v_txt)
  }
  vs <- vapply(results, `[[`, "", "verdict")
  pick <- function(v) { nrs <- vapply(results, `[[`, "", "nr")[vs %in% v]; if (length(nrs)) paste(sprintf("(%s)", nrs), collapse = ", ") else "none" }
  answers <- list(answer("\\text{Certainly true}", sprintf("\\text{%s}", pick("sand")), rel = ":"),
                  answer("\\text{Not necessarily true}", sprintf("\\text{%s}", pick(c("ikke_noedv", "falsk"))), rel = ":"))
  if (any(vs %in% c("tvivl", "fejl"))) answers <- c(answers, list(answer("\\text{Decide yourself}", sprintf("\\text{%s}", pick(c("tvivl", "fejl"))), rel = ":")))
  rg <- t(apply(V, 2, range))
  atoms <- data.frame(check.names = FALSE, "Atom" = vapply(seq_len(nrow(M)), function(i) mce_atom_txt(M, i), ""),
                      "Min" = vapply(rg[, 1], mce_fmt, ""), "Max" = vapply(rg[, 2], mce_fmt, ""),
                      "Empty?" = ifelse(S$empty, "yes (assumed)", ifelse(rg[, 2] <= MCE_TOL, if (S$allpos) "yes (probability 0)" else "can be, probability 0", "can be")))
  tab <- do.call(rbind, rows)
  attr(tab, "align") <- "left"
  res <- new_result(answers, c(list(step(sprintf("%d events give %d atoms (the parts of S in each combination of the events and their complements). The assumptions are linear constraints on the atoms' probabilities. The smallest and largest value of each probability are found exactly in the corners of the feasible region. An atom with probability 0 can still contain outcomes, unless \"all outcomes positive\" is assumed.", ncol(M), nrow(M)))), steps),
    table = tab,
    notes = list(sprintf("Answer in the exam with the necessarily true ones, e.g. \"%s\". \"Not necessarily true\" means that the statement fails in at least one case allowed by the assumptions (a counterexample is shown); \"certainly false\" means that it never holds.", pick("sand"))))
  res$mc <- results
  res$extra <- list(list(title = "The atoms: smallest and largest possible probability under the assumptions", df = atoms))
  res$main <- 0
  res$table_caption <- "Each statement with its verdict. \"Necessarily true\" holds in every case the assumptions allow."
  res
}
