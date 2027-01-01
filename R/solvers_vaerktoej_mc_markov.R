# Multiple choice-tjek: udsagn om Markovkæder ([IPSR] 11.2, Ugeseddel 13) ---------------------------------------
#
# Scenariet starter med "markov:". To tilstande:
#   A. Konkret kæde: matricen eller pilene står under "markov:" (samme format som siden Markov chains), evt. med
#      "start: X0 = 3" og "states: 0, 1, 2". Alt regnes eksakt ud fra P og grafen.
#   B. "markov: any finite chain": udsagnet skal gælde for ALLE endelige kæder. Der ledes efter et modeksempel i et
#      fast bibliotek (K1–K8) og i alle grafstrukturer med r <= 3 (353) med ligelige sandsynligheder. Findes intet,
#      er dommen "Certainly true (theorem)", hvis en kendt regel dækker udsagnet, og ellers "No counterexample found".
# Brugerens tekst evalueres aldrig: den oversættes, parses med str2lang og gennemgås med en hvidliste.
# Genbruger parse_markov, parse_markov_start, markov_structure, markov_stationary, markov_atoms, markov_path_prob og
# markov_diagram fra R/solvers_kap11_markov.R.

MKC_TOL <- 1e-12

mc_is_markov <- function(scenario) any(grepl("^\\s*markov\\s*:", mc_lines(norm_math(scenario %||% "")), ignore.case = TRUE))

# Ordforråd --------------------------------------------------------------------------------------------------------
MKC_CHAIN_WORDS <- c("irreducible", "aperiodic", "periodic", "has_limiting", "has_stationary", "unique_stationary",
                     "all_recurrent", "has_transient", "has_absorbing", "has_selfloop", "always_absorbed",
                     "r", "classes", "n_stationary")
MKC_STATE_FUNS <- c("recurrent", "transient", "absorbing", "aperiodic", "periodic", "period", "selfloop", "mean_return",
                    "stays_in_class")
MKC_FUNS <- c(MKC_STATE_FUNS, "steps", "same_class", "%->%", "%<->%", "stationary", "independent", "same", "sample",
              ".P", ".implies", ".some", ".all", "(", "!", "&&", "||", "==", "!=", "<", "<=", ">", ">=", "+", "-", "*", "/",
              "|")
MKC_SUGGEST <- c(MKC_CHAIN_WORDS, MKC_STATE_FUNS, "steps", "same_class", "stationary", "independent", "same", "sample")
# Kursets danske ord
MKC_DANISH <- c("irreducibel" = "irreducible", "aperiodisk" = "aperiodic", "periodisk" = "periodic",
                "rekurrent" = "recurrent", "absorberende" = "absorbing", "grænsefordeling" = "has_limiting",
                "stationær" = "has_stationary")

mkc_suggest <- function(w) {
  d <- adist(tolower(w), tolower(MKC_SUGGEST))
  if (min(d) <= 3) sprintf(" Did you mean %s?", MKC_SUGGEST[which.min(d)]) else ""
}

# Teksten → R-syntaks. P(...) tages ud som rå tekst (læses med markov_atoms), så "=" og "," inde i P ikke forstyrrer
mkc_translate <- function(txt, probs) {
  t <- norm_math(trimws(txt))
  t <- gsub("↔", "<->", t, fixed = TRUE); t <- gsub("→", "->", t, fixed = TRUE)
  t <- gsub("selv-løkke|selvløkke", "selfloop", t, ignore.case = TRUE)
  for (k in names(MKC_DANISH)) t <- gsub(sprintf("\\b%s\\b", k), MKC_DANISH[[k]], t, perl = TRUE, ignore.case = TRUE)
  # P( … ) med balancerede parenteser → .P(k)
  repeat {
    m <- regexpr("(?<![A-Za-z0-9_.])P\\s*\\(", t, perl = TRUE)
    if (m < 0) break
    open <- m + attr(m, "match.length") - 1
    ch <- strsplit(t, "")[[1]]; depth <- 0; close <- NA
    for (k in open:length(ch)) {
      if (ch[k] == "(") depth <- depth + 1
      if (ch[k] == ")") { depth <- depth - 1; if (depth == 0) { close <- k; break } }
    }
    if (is.na(close)) mc_stop("a bracket in P( … ) is not closed.")
    probs$list <- c(probs$list, substr(t, open + 1, close - 1))
    t <- paste0(substr(t, 1, m - 1), sprintf(".P(%d)", length(probs$list)), substr(t, close + 1, nchar(t)))
  }
  # "for some i: …" eller "… for some i" (og for all)
  q <- regmatches(t, regexec("^for (some|all) ([a-z])\\s*:\\s*(.*)$", t))[[1]]
  if (!length(q)) { q <- regmatches(t, regexec("^(.*?)\\s+for (some|all) ([a-z])\\s*$", t))[[1]]; if (length(q)) q <- q[c(1, 3, 4, 2)] }
  if (length(q)) return(sprintf(".%s(%s, (%s))", q[2], q[3], mkc_translate(q[4], probs)))
  m <- regmatches(t, regexec("^(if|hvis)\\s+(.*?)\\s+(then|så)\\s+(.*)$", t, ignore.case = TRUE))[[1]]
  if (length(m)) return(sprintf(".implies((%s), (%s))", mkc_translate(m[3], probs), mkc_translate(m[5], probs)))
  t <- gsub("<->", "\u0001", t, fixed = TRUE)
  t <- gsub("->", " %->% ", t, fixed = TRUE)
  t <- gsub("\u0001", " %<->% ", t, fixed = TRUE)
  t <- gsub("\\b(and|og)\\b", " && ", t, perl = TRUE)
  t <- gsub("\\b(or|eller)\\b", " || ", t, perl = TRUE)
  t <- gsub("\\b(not|ikke)\\b", " ! ", t, perl = TRUE)
  t <- gsub("(?<![<>!=])=(?!=)", "==", t, perl = TRUE)
  t
}

# Påstanden som udtryk med attributten probs (teksterne i P( … ))
mkc_parse <- function(txt, states = NULL, general = FALSE) {
  probs <- new.env(); probs$list <- character()
  tr <- mkc_translate(txt, probs)
  e <- tryCatch(str2lang(tr), error = function(err) mc_stop("cannot read the statement. Check the brackets, and write e.g. if irreducible then aperiodic."))
  mkc_check(e, states, general, bound = character())
  structure(list(e = e, probs = probs$list), class = "mkc_claim")
}

mkc_is_time <- function(nm) grepl("^X([0-9]+|n)$", nm)

mkc_check <- function(e, states, general, bound) {
  if (is.numeric(e)) return(invisible())
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (nm %in% c(MKC_CHAIN_WORDS, "i", "j", "Inf", "...", bound) || mkc_is_time(nm) || nm %in% states) return(invisible())
    mc_stop(sprintf("unknown word '%s'.%s", nm, mkc_suggest(nm)))
  }
  if (!is.call(e) || !is.symbol(e[[1]])) mc_stop("the statement uses a construction this page does not read.")
  f <- as.character(e[[1]])
  if (!f %in% MKC_FUNS) mc_stop(sprintf("%s() is not allowed for Markov chains.%s", f, mkc_suggest(f)))
  a <- as.list(e)[-1]
  if (f %in% c(".some", ".all")) return(mkc_check(a[[2]], states, general, c(bound, as.character(a[[1]]))))
  if (f == ".P") return(invisible())
  for (x in a) mkc_check(x, states, general, bound)
  if (!general && length(states) && f %in% c(MKC_STATE_FUNS, "steps", "same_class", "%->%", "%<->%")) {
    for (x in a) if (is.numeric(x) && !rnum(x) %in% states) {
      mc_stop(sprintf("'%s' is not a state. The states are %s.", rnum(x), paste(states, collapse = ", ")))
    }
  }
  if (general && f %in% c(MKC_STATE_FUNS, "steps", "same_class", "%->%", "%<->%") &&
      any(vapply(a, is.numeric, TRUE))) mc_stop("in a general chain, write the states as i and j (they mean all states).")
  invisible()
}

# Scenariet --------------------------------------------------------------------------------------------------------
# check_rows = FALSE: rækkesummer tjekkes ikke (visningen "Read as" viser dem i stedet)
mkc_scenario <- function(scenario, check_rows = TRUE) {
  L <- mc_lines(norm_math(scenario))
  k <- grep("^\\s*markov\\s*:", L, ignore.case = TRUE)[1]
  head <- trimws(sub("^[^:]*:", "", L[k]))
  other <- L[-k]
  alien <- grep("~|^\\s*(events|hændelser|haendelser|independent|uafh\\w*|parameter)\\b", other, ignore.case = TRUE, value = TRUE)
  if (length(alien)) mc_stop(sprintf("A Markov chain scenario has only the chain. Remove the line '%s' (or the markov: lines).", alien[1]))
  if (grepl("^(any|every|all|enhver|alle)\\b", head, ignore.case = TRUE)) {
    assume <- lapply(other, function(ln) tryCatch(mkc_parse(ln, general = TRUE),
      mc_error = function(err) mc_stop(sprintf("Check the assumption '%s': %s", ln, conditionMessage(err)))))
    for (i in seq_along(assume)) if (length(intersect(all.vars(assume[[i]]$e), c("i", "j")))) {
      mc_stop(sprintf("The assumption '%s' must be about the whole chain (no i or j).", other[i]))
    }
    return(list(mode = "B", assume = assume, assume_txt = other))
  }
  kw <- grepl("^(start|states|tilstande)\\s*:", other, ignore.case = TRUE)
  val <- function(key) { ln <- grep(sprintf("^%s\\s*:", key), other, ignore.case = TRUE, value = TRUE); if (length(ln)) trimws(sub("^[^:]*:", "", ln[1])) else "" }
  mat <- c(if (nzchar(head)) head, other[!kw])
  if (!length(mat)) mc_stop("Write the transition matrix under markov:, one row per state, or the arrows (1 -> 2: 0.4). For all chains, write markov: any finite chain.")
  pm <- tryCatch(parse_markov(paste(mat, collapse = "\n"), paste(val("states"), val("tilstande"))),
                 error = function(err) mc_stop(conditionMessage(err)))
  P <- pm$P
  if (any(P < -1e-12)) mc_stop("The transition probabilities must be ≥ 0.")
  rs <- rowSums(P); bad <- which(abs(rs - 1) > 1e-8)
  if (check_rows && length(bad)) mc_stop(sprintf("The row for state %s sums to %s, not 1. Each row of P must sum to 1.", pm$states[bad[1]], fmt_txt(rs[bad[1]])))
  start <- tryCatch(parse_markov_start(val("start"), pm$states), error = function(err) mc_stop(conditionMessage(err)))
  list(mode = "A", P = P, states = pm$states, start = start, start_txt = val("start"), fractions = pm$fractions)
}

# Kæderne: et miljø med P, navne og (dovent) strukturen --------------------------------------------------------------
mkc_chain <- function(P, states = as.character(seq_len(nrow(P))), name = NULL, arrows = NULL) {
  ch <- new.env()
  ch$P <- P; ch$states <- states; ch$name <- name; ch$arrows <- arrows
  ch
}

mkc_props <- function(ch) {
  if (!is.null(ch$st)) return(ch)
  P <- ch$P; r <- nrow(P); st <- markov_structure(P)
  A <- P > MKC_TOL
  per <- st$period; per[is.na(per)] <- Inf
  closed_k <- which(st$closed)
  mret <- rep(Inf, r)
  for (k in closed_k) { m <- st$cls == k; pi <- markov_stationary(P, m); mret[m] <- 1 / pi[m] }
  D <- matrix(Inf, r, r); diag(D) <- 0; cur <- diag(r) > 0
  for (n in seq_len(r)) { cur <- (cur %*% A) > 0; D[cur & is.infinite(D)] <- n }
  ch$st <- st; ch$per <- per; ch$mret <- mret; ch$D <- D; ch$closed_k <- closed_k
  ch
}

# Biblioteket: K1–K8 og alle strukturer med r <= 3 (ligelige sandsynligheder). Bygges én gang
MKC_LIB_ARROWS <- list(
  K1 = "1->2, 2->1", K2 = "1->1, 1->2, 2->1, 2->2", K3 = "1->1, 2->2", K4 = "1->1, 2->1, 2->2", K5 = "1->1, 2->3, 3->2",
  K6 = "1->1, 1->2, 2->3, 3->2", K7 = "1->2, 1->4, 2->3, 4->3, 3->1", K8 = "1->2, 1->3, 2->1, 2->3, 3->1, 3->2")
MKC_CACHE <- new.env()

mkc_from_arrows <- function(txt) {
  ar <- trimws(strsplit(txt, ",", fixed = TRUE)[[1]])
  pm <- parse_markov(paste(sprintf("%s: 1", ar), collapse = "\n"))
  pm$P / rowSums(pm$P)
}

mkc_library <- function() {
  if (!is.null(MKC_CACHE$lib)) return(MKC_CACHE$lib)
  lib <- lapply(names(MKC_LIB_ARROWS), function(nm) mkc_chain(mkc_from_arrows(MKC_LIB_ARROWS[[nm]]), name = nm, arrows = MKC_LIB_ARROWS[[nm]]))
  for (r in 1:3) {
    rows <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), r)))[-1, , drop = FALSE]   # ikke-tomme rækker
    idx <- as.matrix(expand.grid(rep(list(seq_len(nrow(rows))), r)))
    for (k in seq_len(nrow(idx))) {
      A <- rows[idx[k, ], , drop = FALSE] * 1
      lib <- c(lib, list(mkc_chain(A / rowSums(A))))
    }
  }
  MKC_CACHE$lib <- lib
  lib
}

mkc_arrows_txt <- function(ch) {
  if (!is.null(ch$arrows)) return(gsub("->", " → ", ch$arrows, fixed = TRUE))
  ij <- which(ch$P > MKC_TOL, arr.ind = TRUE); ij <- ij[order(ij[, 1], ij[, 2]), , drop = FALSE]
  paste(sprintf("%s → %s", ch$states[ij[, 1]], ch$states[ij[, 2]]), collapse = ", ")
}

# Evaluering på én kæde --------------------------------------------------------------------------------------------
# ctx: list(ch, env = tildelingen af i og j (indeks), start = fordeling med attributten t, probs, general, notes)
mkc_nostart <- function() stop(structure(class = c("mkc_nostart", "error", "condition"),
  list(message = "the statement depends on where the chain starts. Add a line start: X0 = … to the scenario.", call = NULL)))

mkc_state <- function(e, ctx) {
  e <- strip_paren(e)
  nm <- if (is.numeric(e)) rnum(e) else if (is.symbol(e)) as.character(e) else mc_stop("a state must be a name, e.g. 3 or i.")
  if (nm %in% names(ctx$env)) return(ctx$env[[nm]])
  k <- match(nm, ctx$ch$states)
  if (is.na(k)) mc_stop(sprintf("'%s' is not a state. The states are %s.", nm, paste(ctx$ch$states, collapse = ", ")))
  k
}

mkc_time <- function(e) {
  e <- strip_paren(e)
  if (!is.symbol(e) || !mkc_is_time(as.character(e))) mc_stop("write a time as X0, X3 or Xn.")
  t <- sub("^X", "", as.character(e))
  if (t == "n") NA_integer_ else as.integer(t)
}

mkc_atoms <- function(txt, ctx) {
  for (v in names(ctx$env)) txt <- gsub(sprintf("\\b%s\\b", v), ctx$ch$states[ctx$env[[v]]], txt, perl = TRUE)
  tryCatch(markov_atoms(txt, ctx$ch$states), error = function(err) mc_stop(conditionMessage(err)))
}

# P(hændelse | betingelse). Starten er en punktmasse fra betingelsen på det tidligste tidspunkt, ellers scenariets start
mkc_prob_atoms <- function(ev, cond, ctx) {
  all <- c(ev, cond); P <- ctx$ch$P
  tmin <- min(vapply(all, `[[`, 0L, "t"))
  pm <- Filter(function(a) a$t == tmin && sum(a$set) == 1, cond)
  if (length(pm)) { v0 <- as.numeric(pm[[1]]$set); t0 <- tmin }
  else if (!is.null(ctx$start) && tmin >= attr(ctx$start, "t")) { v0 <- as.numeric(ctx$start); t0 <- attr(ctx$start, "t") }
  else mkc_nostart()
  den <- if (length(cond)) markov_path_prob(P, v0, t0, cond) else 1
  if (den <= 1e-15) mc_uncheck("the condition has probability 0.")
  markov_path_prob(P, v0, t0, all) / den
}

mkc_prob <- function(k, ctx) {
  parts <- strsplit(ctx$probs[k], "|", fixed = TRUE)[[1]]
  if (length(parts) > 2) mc_stop("write at most one | in P( … ).")
  mkc_prob_atoms(mkc_atoms(parts[1], ctx), if (length(parts) == 2) mkc_atoms(parts[2], ctx) else list(), ctx)
}

mkc_need_start <- function(ctx) if (is.null(ctx$start)) mkc_nostart() else as.numeric(ctx$start)

mkc_chain_value <- function(nm, ch) {
  mkc_props(ch); st <- ch$st; P <- ch$P
  one_closed <- length(ch$closed_k) == 1
  switch(nm,
    irreducible = st$n_cls == 1,
    aperiodic = all(ch$per == 1),
    periodic = any(is.finite(ch$per) & ch$per > 1),
    has_limiting = one_closed && all(ch$per[st$cls == ch$closed_k[1]] == 1),
    has_stationary = TRUE,
    unique_stationary = one_closed,
    n_stationary = if (one_closed) 1 else Inf,
    all_recurrent = all(st$recurrent),
    has_transient = any(!st$recurrent),
    has_absorbing = any(diag(P) > 1 - 1e-12),
    has_selfloop = any(diag(P) > MKC_TOL),
    always_absorbed = any(diag(P) > 1 - 1e-12) && all(vapply(ch$closed_k, function(k) sum(st$cls == k) == 1, TRUE)),
    r = nrow(P),
    classes = st$n_cls)
}

mkc_bool <- function(e, ctx) {
  v <- mkc_ev(e, ctx)
  if (!is.logical(v) || length(v) != 1) mc_stop(sprintf("'%s' is a number, not a statement. Compare it, e.g. == 1.", paste(deparse(e), collapse = "")))
  v
}

# Tolerancen: et decimaltal med k decimaler er afrundet (som resten af siden)
mkc_cmp <- function(op, x, y, e) {
  txt <- paste(deparse(e), collapse = "")
  delta <- mc_delta_txt(txt); if (is.na(delta)) delta <- 1e-9
  if (is.infinite(x) || is.infinite(y)) d <- if (identical(x, y)) 0 else x - y else d <- x - y
  switch(op, "==" = abs(d) <= delta, "!=" = abs(d) > delta, "<" = d < -delta, "<=" = d <= delta, ">" = d > delta, ">=" = d >= -delta)
}

mkc_ev <- function(e, ctx) {
  if (is.numeric(e)) return(e)
  ch <- ctx$ch
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (nm == "Inf") return(Inf)
    if (nm %in% MKC_CHAIN_WORDS) return(mkc_chain_value(nm, ch))
    if (nm %in% names(ctx$env)) mc_stop(sprintf("%s is a state. Write e.g. recurrent(%s).", nm, nm))
    mc_stop(sprintf("'%s' cannot be used here.", nm))
  }
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  mkc_props(ch)
  st <- ch$st
  if (f %in% c(MKC_STATE_FUNS, "steps", "same_class", "%->%", "%<->%")) {
    i <- mkc_state(a[[1]], ctx)
    j <- if (length(a) > 1) mkc_state(a[[2]], ctx)
  }
  switch(f,
    "(" = mkc_ev(a[[1]], ctx),
    "!" = !mkc_bool(a[[1]], ctx),
    "&&" = mkc_bool(a[[1]], ctx) && mkc_bool(a[[2]], ctx),
    "||" = mkc_bool(a[[1]], ctx) || mkc_bool(a[[2]], ctx),
    "+" = , "-" = , "*" = , "/" = { v <- lapply(a, mkc_ev, ctx = ctx); do.call(f, v) },
    "==" = , "!=" = , "<" = , "<=" = , ">" = , ">=" = {
      if (f == "==" && is.symbol(strip_paren(a[[1]])) && mkc_is_time(as.character(strip_paren(a[[1]])))) {
        mc_stop("write a condition on the chain as start: X0 = … in the scenario, after if (if X0 = i then …), or inside P( … ).")
      }
      mkc_cmp(f, mkc_ev(a[[1]], ctx), mkc_ev(a[[2]], ctx), e)
    },
    ".P" = mkc_prob(as.integer(a[[1]]), ctx),
    ".implies" = mkc_implies(a[[1]], a[[2]], ctx)$value,
    ".some" = , ".all" = {
      v <- as.character(a[[1]])
      vals <- vapply(seq_len(nrow(ch$P)), function(s) { c2 <- ctx; c2$env[[v]] <- s; mkc_bool(a[[2]], c2) }, TRUE)
      if (f == ".some") any(vals) else all(vals)
    },
    recurrent = st$recurrent[i], transient = !st$recurrent[i], absorbing = ch$P[i, i] > 1 - 1e-12,
    aperiodic = ch$per[i] == 1, periodic = is.finite(ch$per[i]) && ch$per[i] > 1, period = ch$per[i],
    selfloop = ch$P[i, i] > MKC_TOL, mean_return = ch$mret[i], stays_in_class = st$closed[st$cls[i]],
    steps = ch$D[i, j], same_class = st$cls[i] == st$cls[j],
    "%->%" = st$reach[i, j], "%<->%" = st$reach[i, j] && st$reach[j, i],
    stationary = {
      v <- vapply(a, function(x) as.numeric(mkc_ev(x, ctx)), 0)
      if (length(v) != nrow(ch$P)) mc_stop(sprintf("stationary( … ) needs one probability per state (%d).", nrow(ch$P)))
      delta <- mc_delta_txt(paste(deparse(e), collapse = "")); if (is.na(delta)) delta <- 1e-9
      all(v >= -delta) && abs(sum(v) - 1) <= delta * length(v) && max(abs(as.numeric(v %*% ch$P) - v)) <= delta
    },
    independent = mkc_independent(a, ctx),
    same = {
      s0 <- mkc_need_start(ctx)
      ta <- mkc_time(a[[1]]); tb <- mkc_time(a[[2]])
      if (is.na(ta) || is.na(tb)) max(abs(as.numeric(s0 %*% ch$P) - s0)) <= 1e-9   # Xn og X0 for alle n: starten er stationær
      else max(abs(as.numeric(s0 %*% mat_pow(ch$P, ta)) - as.numeric(s0 %*% mat_pow(ch$P, tb)))) <= 1e-9
    },
    sample = {
      # X0, …, Xn uafhængige og ens fordelte for alle n ⇔ hver række i startens støtte er startfordelingen
      s0 <- mkc_need_start(ctx)
      all(vapply(which(s0 > 1e-15), function(k) max(abs(ch$P[k, ] - s0)) <= 1e-9, TRUE))
    },
    mc_stop(sprintf("%s() cannot be used here.", f)))
}

# independent(Xa, Xb | Xu = k) som list(ta, tb, cond = udtrykket k eller NULL, tu, between = u ligger mellem a og b)
mkc_indep_parts <- function(a) {
  b <- strip_paren(a[[2]]); cond <- NULL
  if (is_fn(b, "|")) { cond <- strip_paren(b[[3]]); b <- b[[2]] }
  ta <- mkc_time(a[[1]]); tb <- mkc_time(b)
  if (is.na(ta) || is.na(tb)) mc_stop("write independent(X1, X3 | X2 = 3) with numbers as times.")
  if (is.null(cond)) return(list(ta = ta, tb = tb, cond = NULL, between = FALSE))
  if (!is_fn(cond, "==")) mc_stop("the condition must be X2 = 3 (one state at one time).")
  tu <- mkc_time(cond[[2]])
  list(ta = ta, tb = tb, cond = cond[[3]], tu = tu, between = tu > min(ta, tb) && tu < max(ta, tb))
}

# Markovegenskaben, når u ligger mellem a og b, ellers regnes det efter med den simultane fordeling
mkc_independent <- function(a, ctx) {
  ip <- mkc_indep_parts(a); ta <- ip$ta; tb <- ip$tb
  if (ip$between) { ctx$notes$markov <- TRUE; return(TRUE) }
  catm <- list()
  if (!is.null(ip$cond)) catm <- list(list(t = ip$tu, set = seq_along(ctx$ch$states) == mkc_state(ip$cond, ctx)))
  S <- seq_along(ctx$ch$states)
  pa <- vapply(S, function(x) mkc_prob_atoms(list(list(t = ta, set = S == x)), catm, ctx), 0)
  pb <- vapply(S, function(y) mkc_prob_atoms(list(list(t = tb, set = S == y)), catm, ctx), 0)
  for (x in S) for (y in S) {
    pxy <- mkc_prob_atoms(list(list(t = ta, set = S == x), list(t = tb, set = S == y)), catm, ctx)
    if (abs(pxy - pa[x] * pb[y]) > 1e-9) return(FALSE)
  }
  TRUE
}

mkc_conjuncts <- function(e) {
  e <- strip_paren(e)
  if (is_fn(e, "&&")) c(mkc_conjuncts(e[[2]]), mkc_conjuncts(e[[3]])) else list(e)
}

# if … then …: "X0 = s" i forudsætningen sætter starten. Giver list(value, premise)
mkc_implies <- function(p, q, ctx) {
  rest <- list()
  for (c1 in mkc_conjuncts(p)) {
    if (is_fn(c1, "==") && is.symbol(strip_paren(c1[[2]])) && mkc_is_time(as.character(strip_paren(c1[[2]])))) {
      if (mkc_time(c1[[2]]) != 0) mc_stop("a condition on a later time must be written inside P( … | … ).")
      s <- mkc_state(c1[[3]], ctx)
      ctx$start <- structure(as.numeric(seq_along(ctx$ch$states) == s), t = 0L)
    } else rest <- c(rest, list(c1))
  }
  prem <- all(vapply(rest, mkc_bool, TRUE, ctx = ctx))
  list(value = if (prem) mkc_bool(q, ctx) else TRUE, premise = prem)
}

# Hele påstanden på én kæde og én tildeling: list(value, premise)
mkc_eval_top <- function(cl, ctx) {
  e <- strip_paren(cl$e)
  if (is_fn(e, ".implies")) return(mkc_implies(e[[2]], e[[3]], ctx))
  list(value = mkc_bool(e, ctx), premise = TRUE)
}

# Frie i og j (ikke bundet af for some / for all)
mkc_free <- function(cl) {
  walk <- function(e, bound) {
    if (is.symbol(e)) return(setdiff(intersect(as.character(e), c("i", "j")), bound))
    if (!is.call(e)) return(character())
    if (is_fn(e, ".some") || is_fn(e, ".all")) return(walk(e[[3]], c(bound, as.character(e[[2]]))))
    unique(unlist(lapply(as.list(e)[-1], walk, bound = bound)))
  }
  intersect(c("i", "j"), walk(cl$e, character()))
}

mkc_assignments <- function(r, free) {
  if (!length(free)) return(list(list()))
  g <- as.matrix(expand.grid(rep(list(seq_len(r)), length(free))))
  lapply(seq_len(nrow(g)), function(k) setNames(as.list(g[k, ]), free))
}

# Startfordelinger, der afprøves i tilstand B: hver tilstand og den ligelige fordeling
mkc_starts <- function(r) {
  c(lapply(seq_len(r), function(s) structure(as.numeric(seq_len(r) == s), t = 0L)), list(structure(rep(1 / r, r), t = 0L)))
}

# Én kæde: første tildeling (og start), hvor påstanden ikke gælder. NULL, hvis den gælder overalt
mkc_on_chain <- function(cl, ch, start, general, assume = list()) {
  mkc_props(ch)
  base <- list(ch = ch, env = list(), start = start, probs = cl$probs, notes = new.env())
  for (a in assume) { c0 <- base; c0$probs <- a$probs; if (!isTRUE(mkc_bool(a$e, c0))) return(list(skip = TRUE)) }
  n_prem <- 0
  # I tilstand B springes en tildeling over, som ikke kan afgøres (fx en betingelse med sandsynlighed 0)
  ev <- function(ctx) if (general) tryCatch(mkc_eval_top(cl, ctx), mc_uncheckable = function(err) NULL) else mkc_eval_top(cl, ctx)
  for (asg in mkc_assignments(nrow(ch$P), mkc_free(cl))) {
    ctx <- base; ctx$env <- asg
    nostart <- FALSE
    r <- tryCatch(ev(ctx), mkc_nostart = function(err) if (general) { nostart <<- TRUE; NULL } else stop(err))
    starts <- if (nostart) mkc_starts(nrow(ch$P)) else list(start)
    for (s in starts) {
      if (nostart) { ctx$start <- s; r <- ev(ctx) }
      if (is.null(r)) next
      if (r$premise) n_prem <- n_prem + 1
      if (!r$value) return(list(cex = list(ch = ch, env = asg, start = if (nostart) s else ctx$start), n_prem = n_prem, notes = base$notes))
    }
  }
  list(cex = NULL, n_prem = n_prem, notes = base$notes)
}

# Regler, der må give "Certainly true (theorem)" i tilstand B. prem ⊆ påstandens forudsætninger, concl = konklusionen
MKC_RULES <- list(
  list(name = "Ugeseddel 13, Sætning F: an irreducible finite chain has only recurrent states", prem = "irreducible", concl = "all_recurrent"),
  list(name = "[IPSR] 11.2.6: an irreducible finite chain has a unique stationary distribution", prem = "irreducible",
       concl = c("unique_stationary", "n_stationary <= 1", "n_stationary == 1")),
  list(name = "a self-loop gives period 1, and all states of an irreducible chain have the same period", prem = c("irreducible", "has_selfloop"), concl = "aperiodic"),
  list(name = "[IPSR] 11.2.6: an irreducible, aperiodic finite chain has a limiting distribution", prem = c("irreducible", "aperiodic"), concl = "has_limiting"),
  list(name = "a limiting distribution is the unique stationary distribution", prem = "has_limiting",
       concl = c("unique_stationary", "n_stationary <= 1", "n_stationary == 1")),
  list(name = "states in the same class have the same period", prem = "i %<->% j", concl = "period(i) == period(j)"),
  list(name = "a recurrent class is closed", prem = "recurrent(i)", concl = "stays_in_class(i)"),
  list(name = "an absorbing state returns after exactly one step", prem = "absorbing(i)", concl = "mean_return(i) == 1"),
  list(name = "a shortest path repeats no state, so it has at most r − 1 steps", prem = "i %->% j", concl = "steps(i, j) < r"),
  list(name = "a finite chain has a stationary distribution and a recurrent state", prem = character(),
       concl = c("has_stationary", ".some(i, (recurrent(i)))", ".some(i, recurrent(i))")))

mkc_dep <- function(e) paste(deparse(strip_paren(e), width.cutoff = 500L), collapse = "")

# Dækkes påstanden af en regel? Giver reglens navn eller NULL. i og j må byttes
mkc_rule <- function(cl, assume) {
  e <- strip_paren(cl$e)
  prem <- unlist(lapply(assume, function(a) vapply(mkc_conjuncts(a$e), mkc_dep, "")))
  concl <- e
  if (is_fn(e, ".implies")) { prem <- c(prem, vapply(mkc_conjuncts(e[[2]]), mkc_dep, "")); concl <- e[[3]] }
  parts <- vapply(mkc_conjuncts(concl), mkc_dep, "")
  swap <- function(s) chartr("ij", "ji", s)
  names_used <- character()
  for (p in parts) {
    # Markovegenskaben: independent(Xa, Xb | Xu = k) med u mellem a og b
    pe <- str2lang(p)
    if (is_fn(pe, "independent") && isTRUE(tryCatch(mkc_indep_parts(as.list(pe)[-1])$between, error = function(err) FALSE))) {
      names_used <- c(names_used, "the Markov property: given the present, the past and the future are independent")
      next
    }
    hit <- NULL
    for (rl in MKC_RULES) for (sw in c(FALSE, TRUE)) {
      pp <- if (sw) swap(p) else p; pr <- if (sw) swap(prem) else prem
      if (pp %in% rl$concl && all(rl$prem %in% pr)) hit <- rl$name
    }
    if (is.null(hit)) return(NULL)
    names_used <- c(names_used, hit)
  }
  paste(unique(names_used), collapse = "; ")
}

# Almindeligt engelsk ----------------------------------------------------------------------------------------------
MKC_EN_CHAIN <- c(irreducible = "the chain is irreducible", aperiodic = "the chain is aperiodic (every state has period 1)",
                  periodic = "the chain is periodic (some state has a finite period > 1)",
                  has_limiting = "the chain has a limiting distribution", has_stationary = "the chain has a stationary distribution",
                  unique_stationary = "the stationary distribution is unique", all_recurrent = "all states are recurrent",
                  has_transient = "some state is transient", has_absorbing = "some state is absorbing",
                  has_selfloop = "some state has a self-loop", always_absorbed = "from every start the chain is absorbed with probability 1",
                  r = "the number of states r", classes = "the number of classes", n_stationary = "the number of stationary distributions")
MKC_EN_STATE <- c(recurrent = "%s is recurrent", transient = "%s is transient", absorbing = "%s is absorbing",
                  aperiodic = "%s is aperiodic", periodic = "%s is periodic", period = "the period of %s", selfloop = "%s has a self-loop",
                  mean_return = "the mean return time to %s", stays_in_class = "from %s the chain stays in the class of %s")

mkc_english <- function(e, probs) {
  en <- function(x) mkc_english(x, probs)
  if (is.numeric(e)) return(fmt_txt(e))
  if (is.symbol(e)) { nm <- as.character(e); return(if (nm %in% names(MKC_EN_CHAIN)) MKC_EN_CHAIN[[nm]] else nm) }
  f <- as.character(e[[1]]); a <- as.list(e)[-1]
  ops <- c("==" = "=", "!=" = "≠", "<" = "<", "<=" = "≤", ">" = ">", ">=" = "≥")
  switch(f,
    "(" = en(a[[1]]),
    "!" = paste("not:", en(a[[1]])),
    "&&" = paste(en(a[[1]]), "and", en(a[[2]])),
    "||" = paste(en(a[[1]]), "or", en(a[[2]])),
    ".implies" = sprintf("If %s, then %s", en(a[[1]]), en(a[[2]])),
    ".some" = sprintf("for some state %s: %s", as.character(a[[1]]), en(a[[2]])),
    ".all" = sprintf("for every state %s: %s", as.character(a[[1]]), en(a[[2]])),
    ".P" = sprintf("P(%s)", probs[as.integer(a[[1]])]),
    "%->%" = sprintf("%s → %s (%s can be reached from %s)", en(a[[1]]), en(a[[2]]), en(a[[2]]), en(a[[1]])),
    "%<->%" = sprintf("%s ↔ %s (they communicate)", en(a[[1]]), en(a[[2]])),
    same_class = sprintf("%s and %s are in the same class", en(a[[1]]), en(a[[2]])),
    steps = sprintf("the fewest steps from %s to %s", en(a[[1]]), en(a[[2]])),
    stationary = sprintf("(%s) is a stationary distribution", paste(vapply(a, en, ""), collapse = ", ")),
    independent = {
      b <- strip_paren(a[[2]])
      if (is_fn(b, "|")) sprintf("%s and %s are independent given %s", en(a[[1]]), en(b[[2]]), en(b[[3]]))
      else sprintf("%s and %s are independent", en(a[[1]]), en(b))
    },
    same = sprintf("%s has the same distribution as %s", en(a[[1]]), en(a[[2]])),
    sample = "X0, …, Xn are independent with the same distribution (a sample)",
    {
      if (f %in% names(ops)) return(paste(en(a[[1]]), ops[[f]], en(a[[2]])))
      if (f %in% names(MKC_EN_STATE)) { s <- en(a[[1]]); return(gsub("%s", s, MKC_EN_STATE[[f]], fixed = TRUE)) }
      paste(deparse(e), collapse = "")
    })
}

mkc_claim_english <- function(cl, general) {
  s <- mkc_english(cl$e, cl$probs)
  s <- paste0(toupper(substr(s, 1, 1)), substring(s, 2))
  fr <- mkc_free(cl)
  if (length(fr)) s <- sprintf("%s (for all states %s)", s, paste(fr, collapse = ", "))
  s
}

# Forklaring af et modeksempel ---------------------------------------------------------------------------------------
mkc_cex_txt <- function(cl, cex, general) {
  ch <- cex$ch
  who <- if (length(cex$env)) paste(sprintf("%s = %s", names(cex$env), ch$states[unlist(cex$env)]), collapse = ", ")
  st <- if (!is.null(cex$start) && general) {
    s <- as.numeric(cex$start)
    if (sum(s > 0) == 1) sprintf("start X0 = %s", ch$states[which(s > 0)]) else "start uniform on the states"
  }
  chain <- if (general) sprintf("the chain %s%s", if (!is.null(ch$name)) paste0(ch$name, ": ") else "", mkc_arrows_txt(ch)) else "the chain"
  ctx <- list(ch = ch, env = cex$env, start = cex$start, probs = cl$probs, notes = new.env())
  e <- strip_paren(cl$e); concl <- e
  if (is_fn(e, ".implies")) concl <- e[[3]]
  # Værdien af konklusionen: tal i en sammenligning, ellers bare "false"
  val <- tryCatch({
    ce <- strip_paren(concl)
    if (is.call(ce) && as.character(ce[[1]]) %in% c("==", "!=", "<", "<=", ">", ">=")) {
      x <- mkc_ev(ce[[2]], if (is_fn(e, ".implies")) mkc_start_from(e[[2]], ctx) else ctx)
      sprintf("%s is %s", mkc_english(ce[[2]], cl$probs), if (is.infinite(x)) "∞" else fmt_txt(signif(x, 6)))
    } else sprintf("\"%s\" is false", mkc_english(ce, cl$probs))
  }, error = function(err) "the conclusion is false")
  if (!general) {
    return(sprintf("False for this chain%s: %s%s.", if (!is.null(who)) paste0(" with ", who) else "",
                   if (is_fn(e, ".implies")) "the condition holds, but " else "", val))
  }
  if (!is_fn(e, ".implies")) val <- paste0(toupper(substr(val, 1, 1)), substring(val, 2))
  sprintf("Counterexample: %s%s%s. %s%s.", chain, if (!is.null(who)) paste0(", ", who) else "", if (!is.null(st)) paste0(", ", st) else "",
          if (is_fn(e, ".implies")) "The condition holds, but " else "", val)
}

mkc_start_from <- function(p, ctx) {
  for (c1 in mkc_conjuncts(p)) if (is_fn(c1, "==") && is.symbol(strip_paren(c1[[2]])) && mkc_is_time(as.character(strip_paren(c1[[2]])))) {
    ctx$start <- structure(as.numeric(seq_along(ctx$ch$states) == mkc_state(c1[[3]], ctx)), t = 0L)
  }
  ctx
}

# Hele tjekket -----------------------------------------------------------------------------------------------------
MKC_VERDICT_TXT <- c(sand = "certainly true", falsk = "certainly false", ingen_modeks = "no counterexample found",
                     ikke = "cannot be checked", fejl = "cannot be read")

mkc_one <- function(txt, sc) {
  general <- sc$mode == "B"
  cl <- mkc_parse(txt, if (!general) sc$states, general)
  en <- mkc_claim_english(cl, general)
  if (!general) {
    ch <- mkc_chain(sc$P, sc$states)
    r <- tryCatch(mkc_on_chain(cl, ch, sc$start, FALSE),
                  mkc_nostart = function(err) list(uncheck = conditionMessage(err)))
    if (!is.null(r$uncheck)) return(list(verdict = "ikke", why = r$uncheck, en = en))
    if (!is.null(r$cex)) return(list(verdict = "falsk", why = mkc_cex_txt(cl, r$cex, FALSE), en = en, basis = "exact"))
    markov_prop <- isTRUE(r$notes$markov)
    why <- if (r$n_prem == 0) "The condition never holds for this chain, so the statement is vacuously true."
           else if (markov_prop) "The Markov property: given the present state, the past and the future are independent."
           else "It holds for this chain (computed exactly from P)."
    return(list(verdict = "sand", why = why, en = en, basis = if (markov_prop) "Markov property" else "exact"))
  }
  t0 <- Sys.time(); n_prem <- 0; tried <- 0
  for (ch in mkc_library()) {
    r <- mkc_on_chain(cl, ch, NULL, TRUE, sc$assume)
    if (isTRUE(r$skip)) next
    tried <- tried + 1
    n_prem <- n_prem + r$n_prem
    if (!is.null(r$cex)) return(list(verdict = "falsk", why = mkc_cex_txt(cl, r$cex, TRUE), en = en, cex = r$cex, basis = "counterexample"))
  }
  never <- if (n_prem == 0) sprintf(" The condition never held in the %d chains tried.", tried) else ""
  rule <- mkc_rule(cl, sc$assume)
  if (!is.null(rule)) return(list(verdict = "sand", why = sprintf("Theorem: %s.%s", rule, never), en = en, basis = "theorem"))
  list(verdict = "ingen_modeks", en = en, basis = "",
       why = sprintf("No counterexample among %d chains (K1–K8 and all %s with at most 3 states). This is not a proof.%s",
                     tried, "graph structures", never))
}

solve_mc_markov <- function(scenario, claims_txt) {
  sc <- mkc_scenario(scenario)
  claims <- mc_parse_claims(norm_math(claims_txt))
  if (!length(claims)) mc_stop("Write at least one statement.")
  general <- sc$mode == "B"
  results <- list(); steps <- list(); rows <- list(); cex_chains <- list()
  for (cl in claims) {
    r <- tryCatch(mkc_one(cl$txt, sc),
                  mc_error = function(err) list(verdict = "fejl", why = conditionMessage(err), en = NULL),
                  mc_uncheckable = function(err) list(verdict = "ikke", why = conditionMessage(err), en = NULL))
    r$nr <- cl$nr; r$txt <- cl$txt
    results[[length(results) + 1]] <- r
    v_txt <- MKC_VERDICT_TXT[[r$verdict]]
    if (r$verdict == "sand" && identical(r$basis, "theorem")) v_txt <- "certainly true (theorem)"
    why <- paste0(toupper(substr(r$why, 1, 1)), substring(r$why, 2))
    tex <- NULL
    if (!is.null(r$cex)) {
      tex <- sprintf("P = %s", mat_tex(r$cex$ch$P))
      cex_chains[[length(cex_chains) + 1]] <- list(ch = r$cex$ch, nr = cl$nr)
    }
    steps[[length(steps) + 1]] <- step(sprintf("(%s) %s%s%s. %s", cl$nr, toupper(substr(v_txt, 1, 1)), substring(v_txt, 2),
                                               if (!is.null(r$en)) paste0(": ", r$en) else "", why), tex)
    rows[[length(rows) + 1]] <- data.frame(check.names = FALSE, "Nr" = cl$nr, "Claim" = cl$txt, "Verdict" = v_txt)
  }
  vs <- vapply(results, `[[`, "", "verdict")
  pick <- function(v) { nrs <- vapply(results, `[[`, "", "nr")[vs %in% v]; if (length(nrs)) paste(sprintf("(%s)", nrs), collapse = ", ") else "none" }
  answers <- list(answer("\\text{Certainly true}", sprintf("\\text{%s}", pick("sand")), rel = ":"),
                  answer("\\text{Certainly false}", sprintf("\\text{%s}", pick("falsk")), rel = ":"))
  if (any(vs == "ingen_modeks")) answers <- c(answers, list(answer("\\text{No counterexample found (not a proof)}", sprintf("\\text{%s}", pick("ingen_modeks")), rel = ":")))
  if (any(vs %in% c("ikke", "fejl"))) answers <- c(answers, list(answer("\\text{Decide yourself}", sprintf("\\text{%s}", pick(c("ikke", "fejl"))), rel = ":")))
  intro <- if (general) {
    sprintf("Any finite Markov chain%s. A statement is certainly false when a counterexample is found among the chains K1–K8 and all graph structures with at most 3 states (equal probabilities in each row). Certainly true only when a known theorem covers it. Otherwise: no counterexample found, which is not a proof.",
            if (length(sc$assume_txt)) paste0(", assuming ", paste(sc$assume_txt, collapse = ", ")) else "")
  } else "The chain is given, so every statement is computed exactly from P and its graph."
  res <- new_result(answers, c(list(step(intro)), steps), table = {tab <- do.call(rbind, rows); attr(tab, "align") <- "left"; tab},
    notes = list(sprintf("Answer in the exam with the certainly true ones, e.g. \"%s\".%s", pick("sand"),
                         if (any(vs == "ingen_modeks")) " \"No counterexample found\" must be decided by hand: the search is not a proof." else "")))
  if (!general) {
    ch <- mkc_props(mkc_chain(sc$P, sc$states))
    res$plot <- function() markov_diagram(sc$P, sc$states, ch$st)
    res$plot_caption <- "<b>The chain from the scenario.</b> Recurrent states are dark, transient ones are light."
  } else if (length(cex_chains)) {
    # Samme kæde som modeksempel til flere udsagn tegnes én gang med alle numrene i titlen
    key <- vapply(cex_chains, function(x) paste(x$ch$P, collapse = ","), "")
    keep <- cex_chains[!duplicated(key)][seq_len(min(6, sum(!duplicated(key))))]
    nrs <- lapply(keep, function(x) vapply(cex_chains[key == paste(x$ch$P, collapse = ",")], `[[`, "", "nr"))
    res$plot <- function() {
      # Titlen står i sin egen række over diagrammet, så den ikke rammer en selv-løkke øverst
      n <- length(keep); nc <- min(n, 3); nr <- ceiling(n / 3)
      m <- matrix(0, 2 * nr, nc)
      for (k in seq_len(n)) { r <- (k - 1) %/% 3; cc <- (k - 1) %% 3 + 1; m[2 * r + 1, cc] <- 2 * k - 1; m[2 * r + 2, cc] <- 2 * k }
      op <- par(no.readonly = TRUE); on.exit(par(op))
      layout(m, heights = rep(c(0.13, 1), nr))
      for (k in seq_len(n)) {
        x <- keep[[k]]
        par(mar = c(0, 0, 0, 0)); plot.new()
        text(0.5, 0.4, sprintf("%s: counterexample to %s", x$ch$name %||% "Chain", paste0("(", nrs[[k]], ")", collapse = ", ")),
             cex = 1.1, col = COL_MUTED)
        markov_diagram(x$ch$P, x$ch$states, mkc_props(x$ch)$st)
      }
    }
    res$plot_height <- 320 * ceiling(length(keep) / 3)
    res$plot_caption <- "<b>The counterexamples.</b> An arrow \\(i \\to j\\) for each transition, all with equal probability in each row."
  }
  res$mc <- results
  res$main <- 0
  res$table_caption <- "Each statement with its verdict."
  res
}
