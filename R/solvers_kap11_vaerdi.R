# Kapitel 11.2: forventede værdier på en Markovkæde ------------------------------------------------
#
# Spørgsmålene "endval" (værdien, hvor kæden ender), "certain" (absorberes kæden med sikkerhed?) og "longavg"
# (langsigtet gennemsnit) til solve_markov(), én funktion pr. spørgsmål. Hver funktion får cx (kæden og hjælperne fra
# solve_markov) og spørgsmålet, og giver list(answers, steps, code). markov_values() bruges også af E[X_n].

# En fejl, der hører til ét felt i ét spørgsmål (field: "a", "b" eller "c"). Siden viser den ved feltet
question_stop <- function(field, msg) {
  stop(structure(class = c("question_error", "error", "condition"), list(message = msg, call = NULL, field = field)))
}

# "1: 100, 4: 400" → en værdi pr. tilstand (NA, hvor ingen er skrevet). Tomt felt: tilstandens nummer.
# needed: de tilstande, der skal have en værdi
markov_values <- function(txt, states, needed) {
  txt <- trimws(norm_math(txt %||% ""))
  if (!nzchar(txt)) {
    v <- suppressWarnings(as.numeric(states))
    if (anyNA(v[needed])) question_stop("c", sprintf("The states are not numbers, so write a value for each state, e.g. %s: 100.", states[which(needed)[1]]))
    return(v)
  }
  v <- rep(NA_real_, length(states))
  for (p in Filter(nzchar, trimws(strsplit(txt, "[,;\n]")[[1]]))) {
    m <- regmatches(p, regexec("^(.+?)\\s*[:=]\\s*(.*)$", p, perl = TRUE))[[1]]
    if (length(m) != 3 || !nzchar(m[3])) question_stop("c", sprintf("Cannot read '%s'. Write state: value, e.g. %s: 100.", p, states[1]))
    i <- match(m[2], states)
    if (is.na(i)) question_stop("c", sprintf("'%s' is not a state. The states are %s.", m[2], paste(states, collapse = ", ")))
    if (!is.na(v[i])) question_stop("c", sprintf("State %s has two values.", states[i]))
    v[i] <- tryCatch(parse_num(m[3], sprintf("The value of state %s", states[i])), error = function(e) question_stop("c", conditionMessage(e)))
  }
  miss <- which(needed & is.na(v))
  if (length(miss)) question_stop("c", sprintf("State %s has no value. Write e.g. %s: 100.", paste(states[miss], collapse = ", "), states[miss[1]]))
  v
}

# Σ værdi · sandsynlighed med tal
value_sum_tex <- function(v, p, keep = p > 1e-14) {
  paste(vapply(which(keep), function(j) sprintf("%s \\cdot %s", paren(mk_exact_tex(v[j])), mk_exact_tex(p[j])), ""), collapse = " + ")
}
state_list <- function(s) if (length(s) < 2) s else paste(paste(s[-length(s)], collapse = ", "), "and", s[length(s)])

# Hvor kan kæden ende, når den starter i en af tilstandene from? ok: kun i absorberende tilstande (så sker det med
# sandsynlighed 1, fordi kæden er endelig). step: begrundelsen, fælles for "certain" og "endval"
markov_ends <- function(cx, from) {
  st <- cx$st; s <- cx$states; r <- length(s)
  hit <- colSums(st$reach[from, , drop = FALSE]) > 0 | seq_len(r) %in% from
  ends <- which(st$closed & vapply(cx$cls, function(m) any(hit[m]), TRUE))
  ab <- intersect(st$absorbing, which(hit))
  bad <- Filter(function(k) sum(cx$cls[[k]]) > 1, ends)
  tr <- hit & !st$recurrent
  from_txt <- if (length(from) == 1) sprintf("from %s ", s[from]) else ""
  if (length(bad)) {
    sets <- paste(vapply(bad, function(k) sprintf("\\(%s\\)", cx$set_tex(cx$cls[[k]])), ""), collapse = " and ")
    txt <- sprintf("%sthe chain can get to the closed class %s, which has more than one state. It stays in the class but keeps moving between its states, so it is not absorbed in one state with probability 1 (%s).",
                   if (nzchar(from_txt)) sub("^f", "F", from_txt) else "With this start ", sets, if (length(ab)) sprintf("state %s is absorbing", state_list(s[ab])) else "there is no absorbing state to reach")
    return(list(ok = FALSE, ab = ab, bad = bad, step = step(txt)))
  }
  txt <- sprintf("State%s %s absorbing (\\(%s\\)).", if (length(ab) > 1) "s" else "", paste(state_list(s[ab]), if (length(ab) > 1) "are" else "is"),
                 paste(c(sprintf("p_{%s%s}", s[ab], s[ab]), "1"), collapse = " = "))
  if (any(tr)) {
    txt <- paste(txt, sprintf("The other states the chain can visit, \\(%s\\), are transient: from each of them it can get to an absorbing state, and it cannot come back (%s). A finite chain leaves the transient states with probability 1, so it ends in an absorbing state with probability 1.",
                              cx$set_tex(tr), sub("^\\((.*)\\)$", "\\1", sheet_ref("saetning_f"))))
  } else txt <- paste(txt, "The chain starts there and stays there.")
  list(ok = TRUE, ab = ab, bad = bad, step = step(txt))
}

# Starttilstandene for et spørgsmål: feltet "from", ellers startfordelingen, ellers alle transiente tilstande hver for sig
markov_from <- function(cx, txt) {
  txt <- trimws(txt %||% "")
  if (nzchar(txt)) {
    i <- tryCatch(cx$idx(txt, "From"), error = function(e) question_stop("a", conditionMessage(e)))
    return(list(set = i, each = TRUE))
  }
  if (!is.null(cx$pi0)) return(list(set = which(cx$pi0 > 0), each = FALSE))
  tr <- which(!cx$st$recurrent)
  list(set = if (length(tr)) tr else seq_along(cx$states), each = TRUE)
}

# "Is the chain absorbed with certainty?"
markov_q_certain <- function(cx, q) {
  f <- markov_from(cx, q$a); E <- markov_ends(cx, f$set)
  lab <- if (f$each && length(f$set) == 1) sprintf("\\text{Absorbed with certainty from } %s", cx$states[f$set]) else "\\text{Absorbed with certainty}"
  list(answers = list(answer(lab, if (E$ok) "\\text{yes, with probability } 1" else "\\text{no}", rel = ":")), steps = list(E$step),
       code = c("# Absorbing states have p_ii = 1", "which(diag(P) == 1)",
                sprintf("round(%s, 6)   # after many steps only the columns of the states where the chain can end are not 0", pn_code(1000, length(cx$states)))))
}

# "Expected value where the chain ends (absorption)": Σ v_l a_{i→l}
markov_q_endval <- function(cx, q) {
  s <- cx$states; r <- length(s); P <- cx$P
  f <- markov_from(cx, q$a); E <- markov_ends(cx, f$set)
  given <- if (f$each) f$set else NA
  lhs <- function(i) if (is.na(i)) "E[\\text{value}]" else sprintf("E[\\text{value} \\mid X_0 = %s]", s[i])
  steps <- list(E$step)
  if (!E$ok) {
    steps <- c(steps, list(step("The chain does not end in one particular state, so there is no value where it ends. In the long run, use the question Long-run average value instead.")))
    return(list(answers = list(answer(lhs(if (length(given) == 1) given else NA), "\\text{not defined, the chain can end in a class with several states}", rel = ":")),
                steps = steps, code = NULL))
  }
  ab <- E$ab
  A <- vapply(ab, function(l) markov_hitting(P, seq_len(r) == l, cx$st$reach)$h, numeric(r))
  v <- markov_values(q[["c"]], s, seq_len(r) %in% ab)
  tr <- which(!cx$st$recurrent & (colSums(cx$st$reach[f$set, , drop = FALSE]) > 0 | seq_len(r) %in% f$set))
  # Absorptionssandsynlighederne: ligninger og løsning pr. absorberende tilstand, eller en henvisning
  for (k in if (length(tr)) seq_along(ab)) {
    l <- ab[k]
    sol <- paste(vapply(tr, function(i) sprintf("a_{%s \\to %s} = %s", s[i], s[l], mk_exact_tex(A[i, k])), ""), collapse = ", \\quad ")
    seen <- cx$absorb_seen[[as.character(l)]]
    if (!is.null(seen) && all(tr %in% seen$rows)) {
      st1 <- step(sprintf("See Q%d for the system of equations. The probability of ending in state %s is:", seen$nr, s[l]), sol)
      st1$see <- seen$key
      steps <- c(steps, list(st1))
      next
    }
    eq <- vapply(tr, function(i) {
      to <- which(P[i, ] > 1e-14 & (seq_len(r) == l | seq_len(r) %in% tr))
      sprintf("a_{%s \\to %s} &= %s", s[i], s[l], if (!length(to)) "0" else paste(vapply(to, function(m) {
        if (m == l) mk_tex(P[i, m]) else sprintf("%s\\,a_{%s \\to %s}", mk_tex(P[i, m]), s[m], s[l])
      }, ""), collapse = " + "))
    }, "")
    steps <- c(steps, list(
      step(sprintf("The probability \\(a_{i \\to %s}\\) of ending in state %s %s: \\(a_{%s \\to %s} = 1\\)%s, and one step forward gives:", s[l], s[l], book_ref("mk_absorb"), s[l], s[l],
                   if (length(ab) > 1) ", it is 0 from the other absorbing states" else ""), sprintf("\\begin{aligned} %s \\end{aligned}", paste(eq, collapse = " \\\\ "))),
      step("Solve the system of equations:", sol)))
  }
  answers <- list()
  for (i in given) {
    a <- if (is.na(i)) as.numeric(cx$pi0 %*% A) else A[i, ]
    nm <- if (is.na(i)) sprintf("P(\\text{ends in } %s)", s[ab]) else sprintf("a_{%s \\to %s}", s[i], s[ab])
    at <- if (is.na(i)) "" else sprintf(" from state %s", s[i])
    if (is.na(i)) {
      steps <- c(steps, list(step(sprintf("The law of total probability %s over the initial distribution:", book_ref("total")),
        sprintf("\\begin{aligned} %s \\end{aligned}", paste(vapply(seq_along(ab), function(k) {
          u <- cx$pi0 > 0 & A[, k] > 1e-14
          sprintf("%s &= \\sum_i P(X_{%d} = i)\\,a_{i \\to %s} = %s = %s", nm[k], cx$t0, s[ab[k]], if (any(u)) value_sum_tex(cx$pi0, A[, k], u) else "0", mk_exact_tex(a[k]))
        }, ""), collapse = " \\\\ ")))))
    }
    val <- sum(a * v[ab])
    steps <- c(steps, list(
      step(sprintf("Check%s: the probabilities of the absorbing states sum to 1.", at), sprintf("%s = %s = 1", paste(nm, collapse = " + "), paste(vapply(a, mk_exact_tex, ""), collapse = " + "))),
      step(sprintf("The expected value%s %s: multiply the value \\(v_l\\) of each absorbing state by the probability of ending there.", at, book_ref("forventning")),
           sprintf("%s = \\sum_l v_l \\cdot %s = %s = %s", lhs(i), if (is.na(i)) "P(\\text{ends in } l)" else sprintf("a_{%s \\to l}", s[i]), value_sum_tex(v[ab], a, TRUE | a > 0), mk_exact_tex(val)))))
    answers <- c(answers, list(answer(lhs(i), val, exact = FALSE, exact_tex = mk_exact(val))))
  }
  vec <- function(x) if (length(x) == 1) as.character(x) else sprintf("c(%s)", paste(x, collapse = ", "))
  n_tr <- length(tr)
  code <- c("# Expected value where the chain ends: u = transient states, ab = absorbing states",
            sprintf("ab <- %s", vec(ab)), sprintf("v <- %s   # the value of each absorbing state", vec(vapply(v[ab], mk_code, ""))),
            if (n_tr) c(sprintf("u <- %s", vec(tr)), sprintf("A <- solve(diag(%d) - P[u, u], P[u, ab, drop = FALSE])   # row: from, column: ends in", n_tr)))
  for (i in given) {
    code <- c(code, if (is.na(i)) c(cx$start_code(), if (n_tr) sprintf("a <- %s[u] %%*%% A + %s[ab]", cx$pi_name, cx$pi_name) else sprintf("a <- %s[ab]", cx$pi_name))
              else if (i %in% tr) sprintf("a <- A[%d, ]   # from state %s", match(i, tr), s[i]) else sprintf("a <- %s", vec(as.integer(ab == i))), "sum(a * v)")
  }
  list(answers = answers, steps = steps, code = code, absorb = if (length(tr)) lapply(ab, function(l) list(state = l, rows = tr)))
}

# "Long-run average value": Σ π_j v_j, kun når den stationære fordeling er entydig
markov_q_longavg <- function(cx, q) {
  lab <- "\\text{Long-run average value}"
  if (is.null(cx$pi)) {
    return(list(answers = list(answer(lab, "\\text{not unique, it depends on the start}", rel = ":")), code = NULL,
                steps = list(step("Long-run average value: the chain has several recurrent classes, so the stationary distribution is not unique, and the average depends on the class the chain ends in. Therefore there is not one number."))))
  }
  s <- cx$states; p <- cx$pi; v <- markov_values(q[["c"]], s, p > 1e-14)
  val <- sum((p * v)[p > 1e-14])
  list(answers = list(answer(lab, val, exact = FALSE, exact_tex = mk_exact(val))),
       steps = list(step(sprintf("Long-run average value: the stationary distribution \\(\\pi\\) is unique (found under About the chain), and in the long run the chain spends the share \\(\\pi_j\\) of the time in state \\(j\\) %s. Multiply each value by the share:", book_ref("mk_graense")),
                         sprintf("\\sum_j \\pi_j v_j = %s = %s", value_sum_tex(v, p), mk_exact_tex(val)))),
       code = c(markov_stationary_code(cx$P, unique = TRUE, irreducible = FALSE)[1:4],
                sprintf("v <- c(%s)   # the value of each state", paste(vapply(ifelse(is.na(v), 0, v), mk_code, ""), collapse = ", ")), "sum(pi * v)   # the long-run average value"))
}
