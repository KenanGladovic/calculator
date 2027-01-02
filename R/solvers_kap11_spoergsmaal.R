# Kapitel 11.2: spørgsmålene til solve_markov(), én funktion pr. type ----------------------------------
#
# markov_q_<type>(cx, q) får cx (kæden og hjælperne fra solve_markov) og spørgsmålet q = list(type, a, b, c), og giver
# list(answers, steps, code, extra). En fejl i spørgsmålet stopper kun det spørgsmål. Typerne endval, certain og longavg
# (forventede værdier) står i R/solvers_kap11_vaerdi.R. MARKOV_QUESTIONS (navne og felter) står i R/solvers_kap11_markov.R.

mk_one_state <- function(atom) sum(atom$set) == 1

# En sandsynlighed skrevet som i opgaven: fra en fast tilstand, en bestemt vej (Sætning E), P(A) med startfordelingen eller P(A | B)
markov_q_prob <- function(cx, q) {
  a <- q$a; P <- cx$P; states <- cx$states; r <- nrow(P); t0 <- cx$t0
  steps <- list(); answers <- list(); code <- character()
  a <- sub("^P\\s*\\(", "", sub("\\)\\s*$", "", a))
  sides <- trimws(strsplit(a, "|", fixed = TRUE)[[1]])
  if (length(sides) > 2 || !nzchar(sides[1])) stop("Write the probability as e.g. X2 = 3 | X0 = 1.", call. = FALSE)
  A <- markov_atoms(sides[1], states)
  B <- if (length(sides) == 2) markov_atoms(sides[2], states) else list()
  lhs <- sprintf("P(%s%s)", paste(vapply(A, `[[`, "", "tex"), collapse = ",\\ "),
                 if (length(B)) paste0(" \\mid ", paste(vapply(B, `[[`, "", "tex"), collapse = ",\\ ")) else "")
  tA <- vapply(A, `[[`, 0L, "t")
  if (length(B) == 1 && mk_one_state(B[[1]]) && all(tA >= B[[1]]$t)) {
    # Betinget på en fast tilstand til et tidligere tidspunkt: Markovegenskaben og tidshomogenitet
    m <- B[[1]]$t; i <- which(B[[1]]$set)
    if (any(tA == m)) stop("The event and the condition concern the same time.", call. = FALSE)
    if (length(A) == 1) {
      n <- A[[1]]$t - m
      if (m > 0) steps <- c(steps, list(step(sprintf("The chain is time-homogeneous %s: only the number of steps counts, not when they are taken. From time %d to time %d there are %d steps:", book_ref("mk_kaede"), m, A[[1]]$t, n),
        sprintf("%s = P(%s \\mid X_{0} = %s)", lhs, sub(sprintf("X_{%d}", A[[1]]$t), sprintf("X_{%d}", n), A[[1]]$tex, fixed = TRUE), states[i]))))
      ns <- cx$nstep_steps(i, n, A[[1]]$set, lhs)
      val <- ns$value; steps <- c(steps, ns$steps)
      code <- c(code, if (n == 1) sprintf("P[%d, %s]   # %s", i, if (sum(A[[1]]$set) == 1) which(A[[1]]$set) else sprintf("c(%s)", paste(which(A[[1]]$set), collapse = ", ")), sides[1])
                else c(sprintf("P%d <- %s", n, pn_code(n, r)),
                       sprintf("%s   # P(%s)", if (sum(A[[1]]$set) == 1) sprintf("P%d[%d, %d]", n, i, which(A[[1]]$set)) else sprintf("sum(P%d[%d, c(%s)])", n, i, paste(which(A[[1]]$set), collapse = ", ")), a)))
    } else {
      val <- markov_path_prob(P, as.numeric(seq_len(r) == i), m, A)
      if (all(vapply(A, mk_one_state, logical(1)))) {
        ord <- order(tA); path <- c(i, vapply(A[ord], function(x) which(x$set), 0L)); tt <- c(m, tA[ord])
        fac <- vapply(seq_along(ord), function(k) mat_pow(P, tt[k + 1] - tt[k])[path[k], path[k + 1]], 0)
        steps <- c(steps, list(step(sprintf("A particular path: multiply the transition probabilities along the path (the Markov property %s, %s).", book_ref("mk_kaede"), sheet_ref("saetning_e")),
          sprintf("%s = %s = %s = %s", lhs,
                  paste(vapply(seq_along(ord), function(k) sprintf("p%s_{%s%s}", if (tt[k + 1] - tt[k] == 1) "" else sprintf("^{(%d)}", tt[k + 1] - tt[k]), states[path[k]], states[path[k + 1]]), ""), collapse = " \\cdot "),
                  paste(vapply(fac, mk_tex, ""), collapse = " \\cdot "), mk_tex(val)))))
      } else {
        steps <- c(steps, list(step("Several times: go forward in time one time at a time, and keep only the states the event allows (sum over the allowed paths).",
                                    sprintf("%s = %s", lhs, mk_tex(val)))))
      }
    }
  } else {
    # Startfordelingen bruges: P(A) eller P(A | B) = P(A, B)/P(B), herunder Bayes baglæns i tid
    p0 <- cx$need_start()
    for (x in c(A, B)) cx$check_time(x$t)
    pAB <- markov_path_prob(P, p0, t0, c(A, B))
    if (!length(B)) {
      val <- pAB
      if (length(A) == 1) {
        n <- A[[1]]$t; js <- which(A[[1]]$set)
        steps <- c(steps, list(step(sprintf("The distribution at time %d is the distribution at time %d times \\(P^{%d}\\) %s:", n, t0, n - t0, book_ref("mk_fordeling")),
                                    cx$pi_at_tex(n)),
          step("Read the probability of the states that make up the event:",
               sprintf("%s = %s = %s", lhs, paste(sprintf("\\pi^{(%d)}_{%s}", n, states[js]), collapse = " + "), mk_tex(val)))))
        code <- c(code, cx$start_code(), sprintf("%s   # the distribution of X%d", cx$pi_code(n), n))
      } else if (all(vapply(A, mk_one_state, logical(1))) && !anyDuplicated(tA)) {
        # Én bestemt vej (Sætning E): sandsynligheden for den første tilstand gange overgangene langs vejen.
        # Springes et tidspunkt over, bruges et element i P^m (summen over tilstanden imellem)
        ord <- order(tA); tt <- tA[ord]; path <- vapply(A[ord], function(x) which(x$set), 0L); gaps <- diff(tt)
        first <- cx$pi_at(tt[1])[path[1]]
        fac <- vapply(seq_along(gaps), function(k) mat_pow(P, gaps[k])[path[k], path[k + 1]], 0)
        if (tt[1] > t0) {
          steps <- c(steps, list(step(sprintf("The first state is at time %d, so first the distribution at time %d %s:", tt[1], tt[1], book_ref("mk_fordeling")),
                                      cx$pi_at_tex(tt[1]))))
        }
        for (k in which(gaps >= 2)) {
          i <- path[k]; j <- path[k + 1]; g <- gaps[k]
          steps <- c(steps, list(if (g == 2) {
            mid <- which(P[i, ] > 1e-14 & P[, j] > 1e-14)
            step(sprintf("From time %d to time %d the time in between is skipped. Sum over the state \\(k\\) at time %d (the law of total probability), which is the element \\((%s, %s)\\) of \\(P^2\\):",
                         tt[k], tt[k + 1], tt[k] + 1, states[i], states[j]),
                 sprintf("p^{(2)}_{%s%s} = \\sum_k p_{%sk}\\,p_{k%s} = %s = %s", states[i], states[j], states[i], states[j],
                         if (length(mid)) paste(vapply(mid, function(m) sprintf("%s \\cdot %s", mk_tex(P[i, m]), mk_tex(P[m, j])), ""), collapse = " + ") else "0",
                         mk_tex(fac[k])))
          } else {
            step(sprintf("From time %d to time %d there are %d steps, so use the element \\((%s, %s)\\) of \\(P^{%d}\\) %s:", tt[k], tt[k + 1], g, states[i], states[j], g, book_ref("mk_nstep")),
                 sprintf("%s = %s, \\qquad p^{(%d)}_{%s%s} = %s", pn_tex(g), mat_tex(mat_pow(P, g)), g, states[i], states[j], mk_tex(fac[k])))
          }))
        }
        fac_names <- c(sprintf("P(X_{%d} = %s)", tt[1], states[path[1]]),
                 vapply(seq_along(gaps), function(k) sprintf("p%s_{%s%s}", if (gaps[k] == 1) "" else sprintf("^{(%d)}", gaps[k]), states[path[k]], states[path[k + 1]]), ""))
        steps <- c(steps, list(step(sprintf("A particular path %s: the probability of the first state times the transition probabilities along the path.", sheet_ref("saetning_e")),
          sprintf("%s = %s = %s = %s", lhs, paste(fac_names, collapse = " \\cdot "), paste(c(mk_tex(first), vapply(fac, mk_tex, "")), collapse = " \\cdot "), mk_tex(val)))))
        first_code <- if (tt[1] == t0) sprintf("%s[%d]", cx$pi_name, path[1]) else sprintf("(%s)[%d]", cx$pi_code(tt[1]), path[1])
        fac_code <- vapply(seq_along(gaps), function(k) {
          if (gaps[k] == 1) sprintf("P[%d, %d]", path[k], path[k + 1]) else sprintf("(%s)[%d, %d]", pn_code(gaps[k], r), path[k], path[k + 1])
        }, "")
        code <- c(code, cx$start_code(), sprintf("%s   # P(%s)", paste(c(first_code, fac_code), collapse = " * "), sides[1]))
      } else {
        steps <- c(steps, list(step(sprintf("Start in the distribution at time %d, go forward in time one time at a time, and keep only the states the event allows (sum over the allowed paths, %s):", t0, sheet_ref("saetning_e")),
                                    sprintf("%s = %s", lhs, mk_tex(val)))))
      }
    } else {
      pB <- markov_path_prob(P, p0, t0, B)
      if (pB <= 0) stop("The condition has probability 0 with that initial distribution.", call. = FALSE)
      val <- pAB / pB
      bayes <- length(A) == 1 && length(B) == 1 && A[[1]]$t < B[[1]]$t && mk_one_state(A[[1]]) && mk_one_state(B[[1]])
      if (bayes) {
        i <- which(A[[1]]$set); j <- which(B[[1]]$set); n <- B[[1]]$t - A[[1]]$t
        pi_a <- cx$pi_at(A[[1]]$t)[i]; pn <- mat_pow(P, n)[i, j]
        steps <- c(steps, list(step(sprintf("The condition is later than the event, so use Bayes' rule %s. The denominator is the law of total probability over the initial states:", book_ref("bayes")),
          sprintf("%s = \\frac{P(%s \\mid %s)\\,P(%s)}{P(%s)} = \\frac{p^{(%d)}_{%s%s} \\cdot %s}{%s} = \\frac{%s \\cdot %s}{%s} = %s", lhs,
                  B[[1]]$tex, A[[1]]$tex, A[[1]]$tex, B[[1]]$tex, n, states[i], states[j], mk_exact_tex(pi_a), mk_exact_tex(pB), mk_tex(pn), mk_exact_tex(pi_a), mk_exact_tex(pB), mk_exact_tex(val)))))
      } else {
        steps <- c(steps, list(step(sprintf("Conditional probability %s with the initial distribution: compute the numerator and the denominator separately.", book_ref("betinget")),
          sprintf("%s = \\frac{P(%s)}{P(%s)} = \\frac{%s}{%s} = %s", lhs,
                  paste(vapply(c(A, B), `[[`, "", "tex"), collapse = ",\\ "), paste(vapply(B, `[[`, "", "tex"), collapse = ",\\ "),
                  mk_tex(pAB), mk_tex(pB), mk_tex(val)))))
      }
    }
  }
  answers <- c(answers, list(answer(lhs, val, exact = FALSE, exact_tex = mk_exact(val))))
  list(answers = answers, steps = steps, code = code)
}

# Fordelingen af X_n: π(n) = π(t0) P^(n − t0)
markov_q_dist <- function(cx, q) {
  a <- q$a; states <- cx$states; t0 <- cx$t0
  steps <- list(); answers <- list(); code <- character(); extra <- list()
  n <- parse_int(a, "n", 0); pin <- cx$pi_at(n)
  steps <- c(steps, list(step(sprintf("The distribution at time %d is the distribution at time %d times \\(P^{%d}\\) %s:", n, t0, n - t0, book_ref("mk_fordeling")),
                              cx$pi_at_tex(n))))
  answers <- c(answers, list(answer(cx$pi_lab(n), vec_tex(pin))))
  code <- c(code, cx$start_code(), sprintf("%s   # the distribution of X%d", cx$pi_code(n), n))
  extra <- c(extra, list(list(title = sprintf("Distribution of X%d", n),
                              df = data.frame(check.names = FALSE, "State" = states, "Probability" = vapply(pin, mk_txt, "")))))
  list(answers = answers, steps = steps, code = code, extra = extra)
}

# Fordelingen af X_0 givet en senere tilstand (Bayes)
markov_q_cdist <- function(cx, q) {
  a <- q$a; P <- cx$P; states <- cx$states; r <- nrow(P); t0 <- cx$t0
  steps <- list(); answers <- list(); code <- character()
  B <- markov_atoms(a, states); p0 <- cx$need_start()
  if (length(B) != 1 || B[[1]]$t <= t0) stop(sprintf("Write the condition as e.g. X%d = 2 (a time after %d).", t0 + 2, t0), call. = FALSE)
  n <- B[[1]]$t - t0; Pn <- mat_pow(P, n); js <- which(B[[1]]$set)
  joint <- p0 * rowSums(Pn[, js, drop = FALSE]); pB <- sum(joint)
  if (pB <= 0) stop("The condition has probability 0 with that initial distribution.", call. = FALSE)
  post <- joint / pB
  x0 <- sprintf("X_%d", t0)
  steps <- c(steps, list(
    step(sprintf("The \\(n\\)-step transition probabilities %s for \\(n = %d\\):", book_ref("mk_nstep"), n), sprintf("%s = %s", pn_tex(n), mat_tex(Pn))),
    step(sprintf("The law of total probability %s over the initial states gives the denominator:", book_ref("total")),
         sprintf("P(%s) = \\sum_i P(%s \\mid %s = i)\\,P(%s = i) = %s = %s", B[[1]]$tex, B[[1]]$tex, x0, x0,
                 paste(vapply(which(p0 > 0), function(i) sprintf("%s \\cdot %s", mk_tex(sum(Pn[i, js])), mk_exact_tex(p0[i])), ""), collapse = " + "), mk_tex(pB))),
    step(sprintf("Bayes' rule %s for each initial state \\(i\\):", book_ref("bayes")),
         sprintf("\\begin{aligned} %s \\end{aligned}", paste(vapply(seq_len(r), function(i) {
           sprintf("P(%s = %s \\mid %s) &= \\frac{%s \\cdot %s}{%s} = %s", x0, states[i], B[[1]]$tex, mk_tex(sum(Pn[i, js])), mk_exact_tex(p0[i]), mk_exact_tex(pB), mk_exact_tex(post[i]))
         }, ""), collapse = " \\\\ ")))))
  for (i in seq_len(r)) answers <- c(answers, list(answer(sprintf("P(%s = %s \\mid %s)", x0, states[i], B[[1]]$tex), post[i], exact = FALSE,
                                                          exact_tex = mk_exact(post[i]))))
  code <- c(code, cx$start_code(), sprintf("P%d <- %s", n, pn_code(n, r)),
            sprintf("%s * P%d[, %d] / sum(%s * P%d[, %d])   # P(X%d = i | X%d = %s)", cx$pi_name, n, js[1], cx$pi_name, n, js[1], t0, B[[1]]$t, states[js[1]]))
  list(answers = answers, steps = steps, code = code)
}

# E[X_n], evt. givet X_0 = i, eller E[v(X_n)] med en værdi pr. tilstand
markov_q_mean <- function(cx, q) {
  a <- q$a; b <- q$b; P <- cx$P; states <- cx$states; r <- nrow(P); st <- cx$st; t0 <- cx$t0
  steps <- list(); answers <- list(); code <- character()
  has_v <- nzchar(trimws(q[["c"]] %||% ""))
  if (!cx$numeric_states && !has_v) stop("E[Xₙ] requires the states to be numbers. Otherwise write a value for each state, e.g. A: 100, B: 400.", call. = FALSE)
  n <- parse_int(a, "n", 0)
  pin <- if (nzchar(b)) as.numeric(mat_pow(P, n)[cx$idx(b, "The initial state"), ]) else cx$pi_at(n)
  sv <- markov_values(q[["c"]], states, pin > 1e-14)
  xn <- sprintf(if (has_v) "v(X_{%d})" else "X_{%d}", n)
  if (nzchar(b)) {
    i <- cx$idx(b, "The initial state"); lhs <- sprintf("E[%s \\mid X_0 = %s]", xn, states[i])
    dist_step <- step(sprintf("The distribution of \\(X_{%d}\\) %s: row %s of \\(%s\\).", n, book_ref("mk_fordeling"), states[i], pn_tex(n)),
                      sprintf("%s = %s, \\qquad P(X_{%d} = j) = %s", pn_tex(n), mat_tex(mat_pow(P, n)), n, vec_tex(pin)))
    dist_code <- sprintf("c(%s) %%*%% %s", paste(as.numeric(seq_len(r) == i), collapse = ", "), pn_code(max(n, 1), r, TRUE))
  } else {
    lhs <- sprintf("E[%s]", xn)
    dist_step <- step(sprintf("The distribution of \\(X_{%d}\\) %s: the distribution at time %d times \\(P^{%d}\\).", n, book_ref("mk_fordeling"), t0, n - t0),
                      cx$pi_at_tex(n))
    dist_code <- cx$pi_code(n)
    code <- c(code, cx$start_code())
  }
  val <- sum((sv * pin)[pin > 1e-14])
  # Er kæden stadig i en transient tilstand med positiv sandsynlighed, er E[X_n] ikke værdien, hvor den ender
  not_done <- length(st$absorbing) > 0 && any(pin[!st$recurrent] > 1e-14)
  steps <- c(steps, list(dist_step,
    step(sprintf("The expected value %s: multiply %s by its probability.%s", book_ref("forventning"),
                 if (has_v) "the value \\(v(j)\\) of each state" else "each state",
                 if (not_done) sprintf(" This is the expected value at time %d, not where the chain ends.", n) else ""),
         sprintf(if (has_v) "%s = \\sum_j v(j) \\cdot P(X_{%d} = j) = %s = %s" else "%s = \\sum_j j \\cdot P(X_{%d} = j) = %s = %s", lhs, n,
                 paste(vapply(which(pin > 1e-14), function(j) sprintf("%s \\cdot %s", fmtp(sv[j]), mk_tex(pin[j])), ""), collapse = " + "), mk_tex(val)))))
  answers <- c(answers, list(answer(lhs, val, exact = FALSE, exact_tex = mk_exact(val))))
  code <- c(code, sprintf("sum(c(%s) * (%s))   # %s", paste(if (has_v) vapply(ifelse(is.na(sv), 0, sv), mk_code, "") else states, collapse = ", "), dist_code, gsub("\\\\mid", "|", lhs)))
  list(answers = answers, steps = steps, code = code)
}

# Middelventetid tilbage til en tilstand. Er kæden irreducibel, bruges r_j = 1/π_j (pensum, 11.2.6), ellers førstetrinsanalyse
markov_q_ret <- function(cx, q) {
  if (is.null(cx$pi) || !cx$irreducible) return(markov_q_hit(cx, q))
  a <- q$a; P <- cx$P; states <- cx$states; pi <- cx$pi; v <- cx$sym$par; pv <- cx$sym$value
  steps <- list(); answers <- list(); code <- character()
  # Pensum (11.2.6): r_l = 1/pi_l i en endelig irreducibel kæde. Førstetrinsanalysen (11.2.5) er ikke pensum
  l <- cx$idx(a, "The state")
  val <- 1 / pi[l]
  steps <- c(steps, list(step(
    sprintf("Mean return time to %s %s: the chain is finite and irreducible, so \\(r_j = 1/\\pi_j\\), where \\(\\pi\\) is the stationary distribution (found under About the chain):", states[l], book_ref("mk_graense")),
    sprintf("r_{%s} = \\frac{1}{\\pi_{%s}} = \\frac{1}{%s} = %s", states[l], states[l], mk_exact_tex(pi[l]), mk_exact_tex(val)))))
  answers <- c(answers, list(answer(sprintf("r_{%s}", states[l]), val, exact = FALSE, exact_tex = mk_exact(val))))
  code <- c(code, markov_stationary_code(P, unique = TRUE, irreducible = FALSE)[1:4],
            sprintf("1 / pi[%d]   # r_%s", l, states[l]))
  if (!is.null(cx$pi_sym)) {
    rs <- rf_inv(cx$pi_sym[[l]])
    steps <- c(steps, list(step(sprintf("With the parameter \\(%s\\): \\(\\pi_{%s}\\) from the stationary distribution (found under About the chain), turned upside down:", v, states[l]),
      sprintf("r_{%s} = \\frac{1}{\\pi_{%s}} = \\frac{1}{%s}, \\qquad r_{%s} = %s, \\qquad r_{%s}\\big|_{%s = %s} = %s", states[l], states[l], rf_tex(cx$pi_sym[[l]], v),
              states[l], rf_tex(rs, v), states[l], v, val_tex(pv), mk_exact_tex(rf_eval(rs, pv))))))
    answers <- c(answers, list(answer(sprintf("r_{%s}(%s)", states[l], v), rf_tex(rs, v))))
    code <- c(code, cx$sym$code(sprintf("r_%s", states[l]), rs))
  }
  list(answers = answers, steps = steps, code = code)
}

# Middelventetid fra i til j. Bruges også af "ret", når kæden ikke er irreducibel (så lægges det første skridt til)
markov_q_hit <- function(cx, q) {
  a <- q$a; b <- q$b; P <- cx$P; states <- cx$states; r <- nrow(P); st <- cx$st; v <- cx$sym$par
  steps <- list(); answers <- list(); code <- character()
  if (q$type == "ret") { l <- cx$idx(a, "The state"); from <- l } else { from <- cx$idx(a, "From"); l <- cx$idx(b, "To") }
  if (q$type == "hit" && from == l) stop("From and to are the same state. Choose \"Mean return time\".", call. = FALSE)
  target <- seq_len(r) == l
  H <- markov_hitting(P, target, st$reach)
  others <- which(!target)
  eq <- vapply(others, function(i) {
    k <- which(P[i, ] > 1e-14 & !target)
    sprintf("t_{%s} &= 1%s", states[i], if (length(k)) paste0(" + ", paste(vapply(k, function(m) sprintf("%s\\,t_{%s}", mk_tex(P[i, m]), states[m]), ""), collapse = " + ")) else "")
  }, "")
  hit_txt <- sprintf("Mean hitting time of state %s %s: let \\(t_i\\) be the expected number of steps until the chain is in %s for the first time, when it starts in \\(i\\). Then \\(t_{%s} = 0\\), and one step forward (the law of total probability) gives \\(t_i = 1 + \\sum_k p_{ik} t_k\\):",
                     states[l], book_ref("mk_hit"), states[l], states[l])
  u <- others[is.finite(H$t[others])]
  if (!is.null(cx$sym) && length(u) && length(u) == length(others)) {
    eq_s <- vapply(u, function(i) {
      k <- which(P[i, ] > 1e-14 & !target)
      sprintf("t_{%s} &= 1%s", states[i], if (length(k)) paste0(" + ", paste(vapply(k, function(m) cx$sym$term(i, m, "t"), ""), collapse = " + ")) else "")
    }, "")
    sol <- cx$sym$linear(u, function(i) rp_const(1))
    steps <- c(steps, list(step(hit_txt, sprintf("\\begin{aligned} %s \\end{aligned}", paste(eq_s, collapse = " \\\\ ")))),
               cx$sym$result(sprintf("t_{%s}", states[u]), sol, H$t[u]))
    if (q$type == "hit") {
      f <- sol$sol[[match(from, u)]]
      sym_ans <- list(answer(sprintf("t_{%s \\to %s}(%s)", states[from], states[l], v), rf_tex(f, v)))
      code <- c(code, cx$sym$code(sprintf("t_%s", states[from]), f))
    } else sym_ans <- list()
  } else {
    sym_ans <- list()
    steps <- c(steps, list(step(hit_txt, sprintf("\\begin{aligned} %s \\end{aligned}", paste(eq, collapse = " \\\\ "))),
      step("Solve the system of equations:", paste(vapply(others, function(i) sprintf("t_{%s} = %s", states[i], mk_exact_tex(H$t[i])), ""), collapse = ", \\quad "))))
  }
  if (q$type == "hit") {
    val <- H$t[from]
    answers <- c(answers, list(answer(sprintf("t_{%s \\to %s}", states[from], states[l]), val, exact = FALSE,
                                      exact_tex = mk_exact(val))), sym_ans)
  } else {
    k <- which(P[l, ] > 1e-14)
    val <- 1 + sum(P[l, k] * H$t[k])
    steps <- c(steps, list(step(
      sprintf("Mean return time to %s %s: the chain is not irreducible, so \\(1/\\pi_l\\) cannot be used. Take one step away from %s, and then wait to come back, \\(r_l = 1 + \\sum_k p_{lk} t_k\\) (first-step analysis; this part of 11.2.5 is not in the syllabus):", states[l], book_ref("mk_return"), states[l]),
      sprintf("r_{%s} = 1 + %s = %s", states[l], paste(vapply(k, function(m) sprintf("%s \\cdot %s", mk_tex(P[l, m]), mk_exact_tex(H$t[m])), ""), collapse = " + "), mk_tex(val)))))
    answers <- c(answers, list(answer(sprintf("r_{%s}", states[l]), val, exact = FALSE,
                                      exact_tex = mk_exact(val))))
  }
  code <- c(code, sprintf("# Mean hitting time of state %s: (I - Q) t = 1, where Q is P without row and column %d", states[l], l),
            sprintf("Q <- P[-%d, -%d]; t <- solve(diag(%d) - Q, rep(1, %d)); t", l, l, r - 1, r - 1),
            if (q$type == "ret") sprintf("1 + sum(P[%d, -%d] * t)   # r_%s", l, l, states[l]))
  list(answers = answers, steps = steps, code = code)
}

# Sandsynligheden for at nå en tilstand
markov_q_absorb <- function(cx, q) {
  a <- q$a; b <- q$b; P <- cx$P; states <- cx$states; r <- nrow(P); st <- cx$st; v <- cx$sym$par
  steps <- list(); answers <- list(); code <- character()
  l <- cx$idx(a, "The state"); from <- if (nzchar(b)) cx$idx(b, "From") else NA
  target <- seq_len(r) == l
  H <- markov_hitting(P, target, st$reach)
  unknown <- which(H$can)
  eq <- vapply(unknown, function(i) {
    k <- which(P[i, ] > 1e-14)
    sprintf("a_{%s} &= %s", states[i], paste(vapply(k, function(m) sprintf("%s\\,a_{%s}", mk_tex(P[i, m]), states[m]), ""), collapse = " + "))
  }, "")
  zero <- which(!target & !H$can)
  if (!is.null(cx$sym) && length(unknown)) {
    eq <- vapply(unknown, function(i) {
      k <- which(P[i, ] > 1e-14)
      sprintf("a_{%s} &= %s", states[i], paste(vapply(k, function(m) cx$sym$term(i, m, "a"), ""), collapse = " + "))
    }, "")
  }
  show <- if (is.na(from)) unknown else from
  seen <- cx$absorb_seen[[as.character(l)]]
  if (is.null(cx$sym) && !is.null(seen) && all(show %in% seen$rows)) {
    s <- step(sprintf("See Q%d for the system of equations. The probability of reaching state %s is:", seen$nr, states[l]),
              paste(vapply(show, function(i) sprintf("a_{%s \\to %s} = %s", states[i], states[l], mk_exact_tex(H$h[i])), ""), collapse = ", \\quad "))
    s$see <- seen$key
    steps <- list(s)
  } else {
    steps <- c(steps, list(step(
      sprintf("The probability of reaching state %s %s: let \\(a_i\\) be the probability of ever getting to %s when the chain starts in \\(i\\). Then \\(a_{%s} = 1\\)%s, and one step forward (the law of total probability) gives \\(a_i = \\sum_k p_{ik} a_k\\):",
              states[l], book_ref("mk_absorb"), states[l], states[l],
              if (length(zero)) sprintf(", \\(a_i = 0\\) for \\(i \\in %s\\) (from there %s cannot be reached)", cx$set_tex(seq_len(r) %in% zero), states[l]) else ""),
      if (length(eq)) sprintf("\\begin{aligned} %s \\end{aligned}", paste(eq, collapse = " \\\\ ")) else sprintf("a_{%s} = 1", states[l])),
      if (length(unknown) && is.null(cx$sym)) step("Solve the system of equations:", paste(vapply(unknown, function(i) sprintf("a_{%s} = %s", states[i], mk_exact_tex(H$h[i])), ""), collapse = ", \\quad "))))
    if (!is.null(cx$sym) && length(unknown)) {
      sol <- cx$sym$linear(unknown, function(i) cx$sym$M[[i, l]])
      steps <- c(steps, cx$sym$result(sprintf("a_{%s}", states[unknown]), sol, H$h[unknown]))
    }
  }
  for (i in show) {
    answers <- c(answers, list(answer(sprintf("a_{%s \\to %s}", states[i], states[l]), H$h[i], exact = FALSE,
                                      exact_tex = mk_exact(H$h[i]))))
    if (!is.null(cx$sym) && i %in% unknown) {
      f <- sol$sol[[match(i, unknown)]]
      answers <- c(answers, list(answer(sprintf("a_{%s \\to %s}(%s)", states[i], states[l], v), rf_tex(f, v))))
      code <- c(code, cx$sym$code(sprintf("a_%s", states[i]), f))
    }
  }
  if (length(unknown)) {
    code <- c(code, sprintf("# The probability of reaching state %s: (I - Q) a = R, Q = P between the states that can reach %s", states[l], states[l]),
              sprintf("u <- c(%s); a <- solve(diag(%d) - P[u, u], P[u, %d]); a", paste(unknown, collapse = ", "), length(unknown), l))
  }
  list(answers = answers, steps = steps, code = code, absorb = list(list(state = l, rows = seq_len(r))))
}

# Forventet tid, til kæden forlader de transiente tilstande
markov_q_tabs <- function(cx, q) {
  a <- q$a; P <- cx$P; states <- cx$states; st <- cx$st; v <- cx$sym$par
  steps <- list(); answers <- list(); code <- character()
  from <- cx$idx(a, "From")
  target <- st$recurrent
  if (all(target)) stop("The chain has no transient states, so there is no absorption to wait for.", call. = FALSE)
  H <- markov_hitting(P, target, st$reach)
  tr <- which(!target)
  eq <- vapply(tr, function(i) {
    k <- which(P[i, ] > 1e-14 & !target)
    sprintf("t_{%s} &= 1%s", states[i], if (length(k)) paste0(" + ", paste(vapply(k, function(m) sprintf("%s\\,t_{%s}", mk_tex(P[i, m]), states[m]), ""), collapse = " + ")) else "")
  }, "")
  if (!is.null(cx$sym)) {
    eq <- vapply(tr, function(i) {
      k <- which(P[i, ] > 1e-14 & !target)
      sprintf("t_{%s} &= 1%s", states[i], if (length(k)) paste0(" + ", paste(vapply(k, function(m) cx$sym$term(i, m, "t"), ""), collapse = " + ")) else "")
    }, "")
  }
  steps <- c(steps, list(step(
    sprintf("Expected time to absorption %s: let \\(t_i\\) be the expected number of steps until the chain leaves the transient states \\(%s\\). For the recurrent states \\(t_i = 0\\), and for the transient ones \\(t_i = 1 + \\sum_k p_{ik} t_k\\):",
            book_ref("mk_hit"), cx$set_tex(!target)),
    sprintf("\\begin{aligned} %s \\end{aligned}", paste(eq, collapse = " \\\\ "))),
    if (is.null(cx$sym)) step("Solve the system of equations. The time is finite, so the chain is absorbed with probability 1:",
         paste(vapply(tr, function(i) sprintf("t_{%s} = %s", states[i], mk_exact_tex(H$t[i])), ""), collapse = ", \\quad "))))
  answers <- c(answers, list(answer(sprintf("t_{%s}", states[from]), H$t[from], exact = FALSE,
                                    exact_tex = mk_exact(H$t[from]))))
  if (!is.null(cx$sym)) {
    sol <- cx$sym$linear(tr, function(i) rp_const(1))
    steps <- c(steps, cx$sym$result(sprintf("t_{%s}", states[tr]), sol, H$t[tr]))
    if (from %in% tr) {
      f <- sol$sol[[match(from, tr)]]
      answers <- c(answers, list(answer(sprintf("t_{%s}(%s)", states[from], v), rf_tex(f, v))))
      code <- c(code, cx$sym$code(sprintf("t_%s", states[from]), f))
    }
  }
  code <- c(code, "# Expected time to absorption: (I - Q) t = 1, Q = P between the transient states",
            sprintf("tr <- c(%s); solve(diag(%d) - P[tr, tr], rep(1, %d))", paste(tr, collapse = ", "), length(tr), length(tr)))
  list(answers = answers, steps = steps, code = code)
}

# P(X_n = j) efter lang tid som én besvarelse (markov_long_paper)
markov_q_long <- function(cx, q) {
  a <- q$a; P <- cx$P; states <- cx$states
  steps <- list(); answers <- list(); code <- character()
  parts <- Filter(nzchar, strsplit(a, "[,;[:space:]]+")[[1]])
  js <- unique(vapply(parts, function(x) cx$idx(x, "The state"), 1L))
  L <- markov_long_paper(P, states, cx$st, cx$cls, cx$pi, cx$stat, cx$eqs_tex, js, cx$pi0)
  steps <- c(steps, list(L$step)); answers <- c(answers, L$answers); code <- c(code, L$code)
  list(answers = answers, steps = steps, code = code)
}

# Kæden Y_n = X_{kn} med overgangsmatrix P^k
markov_q_power <- function(cx, q) {
  a <- q$a; P <- cx$P; states <- cx$states; r <- nrow(P)
  steps <- list(); answers <- list(); code <- character(); extra <- list()
  k <- parse_int(a, "k", 1); Pk <- mat_pow(P, k)
  ar <- which(Pk > 1e-14, arr.ind = TRUE); ar <- ar[order(ar[, 1], ar[, 2]), , drop = FALSE]
  steps <- c(steps, list(step(
    sprintf("The chain \\(Y_n = X_{%dn}\\) only sees every %d-th step of \\(X\\). One step for \\(Y\\) is %d steps for \\(X\\), so the transition matrix of \\(Y\\) is \\(%s\\) %s:", k, k, k, pn_tex(k), book_ref("mk_nstep")),
    sprintf("P_Y = %s = %s", pn_tex(k), mat_tex(Pk))),
    step("The state transition diagram of \\(Y\\) has an arrow \\(i \\to j\\) for each number in \\(P_Y\\) that is not 0 (see the table).")))
  answers <- c(answers, list(answer(sprintf("P_Y = %s", pn_tex(k)), mat_tex(Pk))))
  extra <- c(extra, list(list(title = sprintf("The arrows in the diagram of Y (the matrix P^%d)", k),
                              df = data.frame(check.names = FALSE, "From" = states[ar[, 1]], "To" = states[ar[, 2]], "Probability" = vapply(Pk[ar], mk_txt, "")))))
  code <- c(code, sprintf("%s   # the transition matrix of Y", pn_code(k, r)))
  list(answers = answers, steps = steps, code = code, extra = extra)
}
