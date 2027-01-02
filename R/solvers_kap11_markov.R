# Kapitel 11.2: Markovkæder i diskret tid ([IPSR] 11.2) ---------------------------------------------
#
# solve_markov(P, states, pi0, questions): overgangsmatrix P (række = fra, søjle = til), tilstandenes
# navne, evt. en startfordeling og de spørgsmål, opgaven stiller. Altid: klasser, rekurrent/transient,
# periode, irreducibel/aperiodisk, stationær fordeling (og om den er entydig) og grænsefordeling.
# Spørgsmål (list(type, a, b)):
#   "prob":   en sandsynlighed skrevet som i opgaven, fx "X2 = 3 | X0 = 1", "X5 < 3 | X2 = 1",
#             "X1 = 4, X2 = 4 | X0 = 3" eller "X0 = 1 | X2 = 2" (Bayes, kræver startfordeling)
#   "dist":   fordelingen af X_n ud fra startfordelingen, π(n) = π(0) Pⁿ
#   "cdist":  fordelingen af X_0 givet en senere tilstand, fx "X2 = 2"
#   "mean":   E[X_n], evt. givet X_0 = i, eller E[v(X_n)] med en værdi pr. tilstand (c = "1: 100, 4: 400")
#   (spørgsmålene regnes i R/solvers_kap11_spoergsmaal.R, én funktion pr. type)
#   "endval", "certain", "longavg": forventet værdi hvor kæden ender, sikker absorption og langsigtet gennemsnit
#             (R/solvers_kap11_vaerdi.R). c er værdierne pr. tilstand
#   "ret":    middelventetid tilbage til en tilstand (mean return time)
#   "hit":    middelventetid fra i til j (mean hitting time)
#   "absorb": sandsynligheden for at nå en tilstand (absorptionssandsynlighed) fra i
#   "tabs":   forventet tid, til kæden forlader de transiente tilstande
#   "power":  kæden Y_n = X_{kn} med overgangsmatrix Pᵏ
#   "long":   lim P(X_n = j) "efter lang tid" som én besvarelse til afskrift (markov_long_paper)
# Matrixprodukter og ligningssystemer må regnes i R, når opstillingen vises (Ugeseddel 7), så hvert
# trin viser først matricen eller ligningerne og derefter resultatet.

# group, label: valglisten. when: linjen under den. short og title: navnet på boksen til venstre og på afsnittet i
# trinnene, skrevet ud fra felterne. Et felt, hvis eksempel starter med "empty", må være tomt (se q_missing)
MARKOV_QUESTIONS <- local({
  p <- "Probability and distribution"; e <- "Expected value"; l <- "Long run"; h <- "Hitting and absorption"
  from <- function(txt, a, sep = " from ") if (nzchar(a)) paste0(txt, sep, a) else txt
  q <- function(group, label, when, short, title = short, ...) list(group = group, label = label, when = when, short = short, title = title, ...)
  list(
    prob = q(p, "P(…)", "A probability at one or more times, e.g. X2 = 3 | X0 = 1.",
             function(a, b, c) sprintf("P(%s)", sub("^P\\s*\\((.*)\\)$", "\\1", a)), function(a, b, c) "Probability", a = c("P(", "e.g. X2 = 3 | X0 = 1")),
    dist = q(p, "Distribution of Xₙ", "All the probabilities at one time, from the initial distribution.",
             function(a, b, c) sprintf("Distribution of X%s", a), a = c("n =", "e.g. 3")),
    cdist = q(p, "X₀ given a later state", "Where did the chain start, when a later state is known? (Bayes)",
              function(a, b, c) sprintf("X0 given %s", a), function(a, b, c) sprintf("Distribution of X0 given %s", a), a = c("given", "e.g. X2 = 2")),
    mean = q(e, "E[Xₙ]", "The expected state, or the expected value, at a given time n.",
             function(a, b, c) sprintf("E[%s%s]", if (nzchar(c)) sprintf("v(X%s)", a) else paste0("X", a), if (nzchar(b)) paste(" | X0 =", b) else ""),
             function(a, b, c) from(sprintf("Expected value at time %s", a), b),
             a = c("n =", "e.g. 3"), b = c("given X0 =", "empty: the initial distribution"), c = c("values", "empty: the numbers of the states")),
    endval = q(e, "Value where the chain ends", "When each final state has a value, e.g. the expected selling price.",
               function(a, b, c) from("E[end value]", a), function(a, b, c) from("Expected value where the chain ends,", a),
               a = c("from", "empty: the start"), c = c("values", "empty, or 1: 100, 4: 400")),
    longavg = q(e, "Long-run average value", "The average value per step in the long run, e.g. cost per day.",
                function(a, b, c) "Long-run average value", c = c("values", "empty: the numbers of the states")),
    long = q(l, "Long-run probability", "When the text asks for a probability after a long time.",
             function(a, b, c) sprintf("Long-run P(state %s)", a), function(a, b, c) sprintf("Long-run probability of state %s", a), a = c("state(s):", "e.g. 2 or 1, 3")),
    ret = q(l, "Mean return time", "The average number of steps between two visits to the same state.",
            function(a, b, c) sprintf("Return time to %s", a), function(a, b, c) sprintf("Mean return time to %s", a), a = c("state", "e.g. 2")),
    absorb = q(h, "Absorption probability", "The probability of ever reaching a state, e.g. sold at the high price.",
               function(a, b, c) from(sprintf("P(reach %s", a), paste0(b, ")"), if (nzchar(b)) " from " else ""), function(a, b, c) from(sprintf("Probability of reaching %s", a), b),
               a = c("state", "e.g. 1"), b = c("from", "empty: all states")),
    certain = q(h, "Absorbed with certainty?", "When the text asks whether the chain always ends, e.g. is sold.",
                function(a, b, c) if (nzchar(a)) sprintf("Absorbed? (from %s)", a) else "Absorbed?", function(a, b, c) "Is the chain absorbed with certainty?", a = c("from", "empty: the start")),
    tabs = q(h, "Expected time to absorption", "When the text asks how long it takes until the chain ends (steps, not a value).",
             function(a, b, c) from("E[time to absorption]", a), function(a, b, c) from("Expected time to absorption", a), a = c("from", "e.g. 2")),
    hit = q(h, "Mean hitting time", "When the text asks how many steps it takes to get from one state to another.",
            function(a, b, c) sprintf("E[steps %s to %s]", a, b), function(a, b, c) sprintf("Mean hitting time from %s to %s", a, b), a = c("from", "e.g. 3"), b = c("to", "e.g. 2")),
    power = q("Other", "The chain Yₙ = Xₖₙ", "When only every k-th step is seen, e.g. k = 2 for Y(n) = X(2n).",
              function(a, b, c) sprintf("Y(n) = X(%sn)", a), function(a, b, c) sprintf("The chain Y(n) = X(%sn)", a), a = c("k =", "e.g. 2"))
  )
})

# Indlæsning ------------------------------------------------------------------------------------

# P skrevet som en matrix (én række pr. tilstand) eller som pile fra et diagram ("1 -> 2: 0.4").
# consts: parametre, der må stå i matricen, fx list(p = 0.5). Giver list(P, states).
parse_markov <- function(text, states_txt = "", consts = list()) {
  lines <- trimws(strsplit(gsub(";", "\n", norm_math(text %||% ""), fixed = TRUE), "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  if (!length(lines)) stop("Write the transition matrix P, one row per state, or the arrows from the diagram.", call. = FALSE)
  num <- function(t, what) parse_num_c(t, what, consts)
  given <- trimws(strsplit(trimws(states_txt %||% ""), "[,;[:space:]]+")[[1]])
  given <- given[nzchar(given)]
  if (length(given) == 1 && grepl("^-?[0-9]+:-?[0-9]+$", given)) given <- as.character(eval(str2lang(given)))
  if (any(grepl("->", lines, fixed = TRUE))) {
    arrows <- lapply(seq_along(lines), function(i) {
      m <- regmatches(lines[i], regexec("^(\\S+)\\s*->\\s*(\\S+?)\\s*[:=,[:space:]]\\s*(.+)$", lines[i]))[[1]]
      if (length(m) != 4) stop(sprintf("Line %d cannot be read. Write an arrow as 1 -> 2: 0.4.", i), call. = FALSE)
      list(from = m[2], to = m[3], p = num(m[4], sprintf("Line %d", i)))
    })
    seen <- unique(c(vapply(arrows, `[[`, "", "from"), vapply(arrows, `[[`, "", "to")))
    states <- if (length(given)) given else if (all(grepl("^-?[0-9.]+$", seen))) seen[order(as.numeric(seen))] else seen
    miss <- setdiff(seen, states)
    if (length(miss)) stop(sprintf("The state %s appears in an arrow, but not in the list of states.", miss[1]), call. = FALSE)
    P <- matrix(0, length(states), length(states))
    cells <- matrix("0", length(states), length(states))
    for (k in seq_along(arrows)) {
      a <- arrows[[k]]; i <- match(a$from, states); j <- match(a$to, states)
      P[i, j] <- P[i, j] + a$p
      txt <- regmatches(lines[k], regexec("^\\S+\\s*->\\s*\\S+?\\s*[:=,[:space:]]\\s*(.+)$", lines[k]))[[1]][2]
      cells[i, j] <- if (cells[i, j] == "0") txt else sprintf("%s + (%s)", cells[i, j], txt)
    }
  } else {
    rows <- lapply(seq_along(lines), function(i) {
      ln <- lines[i]
      comma_dec <- grepl("[[:space:]]", ln) && !grepl(",[[:space:]]|[[:space:]],", ln) && grepl("[0-9],[0-9]", ln)
      parts <- if (comma_dec) strsplit(gsub(",", ".", ln, fixed = TRUE), "[[:space:]]+")[[1]] else strsplit(ln, "[,[:space:]]+")[[1]]
      parts <- parts[nzchar(parts)]
      structure(vapply(parts, function(p) num(p, sprintf("Row %d", i)), numeric(1)), txt = parts)
    })
    r <- length(rows)
    bad <- which(lengths(rows) != r)
    if (length(bad)) {
      stop(sprintf("The matrix must be square: there are %d rows, but row %d has %d numbers.", r, bad[1], length(rows[[bad[1]]])),
           call. = FALSE)
    }
    P <- matrix(unlist(rows), nrow = r, byrow = TRUE)
    cells <- matrix(unlist(lapply(rows, attr, "txt")), nrow = r, byrow = TRUE)
    states <- if (length(given)) given else as.character(seq_len(r))
    if (length(states) != r) stop(sprintf("There are %d states, but the matrix has %d rows.", length(states), r), call. = FALSE)
  }
  if (anyDuplicated(states)) stop("Two states have the same name.", call. = FALSE)
  # fractions: tallene er tastet som brøker, så de også vises som brøker. arrows: matricen er tastet som pile
  # cells: tallene som tastet, så en parameter (fx 1-p) kan regnes symbolsk med markov_sym()
  list(P = P, states = states, fractions = any(grepl("/", lines, fixed = TRUE)), arrows = any(grepl("->", lines, fixed = TRUE)),
       cells = cells)
}

# Står en parameter fra feltet Parameter i matricen (fx "1-p"), regnes kæden også symbolsk i den
# (R/motor_rationel.R). Giver NULL med rene tal, eller når flere parametre står i matricen.
# Ellers list(par, M = matricen som polynomier (liste-matrix), value = parameterens værdi)
markov_sym <- function(cells, consts) {
  if (!length(consts) || is.null(cells)) return(NULL)
  used <- names(consts)[vapply(names(consts), function(nm) any(grepl(sprintf("\\b%s\\b", nm), cells, perl = TRUE)), logical(1))]
  if (length(used) != 1) return(NULL)
  par <- used
  r <- nrow(cells)
  M <- matrix(list(), r, r)
  for (i in seq_len(r)) for (j in seq_len(r)) {
    e <- parse_safe(gsub(",", ".", cells[i, j], fixed = TRUE), par)
    M[[i, j]] <- tryCatch(rp_of(e, par), error = function(err) stop(sprintf("Row %d: %s", i, conditionMessage(err)), call. = FALSE))
  }
  list(par = par, M = M, value = consts[[par]])
}

# Startfordelingen: en liste med én sandsynlighed pr. tilstand, eller "X0 = 2" / "2" for en fast start
# Startfordelingen kan gælde et senere tidspunkt: "X1: 1/2, 1/4, ?" eller "X1 = 3". Én sandsynlighed må være ?,
# så findes den, fordi summen er 1. Giver tallene med attributterne t (tidspunktet), missing (pladsen for ?) og
# fractions (tastet som brøker)
parse_markov_start <- function(text, states) {
  text <- trimws(norm_math(text %||% ""))
  if (!nzchar(text)) return(NULL)
  t0 <- 0L
  m <- regmatches(text, regexec("^[Xx]_?\\{?([0-9]+)\\}?\\s*(:|==?)\\s*(.*)$", text))[[1]]
  if (length(m) == 4) { t0 <- as.integer(m[2]); text <- trimws(m[4]) }
  frac <- grepl("/", text, fixed = TRUE)
  # "X0 = 2" eller bare "2": kæden starter i én bestemt tilstand
  if (text %in% states && !grepl("[,;[:space:]]", text) && length(states) > 1) {
    return(structure(as.numeric(states == text), t = t0, missing = NULL, fractions = frac))
  }
  n_q <- lengths(regmatches(text, gregexpr("?", text, fixed = TRUE)))
  if (n_q > 1) stop("Only one probability in the initial distribution can be ?.", call. = FALSE)
  p <- parse_vec(sub("?", "-777", text, fixed = TRUE), "The initial distribution")
  if (length(p) != length(states)) {
    stop(sprintf("The initial distribution must have one probability per state (%d), or be one state, e.g. X0 = %s.",
                 length(states), states[1]), call. = FALSE)
  }
  miss <- if (n_q == 1) which(p == -777) else NULL
  if (length(miss)) {
    rest <- sum(p[-miss])
    if (rest > 1 + 1e-12) stop(sprintf("The given probabilities sum to %s, which is more than 1, so ? cannot be found.", fmt_txt(rest)), call. = FALSE)
    p[miss] <- 1 - rest
  }
  if (any(p < -1e-12) || abs(sum(p) - 1) > 1e-8) stop(sprintf("The initial distribution must sum to 1 (the sum is %s).", fmt_txt(sum(p))), call. = FALSE)
  structure(pmax(p, 0), t = t0, missing = if (length(miss)) as.integer(miss), fractions = frac)
}

# Regnemaskineri ----------------------------------------------------------------------------------

mat_pow <- function(P, n) {
  out <- diag(nrow(P))
  for (k in seq_len(n)) out <- out %*% P
  out
}

# Er matricen eller startfordelingen tastet som brøker, vises tallene også som brøker (1/4, ikke 0.25).
# solve_markov() sætter MK_OPT$frac mens den regner og nulstiller den bagefter
MK_OPT <- new.env()
MK_OPT$frac <- FALSE
mk_frac <- function(v, maxden) {
  if (!MK_OPT$frac || abs(v - round(v)) < 1e-12) return(NULL)
  as_fraction(v, maxden, 1e-10)
}

# Tal i en matrix eller fordeling: korte decimaltal som de står, ellers en lille brøk, ellers 6 cifre
mk_tex <- function(v) {
  if (!is.finite(v)) return(fmt(v))
  f <- mk_frac(v, 200)
  if (!is.null(f)) return(val_tex(f[1] / f[2]))
  if (abs(v * 1e4 - round(v * 1e4)) < 1e-9) return(fmt(round(v, 4)))
  s <- small_frac(v, 60)
  if (!is.null(s)) val_tex(s) else fmt(v)
}
mk_txt <- function(v) {
  if (!is.finite(v)) return(fmt_txt(v))
  f <- mk_frac(v, 200)
  if (!is.null(f)) return(sprintf("%d/%d", f[1], f[2]))
  if (abs(v * 1e4 - round(v * 1e4)) < 1e-9) return(fmt_txt(round(v, 4)))
  f <- as_fraction(v, 60, 1e-10)
  if (is.null(f)) fmt_txt(v) else sprintf("%d/%d", f[1], f[2])
}
# Løsninger af ligningssystemer (π, ventetider, absorption): brøker med nævner op til 2000
mk_exact_tex <- function(v) {
  if (!is.finite(v)) return(fmt(v))
  if (!MK_OPT$frac && abs(v * 1e4 - round(v * 1e4)) < 1e-9) return(fmt(round(v, 4)))
  if (abs(v - round(v)) < 1e-12) return(fmt(round(v)))
  f <- as_fraction(v, 2000, 1e-10)
  if (is.null(f)) fmt(v) else sprintf("%s\\frac{%d}{%d}", if (f[1] < 0) "-" else "", abs(f[1]), f[2])
}
# Den eksakte form til et svar, når den er en brøk (ellers NULL, så kun decimaltallet vises)
mk_exact <- function(v) {
  t <- mk_exact_tex(v)
  if (grepl("frac", t, fixed = TRUE)) t else NULL
}
# Tal til R-koden: 1/3 i stedet for 0.333333333333333
mk_code <- function(v) {
  f <- as_fraction(v, 1000, 1e-12)
  short <- abs(v * 1e4 - round(v * 1e4)) <= 1e-9 && !MK_OPT$frac
  if (!is.null(f) && f[2] != 1 && !short) sprintf("%d/%d", f[1], f[2]) else rnum(v)
}
mat_tex <- function(M) {
  rows <- apply(M, 1, function(r) paste(vapply(r, mk_tex, ""), collapse = " & "))
  body <- paste(rows, collapse = " \\\\ ")
  # Brøker i en matrix vises i fuld størrelse (\dfrac) med mere luft mellem rækkerne, så de kan læses og skrives af
  if (grepl("\\frac", body, fixed = TRUE)) {
    body <- paste(gsub("\\frac", "\\dfrac", rows, fixed = TRUE), collapse = " \\\\[10pt] ")
  }
  sprintf("\\begin{bmatrix} %s \\end{bmatrix}", body)
}
vec_tex <- function(v) sprintf("\\left(%s\\right)", paste(vapply(v, mk_tex, ""), collapse = ",\\ "))
# En fordeling som eksakte brøker, fulgt af decimaltallene, når brøkerne ikke er korte
vec_exact_tex <- function(v) {
  ex <- sprintf("\\left(%s\\right)", paste(vapply(v, mk_exact_tex, ""), collapse = ",\\ "))
  dec <- sprintf("\\left(%s\\right)", paste(fmt(signif(v, 4)), collapse = ",\\ "))
  if (grepl("frac", ex, fixed = TRUE)) paste(ex, "\\approx", dec) else ex
}

# Klasser (tilstande, der kommunikerer), om de er lukkede (rekurrente), og hver tilstands periode
markov_structure <- function(P) {
  r <- nrow(P)
  A <- P > 1e-14
  reach <- diag(r) > 0 | A
  for (k in seq_len(r)) reach <- reach | (reach %*% reach > 0)
  comm <- reach & t(reach)
  cls <- integer(r); n_cls <- 0
  for (i in seq_len(r)) if (cls[i] == 0) { n_cls <- n_cls + 1; cls[comm[i, ]] <- n_cls }
  closed <- vapply(seq_len(n_cls), function(k) { m <- cls == k; !any(A[m, !m, drop = FALSE]) }, logical(1))
  # Periode: største fælles divisor for de n, hvor man kan komme tilbage til i på n skridt
  gcd2 <- function(a, b) if (b == 0) a else gcd2(b, a %% b)
  period <- rep(NA_integer_, r); B <- diag(r) > 0
  for (n in seq_len(r * r + 1)) {
    B <- (B %*% A) > 0
    for (i in which(diag(B))) period[i] <- if (is.na(period[i])) n else gcd2(period[i], n)
  }
  list(reach = reach, cls = cls, n_cls = n_cls, closed = closed, period = period,
       absorbing = which(diag(P) > 1 - 1e-12), recurrent = closed[cls])
}

# Stationær fordeling på én rekurrent klasse (nul uden for klassen)
markov_stationary <- function(P, members) {
  k <- sum(members)
  Q <- P[members, members, drop = FALSE]
  sol <- qr.solve(rbind(t(Q) - diag(k), rep(1, k)), c(rep(0, k), 1))
  out <- numeric(nrow(P)); out[members] <- pmax(sol, 0)
  out / sum(out)
}

# Sandsynligheden h_i for nogensinde at nå mængden A fra i, og middelventetiden t_i (Inf, hvis h_i < 1)
markov_hitting <- function(P, target, reach) {
  r <- nrow(P)
  h <- as.numeric(target); t <- rep(Inf, r); t[target] <- 0
  can <- !target & apply(reach[, target, drop = FALSE], 1, any)
  if (any(can)) {
    Q <- P[can, can, drop = FALSE]
    h[can] <- solve(diag(sum(can)) - Q, rowSums(P[can, target, drop = FALSE]))
    sure <- can; sure[can] <- h[can] > 1 - 1e-10
    if (any(sure)) t[sure] <- solve(diag(sum(sure)) - P[sure, sure, drop = FALSE], rep(1, sum(sure)))
  }
  list(h = pmin(pmax(h, 0), 1), t = t, can = can)
}

# Hændelser ------------------------------------------------------------------------------------------

# "X2 = 3, X4 < 2" -> liste af list(t, set, tex): tidspunkt, de tilstande der opfylder betingelsen, TeX
markov_atoms <- function(text, states) {
  parts <- trimws(strsplit(gsub("\\b(og|and)\\b|&", ",", text, perl = TRUE), ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  numeric_states <- suppressWarnings(!anyNA(as.numeric(states)))
  lapply(parts, function(p) {
    m <- regmatches(p, regexec("^[Xx]_?\\{?([0-9]+)\\}?\\s*(==|!=|<=|>=|=|<|>)\\s*(.+)$", p))[[1]]
    if (length(m) != 4) stop(sprintf("Cannot read '%s'. Write e.g. X2 = 3, X5 < 3 or X1 != 2.", p), call. = FALSE)
    t <- as.integer(m[2]); op <- if (m[3] == "=") "==" else m[3]; val <- trimws(m[4])
    if (op %in% c("==", "!=")) {
      if (!val %in% states) stop(sprintf("'%s' is not a state. The states are %s.", val, paste(states, collapse = ", ")), call. = FALSE)
      set <- if (op == "==") states == val else states != val
    } else {
      if (!numeric_states) stop("< and > require the states to be numbers.", call. = FALSE)
      v <- parse_num(val, "The value in the event")
      set <- get(op)(as.numeric(states), v)
    }
    optex <- c("==" = "=", "!=" = "\\ne", "<" = "<", "<=" = "\\le", ">" = ">", ">=" = "\\ge")[[op]]
    list(t = t, set = set, tex = sprintf("X_{%d} %s %s", t, optex, val))
  })
}

# Sandsynligheden for, at alle betingelserne holder, når kæden har fordelingen v0 til tid t0
markov_path_prob <- function(P, v0, t0, atoms) {
  v <- v0; t <- t0
  for (tt in sort(unique(vapply(atoms, `[[`, 0L, "t")))) {
    v <- as.numeric(v %*% mat_pow(P, tt - t)); t <- tt
    for (a in atoms) if (a$t == tt) v[!a$set] <- 0
  }
  sum(v)
}

# R-koden til den stationære fordeling som på Ugeseddel 14 og i Kiderlens Eksempel 11.15: de første r − 1 rækker af A
# er søjlerne i P med 1 trukket fra på diagonalen, den sidste række er 1-taller, og b = (0, …, 0, 1)
markov_stationary_code <- function(P, unique, irreducible) {
  r <- nrow(P)
  cell <- function(i, j) if (i == j) (if (P[j, i] == 0) "-1" else sprintf("%s - 1", mk_code(P[j, i]))) else mk_code(P[j, i])
  rows <- c(vapply(seq_len(r - 1), function(i) paste(vapply(seq_len(r), function(j) cell(i, j), ""), collapse = ", "), ""),
            paste(rep("1", r), collapse = ", "))
  out <- c("# Stationary distribution: A pi = b (Ugeseddel 14)",
           sprintf("A <- matrix(c(%s), nrow = %d, byrow = TRUE)", paste(rows, collapse = ",  "), r),
           sprintf("b <- c(%s)", paste(c(rep("0", r - 1), "1"), collapse = ", ")))
  if (!unique) return(c(out, "# several recurrent classes: A is singular, and the stationary distribution is not unique"))
  c(out, "pi <- solve(A, b)", "pi", "pi %*% P   # check: gives pi again",
    if (irreducible) "1 / pi   # mean return times")
}

# Navnet på matricen Pⁿ i TeX og i R-koden
# Argumentet for grænsefordelingen ([IPSR] 11.2.6) ---------------------------------------------------------
# Korteste vej from → to inden for members (BFS, mindste indeks først)
mk_bfs <- function(A, from, members) {
  prev <- rep(NA_integer_, nrow(A)); seen <- from; queue <- from
  while (length(queue)) {
    u <- queue[1]; queue <- queue[-1]
    for (v in which(A[u, ] & members)) if (!v %in% seen) { seen <- c(seen, v); prev[v] <- u; queue <- c(queue, v) }
  }
  function(to) { p <- to; while (p[1] != from) p <- c(prev[p[1]], p); p }
}

# Rundtur gennem alle tilstande i members fra start: gå til den nærmeste tilstand, der ikke er besøgt, og til sidst tilbage
mk_round_trip <- function(A, members, start) {
  walk <- start; todo <- setdiff(which(members), start)
  while (length(todo)) {
    path <- mk_bfs(A, walk[length(walk)], members)
    paths <- lapply(todo, path)
    nxt <- paths[[which.min(lengths(paths))]]
    walk <- c(walk, nxt[-1]); todo <- setdiff(todo, nxt)
  }
  c(walk, mk_bfs(A, walk[length(walk)], members)(start)[-1])
}

# Returveje til i: længderne n med p_ii^(n) > 0 (op til nmax), og en vej af længde n (mindste indeks først)
mk_return_lengths <- function(A, i, nmax) {
  B <- diag(nrow(A)) > 0; out <- integer()
  for (n in seq_len(nmax)) { B <- (B %*% A) > 0; if (B[i, i]) out <- c(out, n) }
  out
}
mk_return_path <- function(A, i, n) {
  pw <- list(diag(nrow(A)) > 0)
  for (k in seq_len(n)) pw[[k + 1]] <- (pw[[k]] %*% A) > 0
  path <- i
  for (t in seq_len(n)) {
    u <- path[t]
    path <- c(path, which(A[u, ] & pw[[n - t + 1]][, i])[1])
  }
  path
}
# Vælg returlængder, indtil gcd ikke bliver mindre (gcd = perioden)
mk_gcd_lengths <- function(L) {
  gcd2 <- function(a, b) if (b == 0) a else gcd2(b, a %% b)
  pick <- L[1]; g <- L[1]
  for (n in L[-1]) { if (g == 1) break; h <- gcd2(g, n); if (h < g) { pick <- c(pick, n); g <- h } }
  list(lengths = pick, gcd = g)
}

# Boksen "Write this on paper": endeligt, irreducibelt, aperiodisk → grænsefordelingen findes (11.2.6). Ellers de rekurrente klasser
markov_limit_paper <- function(P, states, st, cls_members, pi, eqs_tex) {
  r <- nrow(P); A <- P > 1e-14
  set_tex <- function(m) sprintf("\\{%s\\}", paste(states[m], collapse = ", "))
  arrow <- function(path) paste(states[path], collapse = " \\to ")
  probs <- function(path) paste(vapply(seq_len(length(path) - 1), function(t) mk_tex(P[path[t], path[t + 1]]), ""), collapse = " \\cdot ")
  rec <- which(st$closed); irreducible <- st$n_cls == 1
  lines <- list(list(text = "Finite:", tex = sprintf("S = %s \\text{ is finite.}", set_tex(rep(TRUE, r)))))
  # Rundtur i en klasse: hver pil med sandsynlighed
  trip_line <- function(m, text) {
    if (sum(m) == 1) return(NULL)
    w <- mk_round_trip(A, m, which(m)[1])
    e <- unique(lapply(seq_len(length(w) - 1), function(t) w[t:(t + 1)]))
    list(text = text, tex = sprintf("%s, \\quad\\text{so}\\quad %s.",
                                    paste(vapply(e, function(x) sprintf("p_{%s%s} = %s > 0", states[x[1]], states[x[2]], mk_tex(P[x[1], x[2]])), ""), collapse = ",\\quad "),
                                    arrow(w)),
         why = "Along the round trip every state can be reached from every other, so they are all in the same class.")
  }
  # Periode i en klasse: løkke, ellers returveje med gcd; d > 1 vises med de mulige returlængder
  period_lines <- function(m, what) {
    loop <- which(m & diag(A))
    if (length(loop)) {
      i <- loop[1]
      return(list(list(text = "Aperiodic:", tex = sprintf("p_{%s%s} = %s > 0", states[i], states[i], mk_tex(P[i, i]))),
                  list(text = sprintf("so state %s has period 1. As %s, all states%s have period 1.", states[i], what,
                                      if (irreducible) "" else " in the class"),
                       why = "A loop means the chain can return in 1 step, and the period divides every return length. All states in a class have the same period.")))
    }
    cand <- lapply(which(m), function(i) { L <- mk_return_lengths(A, i, r * r + 1); c(list(i = i), mk_gcd_lengths(L), list(all = L)) })
    best <- cand[[which.min(vapply(cand, function(c) sum(c$lengths), 0))]]
    i <- best$i
    paths <- lapply(best$lengths, function(n) mk_return_path(A, i, n))
    plines <- lapply(seq_along(paths), function(k) list(text = if (k == 1) sprintf("%s paths that return to state %s:", if (best$gcd == 1) "Aperiodic:" else "Period:", states[i]),
                                                     tex = sprintf("%s \\quad (%s > 0)", arrow(paths[[k]]), probs(paths[[k]]))))
    if (best$gcd == 1) {
      c(plines, list(list(text = sprintf("\\(\\gcd(%s) = 1\\), so state %s has period 1. As %s, all states%s have period 1.",
                                         paste(best$lengths, collapse = ", "), states[i], what, if (irreducible) "" else " in the class"),
                          why = "The period \\(d(i)\\) is the gcd of all \\(n\\) with \\(p_{ii}^{(n)} > 0\\). It divides every return length, so it divides their gcd. All states in a class have the same period.")))
    } else {
      d <- best$gcd
      c(plines, list(list(text = sprintf("The chain can only return to state %s after %s, … steps, so \\(d(%s) = %d\\). As %s, all states%s have period %d > 1.",
                                         states[i], paste(head(best$all, 3), collapse = ", "), states[i], d, what,
                                         if (irreducible) "" else " in the class", d),
                          tex = sprintf("d(%s) = %d", states[i], d))))
    }
  }
  pi_dec <- function(v) {
    rel <- if (all(abs(signif(v, 4) - v) < 1e-12)) "=" else "\\approx"
    sprintf("\\pi %s \\left(%s\\right)", rel, paste(fmt(v, 4), collapse = ",\\ "))
  }
  pi_lines <- function(text) list(list(text = text, tex = eqs_tex), list(tex = pi_dec(pi)))
  ref <- book_ref("mk_graense")
  if (irreducible) {
    lines <- c(lines, list(trip_line(rep(TRUE, r), "Irreducible:"),
                           if (r > 1) list(text = "Hence all states communicate: the chain is irreducible.")),
               period_lines(rep(TRUE, r), "the chain is irreducible"))
    d <- st$period[1]
    lines <- c(lines, if (d == 1) {
      pi_lines(sprintf("The chain is finite, irreducible and aperiodic, so the limiting distribution exists %s, and it is the unique stationary distribution, regardless of where the chain starts. Solve \\(\\pi = \\pi P\\), \\(\\sum_j \\pi_j = 1\\):", ref))
    } else {
      pi_lines(sprintf("No limiting distribution: the chain is periodic with period %d, so \\(P(X_n = j \\mid X_0 = i)\\) oscillates and has no limit %s. The stationary distribution exists anyway (finite and irreducible). Solve \\(\\pi = \\pi P\\), \\(\\sum_j \\pi_j = 1\\):", d, ref))
    })
  } else {
    cls_txt <- vapply(seq_len(st$n_cls), function(k) sprintf("%s \\text{ (%s)}", set_tex(cls_members[[k]]), if (st$closed[k]) "recurrent" else "transient"), "")
    lines <- c(lines, list(list(text = "Irreducible: no, the chain is not irreducible. Look at the classes instead:", tex = paste(cls_txt, collapse = ", \\quad "),
                                why = sprintf("A class is transient when the chain can leave it, and recurrent when it cannot %s.", sheet_ref("saetning_f")))))
    if (length(rec) == 1) {
      m <- cls_members[[rec]]; C <- set_tex(m); tr <- set_tex(!m)
      lines <- c(lines, list(list(text = sprintf("There is exactly one recurrent class, \\(C = %s\\). The chain leaves the transient states %s with probability 1 and then stays in \\(C\\).", C,
                                                 sprintf("\\(%s\\)", tr))),
                             trip_line(m, "In \\(C\\):")),
                 period_lines(m, "\\(C\\) is a class"))
      d <- st$period[which(m)[1]]
      lines <- c(lines, if (d == 1) {
        pi_lines(sprintf("In \\(C\\) the chain is finite, irreducible and aperiodic, so the limiting distribution exists %s, regardless of where the chain starts. It is the unique stationary distribution, and it is 0 on the transient states. Solve \\(\\pi = \\pi P\\), \\(\\sum_j \\pi_j = 1\\):", ref))
      } else {
        pi_lines(sprintf("No limiting distribution: \\(C\\) is periodic with period %d, so \\(P(X_n = j \\mid X_0 = i)\\) oscillates and has no limit %s. The stationary distribution exists anyway (unique, and 0 on the transient states). Solve \\(\\pi = \\pi P\\), \\(\\sum_j \\pi_j = 1\\):", d, ref))
      })
    } else {
      lines <- c(lines, list(
        list(text = sprintf("There are %d recurrent classes. A chain that starts in one of them never leaves it:", length(rec)),
             tex = paste(vapply(seq_along(rec), function(k) sprintf("X_0 \\in %s \\Rightarrow X_n \\in %s \\text{ for all } n", set_tex(cls_members[[rec[k]]]), set_tex(cls_members[[rec[k]]])), ""),
                         collapse = ", \\qquad ")),
        list(text = sprintf("No limiting distribution: where the chain ends up depends on where it starts, so \\(\\lim_{n \\to \\infty} P(X_n = j \\mid X_0 = i)\\) depends on \\(i\\) (or does not exist) %s. A limiting distribution must be the same for all starting states.", ref))))
    }
  }
  step(NULL, paper = list(intro = "Does the limiting distribution exist? Check the conditions: finite, irreducible and aperiodic.",
                          lines = Filter(Negate(is.null), lines)))
}

# "Long-run probability of state j" ---------------------------------------------------------------------
# Lineær kombination c₁π_a + c₂π_b som TeX (led med 0 udelades, koefficienten 1 skrives ikke)
mk_lc <- function(cf, nm) {
  keep <- abs(cf) > 1e-14
  if (!any(keep)) return("0")
  paste(mapply(function(c, n) if (abs(c - 1) < 1e-12) n else sprintf("%s\\,%s", mk_exact_tex(c), n), cf[keep], nm[keep]), collapse = " + ")
}

# π = πP løst ved substitution, når den rekurrente klasse m har højst 3 tilstande. Den sidste tilstand er reference.
# Giver linjer til boksen "Write this on paper", eller NULL, hvis en division med 0 ville opstå (så bruges A, b)
mk_subst_lines <- function(P, m, states) {
  k <- length(m); nm <- sprintf("\\pi_{%s}", states[m]); p <- function(a, b) P[m[a], m[b]]
  if (k == 1) return(list(list(text = sprintf("The recurrent class has one state, so \\(%s = 1\\).", nm[1]))))
  if (k > 3) return(NULL)
  eq <- function(a) sprintf("%s = %s", nm[a], mk_lc(vapply(seq_len(k), function(b) p(b, a), 0), nm))
  out <- list()
  # Første ligning: π₁ udtrykt ved de andre
  d1 <- 1 - p(1, 1)
  if (d1 < 1e-12) return(NULL)
  c1 <- vapply(2:k, function(b) p(b, 1) / d1, 0)
  out <- c(out, list(list(text = sprintf("From the equation for \\(%s\\):", nm[1]),
                          tex = paste0(eq(1), if (p(1, 1) > 1e-14) sprintf(" \\;\\Rightarrow\\; %s\\,%s = %s \\;\\Rightarrow\\; %s = %s", mk_exact_tex(d1), nm[1],
                                                                       mk_lc(vapply(2:k, function(b) p(b, 1), 0), nm[-1]), nm[1], mk_lc(c1, nm[-1])) else ""))))
  if (k == 2) {
    s <- 1 + c1[1]
    out <- c(out, list(list(text = "Insert in the sum:",
                            tex = sprintf("%s + %s = \\left(%s + 1\\right) %s = %s\\,%s = 1 \\;\\Rightarrow\\; %s = %s, \\quad %s = %s \\cdot %s = %s",
                                          mk_lc(c1, nm[2]), nm[2], mk_exact_tex(c1[1]), nm[2], mk_exact_tex(s), nm[2], nm[2], mk_exact_tex(1 / s),
                                          nm[1], mk_exact_tex(c1[1]), mk_exact_tex(1 / s), mk_exact_tex(c1[1] / s)))))
    return(out)
  }
  # Anden ligning med π₁ = a π₂ + b π₃ sat ind: (1 − p₂₂ − p₁₂a) π₂ = (p₁₂b + p₃₂) π₃
  a <- c1[1]; b <- c1[2]
  lhs <- 1 - p(2, 2) - p(1, 2) * a; rhs <- p(1, 2) * b + p(3, 2)
  if (abs(lhs) < 1e-12) return(NULL)
  c2 <- rhs / lhs
  ins <- if (p(1, 2) > 1e-14) {
    terms <- c(sprintf("%s\\left(%s\\right)", mk_exact_tex(p(1, 2)), mk_lc(c1, nm[2:3])),
               if (p(2, 2) > 1e-14) sprintf("%s\\,%s", mk_exact_tex(p(2, 2)), nm[2]),
               if (p(3, 2) > 1e-14) sprintf("%s\\,%s", mk_exact_tex(p(3, 2)), nm[3]))
    sprintf("%s = %s \\;\\Rightarrow\\; ", nm[2], paste(terms, collapse = " + "))
  } else paste0(eq(2), " \\;\\Rightarrow\\; ")
  out <- c(out, list(list(text = sprintf("Insert in the equation for \\(%s\\):", nm[2]),
                          tex = sprintf("%s%s\\,%s = %s\\,%s \\;\\Rightarrow\\; %s = %s\\,%s", ins, mk_exact_tex(lhs), nm[2], mk_exact_tex(rhs), nm[3],
                                        nm[2], mk_exact_tex(c2), nm[3]))))
  c1n <- a * c2 + b
  out <- c(out, list(list(text = sprintf("Then \\(%s\\):", nm[1]),
                          tex = sprintf("%s = %s \\cdot %s\\,%s + %s\\,%s = %s\\,%s", nm[1], mk_exact_tex(a), mk_exact_tex(c2), nm[3], mk_exact_tex(b), nm[3],
                                        mk_exact_tex(c1n), nm[3]))))
  s <- c1n + c2 + 1
  out <- c(out, list(list(text = "Insert in the sum:",
                          tex = sprintf("%s + %s + %s = \\left(%s + %s + 1\\right) %s = %s\\,%s = 1 \\;\\Rightarrow\\; %s = %s",
                                        nm[1], nm[2], nm[3], mk_exact_tex(c1n), mk_exact_tex(c2), nm[3], mk_exact_tex(s), nm[3], nm[3], mk_exact_tex(1 / s))),
                     list(tex = sprintf("%s = %s \\cdot %s = %s, \\qquad %s = %s \\cdot %s = %s", nm[1], mk_exact_tex(c1n), mk_exact_tex(1 / s), mk_exact_tex(c1n / s),
                                        nm[2], mk_exact_tex(c2), mk_exact_tex(1 / s), mk_exact_tex(c2 / s)))))
  out
}

# Lineær kombination med fortegn: -π₁ + 0.1 π₂ − 0.5 π₃ (led med 0 udelades, 1 skrives ikke)
mk_lc_signed <- function(cf, nm) {
  keep <- which(abs(cf) > 1e-14)
  if (!length(keep)) return("0")
  out <- ""
  for (t in seq_along(keep)) {
    c <- cf[keep[t]]; n <- nm[keep[t]]
    term <- if (abs(abs(c) - 1) < 1e-12) n else sprintf("%s\\,%s", mk_tex(abs(c)), n)
    out <- if (t == 1) paste0(if (c < 0) "-" else "", term) else paste(out, if (c < 0) "-" else "+", term)
  }
  out
}

# Fremgangsmåden til π, når den stationære fordeling er entydig (Ugeseddel 14, Kiderlens Eksempel 11.15):
# (1) πP = π som rækkevektor gange matrix, (2) én ligning pr. søjle, (3) den sidste byttes ud med summen,
# (4) alt på venstre side, så koefficienterne er A og b fra R-koden, (5) løsningen: i hånden ved substitution
# (foldet, højst 3 tilstande i den rekurrente klasse) eller solve(A, b), (6) prøven πP = π.
# m: den rekurrente klasse (logisk vektor). Ændrer ingen resultater: π er den samme som før
markov_pi_steps <- function(P, states, m, pi, eqs, irreducible) {
  r <- nrow(P); nm <- sprintf("\\pi_{%s}", states)
  pvec <- sprintf("\\left(%s\\right)", paste(nm, collapse = ",\\ "))
  sum_tex <- paste(nm, collapse = " + ")
  aligned <- function(x) sprintf("\\begin{aligned} %s \\end{aligned}", paste(x, collapse = " \\\\ "))
  steps <- list(
    step(sprintf("Stationary distribution %s: a distribution \\(\\pi\\) that does not change after one step. Write \\(\\pi\\) as a row vector and multiply by \\(P\\):",
                 book_ref("mk_stationaer")),
         sprintf("%s %s = %s, \\qquad %s = 1", pvec, mat_tex(P), pvec, sum_tex)),
    step("Multiply out, column by column: entry \\(j\\) of \\(\\pi P\\) is \\(\\pi\\) times column \\(j\\) of \\(P\\), so \\(\\pi_j = \\sum_k \\pi_k p_{kj}\\). This gives one equation per state:",
         aligned(eqs)),
    step(sprintf("One of the equations is redundant: each row of \\(P\\) sums to 1, so adding all %d equations gives \\(%s = %s\\), which is always true. So the equations are not independent, and the last one follows from the others. Replace it by \\(%s = 1\\), which also rules out \\(\\pi = 0\\):",
                 r, sum_tex, sum_tex, sum_tex),
         aligned(c(eqs[seq_len(r - 1)], sprintf("%s &= 1", sum_tex)))))
  # (4) Koefficienterne: søjlerne i P med 1 trukket fra på diagonalen, og en række 1-taller
  A <- rbind(t(P)[seq_len(r - 1), , drop = FALSE] - diag(r)[seq_len(r - 1), , drop = FALSE], rep(1, r))
  b <- c(rep(0, r - 1), 1)
  left <- c(vapply(seq_len(r - 1), function(j) sprintf("%s &= 0", mk_lc_signed(A[j, ], nm)), ""), sprintf("%s &= 1", sum_tex))
  steps <- c(steps, list(step(
    sprintf("Move everything to the left side. Row \\(j\\) of the coefficients is column \\(j\\) of \\(P\\) with 1 subtracted from \\(p_{jj}\\), and the last row is all 1s %s. This is the system \\(A\\pi^T = b\\) from the R code:",
            "(Ugeseddel 14, Eksempel 11.15)"),
    sprintf("%s \\qquad A = %s, \\quad b = %s", aligned(left), mat_tex(A),
            sprintf("\\begin{bmatrix} %s \\end{bmatrix}", paste(b, collapse = " \\\\ "))))))
  # (5) Løsningen
  why <- if (irreducible) "The chain is finite and irreducible, so the system has exactly one solution: the stationary distribution is unique."
         else sprintf("There is exactly one recurrent class, \\(C = \\{%s\\}\\), so the system has exactly one solution: the stationary distribution is unique. The transient states get \\(\\pi_i = 0\\), because the chain leaves them for good.",
                      paste(states[m], collapse = ", "))
  sub <- mk_subst_lines(P, which(m), states)
  s5 <- step(paste("Solve the system.", why,
                   "A system of equations may be solved in R once it is set up (Ugeseddel 7): \\(\\texttt{solve(A, b)}\\) in the R code below.",
                   if (!is.null(sub)) "By hand: substitution, below."),
             sprintf("\\pi = %s = %s", pvec, vec_exact_tex(pi)))
  if (!is.null(sub)) {
    intro <- if (!irreducible) list(step("Only the equations for \\(C\\) are needed, since \\(\\pi_i = 0\\) for the transient states:"))
    s5$sub <- list(summary = "By hand: substitution", steps = c(intro, lapply(sub, function(l) step(l[["text"]], l[["tex"]]))))
  }
  # (6) Prøven
  piP <- as.numeric(pi %*% P)
  s6 <- step("Check (as in Kiderlen's R code, \\(\\texttt{pi \\%*\\% P}\\)): multiplying by \\(P\\) gives \\(\\pi\\) again, and the entries sum to 1.",
             sprintf("\\pi P = %s = \\pi, \\qquad %s = 1", vec_exact_tex(piP), paste(vapply(pi, mk_exact_tex, ""), collapse = " + ")))
  c(steps, list(s5, s6))
}

# Hele besvarelsen til "Long-run probability of state(s) js": hvad der spørges om, argumentet fra markov_limit_paper,
# π = πP løst (substitution eller A, b), svaret og kontrollen med P^50. Periodisk: kun andelen af tiden.
# Flere rekurrente klasser: absorptionssandsynlighederne fra starten pi0 (eller en besked om at skrive en start)
markov_long_paper <- function(P, states, st, cls_members, pi, stat, eqs_tex, js, pi0) {
  r <- nrow(P); rec <- which(st$closed)
  set_tex <- function(m) sprintf("\\{%s\\}", paste(states[m], collapse = ", "))
  jtex <- if (length(js) == 1) sprintf("X_n = %s", states[js]) else sprintf("X_n \\in %s", set_tex(seq_len(r) %in% js))
  sum_names <- paste(sprintf("\\pi_{%s}", states[js]), collapse = " + ")
  lab <- sprintf("\\lim_{n \\to \\infty} P(%s)", jtex)
  # Introen er almindelig tekst (ingen KaTeX), fx "Long-run probability of states 1, 3"
  intro <- sprintf("Long-run probability of %s %s", if (length(js) == 1) "state" else "states", paste(states[js], collapse = ", "))
  num_tex <- function(v) { ex <- mk_exact_tex(v); if (grepl("frac", ex, fixed = TRUE)) sprintf("%s \\approx %s", ex, fmt(signif(v, 4))) else ex }
  lines <- list(list(text = "\"After a long time\" asks for the limit as \\(n \\to \\infty\\), not for a particular \\(n\\):", tex = lab))
  base <- markov_limit_paper(P, states, st, cls_members, pi, eqs_tex)$paper$lines
  answers <- list(); code <- character()
  if (length(rec) == 1) {
    m <- cls_members[[rec]]; d <- st$period[which(m)[1]]
    base <- base[-length(base)]   # π med decimaler: udregningen står nedenfor
    sub <- mk_subst_lines(P, which(m), states)
    if (is.null(sub)) {
      A <- rbind((t(P) - diag(r))[-r, , drop = FALSE], rep(1, r))
      sub <- list(list(text = sprintf("With %d states, set up \\(A\\pi = b\\) as on Ugeseddel 14: the first rows are the equations \\(\\pi = \\pi P\\) (the columns of \\(P\\) minus 1 on the diagonal), and the last row is the sum. Solve it in R with solve(A, b):", r),
                       tex = sprintf("A = %s, \\qquad b = %s", mat_tex(A), sprintf("\\begin{bmatrix} %s \\end{bmatrix}", paste(c(rep("0", r - 1), "1"), collapse = " \\\\ ")))))
    } else if (any(!m)) {
      sub <- c(list(list(text = sprintf("The transient states get \\(\\pi_i = 0\\) for \\(i \\in %s\\). Solve the equations for \\(C\\):", set_tex(!m)))), sub)
    }
    val <- sum(pi[js])
    lines <- c(lines, base, sub, list(list(text = "The solution:", tex = sprintf("\\pi = \\left(%s\\right) = %s", paste(sprintf("\\pi_{%s}", states), collapse = ",\\ "), vec_exact_tex(pi)))))
    sum_tex <- if (length(js) > 1) sprintf("%s = %s = %s", sum_names, paste(vapply(pi[js], mk_exact_tex, ""), collapse = " + "), num_tex(val)) else sprintf("%s = %s", sum_names, num_tex(val))
    if (d == 1) {
      lines <- c(lines, list(
        list(text = sprintf("Answer: after a long time%s", if (length(js) > 1) ", add the states:" else ":"), tex = sprintf("P(%s) \\approx %s", jtex, sum_tex)),
        list(text = "Check (a check, not a proof): for a large \\(n\\) every row of \\(P^n\\) is almost \\(\\pi\\).", tex = sprintf("P^{50} = %s", mat_tex(mat_pow(P, 50)))),
        list(text = "The initial distribution does not affect the answer: the limit is the same for every start.")))
      answers <- list(answer(lab, val, exact = FALSE, exact_tex = mk_exact(val)))
    } else {
      lines <- c(lines, list(list(text = sprintf("Answer: \\(P(%s)\\) has no limit, because the chain is periodic with period %d. \\(%s\\) is only the long-run fraction of time the chain spends in %s:", jtex, d, sum_names, set_tex(seq_len(r) %in% js)),
                                  tex = sprintf("\\frac{1}{n} \\sum_{k=1}^{n} 1\\{%s\\} \\to %s", sub("X_n", "X_k", jtex, fixed = TRUE), sum_tex))))
      answers <- list(answer(lab, sprintf("\\text{does not exist (period %d)}", d), rel = ":"),
                      answer(sprintf("\\text{Long-run fraction of time in } %s", set_tex(seq_len(r) %in% js)), val, exact = FALSE, exact_tex = mk_exact(val)))
    }
    code <- c(markov_stationary_code(P, unique = TRUE, irreducible = FALSE)[1:4],
              sprintf("%s   # long-run P(%s)", if (length(js) == 1) sprintf("pi[%d]", js) else sprintf("sum(pi[c(%s)])", paste(js, collapse = ", ")),
                      gsub("[\\{}]", "", jtex)),
              if (d == 1) sprintf("%s   # check: all rows are almost pi", pn_code(50, r)))
    return(list(step = step(NULL, paper = list(intro = intro, lines = lines)),
                answers = answers, code = code))
  }
  # Flere rekurrente klasser
  lines <- c(lines, base)
  if (is.null(pi0)) {
    lines <- c(lines, list(list(text = "Start: the answer depends on where the chain starts. Write the initial distribution under Start (e.g. X0 = 3), and the page finds the answer with absorption probabilities.")))
    answers <- list(answer(lab, "\\text{depends on } X_0 \\text{ (write a start)}", rel = ":"))
  } else {
    one <- which(pi0 > 1 - 1e-12)
    lines <- c(lines, list(list(text = "Start:", tex = if (length(one)) sprintf("X_0 = %s", states[one]) else sprintf("P(X_0 = i) = %s", vec_tex(pi0)))))
    val <- 0; contrib <- character()
    for (k in rec) {
      C <- cls_members[[k]]; jin <- js[C[js]]
      if (!length(jin)) next
      H <- markov_hitting(P, C, st$reach); u <- which(H$can)
      eq <- vapply(u, function(i) sprintf("a_{%s} &= %s", states[i], mk_lc(P[i, ], sprintf("a_{%s}", states))), "")
      aC <- sum(pi0 * H$h); piC <- stat[[match(k, rec)]]; dC <- st$period[which(C)[1]]
      lines <- c(lines, list(
        list(text = sprintf("Absorption %s: let \\(a_i\\) be the probability that the chain ends in \\(C = %s\\) when it starts in \\(i\\). \\(a_i = 1\\) in \\(C\\), \\(a_i = 0\\) where \\(C\\) cannot be reached, and \\(a_i = \\sum_k p_{ik} a_k\\) (one step forward):",
                             book_ref("mk_absorb"), set_tex(C)),
             tex = if (length(eq)) sprintf("\\begin{aligned} %s \\end{aligned} \\qquad\\Rightarrow\\qquad %s", paste(eq, collapse = " \\\\ "),
                                           paste(sprintf("a_{%s} = %s", states[u], vapply(H$h[u], mk_exact_tex, "")), collapse = ",\\ ")) else NULL),
        list(text = sprintf("Inside \\(C\\) the chain follows the stationary distribution of \\(C\\)%s:", if (dC > 1) sprintf(" (C is periodic with period %d, so this is only the long-run fraction of time)", dC) else ""),
             tex = sprintf("P(\\text{ends in } C) = \\sum_i P(X_0 = i)\\, a_i = %s, \\qquad %s = %s", mk_exact_tex(aC),
                           paste(sprintf("\\pi^{(C)}_{%s}", states[jin]), collapse = " + "), mk_exact_tex(sum(piC[jin]))))))
      val <- val + aC * sum(piC[jin])
      contrib <- c(contrib, sprintf("%s \\cdot %s", mk_exact_tex(aC), mk_exact_tex(sum(piC[jin]))))
      code <- c(code, sprintf("u <- c(%s); a <- solve(diag(%d) - P[u, u], rowSums(P[u, c(%s), drop = FALSE])); a   # absorption in {%s}",
                              paste(u, collapse = ", "), length(u), paste(which(C), collapse = ", "), paste(states[C], collapse = ", ")))
    }
    tr <- js[!st$recurrent[js]]
    lines <- c(lines, list(list(text = sprintf("Answer%s:", if (length(tr)) sprintf(" (the transient states %s get 0)", set_tex(seq_len(r) %in% tr)) else ""),
                                tex = sprintf("%s = %s = %s", lab, if (length(contrib)) paste(contrib, collapse = " + ") else "0", num_tex(val)))))
    answers <- list(answer(lab, val, exact = FALSE, exact_tex = mk_exact(val)))
  }
  list(step = step(NULL, paper = list(intro = intro, lines = lines)),
       answers = answers, code = code)
}

pn_tex <- function(n) if (n == 1) "P" else sprintf("P^{%d}", n)
# Som Kiderlen (R-filen "11_01 Matrixprodukt"): P %^% n fra pakken expm, i parentes når der ganges med en vektor
pn_code <- function(n, r, paren = FALSE) {
  if (n == 1) return("P")
  s <- sprintf("P %%^%% %d", n)
  if (paren) sprintf("(%s)", s) else s
}

# Selve solveren ------------------------------------------------------------------------------------

# fractions: P er tastet som brøker (vis brøker). arrows: P er tastet som pile fra et diagram.
# pi0 kan have attributterne t (tidspunktet, startfordelingen gælder) og missing (pladsen, der var ?)
# sym: matricen med en parameter fra markov_sym(). Så vises P, rækkesummerne og ligningssystemerne også symbolsk,
# løsningerne forkortes og faktoriseres, og parameterens værdi sættes ind til sammenligning med tallene
solve_markov <- function(P, states = NULL, pi0 = NULL, questions = list(), fractions = FALSE, arrows = FALSE, sym = NULL) {
  frac <- isTRUE(fractions) || isTRUE(attr(pi0, "fractions"))
  old_frac <- MK_OPT$frac; MK_OPT$frac <- frac; on.exit(MK_OPT$frac <- old_frac, add = TRUE)
  t0 <- as.integer(attr(pi0, "t") %||% 0L)
  P <- as.matrix(P); r <- nrow(P)
  if (r < 1 || ncol(P) != r) stop("The transition matrix must be square.", call. = FALSE)
  if (is.null(states)) states <- as.character(seq_len(r))
  states <- as.character(states)
  if (any(!is.finite(P)) || any(P < -1e-12) || any(P > 1 + 1e-12)) stop("All numbers in P must be probabilities between 0 and 1.", call. = FALSE)
  rs <- rowSums(P)
  bad <- which(abs(rs - 1) > 1e-8)
  if (length(bad)) {
    stop(sprintf("Row %d (state %s) sums to %s, but each row of P must sum to 1.", bad[1], states[bad[1]], fmt_txt(rs[bad[1]])),
         call. = FALSE)
  }
  P <- pmax(P, 0)
  st <- markov_structure(P)
  numeric_states <- suppressWarnings(!anyNA(as.numeric(states)))
  idx <- function(txt, what) {
    s <- trimws(sub("^[Xx]_?0\\s*==?\\s*", "", norm_math(txt %||% "")))
    if (!s %in% states) stop(sprintf("%s: '%s' is not a state. The states are %s.", what, s, paste(states, collapse = ", ")), call. = FALSE)
    match(s, states)
  }
  set_tex <- function(m) sprintf("\\{%s\\}", paste(states[m], collapse = ", "))
  ref <- function(key) book_ref(key)

  code <- c(sprintf("P <- matrix(c(%s), nrow = %d, byrow = TRUE)", paste(apply(P, 1, function(row) paste(vapply(row, mk_code, ""), collapse = ", ")), collapse = ",  "), r),
            if (!identical(states, as.character(seq_len(r)))) sprintf("# row and column 1, …, %d correspond to the states %s", r, paste(states, collapse = ", ")))
  steps <- list(step(if (isTRUE(arrows)) {
    sprintf("The transition matrix from the diagram %s: \\(p_{ij}\\) is the number on the arrow \\(i \\to j\\), and 0 where there is no arrow. Row = the state the chain is in, column = the state it goes to. The state space is \\(S = %s\\), and each row sums to 1:",
            ref("mk_matrix"), set_tex(rep(TRUE, r)))
  } else {
    sprintf("The transition matrix %s: row = the state the chain is in, column = the state it goes to. The state space is \\(S = %s\\), and each row sums to 1:",
            ref("mk_matrix"), set_tex(rep(TRUE, r)))
  }, sprintf("P = %s", mat_tex(P))))
  n_p_code <- length(code)
  answers <- list()

  # Symbolsk: P med parameteren, rækkesummerne og hjælpere til ligningssystemerne ---------------------
  sym_steps <- list()
  if (!is.null(sym)) {
    v <- sym$par; M <- sym$M; pv <- sym$value
    sym_mat <- sprintf("\\begin{bmatrix} %s \\end{bmatrix}", paste(vapply(seq_len(r), function(i) {
      paste(vapply(seq_len(r), function(j) rp_tex(M[[i, j]], v), ""), collapse = " & ")
    }, ""), collapse = " \\\\ "))
    sums <- vapply(seq_len(r), function(i) {
      tot <- Reduce(rp_add, M[i, ], rp_const(0))
      if (!(rp_is_const(tot) && abs(rp_eval(tot, 0) - 1) < 1e-12)) {
        stop(sprintf("Row %d (state %s) sums to %s, not 1 for all %s.", i, states[i], gsub("\\\\frac\\{([^}]*)\\}\\{([^}]*)\\}", "\\1/\\2", rp_tex(tot, v)), v), call. = FALSE)
      }
      nz <- Filter(Negate(rp_is_zero), M[i, ])
      sprintf("\\text{row } %s: &\\quad %s = 1", states[i], paste(vapply(nz, function(x) rp_coef_tex(x, v), ""), collapse = " + "))
    }, "")
    sym_steps <- list(
      step(sprintf("The transition matrix with the parameter \\(%s\\) %s: row = the state the chain is in, column = the state it goes to. The state space is \\(S = %s\\):",
                   v, ref("mk_matrix"), set_tex(rep(TRUE, r))), sprintf("P = %s", sym_mat)),
      step(sprintf("Check symbolically that each row sums to 1 for all \\(%s\\), not only for \\(%s = %s\\):", v, v, val_tex(pv)),
           sprintf("\\begin{aligned} %s \\end{aligned}", paste(sums, collapse = " \\\\ "))))
    steps[[1]]$text <- sprintf("With \\(%s = %s\\) the matrix is as below. Which transitions are possible, the classes and the period are read from it, and they are the same for all \\(%s\\) that give the same zeros. The formulas below hold for all such \\(%s\\):",
                               v, val_tex(pv), v, v)
  }
  # Koefficienten foran en ukendt: (1 - p)\,t_{0}, eller kun t_{0}, når den er 1
  # at: tilstanden, den ukendte hører til (standard k; for π_j = Σ p_ij π_i er det i)
  sym_term <- function(i, k, name, at = k) {
    x <- M[[i, k]]
    if (rp_is_const(x) && rp_eval(x, 0) == 1) sprintf("%s_{%s}", name, states[at]) else sprintf("%s\\,%s_{%s}", rp_coef_tex(x, v), name, states[at])
  }
  # (I − Q) x = b for de ukendte u: koefficienten for x_k i ligningen for x_i er M[i, k], b_i er rhs(i)
  sym_linear <- function(u, rhs) {
    n <- length(u)
    A <- matrix(list(), n, n)
    for (a in seq_len(n)) for (b in seq_len(n)) A[[a, b]] <- rp_sub(rp_const(as.numeric(a == b)), M[[u[a], u[b]]])
    rp_solve(A, lapply(u, rhs))
  }
  # Trinene efter ligningerne: løsningen, forkortet og faktoriseret, og værdien sat ind mod tallene
  sym_result_steps <- function(names, sol, num) {
    raw <- vapply(sol$raw, function(f) rf_expanded_tex(f, v), "")
    fac <- vapply(sol$sol, function(f) rf_tex(f, v), "")
    at <- vapply(sol$sol, function(f) rf_eval(f, pv), 0)
    ok <- all(abs(at - num) < 1e-8 * pmax(1, abs(num)))
    out <- list(step(sprintf("Solve the system of equations in \\(%s\\) (Cramer's rule; a system of equations may be solved in R or a CAS when it is set up, Ugeseddel 7):", v),
                     paste(sprintf("%s = %s", names, raw), collapse = ", \\quad ")))
    if (!identical(raw, fac)) {
      out <- c(out, list(step("Cancel the common factors in the numerator and the denominator, and factorize:",
                              paste(sprintf("%s = %s", names, fac), collapse = ", \\quad "))))
    }
    c(out, list(step(sprintf("Insert \\(%s = %s\\) in the formulas, and compare with the numerical solution%s:", v, val_tex(pv),
                             if (ok) " (they agree)" else ". They do not agree, so trust the numbers and check the matrix"),
                     sprintf("\\begin{gathered} %s \\end{gathered}",
                             paste(sprintf("%s = %s = %s \\quad (\\text{numerically } %s)", names, rf_subst_tex(fac, v, pv),
                                           vapply(at, mk_exact_tex, ""), vapply(num, mk_exact_tex, "")), collapse = " \\\\ ")))))
  }
  sym_code <- function(lab, f) sprintf("%s <- %s; (%s)/(%s)   # %s as a formula in %s", v, rnum(pv), ip_r(f$n, v), ip_r(f$d, v), lab, v)

  # Klasser, rekurrent/transient, periode ---------------------------------------------------------
  cls_members <- lapply(seq_len(st$n_cls), function(k) st$cls == k)
  cls_txt <- vapply(seq_len(st$n_cls), function(k) {
    sprintf("%s \\text{ (%s)}", set_tex(cls_members[[k]]), if (st$closed[k]) "recurrent" else "transient")
  }, "")
  irreducible <- st$n_cls == 1
  per <- st$period
  aperiodic <- all(!is.na(per) & per == 1)
  loops <- which(diag(P) > 1e-14)
  arrows_out <- vapply(seq_len(r), function(i) sprintf("%s \\to %s", states[i], set_tex(P[i, ] > 1e-14)), "")
  steps <- c(steps, list(
    step(sprintf("Classes %s: two states are in the same class when one can get from one to the other and back again. From each state the chain can go in one step to:",
                 ref("mk_klasser")), paste(arrows_out, collapse = ", \\qquad ")),
    step(if (irreducible) {
      sprintf("All states communicate, so there is only one class: the chain is irreducible. In a finite irreducible chain all states are recurrent %s.", sheet_ref("saetning_f"))
    } else {
      sprintf("A class is recurrent when the chain cannot leave it (no arrows out of the class), and transient when it can %s: \\(i\\) is transient exactly when there is a \\(j\\) with \\(i \\to j\\) but not \\(j \\to i\\). A finite chain always has at least one recurrent class:", sheet_ref("saetning_f"))
    },
         paste(cls_txt, collapse = ", \\qquad "))))
  per_txt <- if (aperiodic) {
    if (length(loops) && irreducible) {
      sprintf("Period: state %s has an arrow to itself (\\(p_{%s%s} > 0\\)), so it is aperiodic, and in an irreducible chain all states have the same period. The chain is aperiodic.",
              states[loops[1]], states[loops[1]], states[loops[1]])
    } else "Period: \\(d(i)\\) is the greatest common divisor of the numbers of steps \\(n\\) where \\(p_{ii}^{(n)} > 0\\). All states have \\(d(i) = 1\\), so the chain is aperiodic."
  } else "Period: \\(d(i)\\) is the greatest common divisor of the numbers of steps \\(n\\) where the chain can be back in \\(i\\) (\\(p_{ii}^{(n)} > 0\\)). A state with \\(d(i) > 1\\) is periodic:"
  steps <- c(steps, list(step(per_txt, paste(vapply(seq_len(r), function(i) {
    sprintf("d(%s) = %s", states[i], if (is.na(per[i])) "\\text{–}" else fmt(per[i]))
  }, ""), collapse = ", \\quad "))))
  ja <- function(b) if (b) "\\text{yes}" else "\\text{no}"
  # Flere klasser: ét svar for de rekurrente og ét for de transiente, så svarene er korte nok til gitteret
  cls_sets <- function(keep) paste(vapply(which(keep), function(k) set_tex(cls_members[[k]]), ""), collapse = ",\\ ")
  cls_answers <- if (irreducible) {
    list(answer("\\text{Classes}", cls_txt, rel = ":"))
  } else {
    c(list(answer("\\text{Recurrent classes}", cls_sets(st$closed), rel = ":")),
      if (any(!st$closed)) list(answer("\\text{Transient classes}", cls_sets(!st$closed), rel = ":")))
  }
  answers <- c(answers, cls_answers, list(
    answer("\\text{Irreducible}", ja(irreducible), rel = ":"),
    answer("\\text{Aperiodic}", if (aperiodic) "\\text{yes}" else sprintf("\\text{no, } %s", paste(vapply(which(is.na(per) | per != 1), function(i) {
      sprintf("d(%s) = %s", states[i], if (is.na(per[i])) "\\text{–}" else fmt(per[i]))
    }, ""), collapse = ",\\ ")), rel = ":")))
  if (length(st$absorbing)) {
    answers <- c(answers, list(answer("\\text{Absorbing states}", set_tex(seq_len(r) %in% st$absorbing), rel = ":")))
  }

  # Stationær fordeling og grænsefordeling -------------------------------------------------------
  rec <- which(st$closed)
  stat <- lapply(rec, function(k) markov_stationary(P, cls_members[[k]]))
  eqs <- vapply(seq_len(r), function(j) {
    k <- which(P[, j] > 1e-14)
    rhs <- if (!length(k)) "0" else paste(vapply(k, function(i) {
      if (abs(P[i, j] - 1) < 1e-12) sprintf("\\pi_{%s}", states[i]) else sprintf("%s\\,\\pi_{%s}", mk_tex(P[i, j]), states[i])
    }, ""), collapse = " + ")
    sprintf("\\pi_{%s} &= %s", states[j], rhs)
  }, "")
  eqs_tex <- sprintf("\\begin{aligned} %s \\\\ %s &= 1 \\end{aligned}", paste(eqs, collapse = " \\\\ "),
                     paste(sprintf("\\pi_{%s}", states), collapse = " + "))
  pos_limit <- length(steps)
  # Entydig og uden parameter: fremgangsmåden trin for trin (markov_pi_steps). Ellers definitionen og svaret som før
  pi_by_steps <- is.null(sym) && length(rec) == 1
  if (!pi_by_steps) steps <- c(steps, list(step(
    sprintf("Stationary distribution %s: a distribution \\(\\pi\\) with \\(\\pi = \\pi P\\), i.e. \\(\\pi_j = \\sum_k \\pi_k p_{kj}\\) for all \\(j\\), and \\(\\sum_j \\pi_j = 1\\). The system of equations is:",
            ref("mk_stationaer")),
    sprintf("\\begin{aligned} %s \\\\ %s &= 1 \\end{aligned}", paste(eqs, collapse = " \\\\ "),
            paste(sprintf("\\pi_{%s}", states), collapse = " + ")))))
  pi_names <- sprintf("\\left(%s\\right)", paste(sprintf("\\pi_{%s}", states), collapse = ",\\ "))
  pi_sym <- NULL
  if (!is.null(sym)) {
    eqs_s <- vapply(seq_len(r), function(j) {
      k <- which(P[, j] > 1e-14)
      sprintf("\\pi_{%s} &= %s", states[j], if (!length(k)) "0" else paste(vapply(k, function(i) sym_term(i, j, "\\pi", at = i), ""), collapse = " + "))
    }, "")
    steps[[length(steps)]]$tex <- sprintf("\\begin{aligned} %s \\\\ %s &= 1 \\end{aligned}", paste(eqs_s, collapse = " \\\\ "),
                                          paste(sprintf("\\pi_{%s}", states), collapse = " + "))
  }
  if (length(rec) == 1) {
    pi <- stat[[1]]
    if (!is.null(sym)) {
      m <- which(cls_members[[rec[1]]]); n <- length(m)
      A <- matrix(list(), n, n)
      for (a in seq_len(n)) for (b in seq_len(n)) {
        A[[a, b]] <- if (a < n) rp_sub(M[[m[b], m[a]]], rp_const(as.numeric(a == b))) else rp_const(1)
      }
      sol <- rp_solve(A, c(rep(list(rp_const(0)), n - 1), list(rp_const(1))))
      pi_sym <- vector("list", r); for (a in seq_len(n)) pi_sym[[m[a]]] <- sol$sol[[a]]
      steps <- c(steps, sym_result_steps(sprintf("\\pi_{%s}", states[m]), sol, pi[m]))
    }
    steps <- c(steps, if (pi_by_steps) markov_pi_steps(P, states, cls_members[[rec[1]]], pi, eqs, irreducible) else list(step(
      if (irreducible) "The chain is finite and irreducible, so the system has exactly one solution: the stationary distribution is unique."
      else "There is exactly one recurrent class, so the system has exactly one solution (the transient states get probability 0): the stationary distribution is unique.",
      sprintf("\\pi = %s = %s", pi_names, vec_exact_tex(pi)))))
    answers <- c(answers, list(answer(sprintf("\\pi = %s", pi_names), vec_exact_tex(pi)),
                               answer("\\text{Stationary distribution unique}", "\\text{yes}", rel = ":")))
    if (!is.null(pi_sym)) {
      answers <- c(answers, list(answer(sprintf("\\pi(%s)", v), sprintf("\\left(%s\\right)", paste(vapply(seq_len(r), function(j) {
        if (is.null(pi_sym[[j]])) "0" else rf_tex(pi_sym[[j]], v)
      }, ""), collapse = ",\\ ")))))
    }
  } else {
    pi <- NULL
    steps <- c(steps, list(step(
      sprintf("There are %d recurrent classes, so the stationary distribution is not unique. Each recurrent class has its own, and any mixture \\(\\alpha\\pi^{(1)} + (1 - \\alpha)\\pi^{(2)}\\) with \\(0 \\le \\alpha \\le 1\\) is also stationary:",
              length(rec)),
      paste(vapply(seq_along(stat), function(k) sprintf("\\pi^{(%d)} = %s", k, vec_exact_tex(stat[[k]])), ""), collapse = ", \\qquad "))))
    for (k in seq_along(stat)) answers <- c(answers, list(answer(sprintf("\\pi^{(%d)}", k), vec_exact_tex(stat[[k]]))))
    answers <- c(answers, list(answer("\\text{Stationary distribution unique}", "\\text{no}", rel = ":")))
  }
  steps <- append(steps, list(markov_limit_paper(P, states, st, cls_members, pi, eqs_tex)), after = pos_limit)
  rec_aperiodic <- length(rec) == 1 && all(per[cls_members[[rec[1]]]] == 1)
  if (rec_aperiodic) {
    steps <- c(steps, list(step(
      if (irreducible) sprintf("Limiting distribution %s: the chain is finite, irreducible and aperiodic. Then the stationary distribution is also the limiting distribution, regardless of where the chain starts:", ref("mk_graense"))
      else sprintf("Limiting distribution %s: the chain leaves the transient states and ends in the one recurrent class, which is aperiodic. Therefore the limiting distribution exists, and it is the stationary distribution, regardless of where the chain starts:", ref("mk_graense")),
      sprintf("\\lim_{n \\to \\infty} P(X_n = j \\mid X_0 = i) = \\pi_j \\text{ for all } i, \\qquad \\pi = %s", vec_exact_tex(pi))),
      step("Check: for a large \\(n\\) all rows of \\(P^n\\) are (almost) equal to \\(\\pi\\).", sprintf("P^{100} = %s", mat_tex(mat_pow(P, 100))))))
    answers <- c(answers, list(answer("\\text{Limiting distribution}", sprintf("\\text{yes, } \\lim_{n \\to \\infty} P(X_n = j \\mid X_0 = i) = \\pi_j"), rel = ":")))
  } else {
    why <- if (length(rec) > 1) {
      "There are several recurrent classes, so where the chain ends up in the long run depends on where it starts. Therefore there is no limiting distribution (a limiting distribution must not depend on the initial state)."
    } else {
      sprintf("The recurrent class is periodic (period %d), so \\(P(X_n = j \\mid X_0 = i)\\) oscillates with the period and has no limit. Therefore there is no limiting distribution, even though there is a stationary distribution.",
              per[which(cls_members[[rec[1]]])[1]])
    }
    steps <- c(steps, list(step(sprintf("Limiting distribution %s: %s", ref("mk_graense"), why))))
    answers <- c(answers, list(answer("\\text{Limiting distribution}", "\\text{no}", rel = ":")))
  }
  code <- c(code, markov_stationary_code(P, unique = length(rec) == 1, irreducible = irreducible),
            sprintf("%s   # the rows approach the limiting distribution, if it exists", pn_code(100, r)))

  # Trin til en n-trins-sandsynlighed fra en fast tilstand ---------------------------------------
  nstep_steps <- function(i, n, target, lhs) {
    Pn <- mat_pow(P, n)
    js <- which(target)
    val <- sum(Pn[i, js])
    out <- list()
    if (n == 1) {
      out <- list(step("One step: the probability is read directly in row \\(i\\) of \\(P\\).",
                       sprintf("%s = %s = %s", lhs, paste(sprintf("p_{%s%s}", states[i], states[js]), collapse = " + "),
                               if (length(js) > 1) sprintf("%s = %s", paste(vapply(P[i, js], mk_tex, ""), collapse = " + "), mk_tex(val)) else mk_tex(val))))
    } else {
      out <- list(step(sprintf("The \\(n\\)-step transition probabilities are in \\(P^{(n)} = P^n\\) %s. Here \\(n = %d\\):", ref("mk_nstep"), n),
                       sprintf("%s = %s", pn_tex(n), mat_tex(Pn))))
      if (n == 2 && length(js) == 1) {
        k <- which(P[i, ] > 1e-14)
        out <- c(out, list(step("The element is found as row \\(i\\) of \\(P\\) times column \\(j\\) of \\(P\\): sum over the intermediate state \\(k\\).",
          sprintf("%s = \\sum_k p_{%sk}\\,p_{k%s} = %s = %s", lhs, states[i], states[js],
                  paste(vapply(k, function(m) sprintf("%s \\cdot %s", mk_tex(P[i, m]), mk_tex(P[m, js])), ""), collapse = " + "), mk_tex(val)))))
      } else {
        out <- c(out, list(step(sprintf("Read row %s (start in state %s)%s:", states[i], states[i], if (length(js) > 1) " and add the columns of the states that make up the event" else ""),
          sprintf("%s = %s = %s", lhs, paste(sprintf("p^{(%d)}_{%s%s}", n, states[i], states[js]), collapse = " + "),
                  if (length(js) > 1) sprintf("%s = %s", paste(vapply(Pn[i, js], mk_tex, ""), collapse = " + "), mk_tex(val)) else mk_tex(val)))))
      }
    }
    list(value = val, steps = out)
  }
  need_start <- function() {
    if (is.null(pi0)) stop("The question requires an initial distribution. Write it under Start, e.g. 1/2, 1/2, 0 or X0 = 1.", call. = FALSE)
    pi0
  }
  # Startfordelingen gælder til tid t0, så fordelingen til tid n er π^(t0) P^(n − t0)
  pi_lab <- function(n) sprintf("\\pi^{(%d)}", n)
  check_time <- function(n) {
    if (n < t0) stop(sprintf("The initial distribution is given at time %d, so only times from %d on can be computed.", t0, t0), call. = FALSE)
  }
  pi_at <- function(n) { check_time(n); as.numeric(need_start() %*% mat_pow(P, n - t0)) }
  # π^(n) = π^(t0) P^(n − t0) som TeX: formel, indsatte tal og resultat
  pi_at_tex <- function(n) {
    m <- n - t0
    if (m == 0) return(sprintf("%s = %s", pi_lab(n), vec_tex(pi0)))
    sprintf("%s = %s %s = %s %s = %s", pi_lab(n), pi_lab(t0), pn_tex(m), vec_tex(pi0), mat_tex(mat_pow(P, m)), vec_tex(pi_at(n)))
  }
  # R-navnet på startfordelingen er pi0, pi1 … efter tidspunktet, og den skrives kun én gang i koden
  pi_name <- sprintf("pi%d", t0)
  start_code <- function() {
    if (any(startsWith(code, paste0(pi_name, " <- ")))) return(character())
    sprintf("%s <- c(%s)%s", pi_name, paste(vapply(pi0, mk_code, ""), collapse = ", "),
            if (t0 > 0) sprintf("   # the distribution of X%d", t0) else "")
  }
  pi_code <- function(n) if (n == t0) pi_name else sprintf("%s %%*%% %s", pi_name, pn_code(n - t0, r, TRUE))
  # ? i startfordelingen: den manglende sandsynlighed findes, fordi summen er 1
  miss <- attr(pi0, "missing")
  start_steps <- if (length(miss)) {
    given <- pi0[-miss]
    list(step("The missing probability in the initial distribution: the probabilities of a distribution sum to 1.",
              sprintf("P(X_{%d} = %s) = 1 - %s = %s", t0, states[miss], paste(vapply(given[given > 0], mk_tex, ""), collapse = " - "),
                      mk_tex(pi0[miss]))))
  } else list()
  # Svarene, trinnene og koden indtil nu er kædens egenskaber ("About the chain"). Trinnet med P og koden for P står øverst
  about <- result_section("about", "About the chain", answers = answers, steps = steps[-1])
  p_code <- code[seq_len(n_p_code)]; about_code <- code[-seq_len(n_p_code)]
  diagram <- step("The state transition diagram: an arrow \\(i \\to j\\) with the number \\(p_{ij}\\) for each transition that can happen. Recurrent states are dark, transient ones are light.")
  diagram$figure <- markov_diagram(P, states, st)
  chain <- result_section("chain", "The chain", steps = c(sym_steps, steps[1], list(diagram), start_steps))

  # Ét afsnit pr. spørgsmål (markov_q_<type> i R/solvers_kap11_spoergsmaal.R). En fejl stopper kun sit eget spørgsmål
  cx <- list(P = P, states = states, st = st, cls = cls_members, irreducible = irreducible, numeric_states = numeric_states,
             pi = pi, pi0 = pi0, t0 = t0, pi_name = pi_name, pi_sym = pi_sym, stat = stat, eqs_tex = eqs_tex, absorb_seen = list(),
             idx = idx, set_tex = set_tex, check_time = check_time, need_start = need_start, nstep_steps = nstep_steps,
             pi_lab = pi_lab, pi_at = pi_at, pi_at_tex = pi_at_tex, pi_code = pi_code, start_code = start_code,
             sym = if (!is.null(sym)) c(sym, list(term = sym_term, linear = sym_linear, result = sym_result_steps, code = sym_code)))
  extra <- list(); code <- p_code
  q_secs <- lapply(seq_along(questions), function(nr) {
    q <- questions[[nr]]
    for (f in c("a", "b", "c")) q[[f]] <- trimws(norm_math(q[[f]] %||% ""))
    sec <- question_section(MARKOV_QUESTIONS, q, nr, function(q) {
      out <- match.fun(paste0("markov_q_", q$type))(cx, q)
      if (!is.null(sym) && q$type %in% c("endval", "certain", "longavg"))
        out$steps[[1]]$text <- sprintf("With \\(%s = %s\\): %s", sym$par, val_tex(sym$value), out$steps[[1]]$text)
      out
    })
    # Regnede absorptionssandsynligheder: senere spørgsmål henviser hertil i stedet for at gentage ligningerne
    for (x in sec$out$absorb) {
      k <- as.character(x$state)
      if (is.null(cx$absorb_seen[[k]])) cx$absorb_seen[[k]] <<- list(nr = nr, key = sec$key, rows = x$rows)
    }
    code <<- c(code, sec$out$code); extra <<- c(extra, sec$out$extra)
    sec
  })
  code <- c(code, about_code)
  # Har et spørgsmål allerede regnet pi ud (middelventetid), gentages A, b og solve ikke
  code <- code[!(duplicated(code) & (startsWith(code, "A <- ") | startsWith(code, "b <- ") | code == "pi <- solve(A, b)" |
                                     code == "# Stationary distribution: A pi = b (Ugeseddel 14)"))]

  tab <- as.data.frame(matrix(vapply(P, mk_txt, ""), nrow = r), stringsAsFactors = FALSE)
  names(tab) <- paste("to", states)
  tab <- cbind(data.frame(" " = paste("from", states), check.names = FALSE), tab)
  if (any(grepl("%^%", code, fixed = TRUE))) code <- c("library(expm)   # P %^% n is the matrix power (install the package expm once)", code)
  res <- sections_result(chain, q_secs, about, code = code, table = tab)
  res$extra <- extra
  res$table_caption <- "The transition matrix P: the row is the state the chain is in, the column the state it goes to. Each row sums to 1."
  res
}

# Overgangsdiagram som SVG i trinnene: tilstandene på en cirkel, en pil for hver overgang med p > 0
markov_diagram <- function(P, states, st) {
  r <- nrow(P); u <- 100; rad <- 0.17
  ang <- pi / 2 - 2 * pi * (seq_len(r) - 1) / r
  x <- cos(ang); y <- sin(ang)
  px <- function(v) fmt_coord((v + 1.6) * u); py <- function(v) fmt_coord((1.6 - v) * u)
  txt <- function(a, b, s, extra = "") sprintf('<text x="%s" y="%s"%s>%s</text>', px(a), py(b), extra, htmltools::htmlEscape(s))
  out <- character()
  for (i in seq_len(r)) for (j in seq_len(r)) {
    if (P[i, j] <= 1e-14) next
    lab <- mk_txt(P[i, j])
    if (i == j) {
      # Løkke: en lille cirkel uden for tilstanden
      out <- c(out, sprintf('<circle class="loop" cx="%s" cy="%s" r="%s"/>', px(x[i] * (1 + 1.55 * rad)), py(y[i] * (1 + 1.55 * rad)), fmt_coord(rad * 0.75 * u)),
               txt(x[i] * (1 + 3.4 * rad), y[i] * (1 + 3.4 * rad), lab))
      next
    }
    dx <- x[j] - x[i]; dy <- y[j] - y[i]; len <- sqrt(dx^2 + dy^2)
    nx <- dy / len; ny <- -dx / len   # normalen til højre for retningen i -> j
    # Går der også en pil j -> i, bøjes de to pile hver sin vej (som i [IPSR]'s figurer), så de og tallene ikke
    # ligger oven i hinanden. Pilen er en andengradskurve gennem kontrolpunktet (qx, qy)
    bend <- if (P[j, i] > 1e-14) 0.2 else 0
    qx <- (x[i] + x[j]) / 2 + nx * bend * len; qy <- (y[i] + y[j]) / 2 + ny * bend * len
    edge <- function(a, b, d) { l <- sqrt((qx - a)^2 + (qy - b)^2); c(a + (qx - a) / l * d, b + (qy - b) / l * d) }
    s <- edge(x[i], y[i], rad); e <- edge(x[j], y[j], rad)
    # Pilespidsen: en trekant i enden, i retningen fra kontrolpunktet til tilstanden j
    b <- edge(x[j], y[j], rad + 0.1); w <- c(e[2] - b[2], b[1] - e[1]) * 0.45
    out <- c(out, sprintf('<path class="arrow" d="M%s %s Q%s %s %s %s"/>', px(s[1]), py(s[2]), px(qx), py(qy), px(b[1]), py(b[2])),
             sprintf('<polygon class="head" points="%s"/>', paste(px(c(e[1], b[1] + w[1], b[1] - w[1])), py(c(e[2], b[2] + w[2], b[2] - w[2])), sep = ",", collapse = " ")),
             # Tallet står ved pilens midte, lidt ude til højre for retningen, så det hører til netop den pil
             txt(0.25 * s[1] + 0.5 * qx + 0.25 * e[1] + nx * 0.12, 0.25 * s[2] + 0.5 * qy + 0.25 * e[2] + ny * 0.12, lab))
  }
  nodes <- sprintf('<circle class="%s" cx="%s" cy="%s" r="%s"/>%s', ifelse(st$recurrent, "rec", "tra"), px(x), py(y), fmt_coord(rad * u),
                   vapply(seq_len(r), function(i) txt(x[i], y[i], states[i], ' class="name"'), ""))
  # Udsnittet følger tilstandene og løkkernes tal, så intet klippes, og der ikke er tom plads
  far <- ifelse(diag(P) > 1e-14, 1 + 3.4 * rad, 1)
  vx <- (range(x * far) + c(-0.3, 0.3) + 1.6) * u; vy <- (1.6 - rev(range(y * far)) + c(-0.3, 0.3)) * u
  w <- fmt_coord(diff(vx)); h <- fmt_coord(diff(vy))
  paste0(sprintf('<svg class="mk-diagram" viewBox="%s %s %s %s" width="%s" height="%s" role="img" aria-label="State transition diagram">',
                 fmt_coord(vx[1]), fmt_coord(vy[1]), w, h, w, h),
         paste(c(out, nodes), collapse = ""), "</svg>")
}
fmt_coord <- function(v) format(round(v, 1), trim = TRUE)
