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
#   "mean":   E[X_n] (tilstandene skal være tal), evt. givet X_0 = i
#   "ret":    middelventetid tilbage til en tilstand (mean return time)
#   "hit":    middelventetid fra i til j (mean hitting time)
#   "absorb": sandsynligheden for at nå en tilstand (absorptionssandsynlighed) fra i
#   "tabs":   forventet tid, til kæden forlader de transiente tilstande
#   "power":  kæden Y_n = X_{kn} med overgangsmatrix Pᵏ
# Matrixprodukter og ligningssystemer må regnes i R, når opstillingen vises (Ugeseddel 7), så hvert
# trin viser først matricen eller ligningerne og derefter resultatet.

MARKOV_QUESTIONS <- list(
  prob   = list(label = "Probability, e.g. P(X2 = 3 | X0 = 1)", a = c("P(", "e.g. X2 = 3 | X0 = 1")),
  dist   = list(label = "Distribution of Xₙ (from the initial distribution)", a = c("n =", "e.g. 3")),
  cdist  = list(label = "Distribution of X₀ given a later state", a = c("given", "e.g. X2 = 2")),
  mean   = list(label = "Expected value E[Xₙ]", a = c("n =", "e.g. 3"), b = c("given X0 =", "empty: the initial distribution")),
  ret    = list(label = "Mean return time to a state", a = c("state", "e.g. 2")),
  hit    = list(label = "Mean hitting time from i to j", a = c("from", "e.g. 3"), b = c("to", "e.g. 2")),
  absorb = list(label = "Probability of reaching a state (absorption)", a = c("state", "e.g. 1"), b = c("from", "e.g. 3")),
  tabs   = list(label = "Expected time to absorption", a = c("from", "e.g. 2")),
  power  = list(label = "The chain Yₙ = X_{kn} (the matrix Pᵏ)", a = c("k =", "e.g. 2"))
)

# Indlæsning ------------------------------------------------------------------------------------

# P skrevet som en matrix (én række pr. tilstand) eller som pile fra et diagram ("1 -> 2: 0.4").
# consts: parametre, der må stå i matricen, fx list(p = 0.5). Giver list(P, states).
parse_markov <- function(text, states_txt = "", consts = list()) {
  lines <- trimws(strsplit(gsub(";", "\n", norm_math(text %||% ""), fixed = TRUE), "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  if (!length(lines)) stop("Skriv overgangsmatricen P, én række pr. tilstand, eller pilene fra diagrammet.", call. = FALSE)
  num <- function(t, what) parse_num_c(t, what, consts)
  given <- trimws(strsplit(trimws(states_txt %||% ""), "[,;[:space:]]+")[[1]])
  given <- given[nzchar(given)]
  if (length(given) == 1 && grepl("^-?[0-9]+:-?[0-9]+$", given)) given <- as.character(eval(str2lang(given)))
  if (any(grepl("->", lines, fixed = TRUE))) {
    arrows <- lapply(seq_along(lines), function(i) {
      m <- regmatches(lines[i], regexec("^(\\S+)\\s*->\\s*(\\S+?)\\s*[:=,[:space:]]\\s*(.+)$", lines[i]))[[1]]
      if (length(m) != 4) stop(sprintf("Linje %d kan ikke læses. Skriv en pil som 1 -> 2: 0.4.", i), call. = FALSE)
      list(from = m[2], to = m[3], p = num(m[4], sprintf("Linje %d", i)))
    })
    seen <- unique(c(vapply(arrows, `[[`, "", "from"), vapply(arrows, `[[`, "", "to")))
    states <- if (length(given)) given else if (all(grepl("^-?[0-9.]+$", seen))) seen[order(as.numeric(seen))] else seen
    miss <- setdiff(seen, states)
    if (length(miss)) stop(sprintf("Tilstanden %s står i en pil, men ikke i listen af tilstande.", miss[1]), call. = FALSE)
    P <- matrix(0, length(states), length(states))
    for (a in arrows) P[match(a$from, states), match(a$to, states)] <- P[match(a$from, states), match(a$to, states)] + a$p
  } else {
    rows <- lapply(seq_along(lines), function(i) {
      ln <- lines[i]
      comma_dec <- grepl("[[:space:]]", ln) && !grepl(",[[:space:]]|[[:space:]],", ln) && grepl("[0-9],[0-9]", ln)
      parts <- if (comma_dec) strsplit(gsub(",", ".", ln, fixed = TRUE), "[[:space:]]+")[[1]] else strsplit(ln, "[,[:space:]]+")[[1]]
      vapply(parts[nzchar(parts)], function(p) num(p, sprintf("Række %d", i)), numeric(1))
    })
    r <- length(rows)
    bad <- which(lengths(rows) != r)
    if (length(bad)) {
      stop(sprintf("Matricen skal være kvadratisk: der er %d rækker, men række %d har %d tal.", r, bad[1], length(rows[[bad[1]]])),
           call. = FALSE)
    }
    P <- matrix(unlist(rows), nrow = r, byrow = TRUE)
    states <- if (length(given)) given else as.character(seq_len(r))
    if (length(states) != r) stop(sprintf("Der er %d tilstande, men matricen har %d rækker.", length(states), r), call. = FALSE)
  }
  if (anyDuplicated(states)) stop("To tilstande har samme navn.", call. = FALSE)
  list(P = P, states = states)
}

# Startfordelingen: en liste med én sandsynlighed pr. tilstand, eller "X0 = 2" / "2" for en fast start
parse_markov_start <- function(text, states) {
  text <- trimws(norm_math(text %||% ""))
  if (!nzchar(text)) return(NULL)
  # "X0 = 2" eller bare "2": kæden starter i én bestemt tilstand
  one <- trimws(sub("^[Xx]_?0\\s*==?\\s*", "", text))
  if (one %in% states && !grepl("[,;[:space:]]", one) && length(states) > 1) return(as.numeric(states == one))
  p <- parse_vec(text, "Startfordelingen")
  if (length(p) != length(states)) {
    stop(sprintf("Startfordelingen skal have én sandsynlighed pr. tilstand (%d), eller være én tilstand, fx X0 = %s.",
                 length(states), states[1]), call. = FALSE)
  }
  if (any(p < -1e-12) || abs(sum(p) - 1) > 1e-8) stop(sprintf("Startfordelingen skal summere til 1 (summen er %s).", fmt_txt(sum(p))), call. = FALSE)
  pmax(p, 0)
}

# Regnemaskineri ----------------------------------------------------------------------------------

mat_pow <- function(P, n) {
  out <- diag(nrow(P))
  for (k in seq_len(n)) out <- out %*% P
  out
}

# Tal i en matrix eller fordeling: korte decimaltal som de står, ellers en lille brøk, ellers 6 cifre
mk_tex <- function(v) {
  if (!is.finite(v)) return(fmt(v))
  if (abs(v * 1e4 - round(v * 1e4)) < 1e-9) return(fmt(round(v, 4)))
  s <- small_frac(v, 60)
  if (!is.null(s)) val_tex(s) else fmt(v)
}
mk_txt <- function(v) {
  if (!is.finite(v)) return(fmt_txt(v))
  if (abs(v * 1e4 - round(v * 1e4)) < 1e-9) return(fmt_txt(round(v, 4)))
  f <- as_fraction(v, 60, 1e-10)
  if (is.null(f)) fmt_txt(v) else sprintf("%d/%d", f[1], f[2])
}
# Løsninger af ligningssystemer (π, ventetider, absorption): brøker med nævner op til 2000
mk_exact_tex <- function(v) {
  if (!is.finite(v)) return(fmt(v))
  if (abs(v * 1e4 - round(v * 1e4)) < 1e-9) return(fmt(round(v, 4)))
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
  if (!is.null(f) && abs(v * 1e4 - round(v * 1e4)) > 1e-9) sprintf("%d/%d", f[1], f[2]) else rnum(v)
}
mat_tex <- function(M) {
  rows <- apply(M, 1, function(r) paste(vapply(r, mk_tex, ""), collapse = " & "))
  sprintf("\\begin{bmatrix} %s \\end{bmatrix}", paste(rows, collapse = " \\\\ "))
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
  parts <- trimws(strsplit(gsub("\\b(og)\\b|&", ",", text, perl = TRUE), ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  numeric_states <- suppressWarnings(!anyNA(as.numeric(states)))
  lapply(parts, function(p) {
    m <- regmatches(p, regexec("^[Xx]_?\\{?([0-9]+)\\}?\\s*(==|!=|<=|>=|=|<|>)\\s*(.+)$", p))[[1]]
    if (length(m) != 4) stop(sprintf("Kan ikke læse '%s'. Skriv fx X2 = 3, X5 < 3 eller X1 != 2.", p), call. = FALSE)
    t <- as.integer(m[2]); op <- if (m[3] == "=") "==" else m[3]; val <- trimws(m[4])
    if (op %in% c("==", "!=")) {
      if (!val %in% states) stop(sprintf("'%s' er ikke en tilstand. Tilstandene er %s.", val, paste(states, collapse = ", ")), call. = FALSE)
      set <- if (op == "==") states == val else states != val
    } else {
      if (!numeric_states) stop("< og > kræver, at tilstandene er tal.", call. = FALSE)
      v <- parse_num(val, "Værdien i hændelsen")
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

# Navnet på matricen Pⁿ i TeX og i R-koden
pn_tex <- function(n) if (n == 1) "P" else sprintf("P^{%d}", n)
pn_code <- function(n, r) {
  if (n == 1) return("P")
  if (n <= 4) return(paste(rep("P", n), collapse = " %*% "))
  sprintf("Reduce(`%%*%%`, replicate(%d, P, simplify = FALSE))", n)
}

# Selve solveren ------------------------------------------------------------------------------------

solve_markov <- function(P, states = NULL, pi0 = NULL, questions = list()) {
  P <- as.matrix(P); r <- nrow(P)
  if (r < 1 || ncol(P) != r) stop("Overgangsmatricen skal være kvadratisk.", call. = FALSE)
  if (is.null(states)) states <- as.character(seq_len(r))
  states <- as.character(states)
  if (any(!is.finite(P)) || any(P < -1e-12) || any(P > 1 + 1e-12)) stop("Alle tal i P skal være sandsynligheder mellem 0 og 1.", call. = FALSE)
  rs <- rowSums(P)
  bad <- which(abs(rs - 1) > 1e-8)
  if (length(bad)) {
    stop(sprintf("Række %d (tilstand %s) summerer til %s, men hver række i P skal summere til 1.", bad[1], states[bad[1]], fmt_txt(rs[bad[1]])),
         call. = FALSE)
  }
  P <- pmax(P, 0)
  st <- markov_structure(P)
  numeric_states <- suppressWarnings(!anyNA(as.numeric(states)))
  idx <- function(txt, what) {
    s <- trimws(sub("^[Xx]_?0\\s*==?\\s*", "", norm_math(txt %||% "")))
    if (!s %in% states) stop(sprintf("%s: '%s' er ikke en tilstand. Tilstandene er %s.", what, s, paste(states, collapse = ", ")), call. = FALSE)
    match(s, states)
  }
  set_tex <- function(m) sprintf("\\{%s\\}", paste(states[m], collapse = ", "))
  ref <- function(key) book_ref(key)

  code <- c(sprintf("P <- matrix(c(%s), nrow = %d, byrow = TRUE)", paste(apply(P, 1, function(row) paste(vapply(row, mk_code, ""), collapse = ", ")), collapse = ",  "), r),
            if (!identical(states, as.character(seq_len(r)))) sprintf("# række og søjle 1, …, %d svarer til tilstandene %s", r, paste(states, collapse = ", ")))
  steps <- list(step(sprintf("Overgangsmatricen %s: række = den tilstand, kæden er i, søjle = den tilstand, den går til. Tilstandsrummet er \\(S = %s\\), og hver række summerer til 1:",
                             ref("mk_matrix"), set_tex(rep(TRUE, r))),
                     sprintf("P = %s", mat_tex(P))))
  answers <- list()
  extra <- list()

  # Klasser, rekurrent/transient, periode ---------------------------------------------------------
  cls_members <- lapply(seq_len(st$n_cls), function(k) st$cls == k)
  cls_txt <- vapply(seq_len(st$n_cls), function(k) {
    sprintf("%s \\text{ (%s)}", set_tex(cls_members[[k]]), if (st$closed[k]) "rekurrent" else "transient")
  }, "")
  irreducible <- st$n_cls == 1
  per <- st$period
  aperiodic <- all(!is.na(per) & per == 1)
  loops <- which(diag(P) > 1e-14)
  arrows_out <- vapply(seq_len(r), function(i) sprintf("%s \\to %s", states[i], set_tex(P[i, ] > 1e-14)), "")
  steps <- c(steps, list(
    step(sprintf("Klasser %s: to tilstande er i samme klasse, når man kan komme fra den ene til den anden og tilbage igen. Fra hver tilstand kan kæden i ét skridt gå til:",
                 ref("mk_klasser")), paste(arrows_out, collapse = ", \\qquad ")),
    step(if (irreducible) "Alle tilstande kommunikerer, så der er kun én klasse: kæden er irreducibel. I en endelig irreducibel kæde er alle tilstande rekurrente."
         else "En klasse er rekurrent, når kæden ikke kan forlade den (ingen pile ud af klassen), og transient, når den kan. En endelig kæde har altid mindst én rekurrent klasse:",
         paste(cls_txt, collapse = ", \\qquad "))))
  per_txt <- if (aperiodic) {
    if (length(loops) && irreducible) {
      sprintf("Periode: tilstand %s har en pil til sig selv (\\(p_{%s%s} > 0\\)), så den er aperiodisk, og i en irreducibel kæde har alle tilstande samme periode. Kæden er aperiodisk.",
              states[loops[1]], states[loops[1]], states[loops[1]])
    } else "Periode: \\(d(i)\\) er den største fælles divisor for de antal skridt \\(n\\), hvor \\(p_{ii}^{(n)} > 0\\). Alle tilstande har \\(d(i) = 1\\), så kæden er aperiodisk."
  } else "Periode: \\(d(i)\\) er den største fælles divisor for de antal skridt \\(n\\), hvor kæden kan være tilbage i \\(i\\) (\\(p_{ii}^{(n)} > 0\\)). En tilstand med \\(d(i) > 1\\) er periodisk:"
  steps <- c(steps, list(step(per_txt, paste(vapply(seq_len(r), function(i) {
    sprintf("d(%s) = %s", states[i], if (is.na(per[i])) "\\text{–}" else fmt(per[i]))
  }, ""), collapse = ", \\quad "))))
  ja <- function(b) if (b) "\\text{ja}" else "\\text{nej}"
  # Flere klasser: ét svar for de rekurrente og ét for de transiente, så svarene er korte nok til gitteret
  cls_sets <- function(keep) paste(vapply(which(keep), function(k) set_tex(cls_members[[k]]), ""), collapse = ",\\ ")
  cls_answers <- if (irreducible) {
    list(answer("\\text{Klasser}", cls_txt, rel = ":"))
  } else {
    c(list(answer("\\text{Rekurrente klasser}", cls_sets(st$closed), rel = ":")),
      if (any(!st$closed)) list(answer("\\text{Transiente klasser}", cls_sets(!st$closed), rel = ":")))
  }
  answers <- c(answers, cls_answers, list(
    answer("\\text{Irreducibel}", ja(irreducible), rel = ":"),
    answer("\\text{Aperiodisk}", if (aperiodic) "\\text{ja}" else sprintf("\\text{nej, } %s", paste(vapply(which(is.na(per) | per != 1), function(i) {
      sprintf("d(%s) = %s", states[i], if (is.na(per[i])) "\\text{–}" else fmt(per[i]))
    }, ""), collapse = ",\\ ")), rel = ":")))
  if (length(st$absorbing)) {
    answers <- c(answers, list(answer("\\text{Absorberende tilstande}", set_tex(seq_len(r) %in% st$absorbing), rel = ":")))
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
  steps <- c(steps, list(step(
    sprintf("Stationær fordeling %s: en fordeling \\(\\pi\\) med \\(\\pi = \\pi P\\), dvs. \\(\\pi_j = \\sum_k \\pi_k p_{kj}\\) for alle \\(j\\), og \\(\\sum_j \\pi_j = 1\\). Ligningssystemet er:",
            ref("mk_stationaer")),
    sprintf("\\begin{aligned} %s \\\\ %s &= 1 \\end{aligned}", paste(eqs, collapse = " \\\\ "),
            paste(sprintf("\\pi_{%s}", states), collapse = " + ")))))
  pi_names <- sprintf("\\left(%s\\right)", paste(sprintf("\\pi_{%s}", states), collapse = ",\\ "))
  if (length(rec) == 1) {
    pi <- stat[[1]]
    steps <- c(steps, list(step(
      if (irreducible) "Kæden er endelig og irreducibel, så systemet har præcis én løsning: den stationære fordeling er entydig."
      else "Der er præcis én rekurrent klasse, så systemet har præcis én løsning (de transiente tilstande får sandsynlighed 0): den stationære fordeling er entydig.",
      sprintf("\\pi = %s = %s", pi_names, vec_exact_tex(pi)))))
    answers <- c(answers, list(answer(sprintf("\\pi = %s", pi_names), vec_exact_tex(pi)),
                               answer("\\text{Stationær fordeling entydig}", "\\text{ja}", rel = ":")))
  } else {
    pi <- NULL
    steps <- c(steps, list(step(
      sprintf("Der er %d rekurrente klasser, så den stationære fordeling er ikke entydig. Hver rekurrent klasse har sin egen, og enhver blanding \\(\\alpha\\pi^{(1)} + (1 - \\alpha)\\pi^{(2)}\\) med \\(0 \\le \\alpha \\le 1\\) er også stationær:",
              length(rec)),
      paste(vapply(seq_along(stat), function(k) sprintf("\\pi^{(%d)} = %s", k, vec_exact_tex(stat[[k]])), ""), collapse = ", \\qquad "))))
    for (k in seq_along(stat)) answers <- c(answers, list(answer(sprintf("\\pi^{(%d)}", k), vec_exact_tex(stat[[k]]))))
    answers <- c(answers, list(answer("\\text{Stationær fordeling entydig}", "\\text{nej}", rel = ":")))
  }
  rec_aperiodic <- length(rec) == 1 && all(per[cls_members[[rec[1]]]] == 1)
  if (rec_aperiodic) {
    steps <- c(steps, list(step(
      if (irreducible) sprintf("Grænsefordeling %s: kæden er endelig, irreducibel og aperiodisk. Så er den stationære fordeling også grænsefordelingen, uanset hvor kæden starter:", ref("mk_graense"))
      else sprintf("Grænsefordeling %s: kæden forlader de transiente tilstande og ender i den ene rekurrente klasse, som er aperiodisk. Derfor findes grænsefordelingen, og den er den stationære fordeling, uanset hvor kæden starter:", ref("mk_graense")),
      sprintf("\\lim_{n \\to \\infty} P(X_n = j \\mid X_0 = i) = \\pi_j \\text{ for alle } i, \\qquad \\pi = %s", vec_exact_tex(pi))),
      step("Kontrol: for et stort \\(n\\) er alle rækker i \\(P^n\\) (næsten) lig \\(\\pi\\).", sprintf("P^{100} = %s", mat_tex(mat_pow(P, 100))))))
    answers <- c(answers, list(answer("\\text{Grænsefordeling}", sprintf("\\text{ja, } \\lim_{n \\to \\infty} P(X_n = j \\mid X_0 = i) = \\pi_j"), rel = ":")))
  } else {
    why <- if (length(rec) > 1) {
      "Der er flere rekurrente klasser, så hvor kæden ender i det lange løb, afhænger af, hvor den starter. Der findes derfor ingen grænsefordeling (en grænsefordeling må ikke afhænge af starttilstanden)."
    } else {
      sprintf("Den rekurrente klasse er periodisk (periode %d), så \\(P(X_n = j \\mid X_0 = i)\\) svinger i takt med perioden og har ingen grænse. Der findes derfor ingen grænsefordeling, selvom der er en stationær fordeling.",
              per[which(cls_members[[rec[1]]])[1]])
    }
    steps <- c(steps, list(step(sprintf("Grænsefordeling %s: %s", ref("mk_graense"), why))))
    answers <- c(answers, list(answer("\\text{Grænsefordeling}", "\\text{nej}", rel = ":")))
  }
  code <- c(code, "# Stationær fordeling: løs pi = pi P sammen med sum(pi) = 1",
            sprintf("A <- rbind(t(P) - diag(%d), rep(1, %d)); b <- c(rep(0, %d), 1)", r, r, r),
            if (length(rec) == 1) "qr.solve(A, b)" else "# flere rekurrente klasser: løsningen er ikke entydig",
            sprintf("%s   # rækkerne nærmer sig grænsefordelingen, hvis den findes", pn_code(100, r)))

  # Trin til en n-trins-sandsynlighed fra en fast tilstand ---------------------------------------
  nstep_steps <- function(i, n, target, lhs) {
    Pn <- mat_pow(P, n)
    js <- which(target)
    val <- sum(Pn[i, js])
    out <- list()
    if (n == 1) {
      out <- list(step("Ét skridt: sandsynligheden aflæses direkte i række \\(i\\) i \\(P\\).",
                       sprintf("%s = %s = %s", lhs, paste(sprintf("p_{%s%s}", states[i], states[js]), collapse = " + "),
                               if (length(js) > 1) sprintf("%s = %s", paste(vapply(P[i, js], mk_tex, ""), collapse = " + "), mk_tex(val)) else mk_tex(val))))
    } else {
      out <- list(step(sprintf("\\(n\\)-trins-sandsynlighederne står i \\(P^{(n)} = P^n\\) %s. Her er \\(n = %d\\):", ref("mk_nstep"), n),
                       sprintf("%s = %s", pn_tex(n), mat_tex(Pn))))
      if (n == 2 && length(js) == 1) {
        k <- which(P[i, ] > 1e-14)
        out <- c(out, list(step("Elementet findes som række \\(i\\) i \\(P\\) gange søjle \\(j\\) i \\(P\\): summér over mellemtilstanden \\(k\\).",
          sprintf("%s = \\sum_k p_{%sk}\\,p_{k%s} = %s = %s", lhs, states[i], states[js],
                  paste(vapply(k, function(m) sprintf("%s \\cdot %s", mk_tex(P[i, m]), mk_tex(P[m, js])), ""), collapse = " + "), mk_tex(val)))))
      } else {
        out <- c(out, list(step(sprintf("Aflæs række %s (start i tilstand %s)%s:", states[i], states[i], if (length(js) > 1) " og læg søjlerne for de tilstande, hændelsen består af, sammen" else ""),
          sprintf("%s = %s = %s", lhs, paste(sprintf("p^{(%d)}_{%s%s}", n, states[i], states[js]), collapse = " + "),
                  if (length(js) > 1) sprintf("%s = %s", paste(vapply(Pn[i, js], mk_tex, ""), collapse = " + "), mk_tex(val)) else mk_tex(val)))))
      }
    }
    list(value = val, steps = out)
  }
  need_start <- function() {
    if (is.null(pi0)) stop("Spørgsmålet kræver en startfordeling. Skriv den under Start, fx 1/2, 1/2, 0 eller X0 = 1.", call. = FALSE)
    pi0
  }
  one_state <- function(a) sum(a$set) == 1

  for (qq in questions) {
    a <- trimws(norm_math(qq$a %||% "")); b <- trimws(norm_math(qq$b %||% ""))
    if (!nzchar(a)) next
    if (qq$type == "prob") {
      a <- sub("^P\\s*\\(", "", sub("\\)\\s*$", "", a))
      sides <- trimws(strsplit(a, "|", fixed = TRUE)[[1]])
      if (length(sides) > 2 || !nzchar(sides[1])) stop("Skriv sandsynligheden som fx X2 = 3 | X0 = 1.", call. = FALSE)
      A <- markov_atoms(sides[1], states)
      B <- if (length(sides) == 2) markov_atoms(sides[2], states) else list()
      lhs <- sprintf("P(%s%s)", paste(vapply(A, `[[`, "", "tex"), collapse = ",\\ "),
                     if (length(B)) paste0(" \\mid ", paste(vapply(B, `[[`, "", "tex"), collapse = ",\\ ")) else "")
      tA <- vapply(A, `[[`, 0L, "t")
      if (length(B) == 1 && one_state(B[[1]]) && all(tA >= B[[1]]$t)) {
        # Betinget på en fast tilstand til et tidligere tidspunkt: Markovegenskaben og tidshomogenitet
        m <- B[[1]]$t; i <- which(B[[1]]$set)
        if (any(tA == m)) stop("Hændelsen og betingelsen handler om samme tidspunkt.", call. = FALSE)
        if (length(A) == 1) {
          n <- A[[1]]$t - m
          if (m > 0) steps <- c(steps, list(step(sprintf("Kæden er tidshomogen %s: kun antallet af skridt tæller, ikke hvornår de tages. Fra tid %d til tid %d er der %d skridt:", ref("mk_kaede"), m, A[[1]]$t, n),
            sprintf("%s = P(%s \\mid X_{0} = %s)", lhs, sub(sprintf("X_{%d}", A[[1]]$t), sprintf("X_{%d}", n), A[[1]]$tex, fixed = TRUE), states[i]))))
          ns <- nstep_steps(i, n, A[[1]]$set, lhs)
          val <- ns$value; steps <- c(steps, ns$steps)
          code <- c(code, if (n == 1) sprintf("P[%d, %s]   # %s", i, if (sum(A[[1]]$set) == 1) which(A[[1]]$set) else sprintf("c(%s)", paste(which(A[[1]]$set), collapse = ", ")), sides[1])
                    else c(sprintf("P%d <- %s", n, pn_code(n, r)),
                           sprintf("%s   # P(%s)", if (sum(A[[1]]$set) == 1) sprintf("P%d[%d, %d]", n, i, which(A[[1]]$set)) else sprintf("sum(P%d[%d, c(%s)])", n, i, paste(which(A[[1]]$set), collapse = ", ")), a)))
        } else {
          val <- markov_path_prob(P, as.numeric(seq_len(r) == i), m, A)
          if (all(vapply(A, one_state, logical(1)))) {
            ord <- order(tA); path <- c(i, vapply(A[ord], function(x) which(x$set), 0L)); tt <- c(m, tA[ord])
            fac <- vapply(seq_along(ord), function(k) mat_pow(P, tt[k + 1] - tt[k])[path[k], path[k + 1]], 0)
            steps <- c(steps, list(step(sprintf("En bestemt rute: gang overgangssandsynlighederne langs ruten sammen (Markovegenskaben %s).", ref("mk_kaede")),
              sprintf("%s = %s = %s = %s", lhs,
                      paste(vapply(seq_along(ord), function(k) sprintf("p%s_{%s%s}", if (tt[k + 1] - tt[k] == 1) "" else sprintf("^{(%d)}", tt[k + 1] - tt[k]), states[path[k]], states[path[k + 1]]), ""), collapse = " \\cdot "),
                      paste(vapply(fac, mk_tex, ""), collapse = " \\cdot "), mk_tex(val)))))
          } else {
            steps <- c(steps, list(step("Flere tidspunkter: gå frem i tiden ét tidspunkt ad gangen, og behold kun de tilstande, hændelsen tillader (summér over de tilladte ruter).",
                                        sprintf("%s = %s", lhs, mk_tex(val)))))
          }
        }
      } else {
        # Startfordelingen bruges: P(A) eller P(A | B) = P(A, B)/P(B), herunder Bayes baglæns i tid
        p0 <- need_start()
        pAB <- markov_path_prob(P, p0, 0, c(A, B))
        if (!length(B)) {
          val <- pAB
          if (length(A) == 1) {
            n <- A[[1]]$t; pin <- as.numeric(p0 %*% mat_pow(P, n)); js <- which(A[[1]]$set)
            steps <- c(steps, list(step(sprintf("Fordelingen til tid \\(n\\) er startfordelingen gange \\(P^n\\) %s:", ref("mk_fordeling")),
              sprintf("\\pi^{(%d)} = \\pi^{(0)} %s = %s %s = %s", n, pn_tex(n), vec_tex(p0), if (n == 0) "" else mat_tex(mat_pow(P, n)), vec_tex(pin))),
              step("Aflæs sandsynligheden for de tilstande, hændelsen består af:",
                   sprintf("%s = %s = %s", lhs, paste(sprintf("\\pi^{(%d)}_{%s}", n, states[js]), collapse = " + "), mk_tex(val)))))
            code <- c(code, sprintf("pi0 <- c(%s)", paste(vapply(p0, mk_code, ""), collapse = ", ")),
                      sprintf("pi0 %%*%% %s   # fordelingen af X%d", pn_code(n, r), n))
          } else {
            steps <- c(steps, list(step("Start i startfordelingen, gå frem i tiden ét tidspunkt ad gangen, og behold kun de tilstande, hændelsen tillader:",
                                        sprintf("%s = %s", lhs, mk_tex(val)))))
          }
        } else {
          pB <- markov_path_prob(P, p0, 0, B)
          if (pB <= 0) stop("Betingelsen har sandsynlighed 0 med den startfordeling.", call. = FALSE)
          val <- pAB / pB
          bayes <- length(A) == 1 && length(B) == 1 && A[[1]]$t < B[[1]]$t && one_state(A[[1]]) && one_state(B[[1]])
          if (bayes) {
            i <- which(A[[1]]$set); j <- which(B[[1]]$set); n <- B[[1]]$t - A[[1]]$t
            pi_a <- as.numeric(p0 %*% mat_pow(P, A[[1]]$t))[i]; pn <- mat_pow(P, n)[i, j]
            steps <- c(steps, list(step(sprintf("Betingelsen ligger senere end hændelsen, så brug Bayes' regel %s. Nævneren er loven om total sandsynlighed over starttilstandene:", ref("bayes")),
              sprintf("%s = \\frac{P(%s \\mid %s)\\,P(%s)}{P(%s)} = \\frac{p^{(%d)}_{%s%s} \\cdot %s}{%s} = \\frac{%s \\cdot %s}{%s} = %s", lhs,
                      B[[1]]$tex, A[[1]]$tex, A[[1]]$tex, B[[1]]$tex, n, states[i], states[j], mk_exact_tex(pi_a), mk_exact_tex(pB), mk_tex(pn), mk_exact_tex(pi_a), mk_exact_tex(pB), mk_exact_tex(val)))))
          } else {
            steps <- c(steps, list(step(sprintf("Betinget sandsynlighed %s med startfordelingen: regn tæller og nævner hver for sig.", ref("betinget")),
              sprintf("%s = \\frac{P(%s)}{P(%s)} = \\frac{%s}{%s} = %s", lhs,
                      paste(vapply(c(A, B), `[[`, "", "tex"), collapse = ",\\ "), paste(vapply(B, `[[`, "", "tex"), collapse = ",\\ "),
                      mk_tex(pAB), mk_tex(pB), mk_tex(val)))))
          }
        }
      }
      answers <- c(answers, list(answer(lhs, val, exact = FALSE, exact_tex = mk_exact(val))))
    } else if (qq$type == "dist") {
      n <- parse_int(a, "n", 0); p0 <- need_start()
      Pn <- mat_pow(P, n); pin <- as.numeric(p0 %*% Pn)
      steps <- c(steps, list(step(sprintf("Fordelingen til tid \\(n\\) er startfordelingen gange \\(P^n\\) %s:", ref("mk_fordeling")),
        sprintf("\\pi^{(%d)} = \\pi^{(0)} %s = %s %s = %s", n, pn_tex(n), vec_tex(p0), if (n == 0) "" else mat_tex(Pn), vec_tex(pin)))))
      answers <- c(answers, list(answer(sprintf("\\pi^{(%d)}", n), vec_tex(pin))))
      code <- c(code, sprintf("pi0 <- c(%s)", paste(vapply(p0, mk_code, ""), collapse = ", ")), sprintf("pi0 %%*%% %s   # fordelingen af X%d", pn_code(n, r), n))
      extra <- c(extra, list(list(title = sprintf("Fordelingen af X%d", n),
                                  df = data.frame(check.names = FALSE, "Tilstand" = states, "Sandsynlighed" = vapply(pin, mk_txt, "")))))
    } else if (qq$type == "cdist") {
      B <- markov_atoms(a, states); p0 <- need_start()
      if (length(B) != 1 || B[[1]]$t < 1) stop("Skriv betingelsen som fx X2 = 2 (et tidspunkt efter 0).", call. = FALSE)
      n <- B[[1]]$t; Pn <- mat_pow(P, n); js <- which(B[[1]]$set)
      joint <- p0 * rowSums(Pn[, js, drop = FALSE]); pB <- sum(joint)
      if (pB <= 0) stop("Betingelsen har sandsynlighed 0 med den startfordeling.", call. = FALSE)
      post <- joint / pB
      steps <- c(steps, list(
        step(sprintf("\\(n\\)-trins-sandsynlighederne %s for \\(n = %d\\):", ref("mk_nstep"), n), sprintf("%s = %s", pn_tex(n), mat_tex(Pn))),
        step(sprintf("Loven om total sandsynlighed %s over starttilstandene giver nævneren:", ref("total")),
             sprintf("P(%s) = \\sum_i P(%s \\mid X_0 = i)\\,P(X_0 = i) = %s = %s", B[[1]]$tex, B[[1]]$tex,
                     paste(vapply(which(p0 > 0), function(i) sprintf("%s \\cdot %s", mk_tex(sum(Pn[i, js])), mk_exact_tex(p0[i])), ""), collapse = " + "), mk_tex(pB))),
        step(sprintf("Bayes' regel %s for hver starttilstand \\(i\\):", ref("bayes")),
             sprintf("\\begin{aligned} %s \\end{aligned}", paste(vapply(seq_len(r), function(i) {
               sprintf("P(X_0 = %s \\mid %s) &= \\frac{%s \\cdot %s}{%s} = %s", states[i], B[[1]]$tex, mk_tex(sum(Pn[i, js])), mk_exact_tex(p0[i]), mk_exact_tex(pB), mk_exact_tex(post[i]))
             }, ""), collapse = " \\\\ ")))))
      for (i in seq_len(r)) answers <- c(answers, list(answer(sprintf("P(X_0 = %s \\mid %s)", states[i], B[[1]]$tex), post[i], exact = FALSE,
                                                              exact_tex = mk_exact(post[i]))))
      code <- c(code, sprintf("pi0 <- c(%s); P%d <- %s", paste(vapply(p0, mk_code, ""), collapse = ", "), n, pn_code(n, r)),
                sprintf("pi0 * P%d[, %d] / sum(pi0 * P%d[, %d])   # P(X0 = i | X%d = %s)", n, js[1], n, js[1], n, states[js[1]]))
    } else if (qq$type == "mean") {
      if (!numeric_states) stop("E[Xₙ] kræver, at tilstandene er tal.", call. = FALSE)
      n <- parse_int(a, "n", 0); sv <- as.numeric(states)
      if (nzchar(b)) { i <- idx(b, "Starttilstanden"); v0 <- as.numeric(seq_len(r) == i); lhs <- sprintf("E[X_{%d} \\mid X_0 = %s]", n, states[i]) }
      else { v0 <- need_start(); lhs <- sprintf("E[X_{%d}]", n) }
      pin <- as.numeric(v0 %*% mat_pow(P, n)); val <- sum(sv * pin)
      steps <- c(steps, list(
        step(sprintf("Fordelingen af \\(X_{%d}\\) %s: %s.", n, ref("mk_fordeling"), if (nzchar(b)) sprintf("række %s i \\(%s\\)", states[i], pn_tex(n)) else sprintf("\\(\\pi^{(0)} %s\\)", pn_tex(n))),
             sprintf("%s = %s, \\qquad P(X_{%d} = j) = %s", pn_tex(n), mat_tex(mat_pow(P, n)), n, vec_tex(pin))),
        step(sprintf("Middelværdien %s: gang hver tilstand med dens sandsynlighed.", ref("forventning")),
             sprintf("%s = \\sum_j j \\cdot P(X_{%d} = j) = %s = %s", lhs, n,
                     paste(vapply(which(pin > 1e-14), function(j) sprintf("%s \\cdot %s", fmtp(sv[j]), mk_tex(pin[j])), ""), collapse = " + "), mk_tex(val)))))
      answers <- c(answers, list(answer(lhs, val, exact = FALSE, exact_tex = mk_exact(val))))
      code <- c(code, sprintf("sum(c(%s) * (c(%s) %%*%% %s))   # %s", paste(states, collapse = ", "), paste(vapply(v0, mk_code, ""), collapse = ", "), pn_code(max(n, 1), r), gsub("\\\\mid", "|", lhs)))
    } else if (qq$type %in% c("ret", "hit")) {
      if (qq$type == "ret") { l <- idx(a, "Tilstanden"); from <- l } else { from <- idx(a, "Fra"); l <- idx(b, "Til") }
      if (qq$type == "hit" && from == l) stop("Fra og til er samme tilstand. Vælg \"Middelventetid tilbage til en tilstand\".", call. = FALSE)
      target <- seq_len(r) == l
      H <- markov_hitting(P, target, st$reach)
      others <- which(!target)
      eq <- vapply(others, function(i) {
        k <- which(P[i, ] > 1e-14 & !target)
        sprintf("t_{%s} &= 1%s", states[i], if (length(k)) paste0(" + ", paste(vapply(k, function(m) sprintf("%s\\,t_{%s}", mk_tex(P[i, m]), states[m]), ""), collapse = " + ")) else "")
      }, "")
      steps <- c(steps, list(step(
        sprintf("Middelventetid til tilstand %s %s: lad \\(t_i\\) være det forventede antal skridt, til kæden første gang er i %s, når den starter i \\(i\\). Så er \\(t_{%s} = 0\\), og ét skridt frem (loven om total sandsynlighed) giver \\(t_i = 1 + \\sum_k p_{ik} t_k\\):",
                states[l], ref("mk_hit"), states[l], states[l]),
        sprintf("\\begin{aligned} %s \\end{aligned}", paste(eq, collapse = " \\\\ "))),
        step("Løs ligningssystemet:", paste(vapply(others, function(i) sprintf("t_{%s} = %s", states[i], mk_exact_tex(H$t[i])), ""), collapse = ", \\quad "))))
      if (qq$type == "hit") {
        val <- H$t[from]
        answers <- c(answers, list(answer(sprintf("t_{%s \\to %s}", states[from], states[l]), val, exact = FALSE,
                                          exact_tex = mk_exact(val))))
      } else {
        k <- which(P[l, ] > 1e-14)
        val <- 1 + sum(P[l, k] * H$t[k])
        steps <- c(steps, list(step(
          sprintf("Middelventetid tilbage til %s (mean return time) %s: tag ét skridt væk fra %s, og vent så på at komme tilbage, \\(r_l = 1 + \\sum_k p_{lk} t_k\\):", states[l], ref("mk_return"), states[l]),
          sprintf("r_{%s} = 1 + %s = %s", states[l], paste(vapply(k, function(m) sprintf("%s \\cdot %s", mk_tex(P[l, m]), mk_exact_tex(H$t[m])), ""), collapse = " + "), mk_tex(val)))))
        if (!is.null(pi) && irreducible) {
          steps <- c(steps, list(step(sprintf("Kontrol: i en endelig irreducibel kæde er \\(r_j = 1/\\pi_j\\) %s.", ref("mk_graense")),
                                      sprintf("r_{%s} = \\frac{1}{\\pi_{%s}} = \\frac{1}{%s} = %s", states[l], states[l], mk_exact_tex(pi[l]), mk_exact_tex(1 / pi[l])))))
        }
        answers <- c(answers, list(answer(sprintf("r_{%s}", states[l]), val, exact = FALSE,
                                          exact_tex = mk_exact(val))))
      }
      code <- c(code, sprintf("# Middelventetid til tilstand %s: (I - Q) t = 1, hvor Q er P uden række og søjle %d", states[l], l),
                sprintf("Q <- P[-%d, -%d]; t <- solve(diag(%d) - Q, rep(1, %d)); t", l, l, r - 1, r - 1),
                if (qq$type == "ret") sprintf("1 + sum(P[%d, -%d] * t)   # r_%s", l, l, states[l]))
    } else if (qq$type == "absorb") {
      l <- idx(a, "Tilstanden"); from <- if (nzchar(b)) idx(b, "Fra") else NA
      target <- seq_len(r) == l
      H <- markov_hitting(P, target, st$reach)
      unknown <- which(H$can)
      eq <- vapply(unknown, function(i) {
        k <- which(P[i, ] > 1e-14)
        sprintf("a_{%s} &= %s", states[i], paste(vapply(k, function(m) sprintf("%s\\,a_{%s}", mk_tex(P[i, m]), states[m]), ""), collapse = " + "))
      }, "")
      zero <- which(!target & !H$can)
      steps <- c(steps, list(step(
        sprintf("Sandsynligheden for at nå tilstand %s %s: lad \\(a_i\\) være sandsynligheden for nogensinde at komme til %s, når kæden starter i \\(i\\). Så er \\(a_{%s} = 1\\)%s, og ét skridt frem (loven om total sandsynlighed) giver \\(a_i = \\sum_k p_{ik} a_k\\):",
                states[l], ref("mk_absorb"), states[l], states[l],
                if (length(zero)) sprintf(", \\(a_i = 0\\) for \\(i \\in %s\\) (derfra kan %s ikke nås)", set_tex(seq_len(r) %in% zero), states[l]) else ""),
        if (length(eq)) sprintf("\\begin{aligned} %s \\end{aligned}", paste(eq, collapse = " \\\\ ")) else sprintf("a_{%s} = 1", states[l])),
        if (length(unknown)) step("Løs ligningssystemet:", paste(vapply(unknown, function(i) sprintf("a_{%s} = %s", states[i], mk_exact_tex(H$h[i])), ""), collapse = ", \\quad "))))
      show <- if (is.na(from)) unknown else from
      for (i in show) answers <- c(answers, list(answer(sprintf("a_{%s \\to %s}", states[i], states[l]), H$h[i], exact = FALSE,
                                                        exact_tex = mk_exact(H$h[i]))))
      if (length(unknown)) {
        code <- c(code, sprintf("# Sandsynligheden for at nå tilstand %s: (I - Q) a = R, Q = P mellem de tilstande, der kan nå %s", states[l], states[l]),
                  sprintf("u <- c(%s); a <- solve(diag(%d) - P[u, u], P[u, %d]); a", paste(unknown, collapse = ", "), length(unknown), l))
      }
    } else if (qq$type == "tabs") {
      from <- idx(a, "Fra")
      target <- st$recurrent
      if (all(target)) stop("Kæden har ingen transiente tilstande, så der er ingen absorption at vente på.", call. = FALSE)
      H <- markov_hitting(P, target, st$reach)
      tr <- which(!target)
      eq <- vapply(tr, function(i) {
        k <- which(P[i, ] > 1e-14 & !target)
        sprintf("t_{%s} &= 1%s", states[i], if (length(k)) paste0(" + ", paste(vapply(k, function(m) sprintf("%s\\,t_{%s}", mk_tex(P[i, m]), states[m]), ""), collapse = " + ")) else "")
      }, "")
      steps <- c(steps, list(step(
        sprintf("Forventet tid til absorption %s: lad \\(t_i\\) være det forventede antal skridt, til kæden forlader de transiente tilstande \\(%s\\). For de rekurrente tilstande er \\(t_i = 0\\), og for de transiente er \\(t_i = 1 + \\sum_k p_{ik} t_k\\):",
                ref("mk_hit"), set_tex(!target)),
        sprintf("\\begin{aligned} %s \\end{aligned}", paste(eq, collapse = " \\\\ "))),
        step("Løs ligningssystemet. Tiden er endelig, så kæden bliver absorberet med sandsynlighed 1:",
             paste(vapply(tr, function(i) sprintf("t_{%s} = %s", states[i], mk_exact_tex(H$t[i])), ""), collapse = ", \\quad "))))
      answers <- c(answers, list(answer(sprintf("t_{%s}", states[from]), H$t[from], exact = FALSE,
                                        exact_tex = mk_exact(H$t[from]))))
      code <- c(code, "# Forventet tid til absorption: (I - Q) t = 1, Q = P mellem de transiente tilstande",
                sprintf("tr <- c(%s); solve(diag(%d) - P[tr, tr], rep(1, %d))", paste(tr, collapse = ", "), length(tr), length(tr)))
    } else if (qq$type == "power") {
      k <- parse_int(a, "k", 1); Pk <- mat_pow(P, k)
      ar <- which(Pk > 1e-14, arr.ind = TRUE); ar <- ar[order(ar[, 1], ar[, 2]), , drop = FALSE]
      steps <- c(steps, list(step(
        sprintf("Kæden \\(Y_n = X_{%dn}\\) ser kun hvert %d. skridt af \\(X\\). Et skridt for \\(Y\\) er %d skridt for \\(X\\), så overgangsmatricen for \\(Y\\) er \\(%s\\) %s:", k, k, k, pn_tex(k), ref("mk_nstep")),
        sprintf("P_Y = %s = %s", pn_tex(k), mat_tex(Pk))),
        step("Overgangsdiagrammet for \\(Y\\) har en pil \\(i \\to j\\) for hvert tal i \\(P_Y\\), der ikke er 0 (se tabellen).")))
      answers <- c(answers, list(answer(sprintf("P_Y = %s", pn_tex(k)), mat_tex(Pk))))
      extra <- c(extra, list(list(title = sprintf("Pilene i diagrammet for Y (matricen P^%d)", k),
                                  df = data.frame(check.names = FALSE, "Fra" = states[ar[, 1]], "Til" = states[ar[, 2]], "Sandsynlighed" = vapply(Pk[ar], mk_txt, "")))))
      code <- c(code, sprintf("%s   # overgangsmatricen for Y", pn_code(k, r)))
    }
  }

  tab <- as.data.frame(matrix(vapply(P, mk_txt, ""), nrow = r), stringsAsFactors = FALSE)
  names(tab) <- paste("to", states)
  tab <- cbind(data.frame(" " = paste("from", states), check.names = FALSE), tab)
  res <- new_result(answers, steps, code = code, table = tab,
    plot = function() markov_diagram(P, states, st),
    plot_caption = "<b>Overgangsdiagrammet.</b> En pil \\(i \\to j\\) med tallet \\(p_{ij}\\) for hver overgang, der kan ske. Rekurrente tilstande er mørke, transiente er lyse.")
  res$main <- 0
  res$extra <- extra
  res$table_caption <- "Overgangsmatricen P: rækken er den tilstand, kæden er i, søjlen den tilstand, den går til. Hver række summerer til 1."
  res$plot_height <- 360
  res
}

# Overgangsdiagram i base R: tilstandene på en cirkel, en pil for hver overgang med p > 0
markov_diagram <- function(P, states, st) {
  r <- nrow(P)
  ang <- pi / 2 - 2 * pi * (seq_len(r) - 1) / r
  x <- cos(ang); y <- sin(ang)
  rad <- 0.17
  op <- par(mar = c(0, 0, 0, 0)); on.exit(par(op))
  plot(NA, xlim = c(-1.6, 1.6), ylim = c(-1.5, 1.5), asp = 1, axes = FALSE, xlab = "", ylab = "")
  for (i in seq_len(r)) for (j in seq_len(r)) {
    if (P[i, j] <= 1e-14) next
    lab <- mk_txt(P[i, j])
    if (i == j) {
      # Løkke: en lille cirkel uden for tilstanden
      cx <- x[i] * (1 + 1.55 * rad); cy <- y[i] * (1 + 1.55 * rad)
      symbols(cx, cy, circles = rad * 0.75, inches = FALSE, add = TRUE, fg = COL_MUTED)
      text(x[i] * (1 + 3.4 * rad), y[i] * (1 + 3.4 * rad), lab, cex = 0.85, col = COL_MARK)
      next
    }
    dx <- x[j] - x[i]; dy <- y[j] - y[i]; len <- sqrt(dx^2 + dy^2)
    ux <- dx / len; uy <- dy / len
    # Forskyd pilen lidt til højre for retningen, så i -> j og j -> i ikke ligger oven i hinanden
    off <- if (P[j, i] > 1e-14) 0.06 else 0
    ox <- uy * off; oy <- -ux * off
    arrows(x[i] + ux * rad + ox, y[i] + uy * rad + oy, x[j] - ux * rad + ox, y[j] - uy * rad + oy,
           length = 0.09, col = COL_INK, lwd = 1.5)
    # Tallet står ved siden af pilen (til højre for retningen), ikke oven på den
    text(x[i] + dx * 0.4 + uy * (off + 0.11), y[i] + dy * 0.4 - ux * (off + 0.11), lab, cex = 0.85, col = COL_MARK)
  }
  symbols(x, y, circles = rep(rad, r), inches = FALSE, add = TRUE, bg = ifelse(st$recurrent, COL_FILL, "white"), fg = COL_INK, lwd = 2)
  text(x, y, states, font = 2, col = COL_MARK)
}
