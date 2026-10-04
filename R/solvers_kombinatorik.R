# Kapitel 2: Kombinatorik ---------------------------------------------------------

# De to spørgsmål fra noterne -> type. rakkefolge: betyder rækkefølgen noget? igen: må samme element vælges igen?
komb_type <- function(rakkefolge, igen) {
  if (rakkefolge == "ja") {
    if (igen == "ja") "ordnet_med" else "ordnet_uden"
  } else {
    if (igen == "ja") "uordnet_med" else "uordnet_uden"
  }
}

# Model, begrundelse og eksempel (eksemplerne er de samme som i noterne, afsnit "Hvilken formel?").
# Bruges i første trin og som linjen under valget i sidepanelet.
KOMB_INFO <- list(
  ordnet_med = list(name = "ordnet, med tilbagelægning", formula = "\\(n^k\\)", ref = "komb_ordnet_med",
    why = "Rækkefølgen betyder noget, og samme element kan vælges igen. Hver af de k pladser kan udfyldes på n måder (multiplikationsprincippet).",
    ex = "Fx pinkode med 4 cifre: n = 10, k = 4."),
  ordnet_uden = list(name = "ordnet, uden tilbagelægning", formula = "\\(\\frac{n!}{(n-k)!}\\)", ref = "komb_ordnet_uden",
    why = "Rækkefølgen betyder noget, og et element kan ikke vælges igen. Første plads har n muligheder, næste n − 1 osv. (k-permutationer).",
    ex = "Fx guld, sølv og bronze blandt 8 løbere: n = 8, k = 3."),
  uordnet_uden = list(name = "uordnet, uden tilbagelægning", formula = "\\(\\binom{n}{k}\\)", ref = "komb_uordnet_uden",
    why = "Rækkefølgen betyder ikke noget, og et element kan ikke vælges igen: antal delmængder med k elementer (binomialkoefficient).",
    ex = "Fx lottokupon med 7 tal ud af 36: n = 36, k = 7."),
  uordnet_med = list(name = "uordnet, med tilbagelægning", formula = "\\(\\binom{n+k-1}{k}\\)", ref = "komb_uordnet_med",
    why = "Rækkefølgen betyder ikke noget, og samme element kan vælges flere gange (kugler og streger: k kugler og n − 1 skillestreger).",
    ex = "Fx 5 is fra 3 smagsvarianter: n = 3, k = 5."),
  multinomial = list(name = "ordninger med gentagelser", formula = "\\(\\frac{n!}{n_1!\\, n_2! \\cdots}\\)", ref = "komb_multinom",
    why = "n elementer ordnes, hvor n₁ er ens af type 1, n₂ ens af type 2 osv. Bytter man om på ens elementer, får man samme ordning, så der divideres med hver gruppes fakultet.",
    ex = "Fx bogstaverne i MISSISSIPPI: 1, 4, 4, 2.")
)

komb_about <- function(type) {
  i <- KOMB_INFO[[type]]
  # Hårde mellemrum, så "k = 3" ikke knækker over to linjer
  sprintf("%s%s: %s. %s", toupper(substr(i$name, 1, 1)), substring(i$name, 2), i$formula,
          gsub(" = ", " = ", i$ex, fixed = TRUE))
}

# Spørgsmål som rækker: sandsynlighed ved optælling
KOMB_QUESTIONS <- list(
  prob = list(label = "P(A) = |A| / |S|", a = c("|A| =", "fx choose(4,2)*choose(48,3)"), b = c("|S| =", "fx choose(52,5)")),
  comp = list(label = "P(A) = 1 − |Aᶜ| / |S|, fx mindst én", a = c("|Aᶜ| =", "fx choose(48,5)"), b = c("|S| =", "fx choose(52,5)"))
)

# Eksakte heltal ------------------------------------------------------------------
# Antal regnes som produkt af primtalspotenser og ganges ud med store heltal (cifre i base 10^7),
# så fx 26!/17! vises som 1 133 836 704 000 og ikke som 1.13384 · 10^12.

KOMB_MAX_DIGITS <- 3000
BIG_BASE <- 1e7

primes_upto <- function(n) {
  if (n < 2) return(integer())
  is_p <- rep(TRUE, n)
  is_p[1] <- FALSE
  for (p in seq_len(floor(sqrt(n)))) if (p >= 2 && is_p[p]) is_p[seq(p * p, n, by = p)] <- FALSE
  which(is_p)
}

fact_exps <- function(n, primes) {
  vapply(primes, function(p) {
    e <- 0
    q <- p
    while (q <= n) {
      e <- e + n %/% q
      q <- q * p
    }
    e
  }, numeric(1))
}

int_exps <- function(n, primes) {
  vapply(primes, function(p) {
    e <- 0
    while (n %% p == 0) {
      n <- n %/% p
      e <- e + 1
    }
    e
  }, numeric(1))
}

big_mul <- function(d, m) {
  x <- d * m
  carry <- 0
  for (i in seq_along(x)) {
    t <- x[i] + carry
    x[i] <- t %% BIG_BASE
    carry <- t %/% BIG_BASE
  }
  while (carry > 0) {
    x <- c(x, carry %% BIG_BASE)
    carry <- carry %/% BIG_BASE
  }
  x
}

big_from_exps <- function(primes, e) {
  d <- 1
  for (j in seq_along(primes)) {
    left <- e[j]
    p <- primes[j]
    while (left > 0) {
      m <- p
      left <- left - 1
      while (left > 0 && m * p < 1e6) {
        m <- m * p
        left <- left - 1
      }
      d <- big_mul(d, m)
    }
  }
  paste0(d[length(d)], paste(sprintf("%07.0f", rev(d[-length(d)])), collapse = ""))
}

# Cifre grupperet tre og tre: "2598960" -> "2\\,598\\,960"
group_digits <- function(s, sep = "\\,") {
  n <- nchar(s)
  if (n <= 3) return(s)
  starts <- rev(seq(n - 2, 1, by = -3))
  if (starts[1] != 1) starts <- c(1, starts)
  ends <- c(starts[-1] - 1, n)
  paste(substring(s, starts, ends), collapse = sep)
}

# Eksakt antal som cifferstreng, eller NULL hvis tallet er for stort til at vise
komb_exact <- function(type, n, k, counts) {
  log10_val <- switch(type,
    ordnet_med = if (n == 0) 0 else k * log10(n),
    ordnet_uden = (lfactorial(n) - lfactorial(n - k)) / log(10),
    uordnet_uden = lchoose(n, k) / log(10),
    uordnet_med = if (n == 0) 0 else lchoose(n + k - 1, k) / log(10),
    multinomial = (lfactorial(sum(counts)) - sum(lfactorial(counts))) / log(10))
  if (log10_val > KOMB_MAX_DIGITS) return(NULL)
  if (type == "ordnet_med" && (n <= 1 || k == 0)) return(if (n == 0 && k > 0) "0" else "1")
  if (type == "uordnet_med" && n == 0) return(if (k == 0) "1" else "0")
  top <- switch(type, ordnet_med = n, ordnet_uden = n, uordnet_uden = n, uordnet_med = n + k - 1, multinomial = sum(counts))
  if (top > 1e6) return(NULL)
  pr <- primes_upto(top)
  if (!length(pr)) return("1")
  e <- switch(type,
    ordnet_med = k * int_exps(n, pr),
    ordnet_uden = fact_exps(n, pr) - fact_exps(n - k, pr),
    uordnet_uden = fact_exps(n, pr) - fact_exps(k, pr) - fact_exps(n - k, pr),
    uordnet_med = fact_exps(n + k - 1, pr) - fact_exps(k, pr) - fact_exps(n - 1, pr),
    multinomial = fact_exps(sum(counts), pr) - Reduce(`+`, lapply(counts, fact_exps, primes = pr)))
  big_from_exps(pr, e)
}

# Heltal som TeX: grupperede cifre, når de er kendt eksakt
count_tex <- function(x) {
  if (!is.finite(x) || abs(x) > 2^53 || x != round(x)) return(fmt(x))
  s <- group_digits(format(abs(x), scientific = FALSE, trim = TRUE))
  if (x < 0) paste0("-", s) else s
}

gcd_int <- function(a, b) {
  while (b != 0) {
    t <- b
    b <- a %% b
    a <- t
  }
  a
}

# Antal ---------------------------------------------------------------------------

solve_komb <- function(type, n = NULL, k = NULL, counts = NULL, questions = list()) {
  if (type == "multinomial") {
    if (any(counts < 0) || any(abs(counts - round(counts)) > 1e-9)) {
      stop("Antallene skal være ikke-negative heltal.", call. = FALSE)
    }
    counts <- round(counts)
  } else if (type %in% c("ordnet_uden", "uordnet_uden") && k > n) {
    stop("Uden tilbagelægning kan k ikke være større end n.", call. = FALSE)
  }
  N <- if (type == "multinomial") sum(counts) else NULL
  val <- switch(type,
    ordnet_med = n^k,
    ordnet_uden = exp(lfactorial(n) - lfactorial(n - k)),
    uordnet_uden = choose(n, k),
    uordnet_med = if (n == 0) as.numeric(k == 0) else choose(n + k - 1, k),
    multinomial = exp(lfactorial(N) - sum(lfactorial(counts))))
  if (val < 2^53) val <- round(val)

  digits <- komb_exact(type, n, k, counts)
  big <- is.null(digits) || nchar(digits) > 15
  v_tex <- if (is.null(digits)) fmt(val) else group_digits(digits)
  if (!is.null(digits) && nchar(digits) <= 15) val <- as.numeric(digits)

  info <- KOMB_INFO[[type]]
  model <- step(paste0("Model: ", info$name, ". ", info$why, " ", book_ref(info$ref)))
  m <- if (type == "uordnet_med") n + k - 1 else NULL

  label <- switch(type,
    ordnet_med = tpl("`n`^{`k`}", n = n, k = k),
    ordnet_uden = tpl("P_{`n`,`k`}", n = n, k = k),
    uordnet_uden = tpl("\\binom{`n`}{`k`}", n = n, k = k),
    uordnet_med = tpl("\\binom{`m`}{`k`}", m = m, k = k),
    multinomial = sprintf("\\binom{%s}{%s}", fmt(N), paste(fmt(counts), collapse = ",\\,")))

  formulas <- switch(type,
    ordnet_med = list("n^k = \\underbrace{n \\cdot n \\cdots n}_{k \\text{ gange}}",
                      tpl("`n`^{`k`} = `v`", n = n, k = k, v = v_tex)),
    ordnet_uden = {
      factors <- if (k == 0) "1" else if (k <= 7) paste(seq(n, n - k + 1), collapse = " \\cdot ") else
        sprintf("%s \\cdot %s \\cdots %s", n, n - 1, n - k + 1)
      list("P_{n,k} = \\frac{n!}{(n-k)!} = n(n-1)\\cdots(n-k+1)",
           tpl("P_{`n`,`k`} = \\frac{`n`!}{`d`!} = `f` = `v`", n = n, k = k, d = n - k, f = factors, v = v_tex))
    },
    uordnet_uden = list("\\binom{n}{k} = \\frac{n!}{k!\\,(n-k)!}",
                        tpl("\\binom{`n`}{`k`} = \\frac{`n`!}{`k`! \\cdot `d`!} = `v`", n = n, k = k, d = n - k, v = v_tex)),
    uordnet_med = list("\\binom{n+k-1}{k} = \\frac{(n+k-1)!}{k!\\,(n-1)!}",
                       tpl("\\binom{`n` + `k` - 1}{`k`} = \\binom{`m`}{`k`} = `v`", n = n, k = k, m = m, v = v_tex)),
    multinomial = list("\\binom{n}{n_1,\\, n_2,\\, \\ldots,\\, n_r} = \\frac{n!}{n_1!\\, n_2! \\cdots n_r!}",
                       tpl("\\binom{`N`}{`c`} = \\frac{`N`!}{`den`} = `v`", N = N, c = paste(fmt(counts), collapse = ",\\,"),
                           den = paste(paste0(fmt(counts), "!"), collapse = " \\cdot "), v = v_tex)))

  code <- switch(type,
    ordnet_med = sprintf("%s^%s", n, k),
    ordnet_uden = if (k == 0) "1" else sprintf("prod(%s:%s)", n - k + 1, n),
    uordnet_uden = sprintf("choose(%s, %s)", n, k),
    uordnet_med = sprintf("choose(%s + %s - 1, %s)", n, k, k),
    multinomial = sprintf("factorial(%s) / prod(factorial(c(%s)))", N, paste(counts, collapse = ", ")))

  notes <- if (val > 2^53) list(paste(
    "R regner med ca. 16 cifre, så R-koden giver et afrundet tal, når antallet er over 9 · 10¹⁵.",
    if (is.null(digits)) "Tallet er også for stort til at blive vist eksakt her." else
      "Det eksakte heltal ovenfor er regnet ud med primfaktorer."))

  res <- new_result(
    list(answer(label, val, exact_tex = v_tex, approx = big)),
    c(list(model), lapply(formulas, function(f) step(NULL, f))),
    code = code, notes = notes)

  if (length(questions)) res <- komb_add_questions(res, questions)
  res
}

# Sandsynlighed ved optælling ------------------------------------------------------

# Antal skrevet som udtryk, fx choose(4,2)*choose(48,3). Antal er heltal, så komma skiller
# altid argumenter (parse_num ville læse "4,2" som decimaltallet 4.2).
parse_count <- function(text, what) {
  e <- tryCatch(parse_safe(text %||% ""), error = function(err) {
    msg <- conditionMessage(err)
    if (startsWith(msg, "Ukendt navn") || msg == "Feltet er tomt.") msg <- paste(msg, "Skriv et antal, fx 10 eller choose(52,5).")
    stop(sprintf("%s: %s", what, msg), call. = FALSE)
  })
  v <- eval(e, baseenv())
  if (!is.numeric(v) || length(v) != 1 || is.na(v)) stop(sprintf("%s skal være ét tal.", what), call. = FALSE)
  v
}

komb_add_questions <- function(res, questions) {
  # Korte svarnavne, så de ikke knækker i gitteret. Nummer kun når der er flere spørgsmål.
  base <- rep("P(A)", length(questions))
  first <- TRUE
  for (i in seq_along(questions)) {
    q <- questions[[i]]
    comp <- identical(q$type, "comp")
    a_name <- if (comp) "|Aᶜ|" else "|A|"
    a_tex <- if (comp) "|A^c|" else "|A|"
    A <- parse_count(q$a, a_name)
    S <- parse_count(q$b, "|S|")
    for (x in list(list(A, a_name), list(S, "|S|"))) {
      if (x[[1]] < 0 || abs(x[[1]] - round(x[[1]])) > 1e-9) {
        stop(sprintf("%s skal være et antal (et helt tal, mindst 0).", x[[2]]), call. = FALSE)
      }
    }
    if (S == 0) stop("|S| kan ikke være 0.", call. = FALSE)
    if (A > S) stop(sprintf("%s kan ikke være større end |S|.", a_name), call. = FALSE)
    A <- round(A)
    S <- round(S)
    num <- if (comp) S - A else A
    p <- num / S
    lbl <- base[i]
    if (sum(base == lbl) > 1) lbl <- sprintf("%s_{%d}", lbl, i)

    frac <- if (S <= 2^53) {
      g <- gcd_int(num, S)
      if (S / g == 1) count_tex(num / g) else sprintf("\\frac{%s}{%s}", count_tex(num / g), count_tex(S / g))
    } else NULL

    expr_line <- function(name, txt, v) {
      t <- to_tex(trimws(txt))
      if (identical(t, count_tex(v)) || identical(t, fmt(v))) sprintf("%s = %s", name, count_tex(v)) else
        sprintf("%s = %s = %s", name, t, count_tex(v))
    }

    steps <- list()
    if (first) {
      steps <- c(steps, list(step(paste(
        "Alle udfald er lige sandsynlige, så sandsynligheden er gunstige delt med mulige.",
        "Tæl tæller og nævner på samme måde: begge ordnet eller begge uordnet.", book_ref("lige")),
        "P(A) = \\frac{|A|}{|S|}")))
      first <- FALSE
    }
    if (comp) steps <- c(steps, list(step(
      "Det modsatte er lettere at tælle, fx A = mindst én og Aᶜ = ingen. Tæl Aᶜ og træk fra 1.",
      "P(A) = 1 - P(A^c) = 1 - \\frac{|A^c|}{|S|}")))
    steps <- c(steps, list(
      step(NULL, expr_line(a_tex, q$a, A)),
      step(NULL, expr_line("|S|", q$b, S))))
    rhs <- if (comp) sprintf("1 - \\frac{%s}{%s}", count_tex(A), count_tex(S)) else sprintf("\\frac{%s}{%s}", count_tex(A), count_tex(S))
    steps <- c(steps, list(step(NULL, paste0(lbl, " = ", rhs,
      if (!is.null(frac) && !identical(frac, rhs)) paste0(" = ", frac) else "",
      if (!isTRUE(all.equal(signif(p, DIGITS), p, tolerance = 1e-14))) paste0(" \\approx ", fmt(p)) else if (is.null(frac)) paste0(" = ", fmt(p)) else ""))))

    res$answers <- c(res$answers, list(answer(lbl, p, exact_tex = frac)))
    res$steps <- c(res$steps, steps)
    res$code <- c(res$code, if (comp) sprintf("1 - (%s) / (%s)", q$a, q$b) else sprintf("(%s) / (%s)", q$a, q$b))
  }
  res$main <- 0
  res
}
