# Kapitel 4: Egen tæthed og transformationer ---------------------------------------
#
# consts: parametre skrevet som navne i udtrykkene (fx lambda = 2). Formlerne vises med
# symbolet, og tallene regnes med testværdien, så et symbolsk svar kan tjekkes.

integ <- function(f, lo, hi) {
  r <- tryCatch(integrate(f, lo, hi, subdivisions = 2000L, rel.tol = 1e-10),
                error = function(e) stop(sprintf("Integralet kunne ikke beregnes numerisk (%s).", conditionMessage(e)), call. = FALSE))
  r$value
}

# Momenter kan være uendelige, fx E[Y] for Y = 1 + 1/X. Så vises ∞ i stedet for en fejl.
# Langt ude i halen kan g(x)·f(x) give Inf·0 = NaN (fx e^{2x}·3e^{-3x}); de punkter tæller som 0.
integ_or_inf <- function(f, lo, hi) {
  h <- function(x) { v <- f(x); v[is.nan(v)] <- 0; v }
  tryCatch(integ(h, lo, hi), error = function(e) Inf)
}

bounds_tex <- function(lo, hi) c(fmt(lo), fmt(hi))

consts_tex <- function(consts) {
  paste(vapply(names(consts), function(n) paste(to_tex(as.symbol(n)), "=", fmt(consts[[n]])), ""), collapse = ",\\ ")
}

consts_step <- function(consts) {
  if (!length(consts)) return(list())
  list(step("Parametrene står som symboler i formlerne. Tallene er regnet med testværdierne, så du kan tjekke et symbolsk svar ved at indsætte dem:",
            consts_tex(consts)))
}

# Byg tætheden: finder c hvis udtrykket indeholder c
build_density <- function(f_expr, lo, hi, consts = list()) {
  if (lo >= hi) stop("Nedre grænse skal være mindre end øvre grænse.", call. = FALSE)
  has_c <- expr_has_var(f_expr, "c")
  f1 <- make_fun(f_expr, "x", c(list(c = 1), consts))
  steps <- list()
  cval <- NULL
  b <- bounds_tex(lo, hi)
  ftex <- to_tex(str2lang(f_expr))
  if (has_c) {
    f2 <- make_fun(f_expr, "x", c(list(c = 2), consts))
    probe <- seq(if (is.finite(lo)) lo else -5, if (is.finite(hi)) hi else 5, length.out = 7)[2:6]
    if (max(abs(f2(probe) - 2 * f1(probe))) > 1e-9 * max(1, abs(f1(probe)))) {
      stop("c skal indgå som en konstant faktor, fx c*x^2.", call. = FALSE)
    }
    I <- integ(f1, lo, hi)
    if (I <= 0) stop("Integralet af udtrykket (med c = 1) er ikke positivt.", call. = FALSE)
    cval <- 1 / I
    steps <- c(steps, list(step("En tæthed skal integrere til 1. Sæt c uden for integralet og løs:",
      tpl("\\int_{`lo`}^{`hi`} `f` \\,dx = c \\cdot `I` = 1 \\;\\Rightarrow\\; c = \\frac{1}{`I`} = `c`",
          lo = b[1], hi = b[2], f = ftex, I = I, c = cval))))
  }
  f <- make_fun(f_expr, "x", c(list(c = if (is.null(cval)) 1 else cval), consts))
  fs <- function(x) ifelse(x >= lo & x <= hi, f(x), 0)
  grid <- seq(if (is.finite(lo)) lo else -50, if (is.finite(hi)) hi else 50, length.out = 2001)
  if (any(f(grid) < -1e-10, na.rm = TRUE)) stop("Tætheden er negativ et sted i intervallet. En tæthed skal være ≥ 0.", call. = FALSE)
  tot <- integ(f, lo, hi)
  if (abs(tot - 1) > 1e-6) {
    stop(sprintf("Tætheden integrerer til %s, ikke 1. Skriv en konstant c i udtrykket, hvis den skal findes.", fmt_txt(tot)), call. = FALSE)
  }
  list(f = f, fs = fs, cval = cval, steps = steps, lo = lo, hi = hi, ftex = ftex, b = b, f_expr = f_expr)
}

find_quantile <- function(Fn, u, lo, hi) {
  L <- if (is.finite(lo)) lo else { l <- -1; while (Fn(l) > u) l <- l * 2; l }
  H <- if (is.finite(hi)) hi else { h <- 1; while (Fn(h) < u) h <- h * 2; h }
  uniroot(function(z) Fn(z) - u, c(L, H), tol = 1e-10)$root
}

# Hændelse i x som tekst til mellemregningerne: {x : x > 1/2} = (1/2, 1)
event_tex <- function(expr, iv) {
  sprintf("\\{x : %s\\} = %s", to_tex(str2lang(expr)), intervals_tex(iv))
}

# questions: liste af list(type, a, b) som i kapitel 3. Typerne er
#   "point": F(x) i x = a        "interval": P(a < X < b)     "quantile": fraktil q = a
#   "eg": E[g(X)] og Var(g(X))   "prob": P(A)                  "cond": P(A | B)
# Uden questions bruges de gamle argumenter x0, a, b, q, g_expr, event_expr og cond_expr.
solve_custom_cont <- function(f_expr, lo, hi, x0 = NA, a = NA, b = NA, q = NA, g_expr = "",
                              event_expr = "", cond_expr = "", consts = list(), check_expr = "",
                              questions = NULL) {
  # Spørgsmålene om et punkt, et interval og en fraktil bruger de samme beregninger som før
  numq <- function(s, what) if (is.null(s) || !nzchar(trimws(s))) NA else parse_num_c(s, what, consts)
  extra_q <- list()
  for (qq in questions %||% list()) {
    switch(qq$type,
      point = if (is.na(x0)) x0 <- numq(qq$a, "x"),
      interval = if (is.na(a)) { a <- numq(qq$a, "a"); b <- numq(qq$b, "b") },
      quantile = if (is.na(q)) q <- numq(qq$a, "q"),
      extra_q <- c(extra_q, list(qq)))
  }
  dens <- build_density(f_expr, lo, hi, consts)
  f <- dens$f; B <- dens$b
  steps <- c(consts_step(consts), dens$steps)
  Fn <- function(t) if (t <= lo) 0 else integ(f, lo, min(t, hi))

  EX <- integ_or_inf(function(x) x * f(x), lo, hi)
  EX2 <- integ_or_inf(function(x) x^2 * f(x), lo, hi)
  V <- if (is.finite(EX) && is.finite(EX2)) EX2 - EX^2 else Inf
  steps <- c(steps, list(
    step(paste("Middelværdi", book_ref("kont_forv")) |> paste0(":"), tpl("E[X] = \\int_{`lo`}^{`hi`} x \\cdot f_X(x)\\,dx = \\int_{`lo`}^{`hi`} x \\cdot `f` \\,dx = `v`",
                             lo = B[1], hi = B[2], f = if (is.null(dens$cval)) dens$ftex else sub("\\bc\\b", fmt(dens$cval), dens$ftex), v = EX)),
    step("Andet moment:", tpl("E[X^2] = \\int_{`lo`}^{`hi`} x^2 f_X(x)\\,dx = `v`", lo = B[1], hi = B[2], v = EX2)),
    step("Varians. Definitionen \\(\\operatorname{Var}(X) = E[(X - \\mu_X)^2]\\) omskrives til genvejsformlen:",
         tpl("\\operatorname{Var}(X) = E\\big[(X - \\mu_X)^2\\big] = E[X^2] - (E[X])^2 = `a` - `b`^2 = `v`, \\quad \\sigma = `s`",
                                             a = EX2, b = fmtp(EX), v = V, s = sqrt(max(V, 0))))
  ))
  answers <- list()
  if (!is.null(dens$cval)) answers <- c(answers, list(answer("c", dens$cval)))
  answers <- c(answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", V),
                             answer("\\sigma_X", sqrt(max(V, 0)), exact = FALSE)))
  cdef <- if (is.null(dens$cval)) "" else sprintf(", c = %s", rnum(dens$cval))
  pdef <- if (length(consts)) paste0(", ", paste(sprintf("%s = %s", names(consts), rnum(unlist(consts))), collapse = ", ")) else ""
  code <- c(sprintf("f <- function(x%s%s) %s", cdef, pdef, f_expr),
            sprintf("lo <- %s; hi <- %s", rnum(lo), rnum(hi)))
  if (!is.null(dens$cval)) code <- c(code, sprintf("# c fundet som 1 / integrate(function(x) f(x, c = 1), lo, hi)$value"))
  code <- c(code, "EX  <- integrate(function(x) x * f(x), lo, hi)$value",
            "EX2 <- integrate(function(x) x^2 * f(x), lo, hi)$value", "VarX <- EX2 - EX^2")

  # Fordelingsfunktionen som formel: genkend en standardfordeling eller et polynomium
  rec <- if (!length(consts) && is.finite(V)) recognize_density(f, lo, hi, EX, V) else NULL
  if (!is.null(rec)) {
    steps <- c(steps, list(
      step(paste("Genkend fordelingen:", rec$why, "(Fundet ved at sammenligne tætheden med standardfordelingerne i 25 punkter.)"),
           paste0(if (!is.null(rec$f_tex)) paste0("f_X(x) = ", rec$f_tex, " \\;\\Rightarrow\\; ") else "X \\sim ", rec$name)),
      step("Fordelingsfunktionen er derfor:", paste0("F_X(x) = ", rec$F_tex))
    ))
    if (!is.null(rec$r_code)) code <- c(code, sprintf("# X ~ %s, så F(x) er: %s", gsub("\\\\text\\{|\\}|\\\\", "", rec$name), rec$r_code))
  } else {
    rows <- list(c(tpl("\\int_{`lo`}^{x} f_X(t)\\,dt", lo = B[1]),
                   if (is.finite(hi)) tpl("`lo` \\le x < `hi`", lo = B[1], hi = B[2]) else tpl("x \\ge `lo`", lo = B[1])))
    if (is.finite(lo)) rows <- c(list(c("0", tpl("x < `lo`", lo = B[1]))), rows)
    if (is.finite(hi)) rows <- c(rows, list(c("1", tpl("x \\ge `hi`", hi = B[2]))))
    steps <- c(steps, list(step(
      "Fordelingsfunktionen er integralet af tætheden op til x. Tætheden ligner ikke en standardfordeling, så integralet må løses i hånden. Tabellen nedenfor giver værdier til at tjekke svaret med.",
      paste0("F_X(x) = ", cases_tex(rows)))))
  }

  if (!is.na(x0)) {
    v <- Fn(x0)
    steps <- c(steps, list(step("Fordelingsfunktionen i \\(x\\):", tpl("F_X(`x`) = P(X \\le `x`) = \\int_{`lo`}^{`x`} f_X(t)\\,dt = `v`", x = x0, lo = B[1], v = v))))
    answers <- c(answers, list(answer(tpl("F_X(`x`)", x = x0), v)))
    code <- c(code, sprintf("integrate(f, lo, %s)$value   # F(%s)", rnum(x0), rnum(x0)))
  }
  if (!is.na(a) && !is.na(b)) {
    if (a > b) stop("a skal være mindre end b.", call. = FALSE)
    v <- integ(f, max(a, lo), min(b, hi))
    if (max(a, lo) >= min(b, hi)) v <- 0
    steps <- c(steps, list(step("Sandsynlighed for et interval = arealet under tætheden:", tpl("P(`a` < X < `b`) = \\int_{`a`}^{`b`} f_X(x)\\,dx = `v`", a = a, b = b, v = v))))
    ex <- if (!is.null(rec) && is.function(rec$interval) && v > 0) rec$interval(a, b)
    if (!is.null(ex)) steps <- c(steps, list(step("Med fordelingsfunktionen fra før, på eksakt form:", ex$step)))
    answers <- c(answers, list(answer(tpl("P(`a` < X < `b`)", a = a, b = b), v, exact_tex = ex$tex)))
    code <- c(code, sprintf("integrate(f, %s, %s)$value", rnum(max(a, lo)), rnum(min(b, hi))))
  }
  if (!is.na(q)) {
    if (q <= 0 || q >= 1) stop("q skal ligge strengt mellem 0 og 1.", call. = FALSE)
    v <- find_quantile(Fn, q, lo, hi)
    steps <- c(steps, list(step(if (q == 0.5) paste("En median \\(m\\) opfylder \\(P(X \\le m) \\ge \\tfrac12\\) og \\(P(X \\ge m) \\ge \\tfrac12\\)", sheet_ref("median"),
                                                     "For en kontinuert variabel betyder det, at \\(m\\) løser \\(F(m) = 1/2\\):") else "Fraktilen løser \\(F(x) = q\\):",
                                tpl("\\int_{`lo`}^{x} f_X(t)\\,dt = `q` \\;\\Rightarrow\\; x = `v`", lo = B[1], q = q, v = v))))
    answers <- c(answers, list(answer(if (q == 0.5) "\\text{median}" else tpl("x_{`q`}", q = q), v, exact = FALSE)))
    code <- c(code, sprintf("uniroot(function(x) integrate(f, lo, x)$value - %s, c(lo, hi))$root", rnum(q)))
  }
  if (nzchar(trimws(g_expr))) {
    g <- make_fun(g_expr, "x", consts)
    EG <- integ(function(x) g(x) * f(x), lo, hi)
    steps <- c(steps, list(step("LOTUS: \\(E[g(X)] = \\int g(x) f(x)\\,dx\\) (uden først at finde fordelingen af \\(g(X)\\)):",
                                tpl("E[`g`] = \\int_{`lo`}^{`hi`} `g` \\cdot f_X(x)\\,dx = `v`",
                                    g = to_tex(str2lang(g_expr)), lo = B[1], hi = B[2], v = EG))))
    answers <- c(answers, list(answer("E[g(X)]", EG)))
    code <- c(code, sprintf("integrate(function(x) (%s) * f(x), lo, hi)$value", g_expr))
  }

  # Hændelse A og betingelse B, skrevet som betingelser i x
  has_A <- nzchar(trimws(event_expr)); has_B <- nzchar(trimws(cond_expr))
  if (has_A || has_B) {
    IA <- if (has_A) event_intervals(event_expr, lo, hi, consts)
    IB <- if (has_B) event_intervals(cond_expr, lo, hi, consts)
    if (has_A) {
      pA <- integ_intervals(f, IA)
      steps <- c(steps, list(step("Hændelsen A som et område på x-aksen, og sandsynligheden som arealet over det:",
                                  paste0("A = ", event_tex(event_expr, IA), ", \\quad P(A) = `v`") |> tpl(v = pA))))
      answers <- c(answers, list(answer("P(A)", pA)))
    }
    if (has_B) {
      pB <- integ_intervals(f, IB)
      if (pB <= 0) stop("P(B) = 0, så der kan ikke betinges på B.", call. = FALSE)
      steps <- c(steps, list(step("Betingelsen \\(B\\):", paste0("B = ", event_tex(cond_expr, IB), ", \\quad P(B) = `v`") |> tpl(v = pB))))
      answers <- c(answers, list(answer("P(B)", pB)))
      if (has_A) {
        IAB <- intersect_intervals(IA, IB)
        pAB <- integ_intervals(f, IAB)
        v <- pAB / pB
        steps <- c(steps, list(
          step("Snittet \\(A \\cap B\\):", tpl("A \\cap B = `iv`, \\quad P(A \\cap B) = `v`", iv = intervals_tex(IAB), v = pAB)),
          step("Definitionen af betinget sandsynlighed:",
               tpl("P(A \\mid B) = \\frac{P(A \\cap B)}{P(B)} = \\frac{`n`}{`d`} = `v`", n = pAB, d = pB, v = v))))
        answers <- c(answers, list(answer("P(A \\mid B)", v)))
      }
      EXB <- integ_intervals(function(x) x * f(x), IB) / pB
      steps <- c(steps, list(step("Betinget middelværdi: brug den betingede tæthed \\(f(x)/P(B)\\) på \\(B\\):",
                                  tpl("E[X \\mid B] = \\frac{1}{P(B)} \\int_B x f_X(x)\\,dx = `v`", v = EXB))))
      answers <- c(answers, list(answer("E[X \\mid B]", EXB)))
    }
  }

  # Spørgsmål som rækker: E[g(X)], P(A) og P(A | B), med brugerens udtryk i svarnavnet
  empty <- function(s) is.null(s) || !nzchar(trimws(s))
  for (qq in extra_q) {
    if (empty(qq$a)) next
    if (qq$type == "eg") {
      g <- make_fun(qq$a, "x", consts)
      EG <- integ_or_inf(function(x) g(x) * f(x), lo, hi)
      EG2 <- integ_or_inf(function(x) g(x)^2 * f(x), lo, hi)
      VG <- if (is.finite(EG) && is.finite(EG2)) EG2 - EG^2 else Inf
      gT <- var_tex(qq$a)
      steps <- c(steps, list(
        step(paste("LOTUS", book_ref("kont_forv"), "Integrér \\(g(x) f(x)\\). Man behøver ikke først finde fordelingen af \\(g(X)\\):"),
             tpl("E[`g`] = \\int_{`lo`}^{`hi`} `gx` \\cdot f_X(x)\\,dx = `v`", g = gT, gx = to_tex(str2lang(qq$a)), lo = B[1], hi = B[2], v = EG)),
        step(NULL, tpl("\\operatorname{Var}(`g`) = E[(`g`)^2] - (E[`g`])^2 = `v`", g = gT, v = VG))))
      answers <- c(answers, list(answer(sprintf("E[%s]", gT), EG), answer(sprintf("\\operatorname{Var}(%s)", gT), VG)))
      code <- c(code, sprintf("integrate(function(x) (%s) * f(x), lo, hi)$value   # E[g(X)]", qq$a))
    } else if (qq$type == "prob") {
      IA <- event_intervals(qq$a, lo, hi, consts)
      pA <- integ_intervals(f, IA)
      steps <- c(steps, list(step("Hændelsen som et område på x-aksen. Sandsynligheden er arealet under tætheden over området:",
                                  paste0(event_tex(qq$a, IA), ", \\quad P(", var_tex(qq$a), ") = `v`") |> tpl(v = pA))))
      answers <- c(answers, list(answer(sprintf("P(%s)", var_tex(qq$a)), pA)))
    } else if (qq$type == "cond") {
      if (empty(qq$b)) next
      IA <- event_intervals(qq$a, lo, hi, consts); IB <- event_intervals(qq$b, lo, hi, consts)
      pB <- integ_intervals(f, IB)
      if (pB <= 0) stop("P(B) = 0, så der kan ikke betinges på B.", call. = FALSE)
      pAB <- integ_intervals(f, intersect_intervals(IA, IB))
      At <- var_tex(qq$a); Bt <- var_tex(qq$b)
      steps <- c(steps, list(step(paste("Betinget sandsynlighed", book_ref("betinget"), "Arealet over både \\(A\\) og \\(B\\) delt med arealet over \\(B\\):"),
        tpl("P(`A` \\mid `B`) = \\frac{P(`A`,\\ `B`)}{P(`B`)} = \\frac{`n`}{`d`} = `v`", A = At, B = Bt, n = pAB, d = pB, v = pAB / pB))))
      answers <- c(answers, list(answer(sprintf("P(%s \\mid %s)", At, Bt), pAB / pB)))
    }
  }

  xs_all <- NULL
  plo <- if (is.finite(lo)) lo else find_quantile(Fn, 0.001, lo, hi)
  phi <- if (is.finite(hi)) hi else find_quantile(Fn, 0.999, lo, hi)
  xs <- seq(plo, phi, length.out = 400)
  # Formlen for F står sidst, så de numeriske svar beholder deres plads
  if (!is.null(rec)) answers <- c(answers, list(answer("F_X(x)", rec$F_tex)))

  # Tjek af et symbolsk svar: udtrykket regnes med testværdierne og sammenlignes med svarene
  if (nzchar(trimws(check_expr))) {
    cv <- make_fun(check_expr, "x", consts)(0)
    nums <- Filter(function(a) is.numeric(a$value), answers)
    hit <- Filter(function(a) abs(a$value - cv) <= 1e-6 * max(1, abs(cv)), nums)
    steps <- c(steps, list(step(
      if (length(hit)) sprintf("Dit udtryk giver samme tal som %s. Det passer.", paste(vapply(hit, function(a) sprintf("\\(%s\\)", a$label), ""), collapse = " og "))
      else "Dit udtryk matcher ikke nogen af svarene ovenfor med disse testværdier. Tjek regningen, eller prøv med andre testværdier.",
      tpl("`e` = `v`", e = to_tex(str2lang(check_expr)), v = cv))))
    answers <- c(answers, list(answer("\\text{dit udtryk}", cv, exact = FALSE)))
  }

  # Uden genkendelse: en tabel med F(x) til at tjekke en håndregning
  tab <- NULL
  if (is.null(rec)) {
    tx <- pretty(c(plo, phi), 10)
    tx <- tx[tx >= plo & tx <= phi]
    tab <- data.frame(check.names = FALSE, x = tx, "F(x) = P(X ≤ x)" = vapply(tx, Fn, numeric(1)))
  }
  has_ab <- !is.na(a) && !is.na(b)
  marks <- list(
    if (!is.na(x0)) list(x = x0, y0 = 0, y1 = Fn(x0)),
    if (has_ab) list(x = min(b, phi), y0 = Fn(a), y1 = Fn(b))
  )

  res <- new_result(answers, steps, code = code, table = tab,
    plot_caption = c(
      "<b>Venstre: tæthedsfunktionen (PDF)</b> \\(f(x)\\) med den fundne konstant indsat. Hele arealet under kurven er 1.",
      "<b>Højre: fordelingsfunktionen (CDF)</b> \\(F(x) = P(X \\le x)\\), arealet til venstre for x. Den stiger fra 0 til 1.",
      if (has_ab) sprintf("Det skraverede areal og den tykke sorte streg er begge \\(P(%s < X < %s) = F(%s) - F(%s)\\).",
                          fmt_txt(a), fmt_txt(b), fmt_txt(b), fmt_txt(a)),
      if (!is.na(x0)) sprintf("Den tykke sorte streg fra 0 viser \\(F(%s)\\) som en højde.", fmt_txt(x0))),
    plot = function() {
      par(mfrow = c(1, 2))
      y <- f(xs)
      plot(xs, y, type = "l", lwd = 2, col = COL_INK, xlab = "x", ylab = "f(x)", bty = "l", las = 1,
           ylim = c(0, max(y[is.finite(y)]) * 1.08))
      if (has_ab) {
        l2 <- max(a, plo); h2 <- min(b, phi)
        if (h2 > l2) { xx <- seq(l2, h2, length.out = 200)
          polygon(c(l2, xx, h2), c(0, f(xx), 0), col = COL_FILL, border = NA); lines(xs, y, lwd = 2, col = COL_INK) }
      }
      abline(h = 0, col = COL_GRID)

      xc <- seq(plo, phi, length.out = 80)
      plot(xc, vapply(xc, Fn, numeric(1)), type = "l", lwd = 2, col = COL_INK, ylim = c(0, 1),
           xlab = "x", ylab = "F(x) = P(X ≤ x)", bty = "l", las = 1)
      abline(h = c(0, 1), col = COL_GRID)
      draw_cdf_marks(marks)
    })
  res$recognized <- rec$key
  res$main <- 0
  res
}

# Fordelingen givet som CDF: differentiér symbolsk med D() og løs som en tæthed
solve_custom_cont_cdf <- function(F_expr, lo, hi, ..., consts = list()) {
  Fl <- tryCatch(str2lang(F_expr), error = function(e) stop("Kan ikke læse F(x).", call. = FALSE))
  parse_safe(F_expr, c("x", names(consts)))
  dF <- tryCatch(D(Fl, "x"), error = function(e)
    stop("F(x) kan ikke differentieres symbolsk. Brug kun +, -, *, /, ^, exp, log, sqrt, sin og cos.", call. = FALSE))
  f_expr <- paste(deparse(dF, width.cutoff = 500), collapse = "")
  Ffun <- make_fun(F_expr, "x", consts)
  ends <- c(if (is.finite(lo)) lo else -1e8, if (is.finite(hi)) hi else 1e8)
  Fe <- suppressWarnings(Ffun(ends))
  warn <- NULL
  if (!all(is.finite(Fe)) || abs(Fe[1]) > 1e-4 || abs(Fe[2] - 1) > 1e-4) {
    warn <- sprintf("Tjek: F(%s) = %s og F(%s) = %s. En fordelingsfunktion skal gå fra 0 til 1 på R_X.",
                    fmt_txt(lo), fmt_txt(Fe[1]), fmt_txt(hi), fmt_txt(Fe[2]))
  }
  res <- solve_custom_cont(f_expr, lo, hi, ..., consts = consts)
  pre <- list(
    step("Fordelingen er givet ved sin CDF. Tætheden er den afledte (differentiér med sædvanlige regler):",
         sprintf("f_X(x) = F_X'(x) = \\frac{d}{dx}\\left(%s\\right) = %s", to_tex(Fl), to_tex(dF)))
  )
  res$steps <- c(pre, res$steps)
  res$answers <- c(res$answers, list(answer("f_X(x)", pdf_cases(to_tex(dF), lo, hi, "x"))))
  res$notes <- c(res$notes, warn)
  res$code <- c(sprintf("dF <- D(quote(%s), \"x\")   # f(x) = %s", F_expr, f_expr), res$code)
  res
}

# Transformation Y = g(X) -----------------------------------------------------------
# g deles op i monotone stykker. På hvert stykke findes den inverse h (numerisk, eller
# symbolsk hvis den er givet), og f_Y(y) = Σ f_X(h(y)) / |g'(h(y))|. Resultatet tilpasses
# derefter en pæn lukket form og sammenlignes med standardfordelingerne.

# Tal som tekst med ∞ i stedet for Inf
txt_inf <- function(v) if (is.infinite(v)) (if (v > 0) "∞" else "−∞") else fmt_txt(v)

# Tal som TeX, som eksakt brøk når det er muligt (1/6 i stedet for 0.166667)
val_tex <- function(v) {
  fr <- if (is.finite(v)) frac_tex(v)
  if (is.null(fr)) fmt(v) else fr
}

# g'(x): symbolsk med D() hvis muligt, ellers numerisk
deriv_fun <- function(g_expr, g, consts = list()) {
  dg <- tryCatch(D(str2lang(g_expr), "x"), error = function(e) NULL)
  if (!is.null(dg)) {
    return(list(expr = dg, f = function(x) {
      env <- list2env(c(list(x = x), consts), parent = baseenv()); r <- eval(dg, env)
      if (length(r) == 1) rep(r, length(x)) else r
    }))
  }
  list(expr = NULL, f = function(x) { h <- 1e-6 * pmax(1, abs(x)); (g(x + h) - g(x - h)) / (2 * h) })
}

# Del [L, H] i stykker hvor g er monoton
monotone_pieces <- function(g, dgf, L, H) {
  xg <- seq(L, H, length.out = 4001)
  gv <- g(xg)
  d <- sign(diff(gv))
  d[d == 0] <- NA
  # fyld flade/ukendte punkter med nabofortegn
  for (i in seq_along(d)) if (is.na(d[i]) && i > 1) d[i] <- d[i - 1]
  if (all(is.na(d))) stop("g er konstant på intervallet.", call. = FALSE)
  d[is.na(d)] <- d[which(!is.na(d))[1]]
  turns <- which(diff(d) != 0)
  cuts <- vapply(turns, function(i) {
    a <- xg[i]; b <- xg[i + 2]
    r <- tryCatch(uniroot(dgf, c(a, b), tol = 1e-12)$root, error = function(e) xg[i + 1])
    r
  }, numeric(1))
  br <- c(L, cuts, H)
  lapply(seq_len(length(br) - 1), function(i) {
    a <- br[i]; b <- br[i + 1]
    list(a = a, b = b, incr = g(a + 0.75 * (b - a)) > g(a + 0.25 * (b - a)))
  })
}

solve_transform <- function(f_expr, lo, hi, g_expr, h_expr = "", y0 = NA, consts = list()) {
  # Navne som lambda får selv en testværdi, så man ikke skal huske feltet "Symbolske parametre"
  consts <- auto_consts(c(f_expr, g_expr, h_expr), consts)
  auto <- attr(consts, "auto")
  dens <- build_density(f_expr, lo, hi, consts)
  f <- dens$f; B <- dens$b
  g <- make_fun(g_expr, "x", consts)
  gl <- str2lang(g_expr)
  gtex <- to_tex(gl)
  # Parentes om g i LOTUS, når g er en sum: (e^{2x} - 1) · f_X(x), ikke e^{2x} - 1 · f_X(x)
  gtex_f <- if (is_fn(strip_paren(gl), "+") || is_fn(strip_paren(gl), "-")) paste0("\\left(", gtex, "\\right)") else gtex
  steps <- c(consts_step(consts), dens$steps)
  EY <- integ_or_inf(function(x) g(x) * f(x), lo, hi)
  EY2 <- integ_or_inf(function(x) g(x)^2 * f(x), lo, hi)
  VY <- if (is.finite(EY) && is.finite(EY2)) EY2 - EY^2 else Inf
  lotus_steps <- list(
    step(paste("Valgfri kontrol med LOTUS (kræver ikke fordelingen af \\(Y\\))", book_ref("kont_forv")) |> paste0(":"),
         tpl("E[Y] = \\int_{`lo`}^{`hi`} `g` \\cdot f_X(x)\\,dx = `v`", lo = B[1], hi = B[2], g = gtex_f, v = val_tex(EY))),
    step(NULL, tpl("E[Y^2] = \\int g(x)^2 f_X(x)\\,dx = `a`, \\quad \\operatorname{Var}(Y) = E[Y^2] - E[Y]^2 = `a` - \\left(`b`\\right)^2 = `v`",
                   a = val_tex(EY2), b = val_tex(EY), v = val_tex(VY)))
  )
  answers <- list(answer("E[Y]", EY), answer("\\operatorname{Var}(Y)", VY))
  fdef <- if (is.null(dens$cval)) f_expr else sprintf("(function(c) %s)(%s)", f_expr, rnum(dens$cval))
  code <- c(sprintf("f <- function(x) %s   # på [%s, %s]", fdef, rnum(lo), rnum(hi)),
            sprintf("g <- function(x) %s", g_expr),
            sprintf("integrate(function(x) g(x) * f(x), %s, %s)$value   # E[Y]", rnum(lo), rnum(hi)))

  # Effektivt x-interval (uendelige ender skæres, hvor X næsten aldrig kommer)
  FX <- function(t) if (t <= lo) 0 else integ(f, lo, min(t, hi))
  L <- if (is.finite(lo)) lo else find_quantile(FX, 1e-12, lo, hi)
  H <- if (is.finite(hi)) hi else find_quantile(FX, 1 - 1e-12, lo, hi)
  D1 <- deriv_fun(g_expr, g, consts)
  pieces <- monotone_pieces(g, D1$f, L, H)

  # Y-værdier i stykkernes ender. Ved uendelige x-ender bruges grænseværdien g(±∞)
  end_val <- function(x, is_end_inf) {
    if (is_end_inf) { v <- suppressWarnings(g(x)); if (is.nan(v)) g(if (x > 0) H else L) else v } else g(x)
  }
  for (i in seq_along(pieces)) {
    pa <- pieces[[i]]
    ya <- if (i == 1 && is.infinite(lo)) end_val(-Inf, TRUE) else g(pa$a)
    yb <- if (i == length(pieces) && is.infinite(hi)) end_val(Inf, TRUE) else g(pa$b)
    pieces[[i]]$ylo <- min(ya, yb); pieces[[i]]$yhi <- max(ya, yb)
  }
  ylo <- min(vapply(pieces, `[[`, 0, "ylo")); yhi <- max(vapply(pieces, `[[`, 0, "yhi"))

  # Invers på et stykke: numerisk med uniroot
  # Endepunkter hvor g er uendelig (fx -log(x) i 0) rykkes en anelse ind
  inner <- function(pc) {
    w <- (pc$b - pc$a) * 1e-12
    c(if (is.finite(g(pc$a))) pc$a else pc$a + w, if (is.finite(g(pc$b))) pc$b else pc$b - w)
  }
  inv_on <- function(pc, y) {
    br <- inner(pc); ga <- g(br[1]); gb <- g(br[2])
    vapply(y, function(t) {
      if (t < min(ga, gb) || t > max(ga, gb)) return(NA_real_)
      uniroot(function(x) g(x) - t, br, tol = 1e-13)$root
    }, numeric(1))
  }
  fY <- function(y) vapply(y, function(t) {
    if (t <= ylo || t >= yhi) return(0)
    s <- 0
    for (pc in pieces) {
      x <- inv_on(pc, t)
      if (!is.na(x)) s <- s + f(x) / abs(D1$f(x))
    }
    s
  }, numeric(1))

  # Mellemregningerne følger [IPSR] Example 4.9 (Theorem 4.1 i [IPSR], Theorem 4.1′ på Ugeseddel 6):
  # 1. R_Y, 2. g' og monotoni, 3. x_1 = g^{-1}(y), 4. f_X(x_1)/|g'(x_1)| i x_1, 5. udtrykt i y,
  # 6. resultat med "0 ellers" og standardfordeling. LOTUS kommer til sidst som valgfri kontrol.
  one <- length(pieces) == 1
  ref <- book_ref("transformation")
  supp_tex <- sprintf("(%s,\\ %s)", fmt(lo), fmt(hi))
  supp_txt <- sprintf("(%s, %s)", txt_inf(lo), txt_inf(hi))
  ry_tex <- sprintf("(%s,\\ %s)", fmt(ylo), fmt(yhi))
  ry_txt <- sprintf("(%s, %s)", txt_inf(ylo), txt_inf(yhi))
  fl <- str2lang(f_expr)
  cval <- if (!is.null(dens$cval)) snap(dens$cval)
  x1 <- as.symbol("x_1")
  # Fortegn af et udtryk i variablen v på punkterne pts (bruges til |g'| og til at tjekke monotoni)
  sgn_at <- function(v, pts) function(e) {
    vals <- tryCatch(suppressWarnings(eval(e, list2env(c(setNames(list(pts), v), consts), parent = baseenv()))),
                     error = function(err) NA)
    if (length(vals) == 1) vals <- rep(vals, length(pts))
    if (any(!is.finite(vals))) NA else if (all(vals > 0)) 1 else if (all(vals < 0)) -1 else NA
  }
  pretty_tex <- function(e, v, sgn) tryCatch(with_var(v, ms_tex(ms_of(e, sgn))), error = function(err) to_tex(e))

  # 1. Værdimængden
  # Teksten i trinnene bruger \( \), så symbolerne vises som formler (KaTeX), ikke som x₁ og |g'(x₁)|
  steps <- c(steps, list(step(sprintf("Værdimængden (range) \\(R_Y\\): \\(X\\) ligger i \\(R_X = %s\\), så \\(Y = g(X)\\) ligger i \\(R_Y = %s\\) %s.", supp_tex, ry_tex, ref),
                              sprintf("R_Y = g\\big(%s\\big) = %s", supp_tex, ry_tex))))

  # 2. g' og monotoni. Fortegnet af g' afgør, om g er voksende eller aftagende
  dg_tex <- if (!is.null(D1$expr)) pretty_tex(D1$expr, "x", sgn_at("x", y_pts(lo, hi)))
  if (one) {
    incr <- pieces[[1]]$incr
    steps <- c(steps, list(step(sprintf(
      "Tjek monotoni: for \\(x \\in R_X = %s\\) er \\(g'(x) %s 0\\), så \\(g\\) er strengt %s og differentiabel. Derfor gælder transformationssætningen %s %s:",
      supp_tex, if (incr) ">" else "<", if (incr) "voksende" else "aftagende", sheet_ref("thm41"), ref),
      paste0("\\begin{aligned} g'(x) &= ", if (!is.null(dg_tex)) dg_tex else "\\text{findes numerisk}",
             " \\\\ f_Y(y) &= \\begin{cases} \\dfrac{f_X(x_1)}{\\left|g'(x_1)\\right|}, & \\text{hvor } g(x_1) = y \\\\ 0, & \\text{hvis } g(x) = y \\text{ ingen løsning har} \\end{cases} \\end{aligned}"))))
  } else {
    steps <- c(steps, list(step(sprintf(
      "Tjek monotoni: \\(g'(x)\\) skifter fortegn på \\(R_X = %s\\), så \\(g\\) er ikke monoton. Del \\(R_X\\) op i %d stykker, hvor \\(g\\) er monoton: %s. Hvert stykke giver et led %s:",
      supp_tex, length(pieces), paste(vapply(pieces, function(p) sprintf("\\((%s, %s)\\)", fmt(p$a), fmt(p$b)), ""), collapse = ", "), ref),
      paste0(if (!is.null(dg_tex)) paste0("g'(x) = ", dg_tex, ", \\qquad ") else "",
             "f_Y(y) = \\sum_{i} \\frac{f_X(x_i)}{\\left|g'(x_i)\\right|}, \\quad g(x_i) = y"))))
  }

  # 3. Den inverse: given af brugeren, ellers fundet symbolsk ved at isolere x_1 i y = g(x_1)
  hs <- NULL
  inv_eqs <- NULL
  if (nzchar(trimws(h_expr))) {
    h <- make_fun(h_expr, "y", consts)
    hl <- str2lang(h_expr)
    parse_safe(h_expr, c("y", names(consts)))
    xt <- seq(pieces[[1]]$a, pieces[[1]]$b, length.out = 6)[2:5]
    if (max(abs(h(g(xt)) - xt)) > 1e-6 * max(1, abs(xt))) {
      stop("h(y) ser ikke ud til at være den inverse af g(x), når x er i R_X: h(g(x)) ≠ x.", call. = FALSE)
    }
    tryCatch(D(hl, "y"), error = function(e) stop("Kan ikke differentiere h(y) symbolsk. Brug kun +, -, *, /, ^, exp, log og sqrt.", call. = FALSE))
    if (one) hs <- list(hl)
  } else {
    cands <- tryCatch(sym_inverse(do.call(substitute, list(gl, list(x = x1))), v = "x_1"), error = function(e) list())
    picked <- lapply(pieces, function(pc) pick_inverse(cands, g, pc, consts))
    if (length(cands) && !any(vapply(picked, is.null, logical(1)))) {
      hs <- lapply(picked, `[[`, "h")
      inv_eqs <- picked[[1]]$eqs
    }
  }

  sym <- NULL
  y_ok <- function(ex) tryCatch({
    yp <- y_pts(ylo, yhi)
    a <- eval(ex, list2env(c(list(y = yp), consts), parent = baseenv()))
    if (length(a) == 1) a <- rep(a, length(yp))
    b <- fY(yp)
    all(is.finite(a)) && max(abs(a - b)) <= 1e-6 * max(1, abs(b))
  }, error = function(e) FALSE)

  if (!is.null(hs) && one) {
    h1 <- hs[[1]]
    h1_tex <- to_tex(h1)
    steps <- c(steps, list(step(
      if (!is.null(inv_eqs)) "Find \\(x_1 = g^{-1}(y)\\): isolér \\(x_1\\) i \\(y = g(x_1)\\), ét trin ad gangen:" else "Den inverse, som du har skrevet den:",
      if (!is.null(inv_eqs)) inverse_tex(inv_eqs) else paste0("x_1 = ", h1_tex))))
    f1 <- do.call(substitute, list(fl, c(list(x = x1), if (!is.null(cval)) list(c = cval))))
    sx1 <- sgn_at("x_1", y_pts(lo, hi))
    steps <- c(steps, list(step(sprintf(
      "Tjek: \\(y \\in %s\\) giver \\(x_1 \\in %s = R_X\\), altså range af \\(X\\): de \\(x\\), hvor \\(f_X(x) > 0\\) ([IPSR] 4.1.1). Derfor bruges den del af \\(f_X\\), der ikke er 0:",
      ry_tex, supp_tex),
                                paste0("f_X(x_1) = ", pretty_tex(f1, "x_1", sx1)))))
    code <- c(code, sprintf("h <- function(y) %s   # x_1 = g^{-1}(y)", paste(deparse(h1), collapse = "")),
              sprintf("dg <- D(quote(%s), \"x\")", g_expr),
              "fY <- function(y) f(h(y)) / abs(eval(dg, list(x = h(y))))   # Theorem 4.1′ (Ugeseddel 6)")

    # 4. Sæt ind: f_X(x_1) / |g'(x_1)|, stadig i x_1
    q <- NULL
    if (!is.null(D1$expr)) {
      dg1 <- do.call(substitute, list(D1$expr, list(x = x1)))
      s <- sx1(dg1)
      if (!is.na(s)) q <- tryCatch(with_var("x_1", {
        mf <- ms_of(f1, sx1)
        md <- ms_of(dg1, sx1)
        if (s < 0) md <- ms_neg(md)
        list(mf = mf, md = md, mq = ms_mul(mf, ms_inv(md)), s = s)
      }), error = function(e) NULL)
    }
    if (!is.null(q)) {
      with_var("x_1", {
        abs_tex <- ms_tex(q$md)
        fx_tex <- ms_tex(q$mf)
        q_tex <- ms_tex(q$mq)
        mid <- if (length(q$md) == 1 && length(q$mf) == 1 && fx_tex != "1") paste(fx_tex, "\\cdot", ms_tex(ms_inv(q$md)))
        q_expr <- ms_expr(q$mq)
      })
      chain <- unique(c(sprintf("\\frac{%s}{%s}", fx_tex, abs_tex), mid, q_tex))
      steps <- c(steps, list(
        step(sprintf("Sæt ind. Da \\(g'(x_1) %s 0\\), er \\(\\left|g'(x_1)\\right| = %sg'(x_1)\\):", if (q$s > 0) ">" else "<", if (q$s > 0) "" else "-"),
             paste0("\\left|g'(x_1)\\right| = ", abs_tex)),
        step("Del med \\(\\left|g'(x_1)\\right|\\), og behold alt i \\(x_1\\) indtil videre:",
             paste0("f_Y(y) = \\frac{f_X(x_1)}{\\left|g'(x_1)\\right|} = ", paste(chain, collapse = " = ")))))

      # 5. Udtryk i y: sæt x_1 = g^{-1}(y) ind og forenkl. Nævn kun de potensregler, der blev brugt
      SYMV$rules <- character()
      ey <- do.call(substitute, list(q_expr, list(x_1 = call("(", h1))))
      my <- tryCatch(with_var("y", ms_of(ey, sgn_at("y", y_pts(ylo, yhi)))), error = function(e) NULL)
      rules <- SYMV$rules
      if (!is.null(my) && y_ok(ms_expr(my))) {
        y_tex <- ms_tex(my)
        sub_tex <- gsub("x_1", paste0("\\left(", h1_tex, "\\right)"), q_tex, fixed = TRUE)
        rt <- rules_text(rules)
        steps <- c(steps, list(step(
          paste0("Udtryk i y: sæt \\(x_1 = ", h1_tex, "\\) ind", if (nzchar(rt)) paste0(", og brug ", rt) else "", ":"),
          paste0("f_Y(y) = ", if (sub_tex != y_tex) paste0(sub_tex, " = ") else "", y_tex))))
        sym <- list(tex = y_tex, expr = ms_expr(my))
      }
    }
  } else if (!is.null(hs)) {
    # Ikke monoton: ét led pr. stykke, med x_i = g^{-1}(y) på stykke i
    steps <- c(steps, list(step("Find \\(x_i = g^{-1}(y)\\) på hvert stykke (isolér \\(x\\) i \\(y = g(x)\\)):",
      paste(vapply(seq_along(hs), function(i) sprintf("x_{%d} = %s", i, to_tex(hs[[i]])), ""), collapse = ", \\quad "))))
    same_range <- all(vapply(pieces, function(p) isTRUE(all.equal(c(p$ylo, p$yhi), c(ylo, yhi))), logical(1)))
    if (same_range) {
      SYMV$rules <- character()
      sym <- tryCatch(sym_fY(fl, hs, consts, ylo, yhi, fY, dens$cval), error = function(e) NULL)
      rt <- rules_text(SYMV$rules)
      if (!is.null(sym)) {
        steps <- c(steps, list(step(paste0("Sæt ind i hvert led, og læg sammen", if (nzchar(rt)) paste0(" (brug ", rt, ")") else "", ":"),
                                    paste0("f_Y(y) = ", sym$tex))))
      }
    }
    code <- c(code, "# f_Y(y) = sum over stykkerne af f(x_i) / |g'(x_i)|, hvor g(x_i) = y")
  } else {
    code <- c(code, "# f_Y(y) = f(x_1) / |g'(x_1)|, hvor g(x_1) = y (x_1 findes numerisk med uniroot)")
  }

  # 6. Resultat og standardfordeling
  cf <- if (!length(consts)) tryCatch(fit_closed_form(fY, ylo, yhi, "y"), error = function(e) NULL)
  rec <- if (!length(consts) && is.finite(VY)) tryCatch(recognize_density(fY, ylo, yhi, EY, VY, "y"), error = function(e) NULL)
  fY_tex <- if (!is.null(sym)) pdf_cases(sym$tex, ylo, yhi, "y") else if (!is.null(cf)) pdf_cases(cf$tex, ylo, yhi, "y")
  if (!is.null(fY_tex)) {
    steps <- c(steps, list(step("Resultat. For \\(y \\notin R_Y\\) har \\(g(x) = y\\) ingen løsning, så \\(f_Y(y) = 0\\) der (Ugeseddel 6, Theorem 4.1′). Skriv \"0 ellers\" med:",
                                paste0("f_Y(y) = ", fY_tex))))
    if (!is.null(sym)) code <- c(code, sprintf("fY_formel <- function(y) %s   # samme som fY på R_Y", paste(deparse(sym$expr), collapse = "")))
  } else {
    steps <- c(steps, list(step("Udtrykket kunne ikke skrives på en simpel form automatisk. Forenkl det i hånden, og tjek med plottet og f_Y(y) i et punkt.")))
  }
  FY_tex <- if (!is.null(rec)) rec$F_tex else if (!is.null(cf)) cf$F_tex
  if (!is.null(rec)) {
    br <- book_ref(rec$key)
    steps <- c(steps, list(step(paste0("Sammenlign med standardfordelingerne", if (nzchar(br)) paste0(" ", br) else "", ". ", rec$why,
                                       " (Standardfordelingens tæthed kaldes \\(f(y)\\) her, fordi \\(f_X\\) allerede er brugt.)"),
                                paste("Y \\sim", rec$name))))
  } else if (length(consts)) {
    steps <- c(steps, list(step("Med parametre som symboler tjekkes kendte standardfordelinger ikke automatisk. Skriv et tal i stedet for parameteren for at tjekke det.")))
  } else {
    steps <- c(steps, list(step("Y ligner ikke nogen af standardfordelingerne (uniform, eksponential, normal, gamma).")))
  }
  if (!is.null(FY_tex)) steps <- c(steps, list(step("Fordelingsfunktionen for \\(Y\\):", paste0("F_Y(y) = ", FY_tex))))

  # Rækkefølge som i opgaverne: f_Y(y), værdimængden, kendt fordeling, F_Y(y), derefter E og Var
  moments <- answers
  ry <- sprintf("(%s,\\ %s)", fmt(ylo), fmt(yhi))
  answers <- c(
    if (!is.null(fY_tex)) list(answer("f_Y(y)", fY_tex)),
    list(answer("R_Y", ry)),
    if (!is.null(rec)) list(answer("Y", rec$name, rel = "\\sim")),
    if (!is.null(FY_tex)) list(answer("F_Y(y)", FY_tex)),
    moments)
  if (!is.na(y0)) {
    v <- fY(y0)
    FY <- if (y0 <= ylo) 0 else if (y0 >= yhi) 1 else min(1, max(0, integ(fY, ylo, y0)))
    steps <- c(steps, list(step("I punktet \\(y\\):", tpl("f_Y(`y`) = `v`, \\quad F_Y(`y`) = P(Y \\le `y`) = `F`", y = y0, v = v, F = FY))))
    answers <- c(answers, list(answer(tpl("f_Y(`y`)", y = y0), v, exact = FALSE), answer(tpl("F_Y(`y`)", y = y0), FY)))
  }
  # LOTUS til sidst: et tjek af E[Y] og Var(Y), ikke en del af bogens metode
  steps <- c(steps, lotus_steps)

  # Plotområde: Y-værdierne når X ligger mellem sin 0.5 %- og 99.5 %-fraktil
  yplot <- c(ylo, yhi)
  if (!is.finite(yplot[1]) || !is.finite(yplot[2])) {
    xa <- find_quantile(FX, 0.005, lo, hi); xb <- find_quantile(FX, 0.995, lo, hi)
    gr <- range(g(seq(xa, xb, length.out = 2001)), finite = TRUE)
    yplot <- c(if (is.finite(ylo)) ylo else gr[1], if (is.finite(yhi)) yhi else gr[2])
  }
  ys <- seq(yplot[1], yplot[2], length.out = 300)
  res <- new_result(answers, steps, code = code,
    plot_caption = "<b>Tætheden af \\(Y = g(X)\\)</b>, \\(f_Y(y)\\). Læg mærke til, at den ofte har en helt anden form end \\(f_X\\), og at \\(R_Y\\) er billedet af \\(R_X\\) under \\(g\\).",
    plot = function() {
      yy <- fY(ys); yy[!is.finite(yy)] <- NA
      top <- quantile(yy, 0.98, na.rm = TRUE) * 1.3
      plot(ys, yy, type = "l", lwd = 2, col = COL_INK, xlab = "y", ylab = expression(f[Y](y)), bty = "l", las = 1,
           ylim = c(0, max(top, 1e-9)))
      abline(h = 0, col = COL_GRID)
    })
  if (length(auto)) {
    res$notes <- c(res$notes, list(sprintf(
      "\\(%s\\) står som symbol i formlerne. Tallene (E[Y], plottet og tjekket af f_Y) er regnet med testværdien \\(%s\\). Du kan vælge en anden under \"Symbolske parametre\".",
      paste(vapply(auto, function(a) to_tex(as.symbol(a)), ""), collapse = ", "),
      paste(sprintf("%s = %s", vapply(auto, function(a) to_tex(as.symbol(a)), ""), fmt_txt(unlist(consts[auto]))), collapse = ", "))))
  }
  if (length(consts)) {
    res$notes <- c(res$notes, list(
      "E[Y] og Var(Y) er regnet med testværdierne og kan afhænge af parametrene. De kan være ∞ for nogle værdier og endelige for andre (fx er \\(E[e^{2X}] = \\infty\\) for \\(X \\sim \\text{Exponential}(\\lambda)\\), når \\(\\lambda \\le 2\\))."))
  }
  res$recognized <- rec$key
  res$fY <- fY
  # Opgaven spørger typisk efter f_Y(y), så det er hovedsvaret, når det findes
  if (!is.null(fY_tex)) res$main <- which(vapply(answers, function(a) a$label == "f_Y(y)", logical(1)))[1]
  res
}
