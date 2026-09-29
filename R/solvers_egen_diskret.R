# Kapitel 3: Egen diskret stokastisk variabel -----------------------------------
#
# To måder at angive fordelingen:
#   "liste":  x-værdier og sandsynligheder, fx 1,2,3 og 1/4, 1/2, 1/4
#   "formel": x-værdier og et udtryk i x, fx c*x^2. Indeholder udtrykket c,
#             findes c så sandsynlighederne summerer til 1.
#   "cdf":    springpunkterne x og CDF-værdierne F(x) i dem (en trappe-CDF).
#             PMF'en er springene: P(X = x_i) = F(x_i) - F(x_{i-1}).

solve_custom_disc <- function(xs, mode = "liste", probs = NULL, p_expr = NULL,
                              g_expr = "", event_expr = "", cond_expr = "") {
  steps <- list()
  code <- c(sprintf("x <- c(%s)", paste(rnum(xs), collapse = ", ")))
  cval <- NULL
  if (anyDuplicated(xs)) stop("x-værdierne skal være forskellige.", call. = FALSE)

  if (mode == "cdf") {
    if (length(probs) != length(xs)) {
      stop(sprintf("Der er %d springpunkter men %d værdier af F.", length(xs), length(probs)), call. = FALSE)
    }
    o <- order(xs); xs <- xs[o]; Fv <- probs[o]
    if (any(diff(Fv) < -1e-12)) stop("F skal være voksende: værdierne må ikke falde.", call. = FALSE)
    if (abs(Fv[length(Fv)] - 1) > 1e-8) stop(sprintf("F skal ende i 1 (sidste værdi er %s).", fmt_txt(Fv[length(Fv)])), call. = FALSE)
    p <- diff(c(0, Fv))
    jumps <- sprintf("%s - %s = %s", fmt(Fv), fmt(c(0, Fv[-length(Fv)])), fmt(p))
    steps <- c(steps, list(
      step("En trappe-CDF springer i de mulige værdier. Springets højde er sandsynligheden for punktet:",
           "P(X = x_i) = F(x_i) - F(x_{i-1})"),
      step(NULL, paste(sprintf("P(X = %s) = %s", fmt(xs), jumps)[seq_len(min(6, length(xs)))], collapse = ", \\quad "))
    ))
    code <- c(code, sprintf("Fx <- c(%s)", paste(rnum(Fv), collapse = ", ")), "p <- diff(c(0, Fx))   # springene")
  } else if (mode == "liste") {
    if (length(probs) != length(xs)) {
      stop(sprintf("Der er %d x-værdier men %d sandsynligheder.", length(xs), length(probs)), call. = FALSE)
    }
    p <- probs
    code <- c(code, sprintf("p <- c(%s)", paste(rnum(p), collapse = ", ")))
  } else {
    has_c <- expr_has_var(p_expr, "c")
    f1 <- make_fun(p_expr, "x", list(c = 1))
    base <- f1(xs)
    if (has_c) {
      f2 <- make_fun(p_expr, "x", list(c = 2))
      if (max(abs(f2(xs) - 2 * base)) > 1e-9 * max(1, abs(base))) {
        stop("c skal indgå som en konstant faktor, fx c*x^2 eller c/(x+1).", call. = FALSE)
      }
      s <- sum(base)
      if (s <= 0) stop("Summen af udtrykket (med c = 1) er ikke positiv.", call. = FALSE)
      cval <- 1 / s
      p <- cval * base
      h_tex <- to_tex(str2lang(p_expr))
      steps <- c(steps, list(
        step("Sandsynlighederne skal summere til 1. Sæt c uden for summen og løs:",
             tpl("\\sum_x P(X = x) = c \\sum_x \\left(`h`\\right)\\Big|_{c=1} = c \\cdot `s` = 1 \\;\\Rightarrow\\; c = \\frac{1}{`s`} = `c`",
                 h = h_tex, s = s, c = cval))
      ))
      code <- c(code, sprintf("h <- function(x, c = 1) %s", p_expr), "cc <- 1 / sum(h(x))", "p <- h(x, c = cc)")
    } else {
      p <- base
      code <- c(code, sprintf("p <- (function(x) %s)(x)", p_expr))
    }
  }

  if (any(p < -1e-12)) stop("Sandsynligheder kan ikke være negative.", call. = FALSE)
  if (abs(sum(p) - 1) > 1e-8) {
    stop(sprintf("Sandsynlighederne summerer til %s, ikke 1. Brug formel-tilstand med en konstant c, hvis den skal findes.", fmt_txt(sum(p))), call. = FALSE)
  }
  o <- order(xs); xs <- xs[o]; p <- p[o]
  Fx <- cumsum(p)
  EX <- sum(xs * p); EX2 <- sum(xs^2 * p); V <- EX2 - EX^2

  steps <- c(steps, list(
    step(if (is.null(cval)) "Tjek at det er en sandsynlighedsfunktion: alle værdier ≥ 0 og summen er 1." else
           "Kontrol: med denne c summerer sandsynlighederne til 1.",
         tpl("\\sum_x P(X = x) = `s`", s = sum(p))),
    step("Middelværdi (vægtet gennemsnit):",
         sprintf("E[X] = \\sum_x x\\,P(X = x) = %s = %s",
                 sum_tex(sprintf("%s \\cdot %s", fmtp(xs), fmt(p))), fmt(EX))),
    step("Andet moment:",
         sprintf("E[X^2] = \\sum_x x^2\\,P(X = x) = %s = %s",
                 sum_tex(sprintf("%s^2 \\cdot %s", fmtp(xs), fmt(p))), fmt(EX2))),
    step("Varians via genvejsformlen:",
         tpl("\\operatorname{Var}(X) = E[X^2] - (E[X])^2 = `a` - `b`^2 = `v`, \\quad \\sigma = `s`",
             a = EX2, b = fmtp(EX), v = V, s = sqrt(max(V, 0))))
  ))
  code <- c(code, "EX <- sum(x * p)", "EX2 <- sum(x^2 * p)", "VarX <- EX2 - EX^2")

  answers <- list()
  if (!is.null(cval)) answers <- c(answers, list(answer("c", cval)))
  answers <- c(answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", V),
                             answer("\\sigma_X", sqrt(max(V, 0)), exact = FALSE)))
  tab <- data.frame(check.names = FALSE, x = xs, "P(X = x)" = p, "F(x) = P(X ≤ x)" = Fx)
  y_tab <- NULL

  if (nzchar(trimws(g_expr))) {
    g <- make_fun(g_expr, "x")
    gx <- g(xs)
    EG <- sum(gx * p)
    gt <- to_tex(str2lang(g_expr))
    steps <- c(steps, list(
      step("E[g(X)] med LOTUS: indsæt g(x) i stedet for x – man behøver ikke først finde fordelingen af Y = g(X).",
           sprintf("E[g(X)] = \\sum_x g(x)\\,P(X = x) = %s = %s",
                   sum_tex(sprintf("%s \\cdot %s", fmtp(gx), fmt(p))), fmt(EG)))
    ))
    ys <- sort(unique(round(gx, 12)))
    py <- vapply(ys, function(y) sum(p[abs(gx - y) < 1e-9]), numeric(1))
    VY <- sum(ys^2 * py) - EG^2
    steps <- c(steps, list(
      step("Fordelingen af Y = g(X): saml sandsynligheden for alle x med samme g(x).",
           sprintf("P(Y = y) = \\sum_{x:\\, g(x) = y} P(X = x), \\quad g(x) = %s", gt)),
      step("Varians af Y:", tpl("\\operatorname{Var}(Y) = E[Y^2] - (E[Y])^2 = `a` - `b`^2 = `v`",
                                a = sum(ys^2 * py), b = fmtp(EG), v = VY))
    ))
    answers <- c(answers, list(answer("E[g(X)]", EG), answer("\\operatorname{Var}(g(X))", VY)))
    y_tab <- data.frame(check.names = FALSE, y = ys, "P(Y = y)" = py)
    code <- c(code, sprintf("g <- function(x) %s", g_expr), "EgX <- sum(g(x) * p)",
              "pY <- tapply(p, g(x), sum)   # fordelingen af Y = g(X)")
  }

  if (nzchar(trimws(event_expr))) {
    ev <- make_fun(event_expr, "x")
    hit <- as.logical(ev(xs))
    if (anyNA(hit)) stop("Hændelsen skal være en betingelse, fx x >= 2 eller x == 1 | x == 3.", call. = FALSE)
    pe <- sum(p[hit])
    ev_tex <- gsub("\\bx\\b", "X", to_tex(str2lang(event_expr)), perl = TRUE)
    steps <- c(steps, list(
      step(sprintf("Hændelsen %s indeholder x ∈ {%s}:", event_expr, paste(fmt_txt(xs[hit]), collapse = ", ")),
           sprintf("P(%s) = %s = %s", ev_tex,
                   if (any(hit)) sum_tex(fmt(p[hit])) else "0", fmt(pe)))
    ))
    answers <- c(answers, list(answer(sprintf("P(%s)", ev_tex), pe)))
    code <- c(code, sprintf("sum(p[%s])", gsub("\\bx\\b", "x", event_expr)))
  }

  # Betingelse B: P(A | B) = P(A ∩ B) / P(B) og den betingede PMF
  hitB <- NULL
  if (nzchar(trimws(cond_expr))) {
    evB <- make_fun(cond_expr, "x")
    hitB <- as.logical(evB(xs))
    if (anyNA(hitB)) stop("Betingelsen skal skrives som en betingelse, fx x > 0 eller x >= 1.", call. = FALSE)
    pB <- sum(p[hitB])
    if (pB <= 0) stop("P(B) = 0, så der kan ikke betinges på B.", call. = FALSE)
    B_tex <- gsub("\\bx\\b", "X", to_tex(str2lang(cond_expr)), perl = TRUE)
    steps <- c(steps, list(step(sprintf("Betingelsen B = {%s} indeholder x ∈ {%s}:", cond_expr, paste(fmt_txt(xs[hitB]), collapse = ", ")),
                                sprintf("P(B) = %s = %s", sum_tex(fmt(p[hitB])), fmt(pB)))))
    answers <- c(answers, list(answer(sprintf("P(%s)", B_tex), pB)))
    if (nzchar(trimws(event_expr))) {
      pAB <- sum(p[hit & hitB])
      steps <- c(steps, list(step("Betinget sandsynlighed: tæl kun de x, der ligger i både A og B, og del med P(B):",
        sprintf("P(%s \\mid %s) = \\frac{P(A \\cap B)}{P(B)} = \\frac{%s}{%s} = %s", ev_tex, B_tex, fmt(pAB), fmt(pB), fmt(pAB / pB)))))
      answers <- c(answers, list(answer(sprintf("P(%s \\mid %s)", ev_tex, B_tex), pAB / pB)))
      code <- c(code, sprintf("sum(p[(%s) & (%s)]) / sum(p[%s])", event_expr, cond_expr, cond_expr))
    }
    pc <- ifelse(hitB, p / pB, 0)
    EXB <- sum(xs * pc)
    steps <- c(steps, list(step("Den betingede PMF er P(X = x | B) = P(X = x)/P(B) for x i B og 0 ellers. Betinget middelværdi:",
                                tpl("E[X \\mid B] = \\sum_{x \\in B} x \\frac{P(X = x)}{P(B)} = `v`", v = EXB))))
    answers <- c(answers, list(answer("E[X \\mid B]", EXB)))
    tab[["P(X = x | B)"]] <- pc
  }

  in_ev <- if (nzchar(trimws(event_expr))) hit else rep(TRUE, length(xs))
  res <- new_result(answers, steps, code = code, table = tab,
    plot_caption = c(
      "<b>Venstre: sandsynlighedsfunktionen (PMF).</b> Stolpens højde er \\(P(X = x)\\), og alle stolperne tilsammen giver 1. Mørke stolper er med i hændelsen A.",
      "<b>Højre: fordelingsfunktionen (CDF)</b> \\(F(x) = P(X \\le x)\\), en trappe der springer med stolpens højde i hver værdi."),
    plot = function() {
      par(mfrow = c(1, 2))
      int_ticks <- function() {
        at <- pretty(xs)
        if (all(abs(xs - round(xs)) < 1e-9)) at <- unique(round(at[abs(at - round(at)) < 1e-9]))
        axis(1, at = at)
      }
      plot(xs, p, type = "h", lwd = 6, lend = 1, col = ifelse(in_ev, COL_INK, COL_FILL), xlab = "x", ylab = "P(X = x)",
           ylim = c(0, max(p) * 1.08), bty = "l", las = 1, xaxt = "n")
      int_ticks()
      abline(h = 0, col = COL_GRID)
      w <- max(1, diff(range(xs)) * 0.08)
      xl <- c(min(xs) - w, max(xs) + w)
      plot(NA, xlim = xl, ylim = c(0, 1), xlab = "x", ylab = "F(x) = P(X ≤ x)", bty = "l", las = 1, xaxt = "n")
      int_ticks()
      abline(h = c(0, 1), col = COL_GRID)
      segments(c(xl[1], xs), c(0, Fx), c(xs, xl[2]), c(0, Fx), lwd = 2, col = COL_INK)
      points(xs, c(0, head(Fx, -1)), pch = 21, bg = "white", col = COL_INK, cex = 0.8)
      points(xs, Fx, pch = 19, col = COL_INK, cex = 0.8)
    })
  if (!is.null(y_tab)) res$extra <- list(list(title = "Fordelingen af Y = g(X)", df = y_tab))
  res
}
