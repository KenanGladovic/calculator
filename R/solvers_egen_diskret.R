# Kapitel 3: Egen diskret stokastisk variabel -----------------------------------
#
# To måder at angive fordelingen:
#   "liste":  x-værdier og sandsynligheder, fx 1,2,3 og 1/4, 1/2, 1/4
#   "formel": x-værdier og et udtryk i x, fx c*x^2. Indeholder udtrykket c,
#             findes c så sandsynlighederne summerer til 1.
#   "cdf":    springpunkterne x og CDF-værdierne F(x) i dem (en trappe-CDF).
#             PMF'en er springene: P(X = x_i) = F(x_i) - F(x_{i-1}).
#
# Uden spørgsmål gives kun c (ved formel), E[X], Var(X) og σ. Spørgsmål er en liste af
# list(type, a, b), hvor type er
#   "prob": P(A) med A = a          "cond": P(A | B) med A = a og B = b
#   "eg":   E[g(X)] og Var(g(X))    "dist": fordelingen af Y = g(X), g = a
# Den gamle form med g_expr, event_expr og cond_expr virker stadig.

# Udtryk i x (og y) som TeX med store bogstaver: x^2 -> {X}^{2}
var_tex <- function(expr) {
  # x og y bliver til X og Y, også i 2x (men ikke i \max eller exp)
  gsub("(?<![A-Za-z\\\\])y(?![A-Za-z])", "Y", gsub("(?<![A-Za-z\\\\])x(?![A-Za-z])", "X", to_tex(str2lang(expr)), perl = TRUE), perl = TRUE)
}

legacy_questions <- function(g_expr, event_expr, cond_expr) {
  qs <- list()
  if (nzchar(trimws(g_expr))) qs <- c(qs, list(list(type = "eg", a = g_expr)))
  has_A <- nzchar(trimws(event_expr)); has_B <- nzchar(trimws(cond_expr))
  if (has_A) qs <- c(qs, list(list(type = "prob", a = event_expr)))
  if (has_B) qs <- c(qs, list(list(type = "prob", a = cond_expr)))
  if (has_A && has_B) qs <- c(qs, list(list(type = "cond", a = event_expr, b = cond_expr)))
  if (nzchar(trimws(g_expr))) qs <- c(qs, list(list(type = "dist", a = g_expr)))
  qs
}

solve_custom_disc <- function(xs, mode = "liste", probs = NULL, p_expr = NULL,
                              g_expr = "", event_expr = "", cond_expr = "", questions = NULL) {
  if (is.null(questions)) questions <- legacy_questions(g_expr, event_expr, cond_expr)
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
    step(paste(if (is.null(cval)) "Tjek at det er en sandsynlighedsfunktion: alle værdier er \\(\\ge 0\\), og summen er 1." else
           "Kontrol: med denne c summerer sandsynlighederne til 1.", book_ref("pmf")),
         tpl("\\sum_x P(X = x) = `s`", s = sum(p))),
    step(paste("Middelværdi (vægtet gennemsnit)", book_ref("forventning")) |> paste0(":"),
         sprintf("E[X] = \\sum_x x\\,P(X = x) = %s = %s",
                 sum_tex(sprintf("%s \\cdot %s", fmtp(xs), fmt(p))), fmt(EX))),
    step("Andet moment:",
         sprintf("E[X^2] = \\sum_x x^2\\,P(X = x) = %s = %s",
                 sum_tex(sprintf("%s^2 \\cdot %s", fmtp(xs), fmt(p))), fmt(EX2))),
    step(paste("Varians. Definitionen \\(\\operatorname{Var}(X) = E[(X - \\mu_X)^2]\\) omskrives til genvejsformlen", book_ref("varians")) |> paste0(":"),
         tpl("\\operatorname{Var}(X) = E[X^2] - (E[X])^2 = `a` - `b`^2 = `v`, \\quad \\sigma = `s`",
             a = EX2, b = fmtp(EX), v = V, s = sqrt(max(V, 0))))
  ))
  code <- c(code, "EX <- sum(x * p)", "EX2 <- sum(x^2 * p)", "VarX <- EX2 - EX^2")

  answers <- list()
  if (!is.null(cval)) answers <- c(answers, list(answer("c", cval)))
  answers <- c(answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", V),
                             answer("\\sigma_X", sqrt(max(V, 0)), exact = FALSE)))
  tab <- data.frame(check.names = FALSE, x = xs, "P(X = x)" = p, "F(x) = P(X ≤ x)" = Fx)
  extra <- list()
  in_ev <- rep(TRUE, length(xs))
  hits <- function(expr, what) {
    h <- as.logical(make_fun(expr, "x")(xs))
    if (anyNA(h)) stop(sprintf("%s skal være en betingelse i x, fx x > 0, x >= 2 eller x == 1 | x == 3.", what), call. = FALSE)
    h
  }
  empty <- function(s) is.null(s) || !nzchar(trimws(s))

  for (qq in questions) {
    a <- qq$a %||% ""; b <- qq$b %||% ""
    if (qq$type %in% c("prob", "cond", "eg", "dist") && empty(a)) next
    if (qq$type == "prob") {
      hit <- hits(a, "Hændelsen")
      in_ev <- hit
      pe <- sum(p[hit]); ev_tex <- var_tex(a)
      steps <- c(steps, list(
        step(sprintf("Hændelsen \\(%s\\) indeholder \\(x \\in \\{%s\\}\\). Læg deres sandsynligheder sammen:", ev_tex, paste(fmt_txt(xs[hit]), collapse = ", ")),
             sprintf("P(%s) = %s = %s", ev_tex, if (any(hit)) sum_tex(fmt(p[hit])) else "0", fmt(pe)))))
      answers <- c(answers, list(answer(sprintf("P(%s)", ev_tex), pe)))
      code <- c(code, sprintf("sum(p[%s])", a))
    } else if (qq$type == "cond") {
      if (empty(b)) next
      hA <- hits(a, "Hændelsen A"); hB <- hits(b, "Betingelsen B")
      pB <- sum(p[hB])
      if (pB <= 0) stop("P(B) = 0, så der kan ikke betinges på B.", call. = FALSE)
      pAB <- sum(p[hA & hB]); A_tex <- var_tex(a); B_tex <- var_tex(b)
      steps <- c(steps, list(
        step(paste("Betinget sandsynlighed", book_ref("betinget"), "Tæl kun de \\(x\\), der ligger i både \\(A\\) og \\(B\\), og del med \\(P(B)\\):"),
             sprintf("P(%s \\mid %s) = \\frac{P(%s,\\ %s)}{P(%s)} = \\frac{%s}{%s} = %s", A_tex, B_tex, A_tex, B_tex, B_tex,
                     fmt(pAB), fmt(pB), fmt(pAB / pB)))))
      answers <- c(answers, list(answer(sprintf("P(%s \\mid %s)", A_tex, B_tex), pAB / pB)))
      code <- c(code, sprintf("sum(p[(%s) & (%s)]) / sum(p[%s])", a, b, b))
    } else if (qq$type %in% c("eg", "dist")) {
      gx <- make_fun(a, "x")(xs)
      if (length(gx) != length(xs) || any(!is.finite(gx))) stop(sprintf("g(x) = %s giver ikke et tal for alle x.", a), call. = FALSE)
      gT <- var_tex(a)
      if (qq$type == "eg") {
        EG <- sum(gx * p); VG <- round(sum(gx^2 * p) - EG^2, 12)
        steps <- c(steps, list(
          step(paste("LOTUS", book_ref("lotus"), "Indsæt \\(g(x)\\) i stedet for \\(x\\). Man behøver ikke først finde fordelingen af \\(g(X)\\):"),
               sprintf("E[%s] = \\sum_x g(x)\\,P(X = x) = %s = %s", gT, sum_tex(sprintf("%s \\cdot %s", fmtp(gx), fmt(p))), fmt(EG))),
          step(NULL, tpl("\\operatorname{Var}(`g`) = E[(`g`)^2] - (E[`g`])^2 = `a` - `b`^2 = `v`",
                         g = gT, a = sum(gx^2 * p), b = fmtp(EG), v = VG))))
        answers <- c(answers, list(answer(sprintf("E[%s]", gT), EG), answer(sprintf("\\operatorname{Var}(%s)", gT), VG)))
        code <- c(code, sprintf("sum((%s) * p)   # E[g(X)]", a))
      } else {
        ys <- sort(unique(round(gx, 12)))
        py <- vapply(ys, function(y) sum(p[abs(gx - y) < 1e-9]), numeric(1))
        steps <- c(steps, list(
          step(paste0("Fordelingen af \\(Y = ", gT, "\\) ", book_ref("lotus"), " Værdimængden er alle \\(g(x)\\), og sandsynligheden for hver \\(y\\) er summen over de \\(x\\), der giver \\(y\\):"),
               sprintf("R_Y = \\{%s\\}, \\quad P(Y = y) = \\sum_{x:\\, %s = y} P(X = x)", paste(fmt(ys), collapse = ", "), to_tex(str2lang(a))))))
        answers <- c(answers, list(answer("R_Y", sprintf("\\{%s\\}", paste(fmt(ys), collapse = ", ")))))
        extra <- c(extra, list(list(title = sprintf("Fordelingen af Y = %s", a), df = data.frame(check.names = FALSE, y = ys, "P(Y = y)" = py))))
        code <- c(code, sprintf("tapply(p, %s, sum)   # fordelingen af Y = g(X)", a))
      }
    }
  }

  res <- new_result(answers, steps, code = code, table = tab,
    plot_caption = c(
      "<b>Venstre: sandsynlighedsfunktionen (PMF).</b> Stolpens højde er \\(P(X = x)\\), og alle stolperne tilsammen giver 1. Har du spurgt til en sandsynlighed, er stolperne i hændelsen mørke.",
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
  res$extra <- extra
  res$main <- 0
  res
}
