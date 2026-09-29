# Kapitel 3: Egen diskret stokastisk variabel -----------------------------------
#
# To måder at angive fordelingen:
#   "liste":  x-værdier og sandsynligheder, fx 1,2,3 og 1/4, 1/2, 1/4
#   "formel": x-værdier og et udtryk i x, fx c*x^2. Indeholder udtrykket c,
#             findes c så sandsynlighederne summerer til 1.

solve_custom_disc <- function(xs, mode = "liste", probs = NULL, p_expr = NULL,
                              g_expr = "", event_expr = "") {
  steps <- list()
  code <- c(sprintf("x <- c(%s)", paste(rnum(xs), collapse = ", ")))
  cval <- NULL
  if (anyDuplicated(xs)) stop("x-værdierne skal være forskellige.", call. = FALSE)

  if (mode == "liste") {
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

  res <- new_result(answers, steps, code = code, table = tab,
    plot = function() {
      plot(xs, p, type = "h", lwd = 6, lend = 1, col = COL_INK, xlab = "x", ylab = "P(X = x)",
           ylim = c(0, max(p) * 1.08), bty = "l", las = 1)
      abline(h = 0, col = COL_GRID)
    })
  if (!is.null(y_tab)) res$extra <- list(list(title = "Fordelingen af Y = g(X)", df = y_tab))
  res
}
