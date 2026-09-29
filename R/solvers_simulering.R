# Simulering (Monte Carlo) ------------------------------------------------------------
#
# Store tals lov: gennemsnittet af N uafhængige kopier af g(X) nærmer sig E[g(X)].
# Integraler: ∫_a^b g(x) dx = (b - a) · E[g(U)] med U ~ Uniform(a, b).
# set.seed() gør resultatet reproducerbart, så appen er deterministisk.

cont_support <- function(dist, P) {
  switch(dist, uniform = c(P$a, P$b), exponential = c(0, Inf), gamma = c(0, Inf), normal = c(-Inf, Inf))
}

# Den eksakte værdi af E[h(X)] til sammenligning (sum eller integral)
exact_expect <- function(dist, P, h) {
  spec <- dist_spec(dist)
  if (spec$kind == "disc") {
    # Hele halen tages med (op til 5000 værdier), fordi h(x) kan vokse hurtigt, fx e^x
    sup <- spec$support(P)
    xs <- seq(sup[1], if (is.finite(sup[2])) sup[2] else sup[1] + 5000)
    p <- spec$d(xs, P)
    v <- suppressWarnings(h(xs))
    ok <- p > 0 & is.finite(v)
    return(sum(v[ok] * p[ok]))
  }
  s <- cont_support(dist, P)
  integ_or_inf(function(x) h(x) * spec$d(x, P), s[1], s[2])
}

mc_summary_steps <- function(est, se, N) {
  list(
    step("Store tals lov: gennemsnittet af mange uafhængige simulationer nærmer sig middelværdien. Usikkerheden (standardfejlen) falder som 1/√N:",
         tpl("\\text{SE} = \\frac{s}{\\sqrt{N}} = `se`", se = se)),
    step("Et omtrentligt 95 %-interval for den sande værdi:",
         tpl("`e` \\pm 1.96 \\cdot `se` = [`l`, `u`]", e = est, se = se, l = est - 1.96 * se, u = est + 1.96 * se))
  )
}

running_mean_plot <- function(vals, exact, ylab) {
  function() {
    n <- length(vals)
    idx <- unique(round(exp(seq(log(10), log(n), length.out = 300))))
    rm <- cumsum(vals)[idx] / idx
    plot(idx, rm, type = "l", log = "x", lwd = 2, col = COL_INK, xlab = "antal simulationer (logaritmisk akse)",
         ylab = ylab, bty = "l", las = 1, ylim = range(c(rm[-(1:5)], exact), finite = TRUE))
    if (is.finite(exact)) abline(h = exact, col = COL_MARK, lty = 2, lwd = 2)
  }
}

solve_mc_expect <- function(dist, P, g_expr = "x", N = 10000, seed = 1) {
  if (N < 10 || N > 1e7) stop("N skal ligge mellem 10 og 10.000.000.", call. = FALSE)
  spec <- dist_spec(dist)
  g <- make_fun(g_expr, "x")
  set.seed(seed)
  x <- DIST_SAMPLERS[[dist]]$r(N, P)
  gx <- g(x)
  if (any(!is.finite(gx))) stop("g(x) giver uendelige eller ugyldige værdier for nogle af de simulerede x.", call. = FALSE)
  est <- mean(gx); s <- sd(gx); se <- s / sqrt(N)
  ex <- exact_expect(dist, P, g)
  ex2 <- exact_expect(dist, P, function(t) g(t)^2)
  exV <- if (is.finite(ex) && is.finite(ex2)) ex2 - ex^2 else NA
  gtex <- to_tex(str2lang(g_expr))
  name <- dist_name_tex(dist, P)

  steps <- c(list(
    step(sprintf("Simulér N = %s uafhængige værdier af X og beregn g(x) for hver:", format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)),
         sprintf("X_1, \\ldots, X_N \\sim %s, \\quad g(x) = %s", name, gtex)),
    step("Estimatet er gennemsnittet:", tpl("\\hat{E}[g(X)] = \\frac{1}{N} \\sum_{i=1}^{N} g(X_i) = `e`", e = est)),
    step("Variansen af g(X) estimeres med stikprøvevariansen:", tpl("\\widehat{\\operatorname{Var}}(g(X)) = s^2 = `v`", v = s^2))
  ), mc_summary_steps(est, se, N))
  if (is.finite(ex)) {
    steps <- c(steps, list(step(
      if (spec$kind == "disc") "Eksakt værdi til sammenligning (sum over de mulige værdier):" else "Eksakt værdi til sammenligning (numerisk integral):",
      tpl("E[g(X)] = `e`, \\quad \\text{afvigelse} = `d` \\approx `k` \\cdot \\text{SE}", e = ex, d = est - ex, k = round((est - ex) / se, 2)))))
  }

  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("x <- %s", DIST_SAMPLERS[[dist]]$code(P)),
            sprintf("gx <- %s   # g(x)", gsub("\\bx\\b", "x", g_expr)),
            "mean(gx)             # estimat af E[g(X)]",
            "var(gx)              # estimat af Var(g(X))",
            "sd(gx) / sqrt(N)     # standardfejl")
  answers <- list(answer("\\hat{E}[g(X)]", est, exact = FALSE),
                  answer("\\widehat{\\operatorname{Var}}(g(X))", s^2, exact = FALSE),
                  answer("\\text{SE}", se, exact = FALSE))
  if (is.finite(ex)) answers <- c(answers, list(answer("E[g(X)]\\ (\\text{eksakt})", ex, exact = FALSE)))
  if (is.finite(exV)) answers <- c(answers, list(answer("\\operatorname{Var}(g(X))\\ (\\text{eksakt})", exV, exact = FALSE)))

  new_result(answers, steps, code = code,
    notes = list("Samme seed giver samme tal hver gang. Skift seed for at se, hvor meget estimatet svinger."),
    plot_caption = c("<b>Løbende gennemsnit.</b> Kurven viser gennemsnittet af de første n simulationer. Den stiplede sorte linje er den eksakte værdi. Efterhånden som n vokser, falder kurven til ro omkring den: det er store tals lov."),
    plot = running_mean_plot(gx, ex, "gennemsnit af g(X)"))
}

solve_mc_integral <- function(g_expr, a, b, N = 10000, seed = 1) {
  if (!is.finite(a) || !is.finite(b)) stop("Grænserne skal være endelige. Ved uendelige grænser: skriv integralet som E[g(X)] for en passende fordeling.", call. = FALSE)
  if (a >= b) stop("a skal være mindre end b.", call. = FALSE)
  if (N < 10 || N > 1e7) stop("N skal ligge mellem 10 og 10.000.000.", call. = FALSE)
  g <- make_fun(g_expr, "x")
  set.seed(seed)
  u <- runif(N, a, b)
  gu <- g(u)
  if (any(!is.finite(gu))) stop("g(x) giver uendelige eller ugyldige værdier i intervallet.", call. = FALSE)
  w <- b - a
  est <- w * mean(gu); se <- w * sd(gu) / sqrt(N)
  ex <- integ_or_inf(g, a, b)
  gtex <- to_tex(str2lang(g_expr))

  steps <- c(list(
    step("Skriv integralet som en middelværdi. Hvis U ~ Uniform(a, b), er tætheden 1/(b − a), så:",
         tpl("\\int_{`a`}^{`b`} `g` \\,dx = (b - a) \\cdot E[g(U)] = `w` \\cdot E[g(U)]", a = a, b = b, g = gtex, w = w)),
    step(sprintf("Simulér N = %s uniforme værdier og tag gennemsnittet:", format(N, big.mark = ".", decimal.mark = ",", scientific = FALSE)),
         tpl("\\int \\approx `w` \\cdot \\frac{1}{N}\\sum_{i=1}^{N} g(U_i) = `w` \\cdot `m` = `e`", w = w, m = mean(gu), e = est))
  ), mc_summary_steps(est, se, N))
  if (is.finite(ex)) steps <- c(steps, list(step("Eksakt værdi med integrate() til sammenligning:", tpl("\\int_{`a`}^{`b`} `g`\\,dx = `e`", a = a, b = b, g = gtex, e = ex))))

  code <- c(sprintf("set.seed(%s)", seed), sprintf("N <- %s", format(N, scientific = FALSE)),
            sprintf("u <- runif(N, min = %s, max = %s)", rnum(a), rnum(b)),
            sprintf("g <- function(x) %s", g_expr),
            sprintf("(%s - %s) * mean(g(u))          # Monte Carlo-estimat", rnum(b), rnum(a)),
            sprintf("(%s - %s) * sd(g(u)) / sqrt(N)  # standardfejl", rnum(b), rnum(a)),
            sprintf("integrate(g, %s, %s)$value       # eksakt til sammenligning", rnum(a), rnum(b)))
  answers <- list(answer("\\text{MC-estimat}", est, exact = FALSE), answer("\\text{SE}", se, exact = FALSE))
  if (is.finite(ex)) answers <- c(answers, list(answer(tpl("\\int_{`a`}^{`b`} `g`\\,dx", a = a, b = b, g = gtex), ex)))

  new_result(answers, steps, code = code,
    notes = list("Samme seed giver samme tal hver gang. Skift seed for at se, hvor meget estimatet svinger."),
    plot_caption = "<b>Løbende estimat</b> af integralet efter n simulationer. Den stiplede sorte linje er den eksakte værdi.",
    plot = running_mean_plot(w * gu, ex, "estimat af integralet"))
}
