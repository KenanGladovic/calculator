# Kapitel 8.4: test med en kritisk værdi c ------------------------------------------------------------
#
# Opgavetypen fra [IPSR] Example 8.23 og de gamle eksamenssæt: en teststørrelse T (én observation X
# eller gennemsnittet X̄), hvis fordeling kendes under H₀ og under H₁, og testet
#   "accepter H₀, hvis T ≤ c"   (eller T ≥ c).
# solve_crit_test() giver
#   c ud fra signifikansniveauet:  α = P(type I-fejl) = P(forkast H₀ | H₀)        ([IPSR] 8.4.2)
#   eller α ud fra et givet c,
#   konklusionen for en observeret værdi,
#   β = P(type II-fejl) = P(accepter H₀ | H₁) og styrken 1 − β, når H₁ er én værdi.
# Familier: normal (X eller X̄ af n, kendt σ²), exponential, chisq og en egen tæthed f(x) på (lo, hi).

CRIT_FAMILIES <- list(
  normal      = list(label = "Normal N(μ, σ²): X eller gennemsnittet X̄", par = "\\mu"),
  exponential = list(label = "Exponential(λ): én observation X", par = "\\lambda"),
  chisq       = list(label = "χ²(k): én observation X", par = "k"),
  custom      = list(label = "Egen tæthed f(x): én observation X", par = "\\theta")
)

# Teststørrelsens fordeling for én parameterværdi. Giver en liste med
#   name                 fordelingen som TeX
#   cdf, q, d            fordelingsfunktion, fraktil og tæthed (tal)
#   tail_tex(upper, c)   P(T > c) (upper = TRUE) eller P(T < c) som formel. c er "c" eller et tal
#   solve_tex(upper, a)  løsningen af tail = a for c, som TeX (uden selve ligningen)
#   r_tail(upper, c)     R-kode for halesandsynligheden, r_crit(upper, a) R-kode for c
#   r_setup              linjer, der skal stå først i R-koden (egen tæthed), range til plottet
crit_dist <- function(family, par = NA, sigma2 = NA, n = 1, f_expr = "", lo = 0, hi = 1, name = "f") {
  cs <- function(c) if (is.character(c)) c else fmt(c)
  cr <- function(c) if (is.character(c)) c else rnum(c)
  switch(family,
    normal = {
      sd <- sqrt(sigma2 / n)
      var_tex <- if (n == 1) fmt(sigma2) else sprintf("\\tfrac{%s}{%s}", fmt(sigma2), fmt(n))
      sd_tex <- sprintf("\\sqrt{%s}", if (n == 1) fmt(sigma2) else sprintf("%s/%s", fmt(sigma2), fmt(n)))
      sd_code <- if (n == 1) sprintf("sqrt(%s)", rnum(sigma2)) else sprintf("sqrt(%s / %s)", rnum(sigma2), rnum(n))
      z_tex <- function(c) sprintf("\\frac{%s}{%s}", if (par == 0) cs(c) else sprintf("%s - %s", cs(c), fmtp(par)), sd_tex)
      list(name = sprintf("N\\left(%s,\\ %s\\right)", fmt(par), var_tex),
           cdf = function(x) pnorm(x, par, sd), q = function(u) qnorm(u, par, sd), d = function(x) dnorm(x, par, sd),
           tail_tex = function(upper, c) sprintf(if (upper) "1 - \\Phi\\left(%s\\right)" else "\\Phi\\left(%s\\right)", z_tex(c)),
           solve_tex = function(upper, a) {
             z <- qnorm(1 - a)
             lead <- if (par == 0) (if (upper) "" else "-") else paste(fmt(par), if (upper) "+" else "-")
             sprintf("%s = %s = %s\\Phi^{-1}(%s) = %s \\;\\Rightarrow\\; c = %s %s \\cdot %s = %s", z_tex("c"),
                     if (upper) sprintf("z_{%s}", fmt(a)) else sprintf("-z_{%s}", fmt(a)), if (upper) "" else "-", fmt(1 - a),
                     fmt(if (upper) z else -z), lead, fmt(z), sd_tex, fmt(if (upper) par + z * sd else par - z * sd))
           },
           r_tail = function(upper, c) sprintf("%spnorm(%s, mean = %s, sd = %s)", if (upper) "1 - " else "", cr(c), rnum(par), sd_code),
           r_crit = function(upper, a) sprintf("qnorm(%s, mean = %s, sd = %s)", if (upper) paste("1 -", rnum(a)) else rnum(a), rnum(par), sd_code),
           r_setup = character(), range = par + c(-4, 4) * sd)
    },
    exponential = {
      if (!is.finite(par) || par <= 0) stop("Raten λ skal være positiv.", call. = FALSE)
      list(name = sprintf("\\text{Exponential}(%s)", fmt(par)),
           cdf = function(x) pexp(x, par), q = function(u) qexp(u, par), d = function(x) dexp(x, par),
           tail_tex = function(upper, c) {
             expo <- if (is.character(c)) paste0(fmt(par), c) else sprintf("%s \\cdot %s", fmt(par), fmt(c))
             sprintf(if (upper) "e^{-%s}" else "1 - e^{-%s}", expo)
           },
           solve_tex = function(upper, a) {
             sprintf("c = -\\frac{\\ln(%s)}{%s} = %s", fmt(if (upper) a else 1 - a), fmt(par), fmt(-log(if (upper) a else 1 - a) / par))
           },
           r_tail = function(upper, c) sprintf("%spexp(%s, rate = %s)", if (upper) "1 - " else "", cr(c), rnum(par)),
           r_crit = function(upper, a) sprintf("qexp(%s, rate = %s)", if (upper) paste("1 -", rnum(a)) else rnum(a), rnum(par)),
           r_setup = character(), range = c(0, qexp(0.999, par)))
    },
    chisq = {
      if (!is.finite(par) || par <= 0) stop("Antallet af frihedsgrader skal være positivt.", call. = FALSE)
      Fn <- sprintf("F_{\\chi^2(%s)}", fmt(par))
      list(name = sprintf("\\chi^2(%s)", fmt(par)),
           cdf = function(x) pchisq(x, par), q = function(u) qchisq(u, par), d = function(x) dchisq(x, par),
           tail_tex = function(upper, c) sprintf(if (upper) "1 - %s(%s)" else "%s(%s)", Fn, cs(c)),
           solve_tex = function(upper, a) {
             sprintf("c = \\chi^2_{%s,\\,%s} = %s", fmt(if (upper) a else 1 - a), fmt(par), fmt(qchisq(if (upper) 1 - a else a, par)))
           },
           r_tail = function(upper, c) sprintf("%spchisq(%s, df = %s)", if (upper) "1 - " else "", cr(c), rnum(par)),
           r_crit = function(upper, a) sprintf("qchisq(%s, df = %s)", if (upper) paste("1 -", rnum(a)) else rnum(a), rnum(par)),
           r_setup = character(), range = c(0, qchisq(0.999, par)))
    },
    custom = {
      if (!nzchar(trimws(f_expr %||% ""))) stop("Skriv tætheden f(x).", call. = FALSE)
      if (!is.finite(lo) || !is.finite(hi)) stop("Tæthedens interval skal have endelige grænser.", call. = FALSE)
      dens <- build_density(f_expr, lo, hi)
      Fnum <- function(x) vapply(x, function(v) if (v <= lo) 0 else if (v >= hi) 1 else integ(dens$f, lo, v), 0)
      A <- antiderivative(f_expr)
      at <- function(v) eval(A$F, list(x = v))
      # F med x erstattet af c (bogstav eller tal), til formlen for halesandsynligheden
      F_sub <- function(c) do.call(substitute, list(A$F, list(x = if (is.character(c)) as.symbol(c) else signif(c, DIGITS))))
      list(name = sprintf("f_X(x) = %s, \\ %s < x < %s", dens$ftex, fmt(lo), fmt(hi)),
           cdf = Fnum, q = function(u) find_quantile(Fnum, u, lo, hi), d = dens$fs,
           tail_tex = function(upper, c) {
             int <- if (upper) sprintf("\\int_{%s}^{%s} %s\\,dx", cs(c), fmt(hi), dens$ftex)
                    else sprintf("\\int_{%s}^{%s} %s\\,dx", fmt(lo), cs(c), dens$ftex)
             if (is.null(A)) return(int)
             val <- if (upper) s_sub(num_expr(at(hi)), F_sub(c)) else s_sub(F_sub(c), num_expr(at(lo)))
             sprintf("%s = %s", int, to_tex(val))
           },
           solve_tex = function(upper, a) {
             v <- find_quantile(Fnum, if (upper) 1 - a else a, lo, hi)
             # Stamfunktionen a·xᵏ: ligningen kan løses med en rod, fx 1 − c² = 0.05 giver c = √0.95
             p <- if (!is.null(A)) poly_of(A$F)
             k <- if (!is.null(p)) length(p) - 1 else 0
             if (k >= 2 && all(abs(p[seq_len(k)]) < 1e-14)) {
               inside <- (if (upper) at(hi) - a else at(lo) + a) / p[k + 1]
               return(sprintf("c = \\sqrt%s{%s} = %s", if (k == 2) "" else sprintf("[%d]", k), fmt(inside), fmt(v)))
             }
             sprintf("c = %s", fmt(v))
           },
           r_tail = function(upper, c) {
             if (upper) sprintf("integrate(%s, %s, %s)$value", name, cr(c), rnum(hi)) else sprintf("integrate(%s, %s, %s)$value", name, rnum(lo), cr(c))
           },
           r_crit = function(upper, a) {
             sprintf("uniroot(function(c) integrate(%s, %s)$value - %s, c(%s, %s))$root", name,
                     if (upper) sprintf("c, %s", rnum(hi)) else sprintf("%s, c", rnum(lo)), rnum(a), rnum(lo), rnum(hi))
           },
           r_setup = sprintf("%s <- function(x) %s", name, f_expr), range = c(lo, hi))
    },
    stop("Ukendt fordeling.", call. = FALSE))
}

# Normalfordelt gennemsnit med n som bogstav (Vinter 2019/20 Opg 5): svaret er en formel i n
crit_normal_symbolic <- function(p0, p1, sigma2, upper, alpha) {
  if (is.na(alpha)) stop("Med n som bogstav skal signifikansniveauet α være givet. Skriv n som et tal for at regne med et givet c.", call. = FALSE)
  z <- qnorm(1 - alpha); s <- sqrt(sigma2)
  sgn <- if (upper) "+" else "-"
  c_tex <- sprintf("%s\\frac{%s}{\\sqrt{n}}", if (p0 == 0) (if (upper) "" else "-") else paste(fmt(p0), sgn), fmt(z * s))
  rule <- if (upper) c("\\le", ">") else c("\\ge", "<")
  # (c − μ)/√(σ²/n), med c alene når μ = 0
  zn <- function(m) sprintf("\\frac{%s}{\\sqrt{%s/n}}", if (m == 0) "c" else sprintf("c - %s", fmtp(m)), fmt(sigma2))
  rc <- function(line, comment) sprintf("%-42s# %s", line, comment)
  steps <- list(
    step(sprintf("Teststørrelsen er gennemsnittet \\(\\bar X\\) af \\(n\\) uafhængige \\(N(\\mu, %s)\\), så \\(\\bar X \\sim N(\\mu, %s/n)\\). Hypoteserne %s:",
                 fmt(sigma2), fmt(sigma2), book_ref("hyp")),
         sprintf("H_0: \\mu = %s: \\ \\bar X \\sim N\\left(%s,\\ \\tfrac{%s}{n}\\right)%s", fmt(p0), fmt(p0), fmt(sigma2),
                 if (is.na(p1)) "" else sprintf(", \\qquad H_1: \\mu = %s: \\ \\bar X \\sim N\\left(%s,\\ \\tfrac{%s}{n}\\right)", fmt(p1), fmt(p1), fmt(sigma2)))),
    step(sprintf("Testet: accepter \\(H_0\\), hvis \\(\\bar X %s c\\), og forkast \\(H_0\\), hvis \\(\\bar X %s c\\). Signifikansniveauet er sandsynligheden for en type I-fejl (at forkaste \\(H_0\\), når \\(H_0\\) er sand). Standardisér \\(\\bar X\\):",
                 rule[1], rule[2]),
         sprintf("\\alpha = P(\\bar X %s c \\mid H_0) = %s", rule[2],
                 sprintf(if (upper) "1 - \\Phi\\left(%s\\right)" else "\\Phi\\left(%s\\right)", zn(p0)))),
    step(sprintf("Sæt lig med \\(\\alpha = %s\\) og løs for \\(c\\). Her er \\(z_{%s} = \\Phi^{-1}(%s) = %s\\):", fmt(alpha), fmt(alpha), fmt(1 - alpha), fmt(z)),
         sprintf("%s = %s%s \\;\\Rightarrow\\; c = %s %s \\cdot \\frac{\\sqrt{%s}}{\\sqrt{n}} = %s",
                 zn(p0), if (upper) "" else "-", fmt(z), if (p0 == 0) (if (upper) "" else "-") else paste(fmt(p0), sgn), fmt(z), fmt(sigma2), c_tex)))
  answers <- list(answer("c", c_tex))
  code <- c(rc(sprintf("z <- qnorm(1 - %s)", rnum(alpha)), "z_alpha"),
            rc("n <- 10", "indsæt stikprøvestørrelsen"),
            rc(sprintf("crit <- %s %s z * sqrt(%s / n)", rnum(p0), sgn, rnum(sigma2)), "kritisk værdi"))
  if (!is.na(p1)) {
    d <- (p1 - p0) / s
    arg <- sprintf("%s%s %s %s\\sqrt{n}", if (upper) "" else "-", fmt(z), if (d >= 0) "-" else "+", fmt(abs(d)))
    pow <- sprintf(if (upper) "1 - \\Phi\\left(%s\\right)" else "\\Phi\\left(%s\\right)", arg)
    steps <- c(steps, list(
      step("Styrken er sandsynligheden for at forkaste \\(H_0\\), når \\(H_1\\) er sand. Den er \\(1 - \\beta\\), hvor \\(\\beta\\) er sandsynligheden for en type II-fejl. Indsæt \\(c\\) og standardisér med middelværdien under \\(H_1\\):",
           sprintf("\\text{styrke} = P(\\bar X %s c \\mid H_1) = %s = %s", rule[2],
                   sprintf(if (upper) "1 - \\Phi\\left(%s\\right)" else "\\Phi\\left(%s\\right)", zn(p1)), pow))))
    answers <- c(answers, list(answer("\\text{Styrke}", pow)))
    code <- c(code, rc(sprintf("%spnorm(crit, mean = %s, sd = sqrt(%s / n))", if (upper) "1 - " else "", rnum(p1), rnum(sigma2)), "styrken"))
  }
  res <- new_result(answers = answers, steps = steps, code = code)
  res$main <- 0
  res
}

solve_crit_test <- function(family, p0 = NA, p1 = NA, sigma2 = NA, n = NA, f0 = "", f1 = "", lo = 0, hi = 1,
                            accept = c("le", "ge"), alpha = NA, crit = NA, obs = NULL) {
  accept <- match.arg(accept)
  if (!family %in% names(CRIT_FAMILIES)) stop("Ukendt fordeling.", call. = FALSE)
  upper <- accept == "le"                       # forkastelsesområdet er T > c
  if (is.na(alpha) && is.na(crit)) stop("Skriv signifikansniveauet α eller den kritiske værdi c.", call. = FALSE)
  if (!is.na(alpha) && (alpha <= 0 || alpha >= 1)) stop("Signifikansniveauet α skal ligge strengt mellem 0 og 1.", call. = FALSE)
  par <- CRIT_FAMILIES[[family]]$par
  obs <- obs[!is.na(obs)]
  if (family != "custom" && is.na(p0)) stop("Skriv parameterens værdi under H₀.", call. = FALSE)
  if (family == "normal") {
    if (is.na(sigma2) || sigma2 <= 0) stop("Skriv den kendte varians σ² (et positivt tal).", call. = FALSE)
    if (length(obs) > 1) {
      if (!is.na(n) && n != length(obs)) {
        stop(sprintf("n = %s passer ikke med de %d observationer. Lad n stå tomt, eller skriv kun gennemsnittet.", fmt_txt(n), length(obs)), call. = FALSE)
      }
      n <- length(obs)
    }
    if (is.na(n)) return(crit_normal_symbolic(p0, p1, sigma2, upper, alpha))
    if (n < 1 || n != round(n)) stop("n skal være et helt tal på mindst 1.", call. = FALSE)
  } else {
    n <- 1
    if (length(obs) > 1) stop("Testet bruger kun én observation. Skriv ét tal.", call. = FALSE)
  }
  has_h1 <- if (family == "custom") nzchar(trimws(f1 %||% "")) else !is.na(p1)
  D0 <- crit_dist(family, p0, sigma2, n, f0, lo, hi, name = "f0")
  D1 <- if (has_h1) crit_dist(family, p1, sigma2, n, f1, lo, hi, name = "f1")
  Tn <- if (family == "normal" && n > 1) "\\bar X" else "X"
  rule <- if (upper) c("\\le", ">") else c("\\ge", "<")
  hyp_tex <- function(k, value, D) {
    if (family == "custom") sprintf("H_%d: \\ %s", k, D$name) else sprintf("H_%d: %s = %s: \\ %s \\sim %s", k, par, fmt(value), Tn, D$name)
  }

  steps <- list(
    step(sprintf("Teststørrelsen er %s. Dens fordeling under hver hypotese %s:",
                 if (Tn == "X") "observationen \\(X\\)" else sprintf("gennemsnittet \\(\\bar X\\) af \\(n = %s\\) uafhængige \\(N(\\mu, %s)\\), som er \\(N(\\mu, %s/%s)\\)", fmt(n), fmt(sigma2), fmt(sigma2), fmt(n)),
                 book_ref("hyp")),
         paste(c(hyp_tex(0, p0, D0), if (has_h1) hyp_tex(1, p1, D1)), collapse = ", \\qquad ")),
    step(sprintf("Testet: accepter \\(H_0\\), hvis \\(%s %s c\\), og forkast \\(H_0\\), hvis \\(%s %s c\\). Signifikansniveauet \\(\\alpha\\) er sandsynligheden for en type I-fejl: at forkaste \\(H_0\\), selv om \\(H_0\\) er sand %s:",
                 Tn, rule[1], Tn, rule[2], book_ref("hyp")),
         sprintf("\\alpha = P(\\text{type I-fejl}) = P(%s %s c \\mid H_0) = %s", Tn, rule[2], D0$tail_tex(upper, "c"))))
  code <- D0$r_setup
  answers <- list()
  if (!is.na(crit)) {
    cval <- crit
    alpha <- if (upper) 1 - D0$cdf(cval) else D0$cdf(cval)
    steps <- c(steps, list(step(sprintf("Indsæt \\(c = %s\\):", fmt(cval)),
                                sprintf("\\alpha = P(%s %s %s \\mid H_0) = %s = %s", Tn, rule[2], fmt(cval), D0$tail_tex(upper, cval), fmt(alpha)))))
    answers <- c(answers, list(answer("\\alpha", alpha, exact = FALSE)))
    code <- c(code, sprintf("crit <- %s", rnum(cval)),
              sprintf("%s   # signifikansniveauet: P(forkast H0 | H0)", D0$r_tail(upper, "crit")))
  } else {
    cval <- D0$q(if (upper) 1 - alpha else alpha)
    steps <- c(steps, list(step(sprintf("Sæt sandsynligheden lig med \\(\\alpha = %s\\), og løs for \\(c\\):", fmt(alpha)),
                                sprintf("%s = %s \\;\\Rightarrow\\; %s", D0$tail_tex(upper, "c"), fmt(alpha), D0$solve_tex(upper, alpha)))))
    answers <- c(answers, list(answer("c", cval, exact = FALSE)))
    code <- c(code, sprintf("crit <- %s   # kritisk værdi: P(forkast H0 | H0) = %s", D0$r_crit(upper, alpha), rnum(alpha)))
  }

  tobs <- NA
  if (length(obs)) {
    tobs <- mean(obs)
    reject <- if (upper) tobs > cval else tobs < cval
    obs_tex <- if (length(obs) > 1) sprintf("\\bar x = \\frac{1}{%d}\\sum x_i = \\frac{%s}{%d} = %s", length(obs), fmt(sum(obs)), length(obs), fmt(tobs))
               else sprintf("%s = %s", if (Tn == "X") "x" else "\\bar x", fmt(tobs))
    steps <- c(steps, list(step(sprintf("Konklusion: den observerede værdi sammenlignes med \\(c\\). Den ligger i %s, så \\(H_0\\) %s på niveau \\(\\alpha = %s\\).",
                                        if (reject) "forkastelsesområdet" else "acceptområdet", if (reject) "forkastes" else "accepteres (kan ikke forkastes)", fmt(signif(alpha, 4))),
                                sprintf("%s %s c = %s", obs_tex, if (tobs > cval) ">" else if (tobs < cval) "<" else "=", fmt(cval)))))
    answers <- c(answers, list(answer("H_0", if (reject) "\\text{forkastes}" else "\\text{accepteres}", rel = ":")))
    code <- c(code, if (length(obs) > 1) sprintf("xbar <- mean(c(%s))", paste(rnum(obs), collapse = ", ")) else sprintf("x <- %s", rnum(tobs)),
              sprintf("%s %s crit   # %s: H0 %s", if (length(obs) > 1) "xbar" else "x", rule[2], if (reject) "TRUE" else "FALSE", if (reject) "forkastes" else "accepteres"))
  }

  if (has_h1) {
    beta <- if (upper) D1$cdf(cval) else 1 - D1$cdf(cval)
    steps <- c(steps, list(
      step(sprintf("Type II-fejl er at acceptere \\(H_0\\), selv om \\(H_1\\) er sand %s. Sandsynligheden kaldes \\(\\beta\\) og regnes med fordelingen under \\(H_1\\):", book_ref("hyp")),
           sprintf("\\beta = P(\\text{type II-fejl}) = P(%s %s %s \\mid H_1) = %s = %s", Tn, rule[1], fmt(cval), D1$tail_tex(!upper, cval), fmt(beta))),
      step("Styrken er sandsynligheden for at forkaste \\(H_0\\), når \\(H_1\\) er sand, altså \\(1 - \\beta\\):",
           sprintf("\\text{styrke} = P(%s %s %s \\mid H_1) = %s = 1 - \\beta = %s", Tn, rule[2], fmt(cval), D1$tail_tex(upper, cval), fmt(1 - beta)))))
    answers <- c(answers, list(answer("\\beta", beta, exact = FALSE), answer("\\text{Styrke}", 1 - beta, exact = FALSE)))
    code <- c(code, D1$r_setup, sprintf("%s   # styrken: P(forkast H0 | H1)", D1$r_tail(upper, "crit")))
  }

  res <- new_result(answers = answers, steps = steps, code = code,
    plot = function() {
      rng <- range(c(D0$range, D1$range, cval, tobs), na.rm = TRUE)
      xs <- seq(rng[1], rng[2], length.out = 600)
      y0 <- D0$d(xs); y1 <- if (has_h1) D1$d(xs)
      # χ²(1) og lignende går mod uendelig i 0: aksen følger kurvernes højde væk fra kanten
      inner <- xs > rng[1] + 0.03 * diff(rng)
      top <- max(c(y0[inner], y1[inner])[is.finite(c(y0[inner], y1[inner]))]) * 1.08
      area <- function(y, keep, col) {
        if (!any(keep)) return(invisible())
        polygon(c(xs[keep][1], xs[keep], xs[keep][sum(keep)]), c(0, pmin(y[keep], top), 0), col = col, border = NA)
      }
      plot(NA, xlim = rng, ylim = c(0, top), xlab = if (Tn == "X") "x" else expression(bar(x)), ylab = "tæthed", bty = "l", las = 1)
      rej <- if (upper) xs >= cval else xs <= cval
      if (has_h1) area(y1, !rej, COL_FILL)
      area(y0, rej, COL_INK)
      lines(xs, pmin(y0, top), col = COL_INK, lwd = 2)
      if (has_h1) lines(xs, pmin(y1, top), col = COL_MARK, lwd = 2, lty = 2)
      abline(v = cval, col = COL_MARK, lwd = 2)
      mtext("c", side = 3, at = cval, col = COL_MARK, line = 0.2)
      if (!is.na(tobs)) points(tobs, 0, pch = 4, cex = 1.6, lwd = 3, col = COL_MARK, xpd = NA)
    },
    plot_caption = c(sprintf("<strong>Forkastelsesområdet er \\(%s %s c\\).</strong> Den fuldt optrukne kurve er tætheden under \\(H_0\\), og det mørke areal er \\(\\alpha\\): sandsynligheden for at havne i forkastelsesområdet, når \\(H_0\\) er sand.%s%s",
                             Tn, rule[2], if (has_h1) " Den stiplede kurve er tætheden under \\(H_1\\), og det lyse areal er \\(\\beta\\): sandsynligheden for at havne i acceptområdet, når \\(H_1\\) er sand." else "",
                             if (!is.na(tobs)) " Krydset er den observerede værdi." else "")))
  res$main <- 0
  res
}
