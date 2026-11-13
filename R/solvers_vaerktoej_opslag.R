# Hurtige opslag: Φ(x), Φ⁻¹(p) og (n k) ----------------------------------------------
#
# Samme tal som man ville slå op i en tabel, men med mellemregningerne vist.
# μ og σ² er valgfrie: er de 0 og 1, er det standardnormalfordelingen direkte.
# (n k) genbruger solve_komb("uordnet_uden", ...) fra kombinatorik.

check_normal_params <- function(sigma2) {
  if (!is.finite(sigma2) || sigma2 <= 0) stop("σ² skal være positiv.", call. = FALSE)
}

solve_phi <- function(x, mu = 0, sigma2 = 1) {
  check_normal_params(sigma2)
  s <- sqrt(sigma2)
  z <- (x - mu) / s
  zr <- round(z, 4)
  v <- pnorm(z)
  standard <- mu == 0 && sigma2 == 1
  steps <- list()

  if (!standard) {
    steps <- c(steps, list(step("Standardisér: hvis \\(X \\sim N(\\mu, \\sigma^2)\\), er \\(Z = (X - \\mu)/\\sigma \\sim N(0, 1)\\). Husk at \\(\\sigma\\) er kvadratroden af variansen.",
      tpl("z = \\frac{x - \\mu}{\\sigma} = \\frac{`x` - `m`}{\\sqrt{`s2`}} = \\frac{`d`}{`s`} = `z`",
          x = x, m = fmtp(mu), s2 = sigma2, d = x - mu, s = s, z = zr))))
  }
  if (z < 0) {
    steps <- c(steps, list(step("Tabeller viser kun positive \\(z\\). Brug at \\(N(0, 1)\\) er symmetrisk om 0:",
      tpl("\\Phi(`z`) = 1 - \\Phi(`az`) = 1 - `pa` = `v`", z = zr, az = -zr, pa = pnorm(-z), v = v))))
  } else {
    steps <- c(steps, list(step("Slå op i \\(\\Phi\\), fordelingsfunktionen for \\(N(0, 1)\\). Det er arealet til venstre for \\(z\\):",
      tpl("\\Phi(`z`) = `v`", z = zr, v = v))))
  }
  steps <- c(steps, list(step("Arealet til højre er komplementet:",
    tpl("P(Z > `z`) = 1 - \\Phi(`z`) = `w`", z = zr, w = 1 - v))))

  lab_le <- if (standard) tpl("\\Phi(`z`)", z = zr) else tpl("P(X \\le `x`) = \\Phi(`z`)", x = x, z = zr)
  lab_gt <- if (standard) tpl("1 - \\Phi(`z`)", z = zr) else tpl("P(X > `x`)", x = x)
  answers <- list(answer(lab_le, v, exact = FALSE), answer(lab_gt, 1 - v, exact = FALSE))

  if (z > 0) {
    both <- 2 * v - 1
    steps <- c(steps, list(step("Symmetrisk interval om midten (bruges til fx 95 %-intervaller):",
      tpl("P(-`z` \\le Z \\le `z`) = 2\\Phi(`z`) - 1 = `b`", z = zr, b = both))))
    answers <- c(answers, list(answer(tpl("P(|Z| \\le `z`)", z = zr), both, exact = FALSE)))
  }

  code <- if (standard) c(sprintf("pnorm(%s)", rnum(x)), sprintf("1 - pnorm(%s)", rnum(x))) else
    c(sprintf("pnorm(%s, mean = %s, sd = sqrt(%s))", rnum(x), rnum(mu), rnum(sigma2)),
      sprintf("pnorm(%s)   # samme, via z", rnum(signif(z, 10))))
  new_result(answers, steps, code = code)
}

solve_phi_inv <- function(p, mu = 0, sigma2 = 1) {
  if (!is.finite(p) || p <= 0 || p >= 1) stop("p skal ligge strengt mellem 0 og 1.", call. = FALSE)
  check_normal_params(sigma2)
  s <- sqrt(sigma2)
  z <- qnorm(p)
  zr <- round(z, 4)
  standard <- mu == 0 && sigma2 == 1

  steps <- list(step("Find \\(z\\), så arealet til venstre for \\(z\\) er \\(p\\). Det er den omvendte vej af et \\(\\Phi\\)-opslag:",
    tpl("\\Phi(z) = `p` \\;\\Rightarrow\\; z = \\Phi^{-1}(`p`) = `z`", p = p, z = zr)))
  if (p < 0.5) {
    steps <- c(steps, list(step("Tabeller viser kun \\(p \\ge 0.5\\). Brug symmetrien, så \\(z\\) bliver negativ:",
      tpl("\\Phi^{-1}(`p`) = -\\Phi^{-1}(`q`) = -`az` = `z`", p = p, q = 1 - p, az = -zr, z = zr))))
  }
  answers <- list(answer(tpl("z = \\Phi^{-1}(`p`)", p = p), z, exact = FALSE))
  code <- sprintf("qnorm(%s)", rnum(p))

  if (!standard) {
    x <- mu + s * z
    steps <- c(steps, list(step("Regn tilbage til \\(X\\) med \\(X = \\mu + \\sigma Z\\):",
      tpl("x = \\mu + \\sigma z = `m` + \\sqrt{`s2`} \\cdot `zp` = `x`", m = mu, s2 = sigma2, zp = fmtp(zr), x = x))))
    answers <- c(answers, list(answer("x", x, exact = FALSE)))
    code <- c(code, sprintf("qnorm(%s, mean = %s, sd = sqrt(%s))", rnum(p), rnum(mu), rnum(sigma2)))
  }

  new_result(answers, steps, code = code,
    notes = list("Til tosidede intervaller og test med niveau \\(\\alpha\\) bruges \\(p = 1 - \\alpha/2\\). Fx giver \\(p = 0.975\\) \\(z \\approx 1.96\\) til et 95 %-interval."))
}

# Lille brøk (nævner højst maxden) eller NULL. Store nævnere ville "genkende" alt.
small_frac <- function(x, maxden = 60) {
  if (abs(x - round(x)) < 1e-10) return(round(x))
  f <- as_fraction(x, maxden, 1e-10)
  if (is.null(f)) NULL else f[1] / f[2]
}

# Genkend en konstant: brøk, eller brøk gange π, e, √2, √3, ln 2 osv. Ellers NULL
recognize_constant <- function(v) {
  if (!is.finite(v)) return(NULL)
  if (abs(v - round(v)) < 1e-10) return(fmt(round(v)))
  if (!is.null(small_frac(v, 1000))) return(val_tex(small_frac(v, 1000)))
  known <- list(list(k = pi, tex = "\\pi"), list(k = exp(1), tex = "e"), list(k = sqrt(2), tex = "\\sqrt{2}"),
                list(k = sqrt(3), tex = "\\sqrt{3}"), list(k = log(2), tex = "\\ln 2"), list(k = log(3), tex = "\\ln 3"),
                list(k = pi^2, tex = "\\pi^2"), list(k = sqrt(pi), tex = "\\sqrt{\\pi}"))
  for (c in known) {
    s <- small_frac(v / c$k)
    if (!is.null(s) && s != 0) {
      coef <- if (s == 1) "" else if (s == -1) "-" else val_tex(s)
      return(paste0(coef, c$tex))
    }
  }
  # a + b·π, a + b·e eller a + b·ln 2 med små brøker (fx e - 2 eller 4 ln 2 - 7/4 fra partiel integration)
  for (c in known[c(1, 2, 5, 6)]) for (b in c(-6:-1, 1:6)) {
    a <- small_frac(v - b * c$k, 12)
    if (!is.null(a)) {
      bt <- if (b == 1) c$tex else if (b == -1) paste0("-", c$tex) else paste0(b, c$tex)
      at <- val_tex(a)
      return(if (abs(a) < 1e-12) bt else if (a > 0) paste(bt, "+", at) else paste(bt, "-", val_tex(-a)))
    }
  }
  # Polynomium i e af grad 2, fx e² − 2e + 1 = E[e^{X+Y}] for to uafhængige Uniform(0, 1)
  e1 <- exp(1)
  for (b2 in c(-4:-1, 1:4)) for (b1 in -6:6) {
    a <- small_frac(v - b2 * e1^2 - b1 * e1, 12)
    if (!is.null(a)) {
      term <- function(k, tex, first) {
        if (k == 0) return("")
        mag <- if (abs(k) == 1 && nzchar(tex)) "" else val_tex(abs(k))
        paste0(if (k < 0) (if (first) "-" else " - ") else if (first) "" else " + ", mag, tex)
      }
      return(paste0(term(b2, "e^{2}", TRUE), term(b1, "e", FALSE), term(a, "", FALSE)))
    }
  }
  NULL
}

# Integral: stamfunktion med reglerne fra noterne (hvis de rækker) og numerisk værdi.
# Uden a og b: kun stamfunktionen (ubestemt integral).
solve_integral <- function(g_expr, a = NA, b = NA) {
  g <- make_fun(g_expr, "x")
  gl <- str2lang(g_expr)
  gtex <- to_tex(gl)
  sym <- antiderivative(gl)
  definite <- !is.na(a) || !is.na(b)
  if (definite && (is.na(a) || is.na(b))) stop("Angiv både a og b, eller lad begge stå tomme for en stamfunktion.", call. = FALSE)

  steps <- list()
  if (!is.null(sym)) {
    steps <- c(steps, list(step("Find en stamfunktion med reglerne fra overblikket over integrationsregler:")), sym$steps,
      list(step("Stamfunktionen (plus en vilkårlig konstant k):", sprintf("F(x) = %s", to_tex(sym$F))),
           step("Gør prøve: differentiér \\(F\\). Appen har tjekket, at \\(F\'(x) = f(x)\\) i flere punkter.",
                sprintf("F'(x) = %s", to_tex(gl)))))
  } else {
    steps <- c(steps, list(step(paste0("Reglerne fra noterne (de 5 grundregler, (a)–(d), partiel integration og substitution) finder ingen stamfunktion. ",
                                       if (definite) "Værdien findes numerisk nedenfor." else "Angiv a og b for at få værdien numerisk."))))
  }

  if (!definite) {
    if (is.null(sym)) stop("Reglerne fra noterne finder ingen stamfunktion til dette udtryk. Angiv a og b for at få integralets værdi numerisk.", call. = FALSE)
    return(new_result(list(answer(sprintf("\\int %s\\,dx", gtex), paste(to_tex(sym$F), "+ k"))), steps,
                      code = c(sprintf("F <- function(x) %s", paste(deparse(sym$F), collapse = "")),
                               sprintf("D(quote(%s), \"x\")   # prøve: skal give integranden", paste(deparse(sym$F), collapse = "")))))
  }

  if (a >= b) stop("a skal være mindre end b.", call. = FALSE)
  r <- tryCatch(integrate(g, a, b, subdivisions = 2000L, rel.tol = 1e-12),
                error = function(e) stop(sprintf("Integralet kunne ikke beregnes (%s). Divergerer det?", conditionMessage(e)), call. = FALSE))
  v <- r$value
  closed <- recognize_constant(v)
  # Grænser som π/2 vises pænt i stedet for 1.5708
  bt <- function(x) if (is.infinite(x)) fmt(x) else { rc <- recognize_constant(x); if (is.null(rc)) fmt(x) else rc }
  a_num <- a; b_num <- b
  a <- bt(a_num); b <- bt(b_num)

  if (!is.null(sym) && is.finite(a_num) && is.finite(b_num)) {
    Fv <- function(t) eval(sym$F, list2env(list(x = t), parent = baseenv()))
    Fa <- Fv(a_num); Fb <- Fv(b_num)
    steps <- c(steps, list(step("Indsæt grænserne:",
      tpl("\\int_{`a`}^{`b`} `g`\\,dx = \\Big[F(x)\\Big]_{`a`}^{`b`} = F(`b`) - F(`a`) = `fb` - `fa` = `v`",
          a = a, b = b, g = gtex, fb = Fb, fa = Fa, v = Fb - Fa))))
  } else if (!is.null(sym)) {
    steps <- c(steps, list(step("En grænse er uendelig: \\(F(x)\\) skal tages som grænseværdi. Værdien er fundet numerisk.")))
  }
  steps <- c(steps, list(
    step("Kontrol med numerisk integration (integrate()):",
         tpl("\\int_{`a`}^{`b`} `g` \\,dx = `v` \\quad (\\text{numerisk usikkerhed højst } `err`)", a = a, b = b, g = gtex, v = v, err = signif(r$abs.error, 2)))))
  if (!is.null(closed) && closed != fmt(v)) {   # "1 = 1" giver ingen mening
    steps <- c(steps, list(step("Tallet genkendes som en pæn konstant, det eksakte svar:", sprintf("%s = %s", closed, fmt(v)))))
  } else if (is.null(sym)) {
    steps <- c(steps, list(step("Tallet ligner ikke en simpel brøk eller brøk gange \\(\\pi\\), \\(e\\), \\(\\ln 2\\) eller \\(\\sqrt{2}\\). Sammenlign med din egen eksakte værdi som decimaltal.")))
  }
  answers <- list(answer(tpl("\\int_{`a`}^{`b`} `g`\\,dx", a = a, b = b, g = gtex), v, exact = FALSE, exact_tex = closed))
  if (!is.null(sym)) answers <- c(answers, list(answer("F(x)", to_tex(sym$F))))
  new_result(answers, steps, code = c(sprintf("integrate(function(x) %s, %s, %s)$value", g_expr, rnum(a_num), rnum(b_num)),
                                      if (!is.null(sym)) sprintf("D(quote(%s), \"x\")   # prøve af stamfunktionen", paste(deparse(sym$F), collapse = ""))))
}

# Mindste n så et udtryk i n opfylder en ulighed, fx 1 - (5/6)^n >= 1/2
MIN_N_RELS <- c("≥" = ">=", ">" = ">", "≤" = "<=", "<" = "<")

solve_min_n <- function(expr, rel = ">=", target, n_from = 1, n_max = 1e6) {
  h <- make_fun(expr, "n")
  cmp <- switch(rel, ">=" = function(v) v >= target - 1e-12, ">" = function(v) v > target,
                "<=" = function(v) v <= target + 1e-12, "<" = function(v) v < target)
  n <- n_from
  # Hurtigt: prøv i blokke for at undgå mange enkeltkald
  found <- NA
  while (n <= n_max) {
    ns <- seq(n, min(n + 999, n_max))
    ok <- cmp(h(ns))
    if (any(ok, na.rm = TRUE)) { found <- ns[which(ok)[1]]; break }
    n <- n + 1000
  }
  if (is.na(found)) stop(sprintf("Ingen n mellem %s og %s opfylder betingelsen.", n_from, format(n_max, scientific = FALSE)), call. = FALSE)
  etex <- to_tex(str2lang(expr))
  rel_tex <- switch(rel, ">=" = "\\ge", ">" = ">", "<=" = "\\le", "<" = "<")
  around <- max(n_from, found - 3):(found + 2)
  tab <- data.frame(check.names = FALSE, n = around, "værdi" = h(around),
                    "opfyldt?" = ifelse(cmp(h(around)), "ja", "nej"))
  steps <- list(
    step("Prøv \\(n = 1, 2, 3, \\ldots\\) indtil betingelsen er opfyldt første gang:",
         tpl("`e` \\; `r` \\; `t`", e = etex, r = rel_tex, t = target)),
    step(NULL, tpl("n = `a`: \\; `va`, \\qquad n = `b`: \\; `vb`", a = found - 1, va = h(found - 1), b = found, vb = h(found))),
    step("Tjek gerne med logaritmer i hånden. Fx \\(1 - (1 - p)^n \\ge q \\Leftrightarrow n \\ge \\ln(1 - q)/\\ln(1 - p)\\), og rund op.")
  )
  new_result(list(answer("n", found)), steps, table = tab,
             code = c(sprintf("h <- function(n) %s", expr), sprintf("n <- %s:%s", n_from, found + 10),
                      sprintf("min(n[h(n) %s %s])", rel, rnum(target))))
}
