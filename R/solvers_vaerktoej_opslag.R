# Hurtige opslag: Φ(x), Φ⁻¹(p) og (n k) ----------------------------------------------
#
# Samme tal som man ville slå op i en tabel, men med mellemregningerne vist.
# μ og σ² er valgfrie: er de 0 og 1, er det standardnormalfordelingen direkte.
# (n k) genbruger solve_komb("uordnet_uden", ...) fra kombinatorik.

check_normal_params <- function(sigma2) {
  if (!is.finite(sigma2) || sigma2 <= 0) stop("σ² must be positive.", call. = FALSE)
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
    steps <- c(steps, list(step("Standardize: if \\(X \\sim N(\\mu, \\sigma^2)\\), then \\(Z = (X - \\mu)/\\sigma \\sim N(0, 1)\\). Remember that \\(\\sigma\\) is the square root of the variance.",
      tpl("z = \\frac{x - \\mu}{\\sigma} = \\frac{`x` - `m`}{\\sqrt{`s2`}} = \\frac{`d`}{`s`} = `z`",
          x = x, m = fmtp(mu), s2 = sigma2, d = x - mu, s = s, z = zr))))
  }
  if (z < 0) {
    steps <- c(steps, list(step("Tables only show positive \\(z\\). Use that \\(N(0, 1)\\) is symmetric about 0:",
      tpl("\\Phi(`z`) = 1 - \\Phi(`az`) = 1 - `pa` = `v`", z = zr, az = -zr, pa = pnorm(-z), v = v))))
  } else {
    steps <- c(steps, list(step("Look up \\(\\Phi\\), the CDF of \\(N(0, 1)\\). It is the area to the left of \\(z\\):",
      tpl("\\Phi(`z`) = `v`", z = zr, v = v))))
  }
  steps <- c(steps, list(step("The area to the right is the complement:",
    tpl("P(Z > `z`) = 1 - \\Phi(`z`) = `w`", z = zr, w = 1 - v))))

  lab_le <- if (standard) tpl("\\Phi(`z`)", z = zr) else tpl("P(X \\le `x`) = \\Phi(`z`)", x = x, z = zr)
  lab_gt <- if (standard) tpl("1 - \\Phi(`z`)", z = zr) else tpl("P(X > `x`)", x = x)
  answers <- list(answer(lab_le, v, exact = FALSE), answer(lab_gt, 1 - v, exact = FALSE))

  if (z > 0) {
    both <- 2 * v - 1
    steps <- c(steps, list(step("Symmetric interval about the centre (used e.g. for 95 % intervals):",
      tpl("P(-`z` \\le Z \\le `z`) = 2\\Phi(`z`) - 1 = `b`", z = zr, b = both))))
    answers <- c(answers, list(answer(tpl("P(|Z| \\le `z`)", z = zr), both, exact = FALSE)))
  }

  code <- if (standard) c(sprintf("pnorm(%s)", rnum(x)), sprintf("1 - pnorm(%s)", rnum(x))) else
    c(sprintf("pnorm(%s, mean = %s, sd = sqrt(%s))", rnum(x), rnum(mu), rnum(sigma2)),
      sprintf("pnorm(%s)   # same, via z", rnum(signif(z, 10))))
  new_result(answers, steps, code = code)
}

solve_phi_inv <- function(p, mu = 0, sigma2 = 1) {
  if (!is.finite(p) || p <= 0 || p >= 1) stop("p must lie strictly between 0 and 1.", call. = FALSE)
  check_normal_params(sigma2)
  s <- sqrt(sigma2)
  z <- qnorm(p)
  zr <- round(z, 4)
  standard <- mu == 0 && sigma2 == 1

  steps <- list(step("Find \\(z\\) so that the area to the left of \\(z\\) is \\(p\\). It is the other way round of a \\(\\Phi\\) look-up:",
    tpl("\\Phi(z) = `p` \\;\\Rightarrow\\; z = \\Phi^{-1}(`p`) = `z`", p = p, z = zr)))
  if (p < 0.5) {
    steps <- c(steps, list(step("Tables only show \\(p \\ge 0.5\\). Use the symmetry, so \\(z\\) becomes negative:",
      tpl("\\Phi^{-1}(`p`) = -\\Phi^{-1}(`q`) = -`az` = `z`", p = p, q = 1 - p, az = -zr, z = zr))))
  }
  answers <- list(answer(tpl("z = \\Phi^{-1}(`p`)", p = p), z, exact = FALSE))
  code <- sprintf("qnorm(%s)", rnum(p))

  if (!standard) {
    x <- mu + s * z
    steps <- c(steps, list(step("Convert back to \\(X\\) with \\(X = \\mu + \\sigma Z\\):",
      tpl("x = \\mu + \\sigma z = `m` + \\sqrt{`s2`} \\cdot `zp` = `x`", m = mu, s2 = sigma2, zp = fmtp(zr), x = x))))
    answers <- c(answers, list(answer("x", x, exact = FALSE)))
    code <- c(code, sprintf("qnorm(%s, mean = %s, sd = sqrt(%s))", rnum(p), rnum(mu), rnum(sigma2)))
  }

  new_result(answers, steps, code = code,
    notes = list("For two-sided intervals and tests at level \\(\\alpha\\), \\(p = 1 - \\alpha/2\\) is used. E.g. \\(p = 0.975\\) gives \\(z \\approx 1.96\\) for a 95 % interval."))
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
  if (is.na(found)) stop(sprintf("No n between %s and %s satisfies the condition.", n_from, format(n_max, scientific = FALSE)), call. = FALSE)
  etex <- to_tex(str2lang(expr))
  rel_tex <- switch(rel, ">=" = "\\ge", ">" = ">", "<=" = "\\le", "<" = "<")
  around <- max(n_from, found - 3):(found + 2)
  tab <- data.frame(check.names = FALSE, n = around, "value" = h(around),
                    "satisfied?" = ifelse(cmp(h(around)), "yes", "no"))
  steps <- list(
    step("Try \\(n = 1, 2, 3, \\ldots\\) until the condition is satisfied for the first time:",
         tpl("`e` \\; `r` \\; `t`", e = etex, r = rel_tex, t = target)),
    step(NULL, tpl("n = `a`: \\; `va`, \\qquad n = `b`: \\; `vb`", a = found - 1, va = h(found - 1), b = found, vb = h(found))),
    step("Feel free to check with logarithms by hand. E.g. \\(1 - (1 - p)^n \\ge q \\Leftrightarrow n \\ge \\ln(1 - q)/\\ln(1 - p)\\), and round up.")
  )
  new_result(list(answer("n", found)), steps, table = tab,
             code = c(sprintf("h <- function(n) %s", expr), sprintf("n <- %s:%s", n_from, found + 10),
                      sprintf("min(n[h(n) %s %s])", rel, rnum(target))))
}
