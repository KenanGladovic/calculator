# Kapitel 7: normalapproksimation (CLT) og mindste n ------------------------------------------
#
# solve_clt(): S = X₁ + … + Xₙ (eller X̄ = S/n) for uafhængige Xᵢ med samme fordeling.
#   Viser den eksakte sandsynlighed (når fordelingen af S kendes, fx Poisson(nλ) eller Gamma(n, λ))
#   og normalapproksimationen side om side, for heltallige S også med kontinuitetskorrektion.
# solve_min_n(): mindste n, så X̄ ligger højst ε fra μ med sandsynlighed 1 − α.

# Fordelingen af summen af n uafhængige kopier, når den er en standardfordeling
sum_dist <- function(dist, P, n) {
  switch(dist,
    poisson = list(dist = "poisson", P = list(lambda = n * P$lambda)),
    bernoulli = list(dist = "binomial", P = list(n = n, p = P$p)),
    binomial = list(dist = "binomial", P = list(n = n * P$n, p = P$p)),
    geometric = list(dist = "pascal", P = list(m = n, p = P$p)),
    normal = list(dist = "normal", P = list(mu = n * P$mu, sigma2 = n * P$sigma2)),
    exponential = list(dist = "gamma", P = list(alpha = n, lambda = P$lambda)),
    gamma = list(dist = "gamma", P = list(alpha = n * P$alpha, lambda = P$lambda)),
    NULL)
}

solve_clt <- function(dist, P, n = 1, what = c("sum", "mean"), a = -Inf, b = Inf, a_op = "le", b_op = "le") {
  what <- match.arg(what)
  if (n < 1 || abs(n - round(n)) > 1e-9) stop("n must be an integer ≥ 1.", call. = FALSE)
  if (!(a < b) && !(a == b && a_op == "le" && b_op == "le")) stop("The lower limit must be less than the upper one.", call. = FALSE)
  spec <- dist_spec(dist)
  mu <- spec$mean(P); s2 <- spec$var(P)
  disc <- spec$kind == "disc"
  # Grænserne for S (for X̄ ganges med n)
  sa <- if (what == "mean") a * n else a; sb <- if (what == "mean") b * n else b
  ES <- n * mu; VS <- n * s2; sdS <- sqrt(VS)
  V <- if (what == "sum") "S" else "\\bar X"
  op_tex <- c(le = "\\le", lt = "<")
  ev_for <- function(V, a, b) {
    if (is.infinite(a)) sprintf("%s %s %s", V, op_tex[[b_op]], fmt(b))
    else if (is.infinite(b)) sprintf("%s %s %s", V, if (a_op == "le") "\\ge" else ">", fmt(a))
    else sprintf("%s %s %s %s %s", fmt(a), op_tex[[a_op]], V, op_tex[[b_op]], fmt(b))
  }
  ev_tex <- ev_for(V, a, b)
  dn <- dist_name_tex(dist, P)
  steps <- list(step(if (n == 1) sprintf("\\(S = X\\) with \\(X \\sim %s\\):", dn) else sprintf("\\(S = X_1 + \\dots + X_{%d}\\) for independent \\(X_i \\sim %s\\)%s:", n, dn, if (what == "mean") ", and \\(\\bar X = S/n\\)" else ""),
                     tpl("E[S] = n\\,E[X] = `es`, \\qquad \\operatorname{Var}(S) = n\\operatorname{Var}(X) = `vs`",
                         es = ES, vs = VS)))
  if (what == "mean") steps <- c(steps, list(step("Rewrite the event for \\(\\bar X\\) as an event for \\(S = n\\bar X\\):",
                                                  sprintf("P(%s) = P(%s)", ev_tex, ev_for("S", sa, sb)))))
  answers <- list(); code <- character()
  # Heltallig S: < og ≤ omskrives, så grænserne er med
  if (disc) {
    lo <- if (is.infinite(sa)) -Inf else if (a_op == "lt") floor(sa) + 1 else ceiling(sa - 1e-9)
    hi <- if (is.infinite(sb)) Inf else if (b_op == "lt") ceiling(sb) - 1 else floor(sb + 1e-9)
  } else { lo <- sa; hi <- sb }
  # Eksakt
  sd <- sum_dist(dist, P, n)
  if (!is.null(sd)) {
    ex <- dist_interval_prob(sd$dist, sd$P, lo, hi)
    why <- if (n == 1) "The exact probability with the distribution itself" else
      sprintf("The exact distribution of the sum is known %s",
              if (dist %in% c("exponential", "gamma")) sheet_ref("saetning_b") else book_ref("summer"))
    steps <- c(steps, list(step(paste0(why, ":"), sprintf("S \\sim %s, \\qquad P(%s \\le S \\le %s) = %s", dist_name_tex(sd$dist, sd$P), fmt(lo), fmt(hi), fmt(ex)))))
    answers <- c(answers, list(answer("P_{\\text{exact}}", ex, exact = FALSE)))
    sdP <- sd$P
    code <- c(code, sprintf("# exact: S ~ %s", sub("\\\\text\\{([A-Za-z]+)\\}", "\\1", dist_name_tex(sd$dist, sd$P))))
    rp <- function(x) { f <- DISC_DISTS[[sd$dist]]$r_p %||% CONT_DISTS[[sd$dist]]$r_p; if (is.null(f)) NULL else f(x, sdP) }
    if (!is.null(rp(0))) {
      if (is.infinite(lo)) code <- c(code, rp(hi)) else if (is.infinite(hi)) code <- c(code, sprintf("1 - %s", rp(if (disc) lo - 1 else lo)))
      else code <- c(code, sprintf("%s - %s", rp(hi), rp(if (disc) lo - 1 else lo)))
    }
  }
  # Normalapproksimation
  z <- function(x) if (is.infinite(x)) x else (x - ES) / sdS
  Phi <- function(x) if (is.infinite(x)) as.numeric(x > 0) else pnorm(x)
  zt <- function(x) if (is.infinite(x)) fmt(x) else sprintf("\\frac{%s - %s}{\\sqrt{%s}}", fmt(x), fmt(ES), fmt(VS))
  appr <- function(l, h) Phi(z(h)) - Phi(z(l))
  phi_tex <- function(l, h) {
    if (is.infinite(l)) sprintf("\\Phi\\left(%s\\right) = \\Phi(%s)", zt(h), fmt(round(z(h), 4)))
    else if (is.infinite(h)) sprintf("1 - \\Phi\\left(%s\\right) = 1 - \\Phi(%s)", zt(l), fmt(round(z(l), 4)))
    else sprintf("\\Phi\\left(%s\\right) - \\Phi\\left(%s\\right) = \\Phi(%s) - \\Phi(%s)", zt(h), zt(l),
                 fmt(round(z(h), 4)), fmt(round(z(l), 4)))
  }
  A1 <- appr(lo, hi)
  steps <- c(steps, list(
    step(sprintf("The central limit theorem %s: for large \\(n\\), \\(S\\) is approximately normal with the same mean and variance%s:",
                 book_ref("clt"), if (n == 1 && dist == "poisson") " (Poisson\\((\\lambda)\\) is a sum of \\(\\lambda\\) independent Poisson(1), so the CLT applies for large \\(\\lambda\\))" else ""),
         tpl("S \\approx N(`es`,\\ `vs`), \\qquad \\frac{S - `es`}{\\sqrt{`vs`}} \\approx N(0, 1)", es = ES, vs = VS)),
    step("Standardize the limits:",
         sprintf("P(%s \\le S \\le %s) \\approx %s = %s", fmt(lo), fmt(hi), phi_tex(lo, hi), fmt(A1)))))
  answers <- c(answers, list(answer("P_{\\text{CLT}}", A1, exact = FALSE)))
  code <- c(code, sprintf("# normal approximation: S ≈ N(%s, %s)", rnum(ES), rnum(VS)),
            if (is.infinite(lo)) sprintf("pnorm(%s, %s, sqrt(%s))", rnum(hi), rnum(ES), rnum(VS))
            else if (is.infinite(hi)) sprintf("1 - pnorm(%s, %s, sqrt(%s))", rnum(lo), rnum(ES), rnum(VS))
            else sprintf("pnorm(%s, %s, sqrt(%s)) - pnorm(%s, %s, sqrt(%s))", rnum(hi), rnum(ES), rnum(VS), rnum(lo),
                         rnum(ES), rnum(VS)))
  if (disc) {
    lo2 <- lo - 0.5; hi2 <- hi + 0.5
    A2 <- appr(lo2, hi2)
    steps <- c(steps, list(step("\\(S\\) is integer-valued, so with continuity correction the interval is widened by \\(\\tfrac12\\) at each end (each integer value \\(k\\) corresponds to the interval \\([k - \\tfrac12, k + \\tfrac12]\\)):",
                                sprintf("P(%s \\le S \\le %s) \\approx %s = %s", fmt(lo2), fmt(hi2),
                                        phi_tex(lo2, hi2), fmt(A2)))))
    answers <- c(answers, list(answer("P_{\\text{CLT, corr.}}", A2, exact = FALSE)))
    code <- c(code, "# with continuity correction: ± 0.5 on the limits")
  }
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res$plot <- function() {
    xs <- seq(ES - 4 * sdS, ES + 4 * sdS, length.out = 400)
    plot(xs, dnorm(xs, ES, sdS), type = "l", lwd = 2, col = COL_INK, xlab = "s", ylab = "", bty = "l", las = 1)
    if (!is.null(sd) && disc) {
      ks <- unique(round(seq(max(ceiling(min(xs)), 0), floor(max(xs)),
                             length.out = min(80, floor(max(xs)) - max(ceiling(min(xs)), 0) + 1))))
      pk <- DISC_DISTS[[sd$dist]]$d(ks, sd$P)
      inside <- ks >= lo & ks <= hi
      segments(ks, 0, ks, pk, col = ifelse(inside, COL_MARK, COL_FILL), lwd = ifelse(inside, 2, 1.5))
      lines(xs, dnorm(xs, ES, sdS), lwd = 2, col = COL_INK)
    }
    l <- max(lo, min(xs)); h <- min(hi, max(xs))
    xx <- seq(l, h, length.out = 200)
    polygon(c(l, xx, h), c(0, dnorm(xx, ES, sdS), 0), col = adjustcolor(COL_FILL, 0.6), border = NA)
  }
  res$plot_caption <- "<b>The normal approximation.</b> The curve is \\(N(E[S], \\operatorname{Var}(S))\\), and the shaded area is the approximation. For an integer-valued \\(S\\) the vertical lines are the exact PMF, and the dark ones are the event."
  res
}

# Mindste n, så P(|X̄ − μ| ≤ ε) ≥ 1 − α. Med normalfordelte Xᵢ (kendt σ²) er det eksakt, ellers med CLT
solve_min_n_mean <- function(sigma2, eps, conf = 0.95, normal = TRUE) {
  if (sigma2 <= 0 || eps <= 0) stop("σ² and ε must be positive.", call. = FALSE)
  if (conf <= 0 || conf >= 1) stop("The certainty must lie between 0 and 1, e.g. 0.95.", call. = FALSE)
  al <- 1 - conf
  z <- qnorm(1 - al / 2)
  nmin <- (z^2 * sigma2) / eps^2
  n <- ceiling(nmin - 1e-9)
  steps <- list(
    step(sprintf("%s, \\(\\bar X \\sim N(\\mu, \\sigma^2/n)\\), so \\(\\frac{\\bar X - \\mu}{\\sigma/\\sqrt{n}} \\sim N(0, 1)\\)%s:",
                 if (normal) "With normal \\(X_i\\)" else "By the central limit theorem",
                 if (normal) "" else " approximately"),
         tpl("P(|\\bar X - \\mu| \\le `e`) = P\\left(|Z| \\le \\frac{`e`\\sqrt{n}}{\\sigma}\\right) \\ge `c`",
             e = eps, c = conf)),
    step(sprintf("\\(P(|Z| \\le z) = %s\\) gives \\(z = z_{%s} = \\Phi^{-1}(%s)\\):", fmt(conf), fmt(al / 2),
                 fmt(1 - al / 2)),
         tpl("\\frac{`e`\\sqrt{n}}{\\sqrt{`s`}} \\ge `z` \\quad\\Leftrightarrow\\quad n \\ge \\left(\\frac{`z` \\cdot \\sqrt{`s`}}{`e`}\\right)^2 = `nm`", e = eps, s = sigma2, z = round(z, 4), nm = nmin)),
    step("\\(n\\) is an integer, so round up:", sprintf("n = %d", n)))
  res <- new_result(list(answer("n", n)), steps, code = c(sprintf("z <- qnorm(%s)", rnum(1 - al / 2)), sprintf("ceiling((z * sqrt(%s) / %s)^2)", rnum(sigma2), rnum(eps))))
  res
}
