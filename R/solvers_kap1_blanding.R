# Total sandsynlighed og Bayes med fordelinger ----------------------------------------
#
# Klassedeling B_1, …, B_k med P(B_i) (fx krone/plat). Givet B_i har X en kendt fordeling.
# Givet B_i har X en kendt fordeling. Så er
#   P(a ≤ X ≤ b) = Σ w_i P_i(a ≤ X ≤ b)          (loven om total sandsynlighed)
#   P(B_i | a ≤ X ≤ b) = w_i P_i(...) / P(...)    (Bayes)
#   E[X] = Σ w_i E_i[X]
# Eksempel (23/24): krone -> Uniform(0, 5), plat -> Uniform(0, 10), P(krone | 4 ≤ X ≤ 7).

solve_mixture <- function(names, weights, dists, params, a, b) {
  n <- length(weights)
  if (n < 2) stop("Give at least two events B₁, B₂.", call. = FALSE)
  if (a > b) stop("\"from\" must be less than or equal to \"to\".", call. = FALSE)
  liks <- vapply(seq_len(n), function(i) dist_interval_prob(dists[i], params[[i]], a, b), numeric(1))
  means <- vapply(seq_len(n), function(i) dist_spec(dists[i])$mean(params[[i]]), numeric(1))
  vars <- vapply(seq_len(n), function(i) dist_spec(dists[i])$var(params[[i]]), numeric(1))
  tex_names <- sprintf("\\text{%s}", names)
  ev <- tpl("`a` \\le X \\le `b`", a = a, b = b)

  lik_steps <- lapply(seq_len(n), function(i) {
    step(if (i == 1) "The probability of the observed event \\(A\\) given each \\(B_i\\). It is computed from the distribution of \\(X\\) given \\(B_i\\):" else NULL,
         sprintf("P(A \\mid %s) = P_{%s}(%s) = %s", tex_names[i], dist_name_tex(dists[i], params[[i]]), ev,
                 fmt(liks[i])))
  })
  # P(A) = 0: Bayes er ikke defineret, men fordelingen af X kan stadig findes
  pA <- sum(weights * liks)
  res <- if (pA > 0) solve_bayes(weights, liks, tex_names) else {
    if (abs(sum(weights) - 1) > 1e-8) {
      stop(sprintf("P(Bᵢ) must sum to 1, because the B's are a partition. The sum is %s.", fmt_txt(sum(weights))), call. = FALSE)
    }
    r0 <- new_result(list(answer("P(A)", 0), answer("P(A^c)", 1)),
                     list(step(paste("The law of total probability", book_ref("total")) |> paste0(":"),
                               sprintf("P(A) = \\sum_i P(A \\mid B_i)\\,P(B_i) = %s = 0",
                                       sum_tex(sprintf("%s \\cdot %s", fmt(liks), fmt(weights)))))),
                     notes = list("\\(P(A) = 0\\), so \\(P(B_i \\mid A)\\) is not defined (one cannot condition on an event with probability 0)."))
    r0$main <- 0
    r0
  }
  EX <- sum(weights * means)
  EX2 <- sum(weights * (vars + means^2))
  V <- EX2 - EX^2
  res$steps <- c(
    list(step("Given each event \\(B_i\\), \\(X\\) has its own distribution:",
              sprintf("X \\mid %s \\sim %s", tex_names,
                      vapply(seq_len(n), function(i) dist_name_tex(dists[i], params[[i]]), "")) |>
                paste(collapse = ", \\quad "))),
    lik_steps, res$steps,
    list(step("Expected value and variance of \\(X\\) (the law of total expectation, with \\(w_i = P(B_i)\\)):",
              tpl("E[X] = \\sum_i w_i E[X \\mid B_i] = `m`, \\quad E[X^2] = \\sum_i w_i (\\operatorname{Var}_i + \\mu_i^2) = `m2`, \\quad \\operatorname{Var}(X) = `v`",
                  m = EX, m2 = EX2, v = V))))
  res$answers <- c(res$answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", V)))
  res$code <- c(sprintf("# P(A | B_i) with A = {%s <= X <= %s}", rnum(a), rnum(b)),
                vapply(seq_len(n), function(i) sprintf("# %s: %s", names[i], gsub("\\\\text\\{|\\}|\\\\", "", dist_name_tex(dists[i], params[[i]]))), ""),
                res$code)

  # Fordelingen af X: tæthed (kontinuerte), PMF (diskrete) eller en note (blandet). Vægt 0 tæller ikke med
  use <- which(weights > 0)
  kinds <- vapply(use, function(i) dist_spec(dists[i])$kind, "")
  comps <- lapply(use, function(i) list(w = weights[i], dist = dists[i], P = params[[i]], tex = tex_names[i],
                                         sup = mix_support(dists[i], params[[i]])))
  if (all(kinds == "cont")) {
    dr <- mix_density_result(names, comps, a, b)
    res$steps <- c(res$steps, dr$steps)
    res$answers <- c(res$answers, dr$answers)
    res$code <- c(res$code, dr$code)
    res$plot <- dr$plot
    res$plot_caption <- dr$caption
    res$density <- list(f = dr$f, F = dr$F, f_rows = dr$f_rows)
  } else if (all(kinds == "disc")) {
    pm <- mix_pmf(comps)
    res$steps <- c(res$steps, pm$steps)
    res$answers <- c(res$answers, list(answer("P_X(x)", pm$tex)))
    res$code <- c(res$code, pm$code)
    res$density <- list(pmf = pm$pmf)
  } else {
    res$notes <- c(res$notes, "\\(X\\) has no ordinary PDF: the discrete components give point masses (\\(P(X = x) > 0\\) for single values), so \\(F_X\\) jumps there. \\(F_X(x) = \\sum_i P(B_i)F_i(x)\\) still holds.")
  }
  res
}

# PMF for en blanding af diskrete fordelinger: P_X(x) = Σ w_i P_i(x), med værdierne skrevet ud
mix_pmf <- function(comps) {
  pmf <- function(x) Reduce(`+`, lapply(comps, function(c) c$w * dist_spec(c$dist)$d(x, c$P)))
  sup <- lapply(comps, function(c) dist_spec(c$dist)$support(c$P))
  lo <- min(vapply(sup, `[`, 0, 1))
  hi <- max(vapply(sup, `[`, 0, 2))
  xs <- lo:min(hi, lo + 30)
  ps <- pmf(xs)
  keep <- xs[seq_len(max(which(ps > 1e-4 | xs <= lo)))]
  keep <- keep[seq_len(min(length(keep), 10))]
  more <- max(keep) < hi
  rows <- vapply(keep, function(x) sprintf("P_X(%s) &= %s = %s", x,
                 paste(vapply(comps, function(c) sprintf("%s \\cdot %s", val_tex(c$w), val_tex(snap(dist_spec(c$dist)$d(x, c$P)))), ""), collapse = " + "),
                 val_tex(snap(pmf(x)))), "")
  tex <- sprintf("\\begin{aligned} %s%s \\end{aligned}", paste(rows, collapse = " \\\\ "), if (more) " \\\\ &\\;\\vdots" else "")
  steps <- list(
    step(sprintf("All the distributions are discrete, so \\(X\\) is discrete. Its PMF with the law of total probability %s:", book_ref("total")),
         sprintf("P_X(x) = \\sum_i P(B_i)\\,P_i(x) = %s", paste(vapply(comps, function(c) sprintf("%s\\,P_{%s}(x)", val_tex(c$w), c$tex), ""), collapse = " + "))),
    step("The values:", tex))
  code <- c("# The PMF of the mixture (law of total probability)",
            sprintf("pX <- function(x) %s", paste(vapply(comps, function(c) sprintf("%s * %s", mix_rnum(c$w), dist_spec(c$dist)$r_d("x", c$P)), ""),
                                                  collapse = " + ")),
            sprintf("pX(%s:%s)", lo, max(keep)))
  list(steps = steps, tex = tex, pmf = pmf, code = code)
}

# Tætheden og fordelingsfunktionen for blandingen -----------------------------------------------
#
# F_X(x) = Σ w_i F_i(x) (loven om total sandsynlighed) og f_X = F_X' = Σ w_i f_i, skrevet stykkevis.
# Stykkerne deles ved alle endepunkter af komponenternes støtter. Uniform giver eksakte brøker
# (F er lineær på hvert stykke); Exponential, Normal og Gamma står som en sum af led.

# Tal i R-koden som brøk, fx 1/3 i stedet for 0.333333333333333
mix_rnum <- function(v) { f <- as_fraction(v); if (is.null(f)) rnum(v) else sprintf("%d/%d", f[1], f[2]) }

mix_support <- function(dist, P) switch(dist, uniform = c(P$a, P$b), normal = c(-Inf, Inf), c(0, Inf))

# a·x + b som TeX med brøker, fx \frac{7}{18}x - \frac{2}{9}
mix_lin_tex <- function(a, b) {
  a <- snap(a); b <- snap(b)
  ax <- if (a == 0) "" else if (a == 1) "x" else if (a == -1) "-x" else paste0(val_tex(a), "x")
  if (b == 0) return(if (nzchar(ax)) ax else "0")
  if (!nzchar(ax)) return(val_tex(b))
  paste(ax, if (b < 0) "-" else "+", val_tex(abs(b)))
}

mix_exp_tex <- function(l, v = "x") if (snap(l) == 1) sprintf("e^{-%s}", v) else sprintf("e^{-%s%s}", val_tex(l), v)
mix_shift_tex <- function(mu) if (snap(mu) == 0) "x" else sprintf("x %s %s", if (mu < 0) "+" else "-", val_tex(abs(mu)))
mix_w_tex <- function(w) if (snap(w) == 1) "" else paste0(val_tex(w), " \\cdot ")

# w·f_i(x) for en komponent, der ikke er Uniform
mix_f_term <- function(c) {
  P <- c$P; w <- c$w
  switch(c$dist,
    exponential = paste0(val_tex(snap(w * P$lambda)), mix_exp_tex(P$lambda)),
    normal = sprintf("\\frac{%s}{\\sqrt{2\\pi \\cdot %s}} e^{-\\frac{(%s)^2}{2 \\cdot %s}}", val_tex(w), val_tex(P$sigma2),
                     mix_shift_tex(P$mu), val_tex(P$sigma2)),
    gamma = sprintf("%s%s%s", val_tex(snap(w * P$lambda^P$alpha / gamma(P$alpha))),
                    if (snap(P$alpha - 1) == 0) "" else if (snap(P$alpha - 2) == 0) "x" else sprintf("x^{%s}", val_tex(P$alpha - 1)),
                    mix_exp_tex(P$lambda)))
}

# w·F_i(x) for en komponent, der ikke er Uniform. Gamma uden α = 1 står som integral
mix_F_term <- function(c) {
  P <- c$P
  body <- switch(c$dist,
    exponential = sprintf("\\left(1 - %s\\right)", mix_exp_tex(P$lambda)),
    normal = sprintf("\\Phi\\left(\\frac{%s}{%s}\\right)", mix_shift_tex(P$mu),
                     if (!is.null(as_fraction(sqrt(P$sigma2))) || snap(sqrt(P$sigma2)) == round(sqrt(P$sigma2))) val_tex(snap(sqrt(P$sigma2)))
                     else sprintf("\\sqrt{%s}", val_tex(P$sigma2))),
    gamma = if (snap(P$alpha - 1) == 0) sprintf("\\left(1 - %s\\right)", mix_exp_tex(P$lambda))
            else sprintf("\\int_{0}^{x} %s t^{%s} %s\\,dt", val_tex(snap(P$lambda^P$alpha / gamma(P$alpha))), val_tex(P$alpha - 1),
                         mix_exp_tex(P$lambda, "t")))
  paste0(mix_w_tex(c$w), body)
}

# Betingelsen for et stykke, fx 0 \le x < 1
mix_cond <- function(lo, hi, close_hi = FALSE) {
  if (!is.finite(lo) && !is.finite(hi)) return("x \\in \\mathbb{R}")
  if (!is.finite(lo)) return(sprintf("x %s %s", if (close_hi) "\\le" else "<", val_tex(hi)))
  if (!is.finite(hi)) return(sprintf("x \\ge %s", val_tex(lo)))
  sprintf("%s \\le x %s %s", val_tex(lo), if (close_hi) "\\le" else "<", val_tex(hi))
}

# Nabostykker med samme udtryk slås sammen
mix_merge <- function(pcs, key) {
  out <- list()
  for (p in pcs) {
    n <- length(out)
    if (n && identical(out[[n]][[key]], p[[key]]) && out[[n]]$hi == p$lo) out[[n]]$hi <- p$hi else out[[n + 1]] <- p
  }
  out
}

mix_density <- function(comps, pA_given = NULL) {
  pts <- sort(unique(unlist(lapply(comps, function(c) c$sup[is.finite(c$sup)]))))
  edges <- c(-Inf, pts, Inf)
  pcs <- lapply(seq_len(length(edges) - 1), function(k) {
    lo <- edges[k]; hi <- edges[k + 1]
    mid <- if (is.finite(lo) && is.finite(hi)) (lo + hi) / 2 else if (is.finite(hi)) hi - 1 else if (is.finite(lo)) lo + 1 else 0
    ins <- Filter(function(c) c$sup[1] < mid && mid < c$sup[2], comps)
    right <- Filter(function(c) mid >= c$sup[2], comps)
    uni <- Filter(function(c) c$dist == "uniform", ins); oth <- Filter(function(c) c$dist != "uniform", ins)
    k1 <- sum(vapply(uni, function(c) c$w / (c$P$b - c$P$a), 0))
    k0 <- sum(vapply(uni, function(c) -c$w * c$P$a / (c$P$b - c$P$a), 0)) + sum(vapply(right, `[[`, 0, "w"))
    join <- function(first, terms) paste(c(if (!is.null(first)) first, terms), collapse = " + ")
    fterms <- vapply(oth, mix_f_term, "")
    Fterms <- vapply(oth, mix_F_term, "")
    list(lo = lo, hi = hi, zero = !length(ins),
         f = if (!length(ins)) "0" else join(if (snap(k1) != 0 || !length(oth)) val_tex(snap(k1)), fterms),
         F = join(if (snap(k1) != 0 || snap(k0) != 0 || !length(oth)) mix_lin_tex(k1, k0), Fterms))
  })
  pcs <- Filter(function(p) p$hi > p$lo, pcs)
  fm <- mix_merge(pcs, "f")
  f_rows <- list()
  for (i in seq_along(fm)) {
    p <- fm[[i]]
    if (p$zero) next
    nxt_zero <- i == length(fm) || fm[[i + 1]]$zero
    f_rows[[length(f_rows) + 1]] <- c(p$f, mix_cond(p$lo, p$hi, close_hi = nxt_zero && is.finite(p$hi)))
  }
  any_zero <- any(vapply(fm, `[[`, TRUE, "zero"))
  f_tex <- cases_tex(c(f_rows, if (any_zero) list(c("0", "\\text{otherwise}"))))
  F_rows <- lapply(mix_merge(pcs, "F"), function(p) c(p$F, mix_cond(p$lo, p$hi)))
  F_tex <- cases_tex(F_rows)
  list(f_tex = f_tex, F_tex = F_tex, f_rows = f_rows, pts = pts)
}

# Trin, svar, kode og plot for blandingens tæthed (alle komponenter kontinuerte)
mix_density_result <- function(names, comps, a, b) {
  d <- mix_density(comps)
  fn <- function(x) Reduce(`+`, lapply(comps, function(c) c$w * dist_spec(c$dist)$d(x, c$P)))
  Fn <- function(x) Reduce(`+`, lapply(comps, function(c) c$w * dist_spec(c$dist)$p(x, c$P)))
  wsum <- function(fun) paste(vapply(comps, function(c) sprintf("%s\\,%s_{%s}(x)", val_tex(c$w), fun, c$tex), ""), collapse = " + ")
  pts_tex <- if (length(d$pts)) paste(vapply(d$pts, val_tex, ""), collapse = ", ") else NULL
  lo <- if (length(d$pts)) min(vapply(comps, function(c) c$sup[1], 0)) else -Inf
  hi <- if (length(d$pts)) max(vapply(comps, function(c) c$sup[2], 0)) else Inf
  area <- tryCatch(sum(vapply(seq_len(length(c(lo, d$pts, hi)) - 1), function(k) {
    e <- unique(c(lo, d$pts, hi)); if (k >= length(e)) 0 else integ(fn, e[k], e[k + 1])
  }, 0)), error = function(e) NA)
  all_unif <- all(vapply(comps, function(c) c$dist == "uniform", TRUE))
  area_tex <- if (all_unif) {
    # Σ konstant · længde over stykkerne, med brøker
    pcs <- Filter(function(p) !p$zero, mix_merge(Filter(function(p) p$hi > p$lo, lapply(seq_len(length(d$pts) - 1), function(k) {
      lo <- d$pts[k]; hi <- d$pts[k + 1]; m <- (lo + hi) / 2
      list(lo = lo, hi = hi, k = sum(vapply(comps, function(c) if (c$sup[1] < m && m < c$sup[2]) c$w / (c$P$b - c$P$a) else 0, 0)),
           zero = !any(vapply(comps, function(c) c$sup[1] < m && m < c$sup[2], TRUE)), f = NULL)
    })), "k"))
    paste(vapply(pcs, function(p) sprintf("%s \\cdot %s", val_tex(snap(p$k)), paren(val_tex(snap(p$hi - p$lo)))), ""), collapse = " + ")
  }
  steps <- list(
    step(sprintf("The distribution of \\(X\\) with the law of total probability %s: condition on which \\(B_i\\) happened. Here \\(F_i\\) and \\(f_i\\) are the CDF and PDF of \\(X\\) given \\(B_i\\):",
                 book_ref("total")),
         sprintf("F_X(x) = P(X \\le x) = \\sum_i P(B_i)\\,F_i(x) = %s", wsum("F"))),
    step(sprintf("Written piece by piece (the pieces change at the endpoints of the ranges%s):",
                 if (!is.null(pts_tex)) sprintf(", \\(x = %s\\)", pts_tex) else ""),
         sprintf("F_X(x) = %s", d$F_tex)),
    step(sprintf("\\(X\\) is continuous: each \\(F_i\\) is continuous, so the weighted sum \\(F_X\\) is continuous too, and \\(P(X = x) = 0\\) for every \\(x\\). \\(F_X\\) is differentiable except at %s, so \\(X\\) has a PDF %s:",
                 if (!is.null(pts_tex)) sprintf("finitely many points (\\(x = %s\\))", pts_tex) else "no points", book_ref("pdf")),
         "f_X(x) = F_X'(x) = \\sum_i P(B_i)\\,f_i(x)"),
    step("Differentiate each piece (or add the weighted PDFs):", sprintf("f_X(x) = %s", d$f_tex)),
    step("Check: the PDF integrates to 1.",
         if (all_unif) sprintf("\\int_{-\\infty}^{\\infty} f_X(x)\\,dx = %s = %s", area_tex, val_tex(snap(area)))
         else sprintf("\\int_{-\\infty}^{\\infty} f_X(x)\\,dx = \\sum_i P(B_i) \\int f_i(x)\\,dx = \\sum_i P(B_i) = 1 \\quad (\\text{numerically } %s)", fmt(area))))
  rcall <- function(c, what) { r <- dist_spec(c$dist)$r_p("x", c$P); if (what == "d") sub("^p", "d", r) else r }
  code <- c("# The PDF and CDF of the mixture (law of total probability)",
            sprintf("fX <- function(x) %s", paste(vapply(comps, function(c) sprintf("%s * %s", mix_rnum(c$w), rcall(c, "d")), ""), collapse = " + ")),
            sprintf("FX <- function(x) %s", paste(vapply(comps, function(c) sprintf("%s * %s", mix_rnum(c$w), rcall(c, "p")), ""), collapse = " + ")),
            sprintf("integrate(fX, %s, %s, subdivisions = 1000)$value   # area: 1", rnum(lo), rnum(hi)),
            sprintf("integrate(fX, %s, %s)$value   # P(A) = FX(%s) - FX(%s)", rnum(a), rnum(b), rnum(b), rnum(a)))
  plot_fn <- function() {
    rs <- unlist(lapply(comps, function(c) CONT_DISTS[[c$dist]]$range(c$P)))
    xr <- range(rs, d$pts); xr <- xr + c(-1, 1) * 0.08 * diff(xr)
    xs <- sort(c(seq(xr[1], xr[2], length.out = 801), d$pts - 1e-9, d$pts + 1e-9))
    ys <- fn(xs)
    op <- par(mar = c(4.2, 4.2, 1, 1)); on.exit(par(op))
    plot(xs, ys, type = "n", xlab = "x", ylab = expression(f[X](x)), bty = "l", las = 1, ylim = c(0, max(ys) * 1.08))
    sel <- xs >= max(a, xr[1]) & xs <= min(b, xr[2])
    if (any(sel)) polygon(c(xs[sel][1], xs[sel], xs[sel][sum(sel)]), c(0, ys[sel], 0), col = COL_FILL, border = NA)
    lines(xs, ys, col = COL_INK, lwd = 2)
    abline(h = 0, col = COL_GRID)
  }
  list(steps = steps, code = code, plot = plot_fn, f = fn, F = Fn, f_rows = d$f_rows,
       answers = list(answer("f_X(x)", d$f_tex), answer("F_X(x)", d$F_tex)),
       caption = "The PDF \\(f_X\\) of the mixture. The shaded area is \\(P(A)\\).")
}
