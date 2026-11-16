# Kapitel 8.2.3: MLE for en PMF givet som tabel i parameteren --------------------------------------
#
# Opgavetypen "Xᵢ har PMF θ/4 for x = 1, θ/2 for x = 2 og 1 − 3θ/4 for x = 3" med observerede værdier.
# solve_mle_table() tæller, hvor mange gange hver værdi er observeret (n_x), og følger fremgangsmåden:
#   L(θ) = ∏ₓ P(X = x)^{n_x},   ℓ(θ) = Σₓ n_x ln P(X = x),   ℓ'(θ) = 0,   ℓ''(θ̂) < 0.
# Logaritmerne skrives ud og samles (ln(θ/4) = ln θ − ln 4), så ℓ står som c₁ ln g₁(θ) + c₂ ln g₂(θ) + konstant.
# Med to lineære g'er løses ℓ'(θ) = 0 i hånden ved at gange over kors; ellers løses ligningen numerisk.
# mean_target: valgfrit tal m. Så findes også den parameterværdi, hvor E[X] = m (Sommer 2022 Opg 8).

# ln P(X = x) skrevet ud og samlet: giver list(logs = list(list(g, c)), const) med Σ c·ln g(θ) + const,
# eller NULL hvis et led ikke er en logaritme med en talfaktor foran
mle_collect_logs <- function(terms) {
  logs <- list(); const <- 0
  num <- function(e) if (length(all.vars(e))) NA else tryCatch(as.numeric(eval(e, baseenv())), error = function(z) NA)
  ok <- TRUE
  add <- function(e, k) {
    e <- strip_paren(e)
    if (is_fn(e, "+") && length(e) == 3) { add(e[[2]], k); add(e[[3]], k); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 3) { add(e[[2]], k); add(e[[3]], -k); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 2) { add(e[[2]], -k); return(invisible()) }
    if (is_fn(e, "*")) {
      a <- num(e[[2]]); b <- num(e[[3]])
      if (!is.na(a)) { add(e[[3]], k * a); return(invisible()) }
      if (!is.na(b)) { add(e[[2]], k * b); return(invisible()) }
    }
    if (!"theta" %in% all.vars(e)) { const <<- const + k * eval(e, baseenv()); return(invisible()) }
    if (!is_fn(e, "log")) { ok <<- FALSE; return(invisible()) }
    g <- strip_paren(e[[2]]); key <- deparse1(g)
    if (is.null(logs[[key]])) logs[[key]] <<- list(g = g, c = 0)
    logs[[key]]$c <<- logs[[key]]$c + k
  }
  for (t in terms) add(t$e, t$k)
  if (!ok) return(NULL)
  list(logs = Filter(function(l) abs(l$c) > 1e-12, unname(logs)), const = const)
}

solve_mle_table <- function(values_txt, pmf_txt, x, th_lo = 0, th_hi = 1, mean_target = NA) {
  vals <- parse_vec(values_txt, "The values of x")
  parts <- trimws(strsplit(norm_math(pmf_txt %||% ""), ";", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  if (length(parts) != length(vals)) {
    stop(sprintf("There must be one probability per value, separated by semicolons (there are %d values and %d probabilities).",
                 length(vals), length(parts)), call. = FALSE)
  }
  # Parameteren er det ene bogstav, sandsynlighederne bruger (theta, p, q …)
  raw <- lapply(parts, function(p) tryCatch(str2lang(p), error = function(e) stop(sprintf("Cannot read the probability '%s'.", p), call. = FALSE)))
  par <- setdiff(unique(unlist(lapply(raw, all.vars))), "pi")
  if (length(par) != 1) {
    stop("The probabilities must contain exactly one unknown parameter, e.g. theta or p.", call. = FALSE)
  }
  ptex <- if (par %in% GREEK) paste0("\\", par) else par
  hat <- sprintf("\\hat%s_{ML}", if (par %in% GREEK) ptex else paste0(" ", par))
  # Internt hedder parameteren theta; i TeX skrives brugerens navn
  exprs <- lapply(parts, function(p) do.call(substitute, list(parse_safe(p, par), setNames(list(quote(theta)), par))))
  show <- function(tex) if (par == "theta") tex else gsub("\\theta", ptex, tex, fixed = TRUE)
  pmf <- function(th) vapply(exprs, function(e) as.numeric(eval(e, list2env(list(theta = th), parent = baseenv()))), 0)
  if (!(th_lo < th_hi)) stop("The interval of the parameter: the lower limit must be less than the upper one.", call. = FALSE)
  for (th in th_lo + (th_hi - th_lo) * c(0.1, 0.37, 0.5, 0.81)) {
    p <- pmf(th)
    if (any(!is.finite(p)) || any(p < -1e-12)) stop(sprintf("A probability is negative for %s = %s. Check the table and the interval of the parameter.", par, fmt_txt(th)), call. = FALSE)
    if (abs(sum(p) - 1) > 1e-9) stop(sprintf("The probabilities sum to %s for %s = %s, not 1.", fmt_txt(sum(p)), par, fmt_txt(th)), call. = FALSE)
  }
  if (is.null(x) || !length(x)) stop("Write the observed values (the observations).", call. = FALSE)
  idx <- vapply(x, function(xi) { k <- which(abs(vals - xi) < 1e-9); if (length(k)) k[1] else NA_integer_ }, 1L)
  if (anyNA(idx)) stop(sprintf("The observation %s is not among the values of x.", fmt_txt(x[is.na(idx)][1])), call. = FALSE)
  n <- length(x)
  cnt <- tabulate(idx, nbins = length(vals))
  used <- which(cnt > 0)
  ptx <- vapply(exprs, function(e) show(to_tex(e)), "")
  par_if <- function(k) if (is.symbol(exprs[[k]])) ptx[k] else sprintf("\\left(%s\\right)", ptx[k])
  pw <- function(k) if (cnt[k] == 1) par_if(k) else sprintf("%s^{%d}", par_if(k), cnt[k])

  ell <- function(t) vapply(t, function(t1) { p <- pmf(t1)[used]; if (any(p <= 0)) NA_real_ else sum(cnt[used] * log(p)) }, 0)
  grid <- seq(th_lo, th_hi, length.out = 2001)
  lv <- suppressWarnings(ell(grid)); lv[!is.finite(lv)] <- NA
  if (all(is.na(lv))) stop("The log-likelihood is not finite for any value of the parameter in the interval.", call. = FALSE)
  i <- which.max(lv)
  th_num <- optimize(function(t) { v <- ell(t); if (is.finite(v)) v else -1e300 },
                     c(grid[max(1, i - 2)], grid[min(length(grid), i + 2)]), maximum = TRUE, tol = 1e-12)$maximum
  at_edge <- i == 1 || i == length(grid)

  steps <- list(
    step(sprintf("Count how many times each value is observed (\\(n = %d\\) observations). The table below the steps shows the PMF and the counts \\(n_x\\):", n),
         paste(sprintf("n_{%s} = %d", fmt(vals), cnt), collapse = ", \\quad ")),
    step(sprintf("Likelihood %s: the observations are independent, so \\(L\\) is the product of the probabilities of the observed values. Equal factors are collected in powers:", book_ref("mle")),
         sprintf("L(%s) = \\prod_{i=1}^{%d} P(X_i = x_i) = %s", ptex, n, paste(vapply(used, pw, ""), collapse = " \\cdot "))),
    step("Log-likelihood: take \\(\\ln\\), and use \\(\\ln(ab) = \\ln a + \\ln b\\) and \\(\\ln(a^b) = b \\ln a\\):",
         sprintf("\\ell(%s) = \\ln L(%s) = %s", ptex, ptex,
                 paste(vapply(used, function(k) sprintf("%s\\ln%s", if (cnt[k] == 1) "" else as.character(cnt[k]),
                                                        if (is.symbol(exprs[[k]])) paste0(" ", ptx[k]) else sprintf("\\left(%s\\right)", ptx[k])), ""), collapse = " + "))))

  # Saml logaritmerne: c₁ ln g₁(θ) + c₂ ln g₂(θ) + konstant
  col <- mle_collect_logs(lapply(used, function(k) list(e = log_expand(exprs[[k]]), k = cnt[k])))
  gtex <- function(g) show(to_tex(g))
  lng <- function(g) if (is.symbol(g)) sprintf("\\ln %s", gtex(g)) else sprintf("\\ln\\left(%s\\right)", gtex(g))
  signed <- function(parts, vals) {
    out <- ""
    for (j in seq_along(parts)) out <- paste0(out, if (vals[j] < 0) (if (j == 1) "-" else " - ") else if (j == 1) "" else " + ", parts[j])
    out
  }
  th_hat <- th_num; closed <- FALSE
  if (!is.null(col) && length(col$logs)) {
    L <- col$logs
    cs <- vapply(L, `[[`, 0, "c")
    coef_tex <- function(v) if (abs(abs(v) - 1) < 1e-12) "" else val_tex(abs(v))
    steps <- c(steps, list(step("Write out the logarithms, and collect equal terms. The constant does not depend on the parameter and vanishes when differentiating:",
      sprintf("\\ell(%s) = %s + \\text{constant}", ptex, signed(vapply(seq_along(L), function(j) paste0(coef_tex(cs[j]), lng(L[[j]]$g)), ""), cs)))))
    lin <- lapply(L, function(l) lin_of(do.call(substitute, list(l$g, list(theta = quote(x))))))
    is_lin <- vapply(seq_along(L), function(j) is.symbol(L[[j]]$g) || !is.null(lin[[j]]), logical(1))
    ab <- lapply(seq_along(L), function(j) if (is.symbol(L[[j]]$g)) c(0, 1) else lin[[j]])     # g = a + b·θ
    if (all(is_lin)) {
      N <- vapply(seq_along(L), function(j) cs[j] * ab[[j]][2], 0)                               # tæller i c·g'/g
      # Brøken c·g'/g forlænges med fællesnævneren, så der ikke står brøker i brøken: (3/2)/(1 − 3θ/4) = 6/(4 − 3θ)
      den_of <- function(v) {
        if (abs(v - round(v)) < 1e-10) return(1)
        f <- as_fraction(v, 1000, 1e-10)
        if (is.null(f)) NA else f[2]
      }
      for (j in seq_along(L)) {
        d <- vapply(c(N[j], ab[[j]]), den_of, 0)
        m <- if (anyNA(d)) 1 else Reduce(function(a, b) a * b / gcd(a, b), d)
        N[j] <- N[j] * m; ab[[j]] <- ab[[j]] * m
      }
      # a + bθ som TeX
      lin_tex <- function(v) {
        bt <- paste0(if (abs(abs(v[2]) - 1) < 1e-12) "" else val_tex(abs(v[2])), ptex)
        if (abs(v[1]) < 1e-12) paste0(if (v[2] < 0) "-" else "", bt) else sprintf("%s %s %s", val_tex(v[1]), if (v[2] < 0) "-" else "+", bt)
      }
      plain <- function(j) abs(ab[[j]][1]) < 1e-12 && ab[[j]][2] > 0                              # nævneren er et enkelt led
      frac <- function(j, v = N[j]) sprintf("\\frac{%s}{%s}", val_tex(abs(v)), lin_tex(ab[[j]]))
      steps <- c(steps, list(step(sprintf("The likelihood equation: differentiate \\(\\ell\\) with respect to \\(%s\\) (\\(\\frac{d}{d%s} \\ln g = \\frac{g'}{g}\\)), and set equal to 0:", ptex, ptex),
        sprintf("\\ell'(%s) = %s = 0", ptex, signed(vapply(seq_along(L), frac, ""), N)))))
      if (length(L) == 2 && N[1] * N[2] < 0 && !at_edge) {
        pos <- which(N > 0); neg <- which(N < 0)
        Np <- N[pos]; Q <- -N[neg]
        # Np/g_pos = Q/g_neg  ⇒  Np·g_neg = Q·g_pos  ⇒  θ = (Q·a_pos − Np·a_neg)/(Np·b_neg − Q·b_pos)
        th_hat <- (Q * ab[[pos]][1] - Np * ab[[neg]][1]) / (Np * ab[[neg]][2] - Q * ab[[pos]][2])
        closed <- is.finite(th_hat) && abs(th_hat - th_num) < 1e-6
        times <- function(v, j) {
          if (abs(v - 1) < 1e-12) return(lin_tex(ab[[j]]))
          if (plain(j)) lin_tex(v * ab[[j]]) else sprintf("%s\\left(%s\\right)", val_tex(v), lin_tex(ab[[j]]))
        }
        if (closed) steps <- c(steps, list(step(sprintf("Move the negative term to the other side, cross-multiply, and isolate \\(%s\\):", ptex),
          sprintf("%s = %s \\;\\Rightarrow\\; %s = %s \\;\\Rightarrow\\; %s = %s", frac(pos, Np), frac(neg, Q), times(Np, neg), times(Q, pos), hat, val_tex(th_hat)))))
      }
      if (!closed) th_hat <- th_num
      # ℓ'' = −Σ c·b²/g², negativ når alle c > 0
      d2 <- -sum(vapply(seq_along(L), function(j) N[j] * ab[[j]][2] / (ab[[j]][1] + ab[[j]][2] * th_hat)^2, 0))
      d2_parts <- vapply(seq_along(L), function(j) sprintf("\\frac{%s}{%s^2}", val_tex(abs(N[j] * ab[[j]][2])),
                                                           if (plain(j) && abs(ab[[j]][2] - 1) < 1e-12) ptex else sprintf("\\left(%s\\right)", lin_tex(ab[[j]]))), "")
      steps <- c(steps, list(step(sprintf("Second-order check: differentiate again. \\(\\ell''(%s) = %s %s 0\\), so %s", hat, fmt(d2), if (d2 < 0) "<" else "\\ge",
                                          if (d2 < 0) "it is a maximum." else "it is not a maximum. Check the table."),
                                  sprintf("\\ell''(%s) = %s", ptex, signed(d2_parts, -N * vapply(ab, `[`, 0, 2))))))
    }
  }
  if (!closed) {
    if (at_edge) stop(sprintf("The log-likelihood increases all the way to the edge of the interval [%s, %s], so there is no maximum in the interior. Check the table, the observations and the interval of the parameter.",
                              fmt_txt(th_lo), fmt_txt(th_hi)), call. = FALSE)
    steps <- c(steps, list(step(sprintf("The equation \\(\\ell'(%s) = 0\\) cannot be solved by cross-multiplying two terms. Find the maximum of \\(\\ell\\) numerically in R (see the R code and the plot):", ptex),
                                sprintf("%s = %s", hat, fmt(th_hat)))))
  } else {
    steps <- c(steps, list(step("Check: the maximum of \\(\\ell\\) found numerically (see the plot):", sprintf("%s = %s", hat, fmt(th_num)))))
  }
  answers <- list(answer(hat, th_hat))

  # R-kode: PMF'en som opslag i tabellen
  rexpr <- vapply(parts, function(p) deparse1(str2lang(p)), "")
  code <- c(sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
            sprintf("pmf <- function(x, %s) c(%s)[match(x, c(%s))]   # P(X = x) from the table", par, paste(rexpr, collapse = ", "), paste(rnum(vals), collapse = ", ")),
            sprintf("ell <- function(%s) sum(log(pmf(x, %s)))          # log-likelihood", par, par),
            sprintf("optimize(ell, c(%s, %s), maximum = TRUE)$maximum", rnum(th_lo), rnum(th_hi)))

  # Middelværdien som funktion af parameteren, og den værdi der giver E[X] = m
  if (!is.na(mean_target)) {
    EX <- function(th) sum(vals * pmf(th))
    e0 <- EX(th_lo); e1 <- EX(th_hi); mid <- EX((th_lo + th_hi) / 2)
    sum_tex_x <- paste(vapply(seq_along(vals), function(k) sprintf("%s \\cdot %s", fmtp(vals[k]), par_if(k)), ""), collapse = " + ")
    if (abs(mid - (e0 + e1) / 2) < 1e-9 && abs(e1 - e0) > 1e-12) {
      b <- (e1 - e0) / (th_hi - th_lo); a <- e0 - b * th_lo
      sol <- (mean_target - a) / b
      lin_tex <- sprintf("%s %s %s%s", val_tex(a), if (b < 0) "-" else "+", val_tex(abs(b)), ptex)
      steps <- c(steps, list(step(sprintf("The expected value as a function of the parameter %s. Set it equal to %s, and solve:", book_ref("forventning"), fmt(mean_target)),
        sprintf("E[X] = \\sum_x x\\, P(X = x) = %s = %s = %s \\;\\Rightarrow\\; %s = %s", sum_tex_x, lin_tex, fmt(mean_target), ptex, val_tex(sol)))))
    } else {
      sol <- tryCatch(uniroot(function(t) EX(t) - mean_target, c(th_lo, th_hi), tol = 1e-12)$root, error = function(e) NA)
      if (is.na(sol)) stop(sprintf("There is no value of the parameter in the interval where E[X] = %s.", fmt_txt(mean_target)), call. = FALSE)
      steps <- c(steps, list(step(sprintf("The expected value as a function of the parameter %s. The equation \\(E[X] = %s\\) is solved numerically:", book_ref("forventning"), fmt(mean_target)),
        sprintf("E[X] = \\sum_x x\\, P(X = x) = %s = %s \\;\\Rightarrow\\; %s = %s", sum_tex_x, fmt(mean_target), ptex, fmt(sol)))))
    }
    if (sol <= th_lo || sol >= th_hi) stop(sprintf("E[X] = %s requires %s = %s, which lies outside the interval of the parameter.", fmt_txt(mean_target), par, fmt_txt(sol)), call. = FALSE)
    answers <- c(answers, list(answer(sprintf("%s \\text{ with } E[X] = %s", ptex, fmt(mean_target)), sol)))
    code <- c(code, sprintf("EX <- function(%s) sum(c(%s) * c(%s))             # E[X] as a function of %s", par, paste(rnum(vals), collapse = ", "), paste(rexpr, collapse = ", "), par),
              sprintf("uniroot(function(%s) EX(%s) - %s, c(%s, %s))$root", par, par, rnum(mean_target), rnum(th_lo), rnum(th_hi)))
  }

  tab <- data.frame(x = vals, p = vapply(parts, function(p) deparse1(str2lang(p)), ""), n = cnt, check.names = FALSE, stringsAsFactors = FALSE)
  names(tab) <- c("x", "P(X = x)", "count nₓ")
  res <- new_result(answers, steps, code = code, table = tab,
    plot = function() {
      plot(grid, lv, type = "l", lwd = 2, col = COL_INK, xlab = par, ylab = "log-likelihood", bty = "l", las = 1)
      abline(v = th_hat, lty = 2, lwd = 2, col = COL_MARK)
    },
    plot_caption = sprintf("<b>Log-likelihood \\(\\ell(%s)\\).</b> The dashed line is the maximum, \\(%s\\).", ptex, hat),
    notes = list(sprintf("Method for the MLE %s: (1) the likelihood \\(L\\) as the product of the probabilities of the observed values, (2) the log-likelihood \\(\\ell = \\ln L\\), (3) the likelihood equation \\(\\ell' = 0\\), (4) isolate the parameter, (5) check that \\(\\ell'' < 0\\), so it is a maximum.", book_ref("mle"))))
  res$main <- 0
  res$table_caption <- sprintf("The PMF and the number of observations with each value (n = %d in total).", n)
  res
}
