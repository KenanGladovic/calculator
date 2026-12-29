# Kapitel 4: afrunding af en kontinuert variabel, og hændelser med både X og Y ---------------------
#
# solve_round_transform(): Y = ⌈X⌉ (ceiling, der rundes op) eller Y = ⌊X⌋ (floor) for en kontinuert X
# med tæthed f på (lo, hi). Y er diskret, og
#   P(Y = k) = P(k − 1 < X ≤ k) = F_X(k) − F_X(k − 1)      (ceiling)
#   P(Y = k) = P(k ≤ X < k + 1) = F_X(k + 1) − F_X(k)      (floor)
# For X ~ Exponential(λ) er ⌈X⌉ ~ Geometric(1 − e^{−λ}) (Sommer 2023 Opg 8, Sommer 2026 Opg 10).
# add_transform_probs(): P(A) og P(A | B) for hændelser skrevet i x og y, fx "y > 7" givet "x > 6".
# Hændelsen skrives om til X ved at indsætte y = g(x), og sandsynligheden er et integral af f.

is_round_transform <- function(g_expr) {
  gsub("[[:space:]]", "", norm_math(g_expr %||% "")) %in% c("ceiling(x)", "floor(x)")
}

# Raten r, hvis f er tætheden for Exponential(r) på (0, ∞), ellers NA.
# sym: navnet på den symbolske parameter med den værdi (fx "lambda"), eller NULL
exp_rate <- function(f, lo, hi, consts = list()) {
  if (lo != 0 || is.finite(hi)) return(list(r = NA, sym = NULL))
  r <- f(0)
  xs <- c(0.3, 1, 2.5)
  if (!is.finite(r) || r <= 0 || max(abs(f(xs) - r * exp(-r * xs))) > 1e-9 * r) return(list(r = NA, sym = NULL))
  auto <- intersect(attr(consts, "auto"), names(consts))
  hit <- auto[vapply(auto, function(n) abs(consts[[n]] - r) < 1e-12, logical(1))]
  list(r = r, sym = if (length(hit)) hit[1] else NULL)
}

# e^{−t·rate} som TeX: e^{-7\lambda} med et bogstav, e^{-2 \cdot 7} med et tal. t = 0 giver 1
exp_tail_tex <- function(t, E) {
  if (t == 0) return("1")
  if (!is.null(E$sym)) return(sprintf("e^{-%s%s}", if (t == 1) "" else fmt(t), to_tex(as.symbol(E$sym))))
  sprintf("e^{-%s}", if (t == 1) fmt(E$r) else sprintf("%s \\cdot %s", fmt(E$r), fmt(t)))
}

solve_round_transform <- function(f_expr, lo, hi, g_expr, consts = list()) {
  pw <- use_piecewise(f_expr, lo, hi)
  f_expr <- pw$f_expr; lo <- pw$lo; hi <- pw$hi
  consts <- auto_consts(f_expr, consts)
  dens <- build_density(f_expr, lo, hi, consts, pieces = pw$pieces)
  f <- dens$f
  up <- grepl("ceiling", norm_math(g_expr), fixed = TRUE)
  FX <- function(t) vapply(t, function(v) if (v <= lo) 0 else if (v >= hi) 1 else integ(f, lo, v), 0)
  E <- exp_rate(f, lo, hi, consts)
  sym <- !is.null(E$sym)
  # Værdimængden: de hele tal k, hvor P(Y = k) > 0
  kmin <- if (up) floor(lo) + 1 else floor(lo)
  kmax <- if (!is.finite(hi)) Inf else if (up) ceiling(hi) else if (hi == floor(hi)) hi - 1 else floor(hi)
  pmf <- function(k) if (up) FX(k) - FX(k - 1) else FX(k + 1) - FX(k)
  ks <- if (is.finite(kmax)) seq(kmin, kmax) else {
    # Uendelig mange værdier: tag med, til næsten al sandsynlighed er dækket (højst 2000 led)
    k <- kmin; while (FX(if (up) k else k + 1) < 1 - 1e-12 && k - kmin < 2000) k <- k + 1
    seq(kmin, k)
  }
  pk <- pmf(ks)
  EY <- sum(ks * pk)
  round_tex <- if (up) "\\lceil X \\rceil" else "\\lfloor X \\rfloor"
  rng_tex <- if (is.finite(kmax)) sprintf("\\{%s\\}", paste(fmt(ks), collapse = ", ")) else sprintf("\\{%s, %s, %s, \\dots\\}", fmt(kmin), fmt(kmin + 1), fmt(kmin + 2))
  ev_tex <- if (up) "k - 1 < X \\le k" else "k \\le X < k + 1"
  diff_tex <- if (up) "F_X(k) - F_X(k - 1)" else "F_X(k + 1) - F_X(k)"

  steps <- c(consts_step(consts), dens$steps, list(
    step(sprintf("The range: \\(X\\) lies in \\((%s, %s)\\), and \\(Y = %s\\) is %s. So \\(Y\\) is a discrete variable with", dens$b[1], dens$b[2], round_tex,
                 if (up) "the smallest integer greater than or equal to \\(X\\) (rounding up)" else "the largest integer less than or equal to \\(X\\) (rounding down)"),
         sprintf("R_Y = %s", rng_tex)),
    step(sprintf("The PMF %s: for \\(k \\in R_Y\\), \\(Y = k\\) exactly when \\(%s\\). The probability of an interval is a difference of the CDF %s:", book_ref("pmf"), ev_tex, book_ref("cdf")),
         sprintf("P(Y = k) = P(%s) = %s", ev_tex, diff_tex))))
  answers <- list()
  rc <- function(line, comment) sprintf("%-44s# %s", line, comment)
  code <- c(if (length(consts)) sprintf("%s <- %s   # example value of the parameter", names(consts), rnum(unlist(consts))),
            sprintf("f <- function(x) %s", f_expr),
            rc(sprintf("FX <- function(t) integrate(f, %s, t)$value", rnum(lo)), "the CDF of X"),
            rc(sprintf("k <- %s:%s", rnum(ks[1]), rnum(ks[min(length(ks), 8)])), "the first values of Y"),
            rc(if (up) "sapply(k, FX) - sapply(k - 1, FX)" else "sapply(k + 1, FX) - sapply(k, FX)", sprintf("P(Y = k) = %s", if (up) "F(k) - F(k - 1)" else "F(k + 1) - F(k)")))

  if (!is.na(E$r)) {
    lam <- if (sym) to_tex(as.symbol(E$sym)) else fmt(E$r)
    lam_k <- function(k_tex) if (sym) sprintf("%s %s", lam, k_tex) else sprintf("%s \\cdot %s", lam, k_tex)
    p_tex <- sprintf("1 - %s", exp_tail_tex(1, E))
    p <- 1 - exp(-E$r)
    q_tex <- exp_tail_tex(1, E)
    if (up) {
      steps <- c(steps, list(
        step(sprintf("Insert the CDF of \\(\\text{Exponential}(%s)\\) %s, \\(F_X(x) = 1 - e^{-%s}\\) for \\(x \\ge 0\\), and take the common factor outside the brackets:", lam, book_ref("exponential"), lam_k("x")),
             sprintf("P(Y = k) = \\left(1 - e^{-%s}\\right) - \\left(1 - e^{-%s}\\right) = e^{-%s} - e^{-%s} = e^{-%s}\\left(1 - %s\\right)",
                     lam_k("k"), lam_k("(k - 1)"), lam_k("(k - 1)"), lam_k("k"), lam_k("(k - 1)"), q_tex)),
        step(sprintf("Compare with the PMF of \\(\\text{Geometric}(p)\\) %s: \\(P(Y = k) = (1 - p)^{k - 1} p\\) for \\(k = 1, 2, 3, \\dots\\) With \\(1 - p = %s\\) it is the same PMF:", book_ref("speciel_disk"), q_tex),
             sprintf("P(Y = k) = \\left(%s\\right)^{k - 1}\\left(1 - %s\\right) \\;\\Rightarrow\\; Y \\sim \\text{Geometric}(p), \\quad p = %s%s", q_tex, q_tex, p_tex, if (sym) "" else sprintf(" = %s", fmt(p)))),
        step("The same is seen with the CDF: for \\(k \\in R_Y\\), \\(Y \\le k\\) exactly when \\(X \\le k\\), and that is the CDF of \\(\\text{Geometric}(p)\\):",
             sprintf("F_Y(k) = P(Y \\le k) = P(X \\le k) = 1 - e^{-%s} = 1 - \\left(%s\\right)^{k} = 1 - (1 - p)^{k}", lam_k("k"), q_tex)),
        step(sprintf("The expected value of \\(\\text{Geometric}(p)\\) %s:", book_ref("speciel_disk")),
             sprintf("E[Y] = \\frac{1}{p} = \\frac{1}{%s}%s", p_tex, if (sym) "" else sprintf(" = %s", fmt(1 / p))))))
      answers <- list(answer("Y", "\\text{Geometric}(p)", rel = "\\sim"),
                      if (sym) answer("p", p_tex) else answer("p", p, exact = FALSE, exact_tex = p_tex),
                      if (sym) answer("E[Y]", sprintf("\\frac{1}{%s}", p_tex)) else answer("E[Y]", 1 / p, exact = FALSE))
      code <- c(code, rc(sprintf("dgeom(k - 1, 1 - exp(-%s))", if (sym) E$sym else rnum(E$r)), "same number: Geometric(p) with p = 1 - exp(-rate)"))
    } else {
      steps <- c(steps, list(
        step(sprintf("Insert the CDF of \\(\\text{Exponential}(%s)\\) %s, \\(F_X(x) = 1 - e^{-%s}\\) for \\(x \\ge 0\\), and take the common factor outside the brackets:", lam, book_ref("exponential"), lam_k("x")),
             sprintf("P(Y = k) = \\left(1 - e^{-%s}\\right) - \\left(1 - e^{-%s}\\right) = e^{-%s} - e^{-%s} = e^{-%s}\\left(1 - %s\\right)",
                     lam_k("(k + 1)"), lam_k("k"), lam_k("k"), lam_k("(k + 1)"), lam_k("k"), q_tex)),
        step(sprintf("\\(Y\\) starts at 0, so it is \\(Y + 1\\) that is geometric %s: \\(P(Y + 1 = j) = (1 - p)^{j - 1} p\\) for \\(j = 1, 2, 3, \\dots\\) with \\(1 - p = %s\\):", book_ref("speciel_disk"), q_tex),
             sprintf("P(Y = k) = \\left(%s\\right)^{k}\\left(1 - %s\\right) \\;\\Rightarrow\\; Y + 1 \\sim \\text{Geometric}(p), \\quad p = %s%s", q_tex, q_tex, p_tex, if (sym) "" else sprintf(" = %s", fmt(p)))),
        step(sprintf("The expected value: \\(E[Y + 1] = 1/p\\) %s, so", book_ref("speciel_disk")),
             sprintf("E[Y] = \\frac{1}{p} - 1 = \\frac{1}{%s} - 1%s", p_tex, if (sym) "" else sprintf(" = %s", fmt(1 / p - 1))))))
      answers <- list(answer("Y + 1", "\\text{Geometric}(p)", rel = "\\sim"),
                      if (sym) answer("p", p_tex) else answer("p", p, exact = FALSE, exact_tex = p_tex),
                      if (sym) answer("E[Y]", sprintf("\\frac{1}{%s} - 1", p_tex)) else answer("E[Y]", 1 / p - 1, exact = FALSE))
      code <- c(code, rc(sprintf("dgeom(k, 1 - exp(-%s))", if (sym) E$sym else rnum(E$r)), "same number: Y + 1 is Geometric(p) with p = 1 - exp(-rate)"))
    }
  } else {
    steps <- c(steps, list(
      step(sprintf("The CDF is \\(F_X(x) = \\int_{%s}^{x} f_X(t)\\,dt\\) %s. The values of \\(P(Y = k)\\) are in the table below the steps.", dens$b[1], book_ref("pdf")),
           sprintf("P(Y = %s) = %s", fmt(ks[1]), fmt(pk[1]))),
      step(sprintf("The expected value of the discrete variable \\(Y\\) %s:", book_ref("forventning")),
           sprintf("E[Y] = \\sum_{k \\in R_Y} k\\, P(Y = k) = %s", fmt(EY)))))
    answers <- list(answer("E[Y]", EY))
    code <- c(code, rc(if (up) "sum(k * (sapply(k, FX) - sapply(k - 1, FX)))" else "sum(k * (sapply(k + 1, FX) - sapply(k, FX)))",
                       "E[Y] when k covers the whole range"))
  }

  show <- seq_len(min(length(ks), 10))
  tab <- data.frame(k = ks[show], p = vapply(pk[show], snap, 0), F = vapply(cumsum(pk)[show], snap, 0), check.names = FALSE)
  names(tab) <- c("k", "P(Y = k)", "F_Y(k) = P(Y ≤ k)")
  res <- new_result(answers, steps, code = code, table = tab,
    plot = function() {
      plot(ks[show], pk[show], type = "h", lwd = 8, lend = 1, col = COL_FILL, xlab = "k", ylab = "P(Y = k)", bty = "l", las = 1,
           ylim = c(0, max(pk[show]) * 1.1), xaxt = "n")
      axis(1, at = ks[show])
    },
    plot_caption = sprintf("<strong>The PMF of \\(Y = %s\\).</strong>%s", round_tex, if (length(ks) > 10) " Only the first 10 values are shown." else ""))
  res$main <- 0
  res$table_caption <- paste0(if (length(consts)) "The numbers are computed with the example value of the parameter." else "",
                              if (length(ks) > 10) "The first 10 values of Y." else if (is.finite(kmax)) "All values of Y." else "The first values of Y.")
  res
}

# P(A) og P(A | B) for hændelser i x og y med Y = g(X). Lægger trin, svar og R-kode til resultatet res.
# questions: liste af list(type = "prob", a = "y > 7", b = "x > 6" eller "")
add_transform_probs <- function(res, f_expr, lo, hi, g_expr, questions = list(), consts = list()) {
  questions <- Filter(function(q) identical(q$type, "prob") && nzchar(trimws(q$a %||% "")), questions)
  if (!length(questions)) return(res)
  g_expr <- norm_math(g_expr)
  pw <- use_piecewise(f_expr, lo, hi)
  f_expr <- pw$f_expr; lo <- pw$lo; hi <- pw$hi
  consts <- auto_consts(c(f_expr, g_expr), consts)
  dens <- build_density(f_expr, lo, hi, consts)
  f <- dens$f
  E <- exp_rate(f, lo, hi, consts)
  sym <- !is.null(E$sym)
  gtex <- up_xy(to_tex(str2lang(g_expr)))
  # Store X og Y må bruges i feltet. y erstattes af g(x), så hændelsen står i x
  lower <- function(t) gsub("\\bY\\b", "y", gsub("\\bX\\b", "x", norm_math(t), perl = TRUE), perl = TRUE)
  in_x <- function(t) gsub("(?<![A-Za-z0-9_.])y(?![A-Za-z0-9_.(])", sprintf("(%s)", g_expr), t, perl = TRUE)
  ev_label <- function(t) up_xy(to_tex(parse_safe(t, c("x", "y", names(consts)))))
  # Sandsynligheden for en samling intervaller med Exponential: e^{−aλ} − e^{−bλ}
  exp_iv_tex <- function(iv) {
    paste(vapply(seq_len(nrow(iv)), function(i) {
      if (is.infinite(iv$to[i])) exp_tail_tex(iv$from[i], E) else sprintf("%s - %s", exp_tail_tex(iv$from[i], E), exp_tail_tex(iv$to[i], E))
    }, ""), collapse = " + ")
  }
  iv_code <- function(iv) {
    if (!nrow(iv)) return("0")
    paste(sprintf("integrate(f, %s, %s)$value", rnum(iv$from), rnum(iv$to)), collapse = " + ")
  }
  for (q in questions) {
    A <- lower(trimws(q$a)); B <- lower(trimws(q$b %||% ""))
    has_b <- nzchar(B)
    ivA <- event_intervals(in_x(A), lo, hi, consts)
    lab <- if (has_b) sprintf("P(%s \\mid %s)", ev_label(A), ev_label(B)) else sprintf("P(%s)", ev_label(A))
    rewrite <- function(t, iv) sprintf("\\{%s\\} = \\{X \\in %s\\}", ev_label(t), intervals_tex(iv))
    if (has_b) {
      ivB <- event_intervals(in_x(B), lo, hi, consts)
      ivAB <- intersect_intervals(ivA, ivB)
      pB <- integ_intervals(f, ivB)
      if (pB <= 0) stop(sprintf("The condition %s has probability 0, so the conditional probability is not defined.", B), call. = FALSE)
      pAB <- integ_intervals(f, ivAB)
      val <- pAB / pB
      res$steps <- c(res$steps, list(
        step(sprintf("Rewrite the events in terms of \\(X\\) by inserting \\(Y = %s\\). The intersection is the \\(x\\) that lie in both:", gtex),
             sprintf("%s, \\qquad %s, \\qquad A \\cap B = \\{X \\in %s\\}", rewrite(A, ivA), rewrite(B, ivB), intervals_tex(ivAB)))))
      if (!is.na(E$r)) {
        # Begge er haler X > t: e^{−aλ}/e^{−bλ} = e^{−(a − b)λ} (eksponentialfordelingen er uden hukommelse)
        tails <- nrow(ivAB) == 1 && nrow(ivB) == 1 && is.infinite(ivAB$to) && is.infinite(ivB$to)
        simp <- if (tails) exp_tail_tex(ivAB$from - ivB$from, E) else NULL
        res$steps <- c(res$steps, list(step(sprintf("Conditional probability %s with \\(P(X > t) = e^{-%s t}\\) for \\(\\text{Exponential}\\) %s:", book_ref("betinget"),
                                                    if (sym) to_tex(as.symbol(E$sym)) else fmt(E$r), book_ref("exponential")),
          sprintf("%s = \\frac{P(A \\cap B)}{P(B)} = \\frac{%s}{%s}%s%s", lab, exp_iv_tex(ivAB), exp_iv_tex(ivB),
                  if (!is.null(simp)) paste(" =", simp) else "", if (sym) "" else sprintf(" = %s", fmt(val))))))
        res$answers <- c(res$answers, list(if (sym) answer(lab, if (!is.null(simp)) simp else sprintf("\\frac{%s}{%s}", exp_iv_tex(ivAB), exp_iv_tex(ivB)))
                                           else answer(lab, val, exact = FALSE, exact_tex = simp)))
      } else {
        res$steps <- c(res$steps, list(step(sprintf("Conditional probability %s. Each probability is the integral of \\(f_X\\) over the interval:", book_ref("betinget")),
          sprintf("%s = \\frac{P(A \\cap B)}{P(B)} = \\frac{%s}{%s} = %s", lab, fmt(pAB), fmt(pB), fmt(val)))))
        res$answers <- c(res$answers, list(answer(lab, val)))
      }
      res$code <- c(res$code, sprintf("(%s) / (%s)   # %s", iv_code(ivAB), iv_code(ivB), gsub("\\\\mid", "|", gsub("[{}]|\\\\", "", lab))))
    } else {
      val <- integ_intervals(f, ivA)
      res$steps <- c(res$steps, list(step(sprintf("Rewrite the event in terms of \\(X\\) by inserting \\(Y = %s\\). The probability is the integral of \\(f_X\\) over the interval %s:", gtex, book_ref("pdf")),
        sprintf("%s \\;\\Rightarrow\\; %s = %s%s", rewrite(A, ivA), lab,
                if (!is.na(E$r)) exp_iv_tex(ivA) else sprintf("\\int_{%s} f_X(x)\\,dx", intervals_tex(ivA)), if (sym) "" else sprintf(" = %s", fmt(val))))))
      res$answers <- c(res$answers, list(if (sym) answer(lab, exp_iv_tex(ivA)) else answer(lab, val)))
      res$code <- c(res$code, sprintf("%s   # %s", iv_code(ivA), gsub("[{}]|\\\\", "", lab)))
    }
  }
  res
}
