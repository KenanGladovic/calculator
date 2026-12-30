# To diskrete variable med simultan PMF ----------------------------------------------------
#
# Den simultane PMF gives som en tabel (rækker = x, søjler = y) eller som en formel i x og y.
# Celler med ? udfyldes ud fra de marginaler, opgaven giver, og fra at summen er 1, én celle
# ad gangen, som i hånden (fx Sommer 2026: kendte marginaler og to kendte celler).
# Uden spørgsmål gives marginalerne (i tabellen), E[X], Var(X), E[Y], Var(Y), Cov(X, Y)
# og svaret på, om X og Y er uafhængige. Spørgsmålene deles med "To uafhængige variable"
# (joint_questions nedenfor).

# Sum af led som TeX, fx "0.05 + 0.1 + 0.15", forkortet ved mange led
psum_tex <- function(v, max_terms = 6) {
  v <- v[v != 0]
  if (!length(v)) return("0")
  if (length(v) > max_terms) return(paste(paste(vapply(v[1:3], ptex, ""), collapse = " + "), "+ \\dots +",
                                          ptex(v[length(v)])))
  paste(vapply(v, ptex, ""), collapse = " + ")
}

# En middelværdi som sum skrevet ud med tal: "led = produkter = facit", fx
#   0 · 1/9 + 1 · 4/9 + 2 · 4/9 = 0 + 4/9 + 8/9 = 12/9 = 4/3 ≈ 1.33333
# fac: TeX for faktoren i hvert led (x, x^2, g(y) med tallet sat ind), p: sandsynlighederne, val: g-værdierne.
# Er sandsynlighederne brøker, står produkterne over en fælles nævner; ellers som decimaltal.
# drop_zero: udelad led, der giver 0 (én term pr. celle). Over 12 led: de første 3, … og det sidste
# frac: skriv med brøker (TRUE, når tabellen har brøker som 1/18, så også 1/2 står som brøk); NULL afgør det ud fra p
esum_tex <- function(fac, p, val, drop_zero = FALSE, frac = NULL) {
  keep <- p != 0 & (!drop_zero | val != 0)
  fac <- fac[keep]; p <- p[keep]; val <- val[keep]
  prod <- val * p
  total <- sum(prod)
  if (!length(prod)) return("0")
  short <- function(v) if (length(v) > 12) c(v[1:3], "\\dots", v[length(v)]) else v
  rat <- function(v) if (abs(v - round(v)) < 1e-12) c(round(v), 1) else as_fraction(v, max_den = 1000)
  fr <- lapply(prod, rat)
  frac_mode <- (frac %||% has_frac(p)) && all(!vapply(fr, is.null, TRUE))
  terms <- paste(short(sprintf("%s \\cdot %s", fac, vapply(p, if (frac_mode) val_tex else ptex, ""))), collapse = " + ")
  lcm2 <- function(a, b) a / gcd(a, b) * b
  D <- if (frac_mode) Reduce(lcm2, vapply(fr, `[`, 0, 2)) else NA
  if (frac_mode && D <= 1000) {
    k <- round(prod * D)
    one <- function(n) if (n == 0) "0" else if (D == 1) fmt(n) else sprintf("%s\\frac{%d}{%d}", if (n < 0) "-" else "", as.integer(abs(n)), as.integer(D))
    prods <- paste(short(vapply(k, one, "")), collapse = " + ")
    K <- sum(k)
    tot <- one(K)
    red <- val_tex(total)
    if (red != tot) tot <- paste(tot, "=", red)
    dec <- signif(total, 6)
    tot <- paste(tot, if (abs(total - dec) < 1e-12 && red != fmt(total)) paste("=", fmt(total)) else if (red != fmt(total)) paste("\\approx", fmt(total)) else "")
  } else {
    prods <- paste(short(vapply(prod, fmt, "")), collapse = " + ")
    tot <- fmt(total)
  }
  prods <- gsub("\\+ -", "- ", prods)
  out <- c(terms, if (length(prod) > 1 || prods != terms) prods, tot)
  paste(unique(trimws(out)), collapse = " = ")
}

# Har sandsynlighederne brøker, der ikke er korte decimaltal (1/18, 4/9)?
has_frac <- function(p) any(vapply(p[p != 0], function(v) grepl("frac", ptex(v), fixed = TRUE), TRUE))

# Tallet sat ind i et udtryk i x og y, som TeX: (1 - 2y)^2 med y = 1 giver (1 - 2 \cdot 1)^2
subst_tex <- function(expr, x = NULL, y = NULL) {
  num <- function(v) if (v < 0) call("(", v) else v
  e <- do.call(substitute, list(str2lang(expr), c(if (!is.null(x)) list(x = num(x)), if (!is.null(y)) list(y = num(y)))))
  to_tex(e)
}

# Spørgsmål til en simultan PMF på gitteret (x, y) med sandsynligheder pj ------------------
# ctx$term: TeX for én celle i en sum, fx "P(X = x)P(Y = y)" eller "p_{X,Y}(x, y)"
# ctx$VX, VY, CXY: til kovarians-regnereglen for lineære U og V. ctx$indep: X og Y uafhængige
joint_questions <- function(grid, pj, questions, ctx) {
  vars <- c("x", "y")
  ev_hits <- function(expr, what) {
    h <- make_fun_vars(expr, vars)(list(x = grid$x, y = grid$y))
    if (!is.logical(h)) stop(sprintf("%s must be a condition in x and y, e.g. x < 2 & y > 1.", what), call. = FALSE)
    h[is.na(h)] <- FALSE
    h
  }
  num_vals <- function(expr, what) {
    v <- make_fun_vars(expr, vars)(list(x = grid$x, y = grid$y))
    if (!is.numeric(v)) stop(sprintf("%s must be a numeric expression in x and y, e.g. x + y or 2*x - 5*y.", what),
                             call. = FALSE)
    v
  }
  list_terms <- function(hit) {
    idx <- which(hit & pj > 0)
    if (!length(idx) || length(idx) > 6) return(NULL)
    paste(sprintf("P(%s, %s)", fmt(grid$x[idx]), fmt(grid$y[idx])), collapse = " + ")
  }
  empty <- function(s) is.null(s) || !nzchar(trimws(s))
  steps <- list(); answers <- list(); code <- character(); extra <- list()
  sum_term <- ctx$term %||% "P(X = x)P(Y = y)"
  # Fordelingen af Z (og evt. W) som tabel
  z_dist <- function(z) {
    ok <- is.finite(z) & pj > 0
    zr <- round(z[ok], 10)
    zs <- sort(unique(zr))
    list(z = zs, p = vapply(zs, function(v) sum(pj[ok][zr == v]), numeric(1)), ok = ok, zr = zr)
  }

  for (qq in questions) {
    a <- qq$a %||% ""; b <- qq$b %||% ""
    if (empty(a)) next
    if (qq$type == "prob") {
      hit <- ev_hits(a, "The event")
      pA <- sum(pj[hit]); lt <- list_terms(hit)
      steps <- c(steps, list(step("Add the probabilities of all pairs (x, y) that satisfy the event:",
                                  paste0(sprintf("P(%s) = \\sum %s", var_tex(a), sum_term),
                                         if (!is.null(lt)) paste(" =", lt), " = ", fmt(pA)))))
      answers <- c(answers, list(answer(sprintf("P(%s)", var_tex(a)), pA)))
      code <- c(code, sprintf("sum(joint[outer(x, y, function(x, y) %s)])", a))
    } else if (qq$type == "cond") {
      if (empty(b)) next
      hA <- ev_hits(a, "The event A"); hB <- ev_hits(b, "The condition B")
      pB <- sum(pj[hB])
      if (pB <= 0) stop("P(B) = 0, so one cannot condition on B.", call. = FALSE)
      pAB <- sum(pj[hA & hB]); lt <- list_terms(hA & hB)
      steps <- c(steps, list(step(paste("Conditional probability", book_ref("betinget"), "Only pairs that satisfy both A and B count in the numerator:"),
        sprintf("P(%s \\mid %s) = \\frac{P(A \\cap B)}{P(B)} = \\frac{%s%s}{%s} = %s", var_tex(a), var_tex(b),
                if (!is.null(lt)) paste(lt, "= ") else "", fmt(pAB), fmt(pB), fmt(pAB / pB)))))
      answers <- c(answers, list(answer(sprintf("P(%s \\mid %s)", var_tex(a), var_tex(b)), pAB / pB)))
      code <- c(code, sprintf("sum(joint[outer(x, y, function(x, y) (%s) & (%s))]) / sum(joint[outer(x, y, function(x, y) %s)])", a, b, b))
    } else if (qq$type == "indep") {
      if (empty(b)) next
      hA <- ev_hits(a, "The event A"); hB <- ev_hits(b, "The event B")
      pA <- sum(pj[hA]); pB <- sum(pj[hB]); pAB <- sum(pj[hA & hB])
      same <- abs(pAB - pA * pB) < 1e-10
      At <- var_tex(a); Bt <- var_tex(b)
      steps <- c(steps, list(step(sprintf("Two events are independent if \\(P(A \\cap B) = P(A)P(B)\\) %s:", book_ref("uafh")),
        sprintf("P(%s,\\ %s) = %s %s %s \\cdot %s = P(%s)P(%s)", At, Bt, ptex(pAB), if (same) "=" else "\\ne", ptex(pA),
                ptex(pB), At, Bt))))
      answers <- c(answers, list(answer(sprintf("\\{%s\\} \\text{ and } \\{%s\\} \\text{ independent}", At, Bt), if (same) "\\text{yes}" else "\\text{no}", rel = ":")))
    } else if (qq$type %in% c("expect", "var")) {
      g <- num_vals(a, "g")
      ok <- pj > 0 & is.finite(g)
      Eg <- sum(g[ok] * pj[ok]); E2 <- sum(g[ok]^2 * pj[ok])
      gt <- var_tex(a)
      vs <- intersect(all.vars(str2lang(a)), vars)
      if (!isTRUE(ctx$expand)) {
        steps <- c(steps, list(step(sprintf("LOTUS for two variables %s: multiply \\(g(x, y)\\) by the probability in each cell, and add:", book_ref("lotus2")),
          sprintf("E[%s] = \\sum_{x}\\sum_{y} %s \\cdot p_{X,Y}(x, y) = %s", gt, to_tex(str2lang(a)), fmt(Eg)))))
      } else if (length(vs) == 1) {
        # g afhænger kun af den ene variabel: LOTUS for én variabel med dens marginal
        v1 <- vs; V1 <- toupper(v1)
        vals <- sort(unique(grid[[v1]]))
        Pm <- vapply(vals, function(t) sum(pj[grid[[v1]] == t]), 0)
        gv <- make_fun_vars(a, vars)(setNames(list(vals, vals), vars))
        fac <- vapply(vals, function(t) paren(if (v1 == "x") subst_tex(a, x = t) else subst_tex(a, y = t)), "")
        steps <- c(steps, list(step(sprintf("\\(g\\) only depends on \\(%s\\), so use the marginal \\(P_%s\\) and LOTUS for one variable %s:", v1, V1, book_ref("lotus")),
          sprintf("E[%s] = \\sum_%s g(%s)\\,P_%s(%s) = %s", gt, v1, v1, V1, v1, esum_tex(fac, Pm, gv, frac = has_frac(pj))))))
      } else {
        fac <- vapply(seq_along(pj), function(k) paren(subst_tex(a, x = grid$x[k], y = grid$y[k])), "")
        steps <- c(steps, list(step(sprintf("LOTUS for two variables %s: multiply \\(g(x, y)\\) by the probability in each cell, and add (cells that give 0 are left out):", book_ref("lotus2")),
          sprintf("E[%s] = \\sum_{x}\\sum_{y} %s \\cdot p_{X,Y}(x, y) = %s", gt, paren(to_tex(str2lang(a))),
                  esum_tex(fac, pj, ifelse(is.finite(g), g, 0), drop_zero = TRUE, frac = has_frac(pj))))))
      }
      if (qq$type == "expect") {
        answers <- c(answers, list(answer(sprintf("E[%s]", gt), Eg)))
        code <- c(code, sprintf("sum(outer(x, y, function(x, y) %s) * joint)   # E[g(X, Y)]", a))
      } else {
        steps <- c(steps, list(step(sprintf("The variance %s:", book_ref("varians")),
          tpl("\\operatorname{Var}(`g`) = E[(`g`)^2] - (E[`g`])^2 = `a` - (`b`)^2 = `v`", g = gt, a = E2, b = Eg,
              v = E2 - Eg^2))))
        answers <- c(answers, list(answer(sprintf("\\operatorname{Var}(%s)", gt), E2 - Eg^2)))
        code <- c(code, sprintf("g <- outer(x, y, function(x, y) %s); sum(g^2 * joint) - sum(g * joint)^2   # Var(g(X, Y))", a))
      }
    } else if (qq$type == "dist") {
      z <- num_vals(a, "Z")
      d <- z_dist(z)
      zs <- d$z; pz <- d$p
      EZ <- sum(zs * pz); VZ <- sum(zs^2 * pz) - EZ^2
      zt <- var_tex(a)
      steps <- c(steps, list(
        step(sprintf("The distribution of \\(Z = %s\\): for each possible value \\(z\\), add the probabilities of the pairs that give \\(z\\):", to_tex(str2lang(a))),
             sprintf("P(Z = z) = \\sum_{(x, y):\\; %s = z} %s", zt, sum_term)),
        step("Expected value and variance of Z from its distribution:",
             tpl("E[Z] = `e`, \\quad \\operatorname{Var}(Z) = E[Z^2] - (E[Z])^2 = `v`", e = EZ, v = VZ))))
      answers <- c(answers, list(answer(sprintf("E[%s]", zt), EZ), answer(sprintf("\\operatorname{Var}(%s)", zt), VZ)))
      shown <- seq_len(min(40, length(zs)))
      extra <- c(extra, list(list(title = sprintf("Distribution of Z = %s%s", a, if (length(zs) > 40) " (the first 40 values)" else ""),
                                  df = data.frame(check.names = FALSE, z = zs[shown], "P(Z = z)" = pz[shown]))))
      code <- c(code, sprintf("z <- outer(x, y, function(x, y) %s)", a), "tapply(joint, z, sum)   # the distribution of Z")
    } else if (qq$type == "joint") {
      # Simultan PMF af (Z, W), fx Z = |X| og W = Y (Vinter 2022/23, Sommer 2024)
      if (empty(b)) b <- "y"
      z <- num_vals(a, "Z"); w <- num_vals(b, "W")
      ok <- pj > 0 & is.finite(z) & is.finite(w)
      zr <- round(z, 10); wr <- round(w, 10)
      zs <- sort(unique(zr[ok])); ws <- sort(unique(wr[ok]))
      if (length(zs) > 12 || length(ws) > 12) stop("The joint table of (Z, W) becomes too large (over 12 values). Use Distribution of Z instead.", call. = FALSE)
      M <- outer(seq_along(zs), seq_along(ws), Vectorize(function(i, j) sum(pj[ok & zr == zs[i] & wr == ws[j]])))
      zt <- var_tex(a); wt <- var_tex(b)
      # Eksempel på en celle med flere par (fx |X| = 1 kommer fra x = -1 og x = 1)
      ex <- NULL
      for (i in seq_along(zs)) for (j in seq_along(ws)) {
        idx <- which(ok & zr == zs[i] & wr == ws[j])
        if (length(idx) > 1 && is.null(ex)) {
          ex <- sprintf("P(Z = %s, W = %s) = %s = %s + %s = %s", fmt(zs[i]), fmt(ws[j]),
                        paste(sprintf("P(%s, %s)", fmt(grid$x[idx]), fmt(grid$y[idx])), collapse = " + "),
                        paste(vapply(pj[idx][-length(idx)], ptex, ""), collapse = " + "), ptex(pj[idx][length(idx)]),
                        ptex(M[i, j]))
        }
      }
      steps <- c(steps, list(step(sprintf("The joint PMF of \\((Z, W) = (%s,\\ %s)\\): each cell is the sum of the \\(p_{X,Y}(x, y)\\) where \\((x, y)\\) gives exactly those values of \\(Z\\) and \\(W\\)%s:",
                                          zt, wt, if (!is.null(ex)) ". Fx" else ""),
        ex %||% sprintf("P(Z = z, W = w) = \\sum_{(x, y):\\; %s = z,\\; %s = w} p_{X,Y}(x, y)", zt, wt))))
      tab <- data.frame(check.names = FALSE, "z \\ w" = fmt_txt(zs))
      for (j in seq_along(ws)) tab[[fmt_txt(ws[j])]] <- ptxt(M[, j])
      tab[["P(Z = z)"]] <- ptxt(rowSums(M))
      tab <- rbind(tab, c(list("P(W = w)"), as.list(ptxt(colSums(M))), list("1")))
      attr(tab, "margins") <- TRUE
      extra <- c(extra, list(list(title = sprintf("Joint PMF of (Z, W) with Z = %s and W = %s", a, b), df = tab)))
      code <- c(code, sprintf("z <- outer(x, y, function(x, y) %s); w <- outer(x, y, function(x, y) %s)", a, b),
                "tapply(joint, list(z, w), sum)   # joint PMF of (Z, W)")
    } else if (qq$type %in% c("cov", "corr")) {
      if (empty(b)) next
      U <- num_vals(a, "U"); V <- num_vals(b, "V")
      EU <- sum(U * pj); EV <- sum(V * pj); EUV <- sum(U * V * pj)
      cv <- EUV - EU * EV
      Ut <- var_tex(a); Vt <- var_tex(b)
      # Er U og V lineære i x og y? Så vises kovarians-regnereglen med Var(X), Var(Y) og Cov(X, Y)
      lin <- function(expr) {
        f <- make_fun_vars(expr, vars)
        e <- function(x, y) f(list(x = x, y = y))
        k <- c(e(0, 0), e(1, 0) - e(0, 0), e(0, 1) - e(0, 0))
        tx <- c(0.37, -1.3, 2.9); ty <- c(1.7, 0.4, -2.2)
        # Et udtryk som y/x er ikke defineret i x = 0: så er det heller ikke lineært
        d <- suppressWarnings(e(tx, ty) - (k[1] + k[2] * tx + k[3] * ty))
        if (all(is.finite(k)) && all(is.finite(d)) && max(abs(d)) < 1e-9) k else NULL
      }
      ku <- lin(a); kv <- lin(b)
      if (qq$type == "cov" && !is.null(ku) && !is.null(kv) && isTRUE(ctx$indep)) {
        steps <- c(steps, list(step("The rule for covariance. Constants vanish, and \\(\\operatorname{Cov}(X, Y) = 0\\), because \\(X\\) and \\(Y\\) are independent:",
          tpl("\\operatorname{Cov}(`u`,\\ `v`) = `a``c`\\operatorname{Var}(X) + `b``d`\\operatorname{Var}(Y) = `ac` \\cdot `vx` + `bd` \\cdot `vy` = `r`",
              u = Ut, v = Vt, a = fmtp(ku[2]), c = paste0(" \\cdot ", fmtp(kv[2]), " \\, "), b = fmtp(ku[3]),
              d = paste0(" \\cdot ", fmtp(kv[3]), " \\, "),
              ac = fmtp(ku[2] * kv[2]), vx = ctx$VX, bd = fmtp(ku[3] * kv[3]), vy = ctx$VY, r = cv))))
      } else if (qq$type == "cov" && !is.null(ku) && !is.null(kv) && !(abs(ku[2] - 1) < 1e-12 && ku[3] == 0 && kv[2] == 0 && abs(kv[3] - 1) < 1e-12)) {
        mix <- ku[2] * kv[3] + ku[3] * kv[2]
        steps <- c(steps, list(step(sprintf("The rule for covariance %s. Constants vanish, and \\(\\operatorname{Cov}(aX + bY,\\ cX + dY) = ac\\operatorname{Var}(X) + bd\\operatorname{Var}(Y) + (ad + bc)\\operatorname{Cov}(X, Y)\\):", book_ref("kovarians")),
          tpl("\\operatorname{Cov}(`u`,\\ `v`) = `ac` \\cdot `vx` + `bd` \\cdot `vy` + `m` \\cdot `cxy` = `r`",
              u = Ut, v = Vt, ac = fmtp(ku[2] * kv[2]), vx = ctx$VX, bd = fmtp(ku[3] * kv[3]), vy = ctx$VY,
              m = fmtp(mix), cxy = fmtp(ctx$CXY), r = cv))))
      } else {
        steps <- c(steps, list(step(sprintf("Covariance from the definition %s, \\(\\operatorname{Cov}(U, V) = E[UV] - E[U]E[V]\\), with the expected values computed in the joint table:", book_ref("kovarians")),
          tpl("\\operatorname{Cov}(`u`,\\ `v`) = `euv` - `eu` \\cdot `ev` = `r`", u = Ut, v = Vt, euv = EUV,
              eu = fmtp(EU), ev = fmtp(EV), r = cv))))
      }
      if (qq$type == "cov") {
        answers <- c(answers, list(answer(sprintf("\\operatorname{Cov}(%s,\\ %s)", Ut, Vt), cv)))
        code <- c(code, sprintf("U <- outer(x, y, function(x, y) %s); V <- outer(x, y, function(x, y) %s)", a, b),
                  "sum(U * V * joint) - sum(U * joint) * sum(V * joint)   # Cov(U, V)")
      } else {
        VU <- sum(U^2 * pj) - EU^2; VV <- sum(V^2 * pj) - EV^2
        if (VU <= 0 || VV <= 0) stop("U or V has variance 0, so the correlation is not defined.", call. = FALSE)
        rho <- cv / sqrt(VU * VV)
        steps <- c(steps,
                   list(step(sprintf("The correlation %s divides the covariance by the standard deviations:", book_ref("korrelation")),
          tpl("\\rho(`u`, `v`) = \\frac{\\operatorname{Cov}(`u`, `v`)}{\\sqrt{\\operatorname{Var}(`u`)\\operatorname{Var}(`v`)}} = \\frac{`c`}{\\sqrt{`a` \\cdot `b`}} = `r`",
              u = Ut, v = Vt, c = cv, a = VU, b = VV, r = rho))))
        answers <- c(answers, list(answer(sprintf("\\rho(%s,\\ %s)", Ut, Vt), rho, exact = FALSE)))
        code <- c(code, sprintf("U <- outer(x, y, function(x, y) %s); V <- outer(x, y, function(x, y) %s)", a, b),
                  "cv <- sum(U * V * joint) - sum(U * joint) * sum(V * joint)",
                  "cv / sqrt((sum(U^2 * joint) - sum(U * joint)^2) * (sum(V^2 * joint) - sum(V * joint)^2))   # ρ(U, V)")
      }
    } else if (qq$type %in% c("condx", "condy")) {
      # Betinget PMF af X givet Y = y0 (condx) eller af Y givet X = x0 (condy)
      given <- if (qq$type == "condx") "y" else "x"
      G <- toupper(given); Fr <- if (given == "y") "X" else "Y"; fr <- tolower(Fr)
      t0 <- parse_num(a, given)
      sel <- abs(grid[[given]] - t0) < 1e-9
      pm <- sum(pj[sel])
      if (pm <= 0) stop(sprintf("P(%s = %s) = 0, so one cannot condition on %s = %s. Choose a value in R_%s.", G, fmt_txt(t0), G, fmt_txt(t0), G), call. = FALSE)
      vals <- grid[[fr]][sel]; pc <- pj[sel] / pm
      o <- order(vals); vals <- vals[o]; pc <- pc[o]; pr <- pj[sel][o]
      rows <- vapply(seq_along(vals), function(i) sprintf("P_{%s|%s}(%s \\mid %s) &= \\frac{%s}{%s} = %s", Fr, G, fmt(vals[i]), fmt(t0), ptex(pr[i]), ptex(pm), ptex(pc[i])), "")
      EC <- sum(vals * pc)
      steps <- c(steps, list(
        step(sprintf("Conditional PMF %s: divide each cell in %s by the marginal \\(P_%s(%s) = %s\\):",
                     book_ref("betinget_pmf"), if (given == "y") "the column" else "the row", G, fmt(t0), ptex(pm)),
             sprintf("P_{%s|%s}(%s \\mid %s) = \\frac{p_{X,Y}(%s)}{P_%s(%s)}", Fr, G, fr, fmt(t0),
                     if (given == "y") sprintf("x, %s", fmt(t0)) else sprintf("%s, y", fmt(t0)), G, fmt(t0))),
        step("For each value:", sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))),
        step(sprintf("Conditional expectation %s:", book_ref("betinget_forv")),
             sprintf("E[%s \\mid %s = %s] = \\sum %s\\, P_{%s|%s}(%s \\mid %s) = %s", Fr, G, fmt(t0), fr, Fr, G, fr,
                     fmt(t0), fmt(EC)))))
      answers <- c(answers, list(answer(sprintf("E[%s \\mid %s = %s]", Fr, G, fmt(t0)), EC)))
      df <- data.frame(check.names = FALSE, v = fmt_txt(vals), p = ptxt(pc))
      names(df) <- c(fr, sprintf("P(%s = %s | %s = %s)", Fr, fr, G, fmt_txt(t0)))
      extra <- c(extra, list(list(title = sprintf("Conditional PMF of %s given %s = %s", Fr, G, fmt_txt(t0)), df = df)))
      code <- c(code, if (given == "y") sprintf("joint[, y == %s] / sum(joint[, y == %s])   # P(X = x | Y = %s)", rnum(t0), rnum(t0), rnum(t0))
                      else sprintf("joint[x == %s, ] / sum(joint[x == %s, ])   # P(Y = y | X = %s)", rnum(t0),
                                   rnum(t0), rnum(t0)))
    }
  }
  list(steps = steps, answers = answers, code = code, extra = extra)
}

# Udfyld ukendte celler (NA) ud fra marginaler og summen 1, én ligning ad gangen ------------
fill_joint <- function(M, xv, yv, px = NULL, py = NULL) {
  steps <- list()
  cell <- function(i, j) sprintf("p_{X,Y}(%s, %s)", fmt(xv[i]), fmt(yv[j]))
  repeat {
    if (!anyNA(M)) break
    done <- FALSE
    if (!is.null(px)) for (i in seq_len(nrow(M))) {
      u <- which(is.na(M[i, ]))
      if (length(u) == 1) {
        known <- M[i, -u]
        M[i, u] <- px[i] - sum(known)
        steps <- c(steps, list(sprintf("%s &= P_X(%s) - (%s) = %s - (%s) = %s", cell(i, u), fmt(xv[i]),
                                       paste(vapply(seq_along(yv)[-u], function(j) cell(i, j), ""), collapse = " + "),
                                       ptex(px[i]), psum_tex(known), ptex(M[i, u]))))
        done <- TRUE
      }
    }
    if (!is.null(py)) for (j in seq_len(ncol(M))) {
      u <- which(is.na(M[, j]))
      if (length(u) == 1) {
        known <- M[-u, j]
        M[u, j] <- py[j] - sum(known)
        steps <- c(steps, list(sprintf("%s &= P_Y(%s) - (%s) = %s - (%s) = %s", cell(u, j), fmt(yv[j]),
                                       paste(vapply(seq_along(xv)[-u], function(i) cell(i, j), ""), collapse = " + "),
                                       ptex(py[j]), psum_tex(known), ptex(M[u, j]))))
        done <- TRUE
      }
    }
    if (!done && sum(is.na(M)) == 1) {
      u <- which(is.na(M))
      M[u] <- 1 - sum(M, na.rm = TRUE)
      ij <- arrayInd(u, dim(M))
      steps <- c(steps, list(sprintf("%s &= 1 - (\\text{the other cells}) = 1 - %s = %s", cell(ij[1], ij[2]), ptex(sum(M[-u])), ptex(M[u]))))
      done <- TRUE
    }
    if (!done) {
      stop(sprintf("The table cannot be filled in uniquely: %d cells are still missing. Give more cells, or both marginals.", sum(is.na(M))), call. = FALSE)
    }
  }
  list(M = M, steps = steps)
}

# Tabel med marginaler som data.frame til visning
joint_table <- function(M, xv, yv, rowlab = "x \\ y", fmtf = ptxt) {
  tab <- data.frame(check.names = FALSE, v = fmt_txt(xv))
  names(tab) <- rowlab
  for (j in seq_along(yv)) tab[[fmt_txt(yv[j])]] <- fmtf(M[, j])
  tab[["P(X = x)"]] <- fmtf(rowSums(M))
  tab <- rbind(tab, c(list("P(Y = y)"), as.list(fmtf(colSums(M))), list("1")))
  attr(tab, "margins") <- TRUE
  tab
}

# Find de heltal x og y, hvor f(x, y) ikke er 0 (eller er TRUE), ved at prøve alle heltal
# fra -R til R. Rammer mængden kanten, er den for stor (eller uendelig), og der gives en fejl.
INT_SEARCH_R <- 30
find_int_support <- function(f, what) {
  R <- INT_SEARCH_R
  g <- expand.grid(x = -R:R, y = -R:R)
  h <- suppressWarnings(f(g$x, g$y))
  if (length(h) == 1) h <- rep(h, nrow(g))
  nz <- !is.na(h) & h != 0
  if (!any(nz)) stop(sprintf("%s: no integers x and y between -%d and %d satisfy the condition. Check it.", what, R, R),
                     call. = FALSE)
  if (any(nz & (abs(g$x) == R | abs(g$y) == R))) {
    stop(sprintf("%s: the set reaches x or y = ±%d, so it is too large or infinite. Write the values of x and y yourself.", what, R), call. = FALSE)
  }
  list(x = sort(unique(g$x[nz])), y = sort(unique(g$y[nz])), pts = g[nz, ], R = R)
}

# M: matrix med length(xv) rækker og length(yv) søjler (NA = ukendt celle), eller
# p_expr: formel i x og y (må indeholde c, som findes ud fra summen 1). Er xv og yv NULL,
#   findes de som de heltal, hvor formlen ikke er 0, eller
# set_cond: et punkt vælges helt tilfældigt fra mængden C = {(x, y) heltal : betingelsen}
#   (fx [IPSR] 5.1.6 Problem 9: x^2 + abs(y) <= 2). Så er p = 1/|C| i hvert punkt.
solve_joint_pmf <- function(xv = NULL, yv = NULL, M = NULL, p_expr = NULL, px = NULL, py = NULL, questions = list(),
                            set_cond = NULL) {
  steps <- list(); answers <- list()
  code_tab <- NULL
  given_px <- FALSE; given_py <- FALSE   # marginaler givet som input, når tabellen har ?
  if (!is.null(set_cond)) {
    cl <- tryCatch(parse_safe(set_cond, c("x", "y")),
                   error = function(e) stop(sprintf("The set C: %s", conditionMessage(e)), call. = FALSE))
    test <- function(x, y) {
      r <- eval(cl, list2env(list(x = x, y = y), parent = baseenv()))
      if (!is.logical(r)) stop("The set C must be a condition in x and y, e.g. x^2 + abs(y) <= 2.", call. = FALSE)
      if (length(r) == 1) rep(r, length(x)) else r
    }
    sup <- find_int_support(test, "The set C")
    xv <- sup$x; yv <- sup$y
    n <- nrow(sup$pts)
    M <- outer(xv, yv, function(x, y) as.numeric(test(x, y))) / n
    pts <- sup$pts[order(sup$pts$x, sup$pts$y), ]
    ctex <- if (n <= 30) sprintf("C = \\{%s\\}", paste(sprintf("(%s, %s)", fmt(pts$x), fmt(pts$y)), collapse = ",\\ ")) else sprintf("|C| = %d", n)
    steps <- c(steps, list(
      step(sprintf("Find the points of \\(C\\): \\(x\\) and \\(y\\) are integers satisfying \\(%s\\). Try all integers (here from \\(-%d\\) to \\(%d\\)). Then \\(x\\) can only be \\(%s\\), and \\(y\\) only \\(%s\\):",
                   to_tex(cl), sup$R, sup$R, paste(fmt(xv), collapse = ", "), paste(fmt(yv), collapse = ", ")), ctex),
      step(sprintf("The point is chosen completely at random, so all %d points have the same probability %s:", n,
                   book_ref("lige")),
           sprintf("p_{X,Y}(x, y) = \\begin{cases} \\frac{1}{|C|} = \\frac{1}{%d} & (x, y) \\in C \\\\ 0 & \\text{otherwise} \\end{cases}", n))))
    code_tab <- sprintf("joint <- outer(x, y, function(x, y) %s) / %d   # 1/|C| at each point of C", set_cond, n)
  } else if (!is.null(p_expr)) {
    pl <- tryCatch(parse_safe(p_expr, c("x", "y", "c")),
                   error = function(e) stop(sprintf("p(x, y): %s", conditionMessage(e)), call. = FALSE))
    if (is.null(xv) || is.null(yv)) {
      f1 <- function(x, y) { r <- eval(pl, list2env(list(x = x, y = y, c = 1), parent = baseenv())); as.numeric(r) }
      sup <- find_int_support(f1, "p(x, y)")
      if (is.null(xv)) xv <- sup$x
      if (is.null(yv)) yv <- sup$y
      steps <- c(steps, list(step(sprintf("The values of \\(x\\) and \\(y\\) are found by trying all integers from \\(-%d\\) to \\(%d\\) and keeping those where the formula is not 0:", sup$R, sup$R),
                                  sprintf("R_X = \\{%s\\}, \\qquad R_Y = \\{%s\\}", paste(fmt(xv), collapse = ", "),
                                          paste(fmt(yv), collapse = ", ")))))
    }
    ev <- function(cv) outer(xv, yv, function(x, y) {
      r <- eval(pl, list2env(list(x = x, y = y, c = cv), parent = baseenv()))
      if (length(r) == 1) rep(r, length(x)) else r
    })
    ptex_f <- to_tex(pl)
    if ("c" %in% all.vars(pl)) {
      s1 <- sum(ev(1))
      if (!is.finite(s1) || s1 <= 0) stop("The sum of the formula with c = 1 is not positive, so c cannot be found.",
                                          call. = FALSE)
      cval <- 1 / s1
      steps <- c(steps, list(step("Find \\(c\\): all probabilities must sum to 1. Insert all pairs \\((x, y)\\) and add:",
                                  sprintf("\\sum_x \\sum_y %s = c \\cdot %s = 1 \\quad\\Rightarrow\\quad c = %s",
                                          ptex_f, ptex(s1), ptex(cval)))))
      answers <- c(answers, list(answer("c", cval)))
      M <- ev(cval)
    } else {
      M <- ev(0)
    }
    has_cond <- any(c("<", "<=", ">", ">=", "==", "!=") %in% all.names(pl))
    steps <- c(list(step(sprintf("The joint PMF %s is given by a formula. Insert each pair \\((x, y)\\) (see the table)%s:", book_ref("simultan_pmf"),
                                 if (has_cond) ". A condition in brackets is 1 when it is true, and 0 otherwise" else ""),
                         sprintf("p_{X,Y}(x, y) = %s, \\quad x \\in \\{%s\\},\\ y \\in \\{%s\\}", ptex_f,
                                 paste(fmt(xv), collapse = ", "), paste(fmt(yv), collapse = ", ")))),
               steps)
    code_tab <- sprintf("joint <- outer(x, y, function(x, y) %s)", if ("c" %in% all.vars(pl)) sub("\\bc\\b", rnum(1 / sum(ev(1))), p_expr, perl = TRUE) else p_expr)
  } else {
    if (!identical(dim(M), c(length(xv), length(yv)))) {
      stop(sprintf("The table must have %d rows (one for each x) and %d numbers in each row (one for each y).", length(xv), length(yv)), call. = FALSE)
    }
    steps <- c(steps, list(step(sprintf("The joint PMF %s: the cell in row \\(x\\) and column \\(y\\) is \\(p_{X,Y}(x, y) = P(X = x, Y = y)\\) (see the table).", book_ref("simultan_pmf")))))
    if (anyNA(M)) {
      if (!is.null(px) && length(px) != length(xv)) stop(sprintf("P_X must have %d numbers, one for each x.", length(xv)), call. = FALSE)
      if (!is.null(py) && length(py) != length(yv)) stop(sprintf("P_Y must have %d numbers, one for each y.", length(yv)), call. = FALSE)
      fj <- fill_joint(M, xv, yv, px, py)
      M <- fj$M
      # De givne marginaler først, så det er tydeligt, hvad cellerne udfyldes ud fra
      gm <- if (has_frac(c(px, py))) val_tex else ptex
      giv <- c(if (!is.null(px)) paste(sprintf("P_X(%s) = %s", fmt(xv), vapply(px, gm, "")), collapse = ",\\quad "),
               if (!is.null(py)) paste(sprintf("P_Y(%s) = %s", fmt(yv), vapply(py, gm, "")), collapse = ",\\quad "))
      if (length(giv)) {
        steps <- c(steps, list(step("Given marginals (from the problem):",
                                    sprintf("\\begin{aligned} %s \\end{aligned}", paste(giv, collapse = " \\\\ ")))))
        given_px <- !is.null(px); given_py <- !is.null(py)
      }
      steps <- c(steps, list(step("Fill in the missing cells one at a time. Use a row (or column) with only one unknown cell: the cells in the row sum to the marginal.",
                                  sprintf("\\begin{aligned} %s \\end{aligned}", paste(fj$steps, collapse = " \\\\ ")))))
    }
  }
  if (anyDuplicated(xv) || anyDuplicated(yv)) stop("The values of x and y must not be repeated.", call. = FALSE)
  if (any(!is.finite(M))) stop("All cells must be numbers.", call. = FALSE)
  if (any(M < -1e-12)) stop("The probabilities must not be negative. Check the table (and the marginals, if cells are filled in from them).", call. = FALSE)
  M[M < 0] <- 0
  if (abs(sum(M) - 1) > 1e-8) stop(sprintf("The probabilities sum to %s, not 1. Check the table.", fmt_txt(sum(M))), call. = FALSE)
  PX <- rowSums(M); PY <- colSums(M)
  for (chk in list(list(g = px, c = PX, n = "P_X"), list(g = py, c = PY, n = "P_Y"))) {
    if (!is.null(chk$g) && length(chk$g) == length(chk$c) && max(abs(chk$g - chk$c)) > 1e-8) {
      stop(sprintf("The given %s does not agree with the table (the table gives %s).", chk$n, paste(ptxt(chk$c), collapse = ", ")), call. = FALSE)
    }
  }

  # Marginaler
  marg_rows <- function(vals, P, byrow, name, v) {
    rows <- vapply(seq_along(vals), function(i) {
      terms <- if (byrow) M[i, ] else M[, i]
      sprintf("%s(%s) &= %s = %s", name, fmt(vals[i]), psum_tex(terms), ptex(P[i]))
    }, "")
    if (length(rows) > 8) rows <- c(rows[1:7], "&\\ \\vdots")
    sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))
  }
  steps <- c(steps, list(
    step(if (given_px) "Check: the rows sum to the given marginals:" else
           sprintf("The marginal of \\(X\\) %s: add each row (the law of total probability):", book_ref("marginal_pmf")),
         marg_rows(xv, PX, TRUE, "P_X", "x")),
    step(if (given_py) "Check: the columns sum to the given marginals:" else "The marginal of \\(Y\\): add each column:",
         marg_rows(yv, PY, FALSE, "P_Y", "y"))))
  EX <- sum(xv * PX); EY <- sum(yv * PY)
  VX <- sum(xv^2 * PX) - EX^2; VY <- sum(yv^2 * PY) - EY^2
  EXY <- sum(outer(xv, yv) * M)
  CXY <- EXY - EX * EY
  # E og E[·^2] med leddene skrevet ud, derefter variansen som før. Brøker, når tabellen har brøker
  fr_tab <- has_frac(M)
  mom_tex <- function(v, P, V, n, l) {
    rows <- c(sprintf("E[%s] &= \\sum %s\\,P_%s(%s) = %s", n, l, n, l, esum_tex(fmt(v), P, v, frac = fr_tab)),
              sprintf("E[%s^2] &= \\sum %s^2\\,P_%s(%s) = %s", n, l, n, l, esum_tex(paste0(fmtp(v), "^2"), P, v^2, frac = fr_tab)),
              tpl(paste0("\\operatorname{Var}(", n, ") &= E[", n, "^2] - (E[", n, "])^2 = `e2` - `e`^2 = `vv`"),
                  e2 = sum(v^2 * P), e = fmtp(sum(v * P)), vv = V))
    sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))
  }
  steps <- c(steps, list(
    step(sprintf("Expected value and variance of each variable from its marginal %s:", book_ref("forventning")),
         mom_tex(xv, PX, VX, "X", "x")),
    step(NULL, mom_tex(yv, PY, VY, "Y", "y"))))
  G <- expand.grid(i = seq_along(xv), j = seq_along(yv))
  gx <- xv[G$i]; gy <- yv[G$j]
  steps <- c(steps, list(step(sprintf("Covariance %s. First \\(E[XY] = \\sum_x \\sum_y xy\\,p_{X,Y}(x, y)\\), where cells with \\(x = 0\\) or \\(y = 0\\) give 0:", book_ref("kovarians")),
    paste0("E[XY] = ", esum_tex(sprintf("%s \\cdot %s", fmtp(gx), fmtp(gy)), M[cbind(G$i, G$j)], gx * gy, drop_zero = TRUE, frac = fr_tab), ",\\qquad ",
           tpl("\\operatorname{Cov}(X, Y) = E[XY] - E[X]E[Y] = `exy` - `ex` \\cdot `ey` = `c`", exy = EXY, ex = EX,
               ey = fmtp(EY), c = CXY)))))

  # Uafhængighed: p(x, y) = P_X(x)P_Y(y) i alle celler, sammenlignet med tolerance. Cellerne i rækkefølge x, så y
  G2 <- expand.grid(j = seq_along(yv), i = seq_along(xv))
  pc <- M[cbind(G2$i, G2$j)]; prc <- PX[G2$i] * PY[G2$j]
  ok <- abs(pc - prc) < 1e-9
  itab <- data.frame(check.names = FALSE, "(x, y)" = sprintf("(%s, %s)", fmt_txt(xv[G2$i]), fmt_txt(yv[G2$j])),
                     "P(X = x, Y = y)" = ptxt(pc), "P(X = x) · P(Y = y)" = ptxt(prc), "Equal?" = ifelse(ok, "✓", "✗"))
  steps <- c(steps, list(step(sprintf("If \\(X\\) and \\(Y\\) were independent, then \\(p_{X,Y}(x, y) = P_X(x) P_Y(y)\\) would hold for all \\(x, y\\) %s. Compare every cell:", book_ref("uafh_disk2")),
                              table = itab, fold = nrow(itab) > 12)))
  indep <- all(ok)
  if (indep) {
    steps <- c(steps, list(step("All cells agree. Hence \\(X\\) and \\(Y\\) are independent.")))
  } else {
    k <- which(!ok)[1]
    # Brøk og decimaltal (3 betydende cifre), eller kun decimaltallet, når det er kort
    two <- function(v, frac_first) {
      t <- ptex(v)
      if (!grepl("frac", t, fixed = TRUE)) return(t)
      if (frac_first) paste(t, "\\approx", fmt(v, 3)) else paste(fmt(v, 3), "\\approx", t)
    }
    xk <- fmt(xv[G2$i[k]]); yk <- fmt(yv[G2$j[k]])
    mt <- if (fr_tab) val_tex else ptex   # marginalerne som brøk, når tabellen har brøker
    steps <- c(steps, list(
      step("The first cell that does not agree:",
           sprintf("p_{X,Y}(%s, %s) = %s \\ne %s = %s \\cdot %s = P_X(%s) P_Y(%s)", xk, yk, two(pc[k], TRUE),
                   two(prc[k], FALSE), mt(PX[G2$i[k]]), mt(PY[G2$j[k]]), xk, yk)),
      step(if (CXY != 0) "Hence \\(X\\) and \\(Y\\) are not independent (which can also be seen from \\(\\operatorname{Cov}(X, Y) \\ne 0\\))." else
             "Hence \\(X\\) and \\(Y\\) are not independent, even though \\(\\operatorname{Cov}(X, Y) = 0\\). Covariance 0 is not enough for independence.")))
  }
  answers <- c(answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", VX), answer("E[Y]", EY), answer("\\operatorname{Var}(Y)", VY),
                             answer("\\operatorname{Cov}(X, Y)", CXY),
                             answer("X \\text{ and } Y \\text{ independent}", if (indep) "\\text{yes}" else "\\text{no}",
                                    rel = ":")))
  code <- c(sprintf("x <- c(%s); y <- c(%s)", paste(rnum(xv), collapse = ", "), paste(rnum(yv), collapse = ", ")),
            code_tab %||% sprintf("joint <- matrix(c(%s), nrow = %d, byrow = TRUE)   # rows = x, columns = y",
                                  paste(rnum(as.vector(t(M))), collapse = ", "), length(xv)),
            "px <- rowSums(joint); py <- colSums(joint)   # marginals",
            "EX <- sum(x * px); EY <- sum(y * py)",
            "sum(outer(x, y) * joint) - EX * EY   # Cov(X, Y)",
            "all(abs(joint - outer(px, py)) < 1e-12)   # independent?")

  grid <- expand.grid(x = xv, y = yv)
  pj <- as.vector(M)
  jq <- joint_questions(grid, pj, questions, list(term = "p_{X,Y}(x, y)", VX = VX, VY = VY, CXY = CXY, indep = FALSE,
                                                  expand = TRUE))
  res <- new_result(c(answers, jq$answers), c(steps, jq$steps), code = c(code, jq$code), table = joint_table(M, xv, yv))
  res$extra <- jq$extra
  res$main <- 0
  res$table_caption <- "The joint table: the rows are x, the columns are y, and each cell is P(X = x, Y = y). The last column and the bottom row are the marginals P(X = x) and P(Y = y) (row sums and column sums)."
  res
}

# Tabel skrevet som tekst: én række pr. linje (eller adskilt med ;), tal adskilt med mellemrum
# eller komma. ? er en ukendt celle.
parse_joint_table <- function(text, nx, ny) {
  lines <- trimws(strsplit(gsub(";", "\n", text %||% "", fixed = TRUE), "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) != nx) stop(sprintf("The table has %d rows, but there are %d values of x. Write one row per x (line break or ;).", length(lines), nx), call. = FALSE)
  rows <- lapply(seq_along(lines), function(i) {
    ln <- trimws(lines[i])
    # Komma er skilletegn, medmindre tallene er adskilt med mellemrum og kommaet sidder inde i et tal (0,05)
    comma_dec <- grepl("[[:space:]]", ln) && !grepl(",[[:space:]]|[[:space:]],", ln) && grepl("[0-9],[0-9]", ln)
    parts <- if (comma_dec) strsplit(gsub(",", ".", ln, fixed = TRUE), "[[:space:]]+")[[1]] else strsplit(ln, "[,[:space:]]+")[[1]]
    parts <- parts[nzchar(parts)]
    if (length(parts) != ny) stop(sprintf("Row %d has %d numbers, but there are %d values of y.", i, length(parts), ny),
                                  call. = FALSE)
    vapply(parts, function(p) if (p == "?") NA_real_ else parse_num(p, sprintf("Row %d", i)), numeric(1))
  })
  matrix(unlist(rows), nrow = nx, byrow = TRUE)
}
