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

# En hændelse skrevet A | B (eller): trinnet P(A ∪ B) = P(A) + P(B) − P(A ∩ B) med tallene.
# prob(e): sandsynligheden for hændelsen e (tekst), show: formaterer den (tal eller udtryk i en parameter)
union_step <- function(a, prob, show) {
  e <- tryCatch(str2lang(a), error = function(err) NULL)
  if (!is.call(e) || !identical(e[[1]], as.name("|")) || length(e) != 3) return(list())
  A <- deparse1(e[[2]]); B <- deparse1(e[[3]]); AB <- sprintf("(%s) & (%s)", A, B)
  pa <- prob(A); pb <- prob(B); pab <- prob(AB); pu <- prob(a)
  list(step(sprintf("The event is a union of \\(A = \\{%s\\}\\) and \\(B = \\{%s\\}\\). Use the inclusion-exclusion principle %s:",
                    var_tex(A), var_tex(B), book_ref("inklusion")),
            sprintf("P(A \\cup B) = P(A) + P(B) - P(A \\cap B) = %s + %s - %s = %s", show(pa), show(pb), show(pab), show(pu))))
}

# Spørgsmål til en simultan PMF på gitteret (x, y) med sandsynligheder pj ------------------
# ctx$term: TeX for én celle i en sum, fx "P(X = x)P(Y = y)" eller "p_{X,Y}(x, y)"
# ctx$VX, VY, CXY: til kovarians-regnereglen for lineære U og V. ctx$indep: X og Y uafhængige
joint_questions <- function(grid, pj, questions, ctx) {
  vars <- c("x", "y")
  ev_hits <- function(expr, what) grid_hits(expr, grid, what)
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
    if (qq$type %in% c("prob", "cond", "indep")) { a <- norm_event(a); b <- norm_event(b) }
    if (qq$type == "prob") {
      hit <- ev_hits(a, "The event")
      pA <- sum(pj[hit]); lt <- list_terms(hit)
      steps <- c(steps, list(step("Add the probabilities of all pairs (x, y) that satisfy the event:",
                                  paste0(sprintf("P(%s) = \\sum %s", var_tex(a), sum_term),
                                         if (!is.null(lt)) paste(" =", lt), " = ", fmt(pA)))))
      steps <- c(steps, union_step(a, function(e) sum(pj[ev_hits(e, "The event")]), fmt))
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
  if (any(vapply(questions, function(q) identical(q$type, "cov0"), TRUE))) {
    stop("\"Find s so that Cov(X, Y) = 0\" needs a parameter: write a letter such as s in the cells of the table.", call. = FALSE)
  }
  given_px <- FALSE; given_py <- FALSE   # marginaler givet som input, når tabellen har ?
  gx <- NULL; gy <- NULL; pl <- NULL         # givne marginaler (tal eller formel) og formlen for p(x, y)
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
    gx <- given_marg(px, xv, "x", "P(X = x)"); gy <- given_marg(py, yv, "y", "P(Y = y)")
    px <- gx$p; py <- gy$p
    if (anyNA(M)) {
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
  if (!is.null(p_expr) || !is.null(set_cond)) {
    gx <- given_marg(px, xv, "x", "P(X = x)"); gy <- given_marg(py, yv, "y", "P(Y = y)")
  }
  if (any(!is.finite(M))) stop("All cells must be numbers.", call. = FALSE)
  if (any(M < -1e-12)) stop("The probabilities must not be negative. Check the table (and the marginals, if cells are filled in from them).", call. = FALSE)
  M[M < 0] <- 0
  if (abs(sum(M) - 1) > 1e-8) stop(sprintf("The probabilities sum to %s, not 1. Check the table.", fmt_txt(sum(M))), call. = FALSE)
  PX <- rowSums(M); PY <- colSums(M)
  for (chk in list(list(g = gx, c = PX, n = "P(X = x)", v = xv, l = "x", s = "row sum"),
                   list(g = gy, c = PY, n = "P(Y = y)", v = yv, l = "y", s = "column sum"))) {
    k <- if (is.null(chk$g)) integer() else which(abs(chk$g$p - chk$c) > 1e-8)
    if (length(k)) {
      stop(sprintf("The given %s does not agree with the joint PMF at %s = %s: it gives %s, but the %s of the joint PMF is %s. Check %s under Given in the problem.",
                   chk$n, chk$l, fmt_txt(chk$v[k[1]]), ptxt(chk$g$p[k[1]]), chk$s, ptxt(chk$c[k[1]]), chk$n), call. = FALSE)
    }
  }

  # Marginaler: udledt, kontrolleret mod de givne (når tabellen er fyldt ud fra dem) eller givet i opgaven
  fr_tab <- has_frac(M)
  mt <- if (fr_tab) val_tex else ptex   # marginalerne som brøk, når tabellen har brøker
  marg_rows <- function(vals, P, byrow, name, v) {
    rows <- vapply(seq_along(vals), function(i) {
      terms <- if (byrow) M[i, ] else M[, i]
      sprintf("%s(%s) &= %s = %s", name, fmt(vals[i]), psum_tex(terms), ptex(P[i]))
    }, "")
    if (length(rows) > 8) rows <- c(rows[1:7], "&\\ \\vdots")
    sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))
  }
  given_step <- function(g, vals, P, name, v, sums) {
    vt <- paste(sprintf("%s(%s) = %s", name, fmt(vals), vapply(P, mt, "")), collapse = ",\\quad ")
    step(sprintf("Given in the problem. It agrees with the %s of the joint PMF, so it is used directly:", sums),
         if (!is.null(g$expr)) sprintf("%s(%s) = %s:\\quad %s", name, v, to_tex(g$expr), vt) else vt)
  }
  steps <- c(steps, list(
    if (given_px) step("Check: the rows sum to the given marginals:", marg_rows(xv, PX, TRUE, "P_X", "x")) else
      if (!is.null(gx)) given_step(gx, xv, PX, "P_X", "x", "row sums") else
        step(sprintf("The marginal of \\(X\\) %s: add each row (the law of total probability):", book_ref("marginal_pmf")),
             marg_rows(xv, PX, TRUE, "P_X", "x")),
    if (given_py) step("Check: the columns sum to the given marginals:", marg_rows(yv, PY, FALSE, "P_Y", "y")) else
      if (!is.null(gy)) given_step(gy, yv, PY, "P_Y", "y", "column sums") else
        step("The marginal of \\(Y\\): add each column:", marg_rows(yv, PY, FALSE, "P_Y", "y"))))
  EX <- sum(xv * PX); EY <- sum(yv * PY)
  VX <- sum(xv^2 * PX) - EX^2; VY <- sum(yv^2 * PY) - EY^2
  EXY <- sum(outer(xv, yv) * M)
  CXY <- EXY - EX * EY
  # E og E[·^2] med leddene skrevet ud, derefter variansen som før. Brøker, når tabellen har brøker
  mom_tex <- function(v, P, V, n, l) {
    rows <- c(sprintf("E[%s] &= \\sum %s\\,P_%s(%s) = %s", n, l, n, l, esum_tex(fmt(v), P, v, frac = fr_tab)),
              sprintf("E[%s^2] &= \\sum %s^2\\,P_%s(%s) = %s", n, l, n, l, esum_tex(paste0(fmtp(v), "^2"), P, v^2, frac = fr_tab)),
              tpl(paste0("\\operatorname{Var}(", n, ") &= E[", n, "^2] - (E[", n, "])^2 = `e2` - `e`^2 = `vv`"),
                  e2 = sum(v^2 * P), e = fmtp(sum(v * P)), vv = V))
    sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))
  }
  # Det, der altid regnes (E, Var, Cov, uafhængighed). Med spørgsmål står det foldet under "Also computed"
  base <- list(
    step(sprintf("Expected value and variance of each variable from its marginal %s:", book_ref("forventning")),
         mom_tex(xv, PX, VX, "X", "x")),
    step(NULL, mom_tex(yv, PY, VY, "Y", "y")))
  G <- expand.grid(i = seq_along(xv), j = seq_along(yv))
  gx_ <- xv[G$i]; gy_ <- yv[G$j]
  base <- c(base, list(step(sprintf("Covariance %s. First \\(E[XY] = \\sum_x \\sum_y xy\\,p_{X,Y}(x, y)\\), where cells with \\(x = 0\\) or \\(y = 0\\) give 0:", book_ref("kovarians")),
    paste0("E[XY] = ", esum_tex(sprintf("%s \\cdot %s", fmtp(gx_), fmtp(gy_)), M[cbind(G$i, G$j)], gx_ * gy_, drop_zero = TRUE, frac = fr_tab), ",\\qquad ",
           tpl("\\operatorname{Cov}(X, Y) = E[XY] - E[X]E[Y] = `exy` - `ex` \\cdot `ey` = `c`", exy = EXY, ex = EX,
               ey = fmtp(EY), c = CXY)))))

  # Uafhængighed: p(x, y) = P_X(x)P_Y(y) i alle celler, sammenlignet med tolerance. Cellerne i rækkefølge x, så y
  G2 <- expand.grid(j = seq_along(yv), i = seq_along(xv))
  pc <- M[cbind(G2$i, G2$j)]; prc <- PX[G2$i] * PY[G2$j]
  ok <- abs(pc - prc) < 1e-9
  itab <- data.frame(check.names = FALSE, "(x, y)" = sprintf("(%s, %s)", fmt_txt(xv[G2$i]), fmt_txt(yv[G2$j])),
                     "P(X = x, Y = y)" = ptxt(pc), "P(X = x) · P(Y = y)" = ptxt(prc), "Equal?" = ifelse(ok, "✓", "✗"))
  base <- c(base, list(step(sprintf("If \\(X\\) and \\(Y\\) were independent, then \\(p_{X,Y}(x, y) = P_X(x) P_Y(y)\\) would hold for all \\(x, y\\) %s. Compare every cell:", book_ref("uafh_disk2")),
                            table = itab, fold = nrow(itab) > 12)))
  indep <- all(ok)
  if (indep) {
    base <- c(base, list(step("All cells agree. Hence \\(X\\) and \\(Y\\) are independent.")))
  } else {
    k <- which(!ok)[1]
    # Brøk og decimaltal (3 betydende cifre), eller kun decimaltallet, når det er kort
    two <- function(v, frac_first) {
      t <- ptex(v)
      if (!grepl("frac", t, fixed = TRUE)) return(t)
      if (frac_first) paste(t, "\\approx", fmt(v, 3)) else paste(fmt(v, 3), "\\approx", t)
    }
    xk <- fmt(xv[G2$i[k]]); yk <- fmt(yv[G2$j[k]])
    base <- c(base, list(
      step("The first cell that does not agree:",
           sprintf("p_{X,Y}(%s, %s) = %s \\ne %s = %s \\cdot %s = P_X(%s) P_Y(%s)", xk, yk, two(pc[k], TRUE),
                   two(prc[k], FALSE), mt(PX[G2$i[k]]), mt(PY[G2$j[k]]), xk, yk)),
      step(if (CXY != 0) "Hence \\(X\\) and \\(Y\\) are not independent (which can also be seen from \\(\\operatorname{Cov}(X, Y) \\ne 0\\))." else
             "Hence \\(X\\) and \\(Y\\) are not independent, even though \\(\\operatorname{Cov}(X, Y) = 0\\). Covariance 0 is not enough for independence.")))
  }
  code <- c(sprintf("x <- c(%s); y <- c(%s)", paste(rnum(xv), collapse = ", "), paste(rnum(yv), collapse = ", ")),
            code_tab %||% sprintf("joint <- matrix(c(%s), nrow = %d, byrow = TRUE)   # rows = x, columns = y",
                                  paste(rnum(as.vector(t(M))), collapse = ", "), length(xv)),
            "px <- rowSums(joint); py <- colSums(joint)   # marginals",
            "EX <- sum(x * px); EY <- sum(y * py)",
            "sum(outer(x, y) * joint) - EX * EY   # Cov(X, Y)",
            "all(abs(joint - outer(px, py)) < 1e-12)   # independent?")

  # Spørgsmålene i den rækkefølge, de er tilføjet, hver med en overskrift
  grid <- expand.grid(x = xv, y = yv)
  pj <- as.vector(M)
  D <- cell_den(M)
  ctx <- list(term = "p_{X,Y}(x, y)", VX = VX, VY = VY, CXY = CXY, indep = FALSE, expand = TRUE)
  qs <- Filter(jp_q_filled, questions)
  q_steps <- list(); q_ans <- list(); q_code <- character(); extra <- list(); outs <- list()
  cond <- NULL; asked_indep <- FALSE; asked_sd <- character()
  for (i in seq_along(qs)) {
    qq <- qs[[i]]
    out <- switch(qq$type,
      prob = jp_prob(norm_event(qq$a), xv, yv, M, D),
      sdist = jp_sdist(qq$a, grid, pj),
      condyall = jp_cond_all("x", xv, yv, M, D, list(p = pl, m = gx$expr)),
      condxall = jp_cond_all("y", xv, yv, M, D, list(p = pl, m = gy$expr)),
      indepxy = jp_indep(qq$a, qq$b, xv, yv, M, cond),
      joint_questions(grid, pj, list(qq), ctx))
    if (qq$type %in% c("condyall", "condxall")) cond <- out
    if (qq$type == "indepxy" && trimws(qq$a %||% "") %in% c("", "x") && trimws(qq$b %||% "") %in% c("", "y")) asked_indep <- TRUE
    if (qq$type == "sdist") asked_sd <- c(asked_sd, toupper(trimws(qq$a)))
    q_steps <- c(q_steps, jp_head(out$steps, i, qq))
    q_ans <- c(q_ans, out$answers); q_code <- c(q_code, out$code); extra <- c(extra, out$extra)
    outs <- c(outs, list(out))
  }

  # Standardfordelingen af X og Y (når den findes, og der ikke er spurgt om den)
  rec_steps <- list(); rec_ans <- list()
  for (n in c("X", "Y")) {
    rec <- recognize_marginal(if (n == "X") xv else yv, if (n == "X") PX else PY, n)
    if (!rec$found || n %in% asked_sd) next
    st <- rec$steps
    st[[1]]$heading <- sprintf("Which special distribution does \\(%s\\) have?", n)
    rec_steps <- c(rec_steps, st)
    rec_ans <- c(rec_ans, list(rec_answer(n, rec)))
  }
  base_ans <- c(answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", VX), answer("E[Y]", EY), answer("\\operatorname{Var}(Y)", VY),
                              answer("\\operatorname{Cov}(X, Y)", CXY)),
                if (!asked_indep) list(answer("X \\text{ and } Y \\text{ independent}", if (indep) "\\text{yes}" else "\\text{no}", rel = ":")))
  if (!length(qs)) {
    all_steps <- c(steps, base, if (length(rec_steps)) list(step(NULL, sub = list(
      summary = sprintf("Special distributions: %s", paste(vapply(rec_ans, function(a) sprintf("\\(%s %s %s\\)", a$label, a$rel, a$value), ""), collapse = ", ")),
      steps = rec_steps))))
    all_ans <- c(base_ans, rec_ans)
  } else {
    all_steps <- c(steps, q_steps,
                   list(step(NULL, sub = list(summary = "Also computed", steps = c(base, rec_steps))),
                        jp_paper(outs)))
    all_ans <- c(q_ans, base_ans, rec_ans)
  }
  res <- new_result(all_ans, all_steps, code = c(code, q_code), table = joint_table(M, xv, yv))
  res$extra <- extra
  res$main <- 0
  res$table_caption <- "The joint table: the rows are x, the columns are y, and each cell is P(X = x, Y = y). The last column and the bottom row are the marginals P(X = x) and P(Y = y) (row sums and column sums)."
  res
}

# Tabel skrevet som tekst: én række pr. linje (eller adskilt med ;), tal adskilt med mellemrum
# eller komma. ? er en ukendt celle. rows: hvad rækkerne er ("x", eller "y" når x står i søjlerne; så
# transponeres tabellen bagefter med t()). Cellerne som tekst (parse_joint_cells), så de kan være udtryk i en parameter
parse_joint_cells <- function(text, nr, nc, rows = "x") {
  cols <- if (rows == "x") "y" else "x"
  lines <- trimws(strsplit(gsub(";", "\n", text %||% "", fixed = TRUE), "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) != nr) stop(sprintf("The table has %d rows, but there are %d values of %s. Write one row per %s (line break or ;).", length(lines), nr, rows, rows), call. = FALSE)
  rows_l <- lapply(seq_along(lines), function(i) {
    ln <- trimws(lines[i])
    # Komma er skilletegn, medmindre tallene er adskilt med mellemrum og kommaet sidder inde i et tal (0,05)
    comma_dec <- grepl("[[:space:]]", ln) && !grepl(",[[:space:]]|[[:space:]],", ln) && grepl("[0-9],[0-9]", ln)
    parts <- if (comma_dec) strsplit(gsub(",", ".", ln, fixed = TRUE), "[[:space:]]+")[[1]] else strsplit(ln, "[,[:space:]]+")[[1]]
    parts <- parts[nzchar(parts)]
    # Med et bogstav (en parameter) samles et udtryk med mellemrum igen: "0.48 - s" er én celle
    if (grepl("[A-Za-z]", ln)) {
      out <- character()
      for (p in parts) {
        k <- length(out)
        open <- k > 0 && (grepl("[-+*/^(]$", out[k]) || sum(gregexpr("\\(", out[k])[[1]] > 0) > sum(gregexpr("\\)", out[k])[[1]] > 0))
        if (k > 0 && (open || grepl("^[-+*/^)]", p))) out[k] <- paste(out[k], p) else out <- c(out, p)
      }
      parts <- out
    }
    if (length(parts) != nc) stop(sprintf("Row %d has %d numbers, but there are %d values of %s.", i, length(parts), nc, cols),
                                  call. = FALSE)
    parts
  })
  matrix(unlist(rows_l), nrow = nr, byrow = TRUE)
}
parse_joint_table <- function(text, nx, ny, rows = "x") {
  cells <- parse_joint_cells(text, nx, ny, rows)
  M <- vapply(seq_along(cells), function(k) {
    p <- cells[k]
    if (p == "?") NA_real_ else parse_num(p, sprintf("Row %d", (k - 1) %% nx + 1))
  }, numeric(1))
  matrix(M, nrow = nx)
}

# Parameteren i cellerne (fx s), eller character(0), når alle celler er tal eller ?
joint_param_name <- function(cells) {
  v <- unique(unlist(lapply(cells[cells != "?"], function(p) {
    tryCatch(all.vars(str2lang(gsub(",", ".", norm_math(p), fixed = TRUE))), error = function(e) character())
  })))
  setdiff(v, c("pi", "e"))
}

# Tabel med en parameter (fx s) ----------------------------------------------------------------------
# Cellerne er polynomier i parameteren (rp fra R/motor_rationel.R), fx 0.48 - s. Marginaler, E, Var, Cov og P(A)
# regnes som udtryk i s. range: valgfrit interval ("0 < s < 0.48"), value: valgfri værdi af s til genkendelse af
# marginaler, der afhænger af s, og til de spørgsmål, der kun findes med tal

# Polynomiet som TeX i stigende potens: decimaltal, når koefficienterne er korte decimaltal (0.48 - s), ellers brøker
rp_show <- function(a, v) {
  cs <- a$c / a$d
  if (!all(abs(signif(cs, 6) - cs) < 1e-12)) return(rp_tex(a, v))
  terms <- character()
  for (k in seq_along(cs)) {
    co <- cs[k]; if (co == 0) next
    mono <- if (k == 1) "" else if (k == 2) v else sprintf("%s^{%d}", v, k - 1)
    body <- paste0(if (abs(co) == 1 && k > 1) "" else fmt(abs(co)), mono)
    terms <- c(terms, if (!length(terms)) (if (co < 0) paste0("-", body) else body) else paste(if (co < 0) "-" else "+", body))
  }
  if (!length(terms)) "0" else paste(terms, collapse = " ")
}
rp_paren <- function(a, v) if (sum(a$c != 0) > 1) sprintf("(%s)", rp_show(a, v)) else rp_show(a, v)
rp_text <- function(a, v) gsub("\\^\\{(\\d+)\\}", "^\\1", gsub(" - ", " − ", rp_show(a, v)))
rp_sum <- function(l) Reduce(rp_add, l, rp_const(0))

# Intervallet for parameteren, fx "0 < s < 0.48" eller "0 <= s <= 1/2"
parse_param_range <- function(txt, v) {
  t <- gsub("\\s+", "", norm_math(txt %||% ""))
  if (!nzchar(t)) return(NULL)
  m <- regmatches(t, regexec(sprintf("^(.+?)(<=|<)%s(<=|<)(.+)$", v), t))[[1]]
  if (length(m) != 5) stop(sprintf("The interval for %s: write it as 0 < %s < 0.48 (with < or <=).", v, v), call. = FALSE)
  lo <- parse_num(m[2], "The interval"); hi <- parse_num(m[5], "The interval")
  if (lo >= hi) stop("The interval: the lower bound must be less than the upper bound.", call. = FALSE)
  list(lo = lo, hi = hi, lo_in = m[3] == "<=", hi_in = m[4] == "<=",
       tex = sprintf("%s %s %s %s %s", fmt(lo), if (m[3] == "<=") "\\le" else "<", v, if (m[4] == "<=") "\\le" else "<", fmt(hi)))
}

solve_joint_pmf_param <- function(xv, yv, cells, range = "", value = "", questions = list()) {
  if (!identical(dim(cells), c(length(xv), length(yv)))) {
    stop(sprintf("The table must have %d rows (one for each x) and %d numbers in each row (one for each y).", length(xv), length(yv)), call. = FALSE)
  }
  if (any(cells == "?")) stop("A table with a parameter cannot have ? cells. Write all cells.", call. = FALSE)
  if (anyDuplicated(xv) || anyDuplicated(yv)) stop("The values of x and y must not be repeated.", call. = FALSE)
  v <- joint_param_name(cells)
  if (length(v) != 1) stop(sprintf("The cells may contain only one parameter (a letter such as s), not %s.", paste(v, collapse = " and ")), call. = FALSE)
  nx <- length(xv); ny <- length(yv)
  P <- matrix(list(), nx, ny)
  for (i in seq_len(nx)) for (j in seq_len(ny)) {
    e <- tryCatch(parse_safe(gsub(",", ".", cells[i, j], fixed = TRUE), v),
                  error = function(err) stop(sprintf("The cell (x = %s, y = %s): %s", fmt_txt(xv[i]), fmt_txt(yv[j]), conditionMessage(err)), call. = FALSE))
    P[[i, j]] <- tryCatch(rp_of(e, v), error = function(err) stop(sprintf("The cell (x = %s, y = %s): %s", fmt_txt(xv[i]), fmt_txt(yv[j]), sub("in the matrix", "in the table", conditionMessage(err))), call. = FALSE))
  }
  V <- sprintf("\\(%s\\)", v)
  cell_tex <- function(i, j) rp_paren(P[[i, j]], v)
  const_txt <- function(a, what) if (rp_is_const(a)) sprintf(" %s does not depend on %s.", what, V) else sprintf(" %s depends on %s.", what, V)
  steps <- list(step(sprintf("The joint PMF %s with the parameter %s: the cell in row \\(x\\) and column \\(y\\) is \\(p_{X,Y}(x, y) = P(X = x, Y = y)\\) (see the table).", book_ref("simultan_pmf"), V)))

  # Summen er 1 for alle s, og cellerne er ikke negative
  tot <- rp_sum(as.list(P))
  terms_tex <- paste(vapply(seq_along(P), function(k) rp_paren(P[[k]], v), "")[vapply(P, function(a) !rp_is_zero(a), TRUE)], collapse = " + ")
  if (!(rp_is_const(tot) && abs(rp_eval(tot, 0) - 1) < 1e-12)) {
    stop(sprintf("The cells sum to %s, not 1 for all %s. Check the table.", rp_text(tot, v), v), call. = FALSE)
  }
  steps <- c(steps, list(step(sprintf("Check: the cells sum to 1 for all %s:", V), sprintf("%s = 1", terms_tex))))
  rg <- parse_param_range(range, v)
  lin <- all(vapply(P, function(a) ip_deg(a$c) <= 1, TRUE))
  if (lin) {
    # Hver celle a + b·s ≥ 0 giver en halvlinje; fællesmængden er intervallet, hvor tabellen er en PMF
    lo <- -Inf; hi <- Inf
    for (a in P) {
      a0 <- rp_eval(a, 0); a1 <- if (length(a$c) > 1) a$c[2] / a$d else 0
      if (a1 > 0) lo <- max(lo, -a0 / a1) else if (a1 < 0) hi <- min(hi, -a0 / a1) else if (a0 < -1e-12) lo <- Inf
    }
    if (lo > hi + 1e-12) stop(sprintf("There is no %s for which all cells are 0 or more.", v), call. = FALSE)
    steps <- c(steps, list(step(sprintf("All cells must be 0 or more. That holds exactly for these values of %s:", V),
                                sprintf("%s \\le %s \\le %s", fmt(lo), v, fmt(hi)))))
  }
  if (!is.null(rg)) {
    tt <- seq(rg$lo, rg$hi, length.out = 2001)
    if (!rg$lo_in) tt <- tt[-1]; if (!rg$hi_in) tt <- tt[-length(tt)]
    for (i in seq_len(nx)) for (j in seq_len(ny)) {
      bad <- which(vapply(tt, function(t) rp_eval(P[[i, j]], t), 0) < -1e-12)
      if (length(bad)) stop(sprintf("The cell (x = %s, y = %s) = %s is negative for %s = %s, which is in the interval. Check the interval.",
                                    fmt_txt(xv[i]), fmt_txt(yv[j]), rp_text(P[[i, j]], v), v, fmt_txt(signif(tt[bad[1]], 4))), call. = FALSE)
    }
    steps <- c(steps, list(step(sprintf("The problem gives the interval \\(%s\\). All cells are 0 or more there.", rg$tex))))
  }
  sv <- if (nzchar(trimws(value %||% ""))) parse_num(value, sprintf("The value of %s", v)) else NA
  if (!is.na(sv)) {
    neg <- vapply(P, function(a) rp_eval(a, sv), 0) < -1e-12
    if (any(neg) || (!is.null(rg) && (sv < rg$lo || sv > rg$hi))) stop(sprintf("The value %s = %s gives a negative cell or is outside the interval.", v, fmt_txt(sv)), call. = FALSE)
  }

  # Marginaler, E, Var og Cov som udtryk i s
  PX <- lapply(seq_len(nx), function(i) rp_sum(P[i, ]))
  PY <- lapply(seq_len(ny), function(j) rp_sum(P[, j]))
  marg <- function(vals, M, name, byrow) {
    rows <- vapply(seq_along(vals), function(k) {
      cs <- if (byrow) seq_len(ny) else seq_len(nx)
      parts <- vapply(cs, function(c) if (byrow) cell_tex(k, c) else cell_tex(c, k), "")
      nz <- vapply(cs, function(c) !rp_is_zero(if (byrow) P[[k, c]] else P[[c, k]]), TRUE)
      sprintf("P_%s(%s) &= %s = %s", name, fmt(vals[k]), if (any(nz)) paste(parts[nz], collapse = " + ") else "0", rp_show(M[[k]], v))
    }, "")
    sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))
  }
  allc <- function(l) all(vapply(l, rp_is_const, TRUE))
  steps <- c(steps, list(
    step(sprintf("The marginal of \\(X\\) %s: add each row (the law of total probability).%s", book_ref("marginal_pmf"), const_txt(if (allc(PX)) rp_const(0) else rp_var(), "\\(P_X\\)")),
         marg(xv, PX, "X", TRUE)),
    step(sprintf("The marginal of \\(Y\\): add each column.%s", const_txt(if (allc(PY)) rp_const(0) else rp_var(), "\\(P_Y\\)")),
         marg(yv, PY, "Y", FALSE))))
  mom <- function(vals, M, name, l) {
    E <- rp_sum(lapply(seq_along(vals), function(k) rp_mul(rp_const(vals[k]), M[[k]])))
    E2 <- rp_sum(lapply(seq_along(vals), function(k) rp_mul(rp_const(vals[k]^2), M[[k]])))
    Var <- rp_sub(E2, rp_mul(E, E))
    sm <- function(f) paste(vapply(seq_along(vals), function(k) sprintf("%s \\cdot %s", f(vals[k]), rp_paren(M[[k]], v)), ""), collapse = " + ")
    rows <- c(sprintf("E[%s] &= \\sum %s\\,P_%s(%s) = %s = %s", name, l, name, l, sm(fmtp), rp_show(E, v)),
              sprintf("E[%s^2] &= %s = %s", name, sm(function(t) paste0(fmtp(t), "^2")), rp_show(E2, v)),
              sprintf("\\operatorname{Var}(%s) &= E[%s^2] - (E[%s])^2 = %s - %s^2 = %s", name, name, name, rp_paren(E2, v), rp_paren(E, v), rp_show(Var, v)))
    list(E = E, Var = Var, tex = sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ ")))
  }
  mx <- mom(xv, PX, "X", "x"); my <- mom(yv, PY, "Y", "y")
  base <- list(step(sprintf("Expected value and variance of each variable from its marginal %s:", book_ref("forventning")), mx$tex),
               step(NULL, my$tex))
  G <- expand.grid(i = seq_len(nx), j = seq_len(ny))
  nzxy <- which(xv[G$i] * yv[G$j] != 0 & vapply(seq_len(nrow(G)), function(k) !rp_is_zero(P[[G$i[k], G$j[k]]]), TRUE))
  EXY <- rp_sum(lapply(nzxy, function(k) rp_mul(rp_const(xv[G$i[k]] * yv[G$j[k]]), P[[G$i[k], G$j[k]]])))
  exy_terms <- if (length(nzxy)) paste(vapply(nzxy, function(k) sprintf("%s \\cdot %s \\cdot %s", fmtp(xv[G$i[k]]), fmtp(yv[G$j[k]]), cell_tex(G$i[k], G$j[k])), ""), collapse = " + ") else "0"
  CXY <- rp_sub(EXY, rp_mul(mx$E, my$E))
  cov_tex <- sprintf("\\operatorname{Cov}(X, Y) = E[XY] - E[X]E[Y] = %s - %s \\cdot %s = %s", rp_paren(EXY, v), rp_paren(mx$E, v), rp_paren(my$E, v), rp_show(CXY, v))
  base <- c(base, list(step(sprintf("Covariance %s.%s First \\(E[XY] = \\sum_x \\sum_y xy\\,p_{X,Y}(x, y)\\), where cells with \\(x = 0\\) or \\(y = 0\\) give 0:", book_ref("kovarians"), const_txt(CXY, "\\(\\operatorname{Cov}(X, Y)\\)")),
                              sprintf("\\begin{aligned} & E[XY] = %s = %s \\\\ & %s \\end{aligned}", exy_terms, rp_show(EXY, v), cov_tex))))
  val <- function(a) if (rp_is_const(a)) rp_eval(a, 0) else rp_show(a, v)
  answers <- list(answer("E[X]", val(mx$E)), answer("\\operatorname{Var}(X)", val(mx$Var)), answer("E[Y]", val(my$E)),
                  answer("\\operatorname{Var}(Y)", val(my$Var)), answer("\\operatorname{Cov}(X, Y)", val(CXY)))
  Mat <- function(t) matrix(vapply(P, function(a) rp_eval(a, t), 0), nx, ny)
  grid <- expand.grid(x = xv, y = yv)
  hits <- function(e, what) grid_hits(e, grid, what)
  Pl <- as.list(P)   # i samme rækkefølge som grid (x varierer hurtigst)
  prob_rp <- function(e) rp_sum(Pl[hits(e, "The event")])
  code <- c(sprintf("x <- c(%s); y <- c(%s)", paste(rnum(xv), collapse = ", "), paste(rnum(yv), collapse = ", ")),
            sprintf("%s <- %s   # a value of the parameter", v, if (is.na(sv)) "0.3" else rnum(sv)),
            sprintf("joint <- matrix(c(%s), nrow = %d, byrow = TRUE)   # rows = x, columns = y", paste(gsub(" ", "", t(cells)), collapse = ", "), nx),
            "px <- rowSums(joint); py <- colSums(joint)   # marginals",
            "sum(outer(x, y) * joint) - sum(x * px) * sum(y * py)   # Cov(X, Y)")

  # Spørgsmål i den rækkefølge, de er tilføjet, hver med en overskrift. Svarene kommer før E, Var og Cov
  q_steps <- list(); q_ans <- list(); outs <- list(); extra <- list(); cond <- NULL; asked_sd <- character(); qi <- 0
  need_sv <- function() {
    if (is.na(sv)) stop(sprintf("This question is computed with numbers. Write a value of %s under Parameter in the table.", v), call. = FALSE)
    Mat(sv)
  }
  at_sv <- function() step(sprintf("Computed with the value \\(%s = %s\\):", v, ptex(sv)))
  for (qq in Filter(jp_q_filled, questions)) {
    qi <- qi + 1
    a <- qq$a %||% ""
    st <- list(); qa <- list(); out <- list()
    if (qq$type == "cov0") {
      cc <- CXY$c / CXY$d
      roots <- if (rp_is_zero(CXY) || length(cc) == 1) numeric() else { r <- polyroot(cc); Re(r)[abs(Im(r)) < 1e-9] }
      roots <- sort(unique(round(roots, 12)))
      ok <- vapply(roots, function(t) all(vapply(P, function(a) rp_eval(a, t), 0) >= -1e-12) &&
                     (is.null(rg) || ((t > rg$lo || (rg$lo_in && t >= rg$lo)) && (t < rg$hi || (rg$hi_in && t <= rg$hi)))), TRUE)
      if (rp_is_zero(CXY)) {
        st <- list(step(sprintf("\\(\\operatorname{Cov}(X, Y) = 0\\) for all %s.", V)))
      } else {
        eq <- sprintf("%s - %s \\cdot %s = %s = 0", rp_paren(EXY, v), rp_paren(mx$E, v), rp_paren(my$E, v), rp_show(CXY, v))
        st <- list(step(sprintf("Find %s so that \\(X\\) and \\(Y\\) are uncorrelated: \\(\\operatorname{Cov}(X, Y) = E[XY] - E[X]E[Y] = 0\\) with \\(E[X] = %s\\), \\(E[Y] = %s\\) and \\(E[XY] = %s\\):",
                                V, rp_show(mx$E, v), rp_show(my$E, v), rp_show(EXY, v)), eq))
        if (!length(roots)) {
          st <- c(st, list(step(sprintf("The equation has no solution, so there is no %s with \\(\\operatorname{Cov}(X, Y) = 0\\).", V))))
        } else {
          st <- c(st, list(step("The solutions of the equation:", paste(sprintf("%s = %s", v, vapply(roots, ptex, "")), collapse = ", \\quad "))))
          if (!any(ok)) {
            st <- c(st, list(step("None of them is in the interval (or gives a valid table), so there is no solution with \\(\\operatorname{Cov}(X, Y) = 0\\).")))
          } else {
            if (any(!ok)) st <- c(st, list(step(sprintf("Keep only the solutions in the interval: %s.", paste(sprintf("\\(%s = %s\\)", v, vapply(roots[ok], ptex, "")), collapse = ", ")))))
            for (t in roots[ok]) {
              M0 <- Mat(t); px0 <- rowSums(M0); py0 <- colSums(M0)
              ind <- max(abs(M0 - outer(px0, py0))) < 1e-9
              G2 <- which(abs(M0 - outer(px0, py0)) >= 1e-9, arr.ind = TRUE)
              st <- c(st, list(step(sprintf("With \\(%s = %s\\): %s", v, ptex(t), if (ind) {
                "every cell equals \\(P_X(x)P_Y(y)\\), so \\(X\\) and \\(Y\\) are also independent."
              } else {
                sprintf("\\(X\\) and \\(Y\\) are uncorrelated, but not independent: \\(p_{X,Y}(%s, %s) = %s \\ne %s = P_X(%s)P_Y(%s)\\).",
                        fmt(xv[G2[1, 1]]), fmt(yv[G2[1, 2]]), ptex(M0[G2[1, 1], G2[1, 2]]), ptex(px0[G2[1, 1]] * py0[G2[1, 2]]), fmt(xv[G2[1, 1]]), fmt(yv[G2[1, 2]]))
              }))))
              qa <- c(qa, list(answer(sprintf("%s \\text{ with } \\operatorname{Cov}(X, Y) = 0", v), t)))
            }
          }
          code <- c(code, sprintf("polyroot(c(%s))   # Cov(X, Y) = 0 as a polynomial in %s", paste(rnum(cc), collapse = ", "), v))
        }
      }
    } else if (qq$type == "prob") {
      a <- norm_event(a)
      h <- hits(a, "The event")
      pa <- rp_sum(Pl[h])
      idx <- which(h & vapply(Pl, function(x) !rp_is_zero(x), TRUE))
      tt <- if (length(idx)) paste(vapply(idx, function(k) rp_paren(Pl[[k]], v), ""), collapse = " + ") else "0"
      st <- c(list(step(sprintf("Add the probabilities of all pairs (x, y) that satisfy the event.%s", const_txt(pa, "The result")),
                        sprintf("P(%s) = \\sum p_{X,Y}(x, y) = %s = %s", var_tex(a), tt, rp_show(pa, v)))),
              union_step(a, prob_rp, function(r) rp_paren(r, v)))
      qa <- list(answer(sprintf("P(%s)", var_tex(a)), val(pa)))
    } else if (qq$type == "expect") {
      g <- make_fun_vars(a, c("x", "y"))(list(x = grid$x, y = grid$y))
      if (!is.numeric(g)) stop("g must be a numeric expression in x and y, e.g. x + y or 2*x - 5*y.", call. = FALSE)
      eg <- rp_sum(lapply(seq_along(Pl), function(k) if (rp_is_zero(Pl[[k]]) || g[k] == 0) rp_const(0) else rp_mul(rp_const(g[k]), Pl[[k]])))
      st <- list(step(sprintf("LOTUS for two variables %s: multiply \\(g(x, y)\\) by the probability in each cell, and add.%s", book_ref("lotus2"), const_txt(eg, "The result")),
                      sprintf("E[%s] = %s", var_tex(a), rp_show(eg, v))))
      qa <- list(answer(sprintf("E[%s]", var_tex(a)), val(eg)))
    } else if (qq$type == "sdist" && toupper(trimws(a)) %in% c("X", "Y") && allc(if (toupper(trimws(a)) == "X") PX else PY)) {
      # En marginal, der ikke afhænger af s, genkendes uden en værdi af s
      n <- toupper(trimws(a))
      out <- jp_sdist(n, grid, as.vector(Mat(0)))
      st <- out$steps; qa <- out$answers; asked_sd <- c(asked_sd, n)
    } else {
      M0 <- need_sv()
      if (qq$type == "sdist") {
        out <- jp_sdist(a, grid, as.vector(M0))
        asked_sd <- c(asked_sd, toupper(trimws(a)))
        out$answers[[1]]$label <- sprintf("%s \\ (%s = %s)", out$answers[[1]]$label, v, fmt(sv))
      } else if (qq$type %in% c("condyall", "condxall")) {
        out <- jp_cond_all(if (qq$type == "condyall") "x" else "y", xv, yv, M0, cell_den(M0))
        cond <- out
      } else if (qq$type == "indepxy") {
        out <- jp_indep(a, qq$b, xv, yv, M0, cond)
      } else {
        px0 <- rowSums(M0); py0 <- colSums(M0)
        EX0 <- sum(xv * px0); EY0 <- sum(yv * py0)
        out <- joint_questions(grid, as.vector(M0), list(qq),
                               list(term = "p_{X,Y}(x, y)", VX = sum(xv^2 * px0) - EX0^2, VY = sum(yv^2 * py0) - EY0^2,
                                    CXY = sum(outer(xv, yv) * M0) - EX0 * EY0, indep = FALSE, expand = TRUE))
      }
      st <- c(list(at_sv()), out$steps); qa <- out$answers
    }
    q_steps <- c(q_steps, jp_head(st, qi, qq))
    q_ans <- c(q_ans, qa); code <- c(code, out$code); extra <- c(extra, out$extra)
    outs <- c(outs, list(list(answers = qa, why = out$why)))
  }

  # Genkend marginalerne: kun med tal, så for en marginal med s kun ved en indsat værdi
  for (mg in list(list(vals = xv, M = PX, n = "X"), list(vals = yv, M = PY, n = "Y"))) {
    if (mg$n %in% asked_sd) next
    at <- if (allc(mg$M)) NA else sv
    if (!allc(mg$M) && is.na(at)) next
    pn <- vapply(mg$M, function(a) rp_eval(a, if (is.na(at)) 0 else at), 0)
    rec <- recognize_marginal(mg$vals, pn, mg$n)
    if (!rec$found) next
    st <- rec$steps
    st[[1]]$heading <- sprintf("Which special distribution does \\(%s\\) have?%s", mg$n, if (is.na(at)) "" else sprintf(" (with \\(%s = %s\\))", v, ptex(at)))
    base <- c(base, st)
    answers <- c(answers, list(rec_answer(if (is.na(at)) mg$n else sprintf("%s \\ (%s = %s)", mg$n, v, fmt(at)), rec)))
  }
  steps <- if (!qi) c(steps, base) else
    c(steps, q_steps, list(step(NULL, sub = list(summary = "Also computed", steps = base)), jp_paper(outs)))
  answers <- c(q_ans, answers)

  tab <- data.frame(check.names = FALSE, v = fmt_txt(xv))
  names(tab) <- "x \\ y"
  for (j in seq_len(ny)) tab[[fmt_txt(yv[j])]] <- vapply(P[, j], rp_text, "", v = v)
  tab[["P(X = x)"]] <- vapply(PX, rp_text, "", v = v)
  tab <- rbind(tab, c(list("P(Y = y)"), as.list(vapply(PY, rp_text, "", v = v)), list("1")))
  attr(tab, "margins") <- TRUE
  res <- new_result(answers, steps, code = code, table = tab)
  res$extra <- extra
  res$main <- 0
  res$table_caption <- sprintf("The joint table with the parameter %s: the rows are x, the columns are y, and each cell is P(X = x, Y = y). The last column and the bottom row are the marginals.", v)
  res
}
