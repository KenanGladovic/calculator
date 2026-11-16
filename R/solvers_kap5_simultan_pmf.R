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

# Spørgsmål til en simultan PMF på gitteret (x, y) med sandsynligheder pj ------------------
# ctx$term: TeX for én celle i en sum, fx "P(X = x)P(Y = y)" eller "p_{X,Y}(x, y)"
# ctx$VX, VY, CXY: til kovarians-regnereglen for lineære U og V. ctx$indep: X og Y uafhængige
joint_questions <- function(grid, pj, questions, ctx) {
  vars <- c("x", "y")
  ev_hits <- function(expr, what) {
    h <- make_fun_vars(expr, vars)(list(x = grid$x, y = grid$y))
    if (!is.logical(h)) stop(sprintf("%s skal være en betingelse i x og y, fx x < 2 & y > 1.", what), call. = FALSE)
    h[is.na(h)] <- FALSE
    h
  }
  num_vals <- function(expr, what) {
    v <- make_fun_vars(expr, vars)(list(x = grid$x, y = grid$y))
    if (!is.numeric(v)) stop(sprintf("%s skal være et taludtryk i x og y, fx x + y eller 2*x - 5*y.", what),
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
      hit <- ev_hits(a, "Hændelsen")
      pA <- sum(pj[hit]); lt <- list_terms(hit)
      steps <- c(steps, list(step("Læg sandsynlighederne sammen for alle par (x, y), der opfylder hændelsen:",
                                  paste0(sprintf("P(%s) = \\sum %s", var_tex(a), sum_term),
                                         if (!is.null(lt)) paste(" =", lt), " = ", fmt(pA)))))
      answers <- c(answers, list(answer(sprintf("P(%s)", var_tex(a)), pA)))
      code <- c(code, sprintf("sum(joint[outer(x, y, function(x, y) %s)])", a))
    } else if (qq$type == "cond") {
      if (empty(b)) next
      hA <- ev_hits(a, "Hændelsen A"); hB <- ev_hits(b, "Betingelsen B")
      pB <- sum(pj[hB])
      if (pB <= 0) stop("P(B) = 0, så der kan ikke betinges på B.", call. = FALSE)
      pAB <- sum(pj[hA & hB]); lt <- list_terms(hA & hB)
      steps <- c(steps, list(step(paste("Betinget sandsynlighed", book_ref("betinget"), "Kun par, der opfylder både A og B, tæller i tælleren:"),
        sprintf("P(%s \\mid %s) = \\frac{P(A \\cap B)}{P(B)} = \\frac{%s%s}{%s} = %s", var_tex(a), var_tex(b),
                if (!is.null(lt)) paste(lt, "= ") else "", fmt(pAB), fmt(pB), fmt(pAB / pB)))))
      answers <- c(answers, list(answer(sprintf("P(%s \\mid %s)", var_tex(a), var_tex(b)), pAB / pB)))
      code <- c(code, sprintf("sum(joint[outer(x, y, function(x, y) (%s) & (%s))]) / sum(joint[outer(x, y, function(x, y) %s)])", a, b, b))
    } else if (qq$type == "indep") {
      if (empty(b)) next
      hA <- ev_hits(a, "Hændelsen A"); hB <- ev_hits(b, "Hændelsen B")
      pA <- sum(pj[hA]); pB <- sum(pj[hB]); pAB <- sum(pj[hA & hB])
      same <- abs(pAB - pA * pB) < 1e-10
      At <- var_tex(a); Bt <- var_tex(b)
      steps <- c(steps, list(step(sprintf("To hændelser er uafhængige, hvis \\(P(A \\cap B) = P(A)P(B)\\) %s:", book_ref("uafh")),
        sprintf("P(%s,\\ %s) = %s %s %s \\cdot %s = P(%s)P(%s)", At, Bt, ptex(pAB), if (same) "=" else "\\ne", ptex(pA),
                ptex(pB), At, Bt))))
      answers <- c(answers, list(answer(sprintf("\\{%s\\} \\text{ og } \\{%s\\} \\text{ uafhængige}", At, Bt), if (same) "\\text{yes}" else "\\text{no}", rel = ":")))
    } else if (qq$type %in% c("expect", "var")) {
      g <- num_vals(a, "g")
      ok <- pj > 0 & is.finite(g)
      Eg <- sum(g[ok] * pj[ok]); E2 <- sum(g[ok]^2 * pj[ok])
      gt <- var_tex(a)
      steps <- c(steps, list(step(sprintf("LOTUS for to variable %s: gang \\(g(x, y)\\) med sandsynligheden i hver celle, og læg sammen:", book_ref("lotus2")),
        sprintf("E[%s] = \\sum_{x}\\sum_{y} %s \\cdot p_{X,Y}(x, y) = %s", gt, to_tex(str2lang(a)), fmt(Eg)))))
      if (qq$type == "expect") {
        answers <- c(answers, list(answer(sprintf("E[%s]", gt), Eg)))
        code <- c(code, sprintf("sum(outer(x, y, function(x, y) %s) * joint)   # E[g(X, Y)]", a))
      } else {
        steps <- c(steps, list(step(sprintf("Variansen %s:", book_ref("varians")),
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
        step(sprintf("Fordelingen af \\(Z = %s\\): for hver mulig værdi \\(z\\) lægges sandsynlighederne for de par sammen, der giver \\(z\\):", to_tex(str2lang(a))),
             sprintf("P(Z = z) = \\sum_{(x, y):\\; %s = z} %s", zt, sum_term)),
        step("Middelværdi og varians af Z ud fra dens fordeling:",
             tpl("E[Z] = `e`, \\quad \\operatorname{Var}(Z) = E[Z^2] - (E[Z])^2 = `v`", e = EZ, v = VZ))))
      answers <- c(answers, list(answer(sprintf("E[%s]", zt), EZ), answer(sprintf("\\operatorname{Var}(%s)", zt), VZ)))
      shown <- seq_len(min(40, length(zs)))
      extra <- c(extra, list(list(title = sprintf("Fordelingen af Z = %s%s", a, if (length(zs) > 40) " (de første 40 værdier)" else ""),
                                  df = data.frame(check.names = FALSE, z = zs[shown], "P(Z = z)" = pz[shown]))))
      code <- c(code, sprintf("z <- outer(x, y, function(x, y) %s)", a), "tapply(joint, z, sum)   # fordelingen af Z")
    } else if (qq$type == "joint") {
      # Simultan PMF af (Z, W), fx Z = |X| og W = Y (Vinter 2022/23, Sommer 2024)
      if (empty(b)) b <- "y"
      z <- num_vals(a, "Z"); w <- num_vals(b, "W")
      ok <- pj > 0 & is.finite(z) & is.finite(w)
      zr <- round(z, 10); wr <- round(w, 10)
      zs <- sort(unique(zr[ok])); ws <- sort(unique(wr[ok]))
      if (length(zs) > 12 || length(ws) > 12) stop("Den simultane tabel for (Z, W) bliver for stor (over 12 værdier). Brug Fordelingen af Z i stedet.", call. = FALSE)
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
      steps <- c(steps, list(step(sprintf("Den simultane PMF for \\((Z, W) = (%s,\\ %s)\\): hver celle er summen af de \\(p_{X,Y}(x, y)\\), hvor \\((x, y)\\) giver netop de værdier af \\(Z\\) og \\(W\\)%s:",
                                          zt, wt, if (!is.null(ex)) ". Fx" else ""),
        ex %||% sprintf("P(Z = z, W = w) = \\sum_{(x, y):\\; %s = z,\\; %s = w} p_{X,Y}(x, y)", zt, wt))))
      tab <- data.frame(check.names = FALSE, "z \\ w" = fmt_txt(zs))
      for (j in seq_along(ws)) tab[[fmt_txt(ws[j])]] <- ptxt(M[, j])
      tab[["P(Z = z)"]] <- ptxt(rowSums(M))
      tab <- rbind(tab, c(list("P(W = w)"), as.list(ptxt(colSums(M))), list("1")))
      attr(tab, "margins") <- TRUE
      extra <- c(extra, list(list(title = sprintf("Simultan PMF for (Z, W) med Z = %s og W = %s", a, b), df = tab)))
      code <- c(code, sprintf("z <- outer(x, y, function(x, y) %s); w <- outer(x, y, function(x, y) %s)", a, b),
                "tapply(joint, list(z, w), sum)   # simultan PMF for (Z, W)")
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
        steps <- c(steps, list(step("Kovarians-regnereglen. Konstanter forsvinder, og \\(\\operatorname{Cov}(X, Y) = 0\\), fordi \\(X\\) og \\(Y\\) er uafhængige:",
          tpl("\\operatorname{Cov}(`u`,\\ `v`) = `a``c`\\operatorname{Var}(X) + `b``d`\\operatorname{Var}(Y) = `ac` \\cdot `vx` + `bd` \\cdot `vy` = `r`",
              u = Ut, v = Vt, a = fmtp(ku[2]), c = paste0(" \\cdot ", fmtp(kv[2]), " \\, "), b = fmtp(ku[3]),
              d = paste0(" \\cdot ", fmtp(kv[3]), " \\, "),
              ac = fmtp(ku[2] * kv[2]), vx = ctx$VX, bd = fmtp(ku[3] * kv[3]), vy = ctx$VY, r = cv))))
      } else if (qq$type == "cov" && !is.null(ku) && !is.null(kv) && !(abs(ku[2] - 1) < 1e-12 && ku[3] == 0 && kv[2] == 0 && abs(kv[3] - 1) < 1e-12)) {
        mix <- ku[2] * kv[3] + ku[3] * kv[2]
        steps <- c(steps, list(step(sprintf("Kovarians-regnereglen %s. Konstanter forsvinder, og \\(\\operatorname{Cov}(aX + bY,\\ cX + dY) = ac\\operatorname{Var}(X) + bd\\operatorname{Var}(Y) + (ad + bc)\\operatorname{Cov}(X, Y)\\):", book_ref("kovarians")),
          tpl("\\operatorname{Cov}(`u`,\\ `v`) = `ac` \\cdot `vx` + `bd` \\cdot `vy` + `m` \\cdot `cxy` = `r`",
              u = Ut, v = Vt, ac = fmtp(ku[2] * kv[2]), vx = ctx$VX, bd = fmtp(ku[3] * kv[3]), vy = ctx$VY,
              m = fmtp(mix), cxy = fmtp(ctx$CXY), r = cv))))
      } else {
        steps <- c(steps, list(step(sprintf("Kovarians via definitionen %s, \\(\\operatorname{Cov}(U, V) = E[UV] - E[U]E[V]\\), med middelværdierne regnet i den simultane tabel:", book_ref("kovarians")),
          tpl("\\operatorname{Cov}(`u`,\\ `v`) = `euv` - `eu` \\cdot `ev` = `r`", u = Ut, v = Vt, euv = EUV,
              eu = fmtp(EU), ev = fmtp(EV), r = cv))))
      }
      if (qq$type == "cov") {
        answers <- c(answers, list(answer(sprintf("\\operatorname{Cov}(%s,\\ %s)", Ut, Vt), cv)))
        code <- c(code, sprintf("U <- outer(x, y, function(x, y) %s); V <- outer(x, y, function(x, y) %s)", a, b),
                  "sum(U * V * joint) - sum(U * joint) * sum(V * joint)   # Cov(U, V)")
      } else {
        VU <- sum(U^2 * pj) - EU^2; VV <- sum(V^2 * pj) - EV^2
        if (VU <= 0 || VV <= 0) stop("U eller V har varians 0, så korrelationen er ikke defineret.", call. = FALSE)
        rho <- cv / sqrt(VU * VV)
        steps <- c(steps,
                   list(step(sprintf("Korrelationen %s deler kovariansen med spredningerne:", book_ref("korrelation")),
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
      if (pm <= 0) stop(sprintf("P(%s = %s) = 0, så der kan ikke betinges på %s = %s. Vælg en værdi i R_%s.", G, fmt_txt(t0), G, fmt_txt(t0), G), call. = FALSE)
      vals <- grid[[fr]][sel]; pc <- pj[sel] / pm
      o <- order(vals); vals <- vals[o]; pc <- pc[o]; pr <- pj[sel][o]
      rows <- vapply(seq_along(vals), function(i) sprintf("P_{%s|%s}(%s \\mid %s) &= \\frac{%s}{%s} = %s", Fr, G, fmt(vals[i]), fmt(t0), ptex(pr[i]), ptex(pm), ptex(pc[i])), "")
      EC <- sum(vals * pc)
      steps <- c(steps, list(
        step(sprintf("Betinget PMF %s: del hver celle i %s med marginalen \\(P_%s(%s) = %s\\):",
                     book_ref("betinget_pmf"), if (given == "y") "søjlen" else "rækken", G, fmt(t0), ptex(pm)),
             sprintf("P_{%s|%s}(%s \\mid %s) = \\frac{p_{X,Y}(%s)}{P_%s(%s)}", Fr, G, fr, fmt(t0),
                     if (given == "y") sprintf("x, %s", fmt(t0)) else sprintf("%s, y", fmt(t0)), G, fmt(t0))),
        step("For hver værdi:", sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))),
        step(sprintf("Betinget middelværdi %s:", book_ref("betinget_forv")),
             sprintf("E[%s \\mid %s = %s] = \\sum %s\\, P_{%s|%s}(%s \\mid %s) = %s", Fr, G, fmt(t0), fr, Fr, G, fr,
                     fmt(t0), fmt(EC)))))
      answers <- c(answers, list(answer(sprintf("E[%s \\mid %s = %s]", Fr, G, fmt(t0)), EC)))
      df <- data.frame(check.names = FALSE, v = fmt_txt(vals), p = ptxt(pc))
      names(df) <- c(fr, sprintf("P(%s = %s | %s = %s)", Fr, fr, G, fmt_txt(t0)))
      extra <- c(extra, list(list(title = sprintf("Betinget PMF af %s givet %s = %s", Fr, G, fmt_txt(t0)), df = df)))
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
      steps <- c(steps, list(sprintf("%s &= 1 - (\\text{de andre celler}) = 1 - %s = %s", cell(ij[1], ij[2]), ptex(sum(M[-u])), ptex(M[u]))))
      done <- TRUE
    }
    if (!done) {
      stop(sprintf("Tabellen kan ikke udfyldes entydigt: %d celler mangler stadig. Angiv flere celler, eller begge marginaler.", sum(is.na(M))), call. = FALSE)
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
  if (!any(nz)) stop(sprintf("%s: ingen heltal x og y mellem -%d og %d opfylder betingelsen. Tjek den.", what, R, R),
                     call. = FALSE)
  if (any(nz & (abs(g$x) == R | abs(g$y) == R))) {
    stop(sprintf("%s: mængden når ud til x eller y = ±%d, så den er for stor eller uendelig. Skriv værdierne af x og y selv.", what, R), call. = FALSE)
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
  if (!is.null(set_cond)) {
    cl <- tryCatch(parse_safe(set_cond, c("x", "y")),
                   error = function(e) stop(sprintf("Mængden C: %s", conditionMessage(e)), call. = FALSE))
    test <- function(x, y) {
      r <- eval(cl, list2env(list(x = x, y = y), parent = baseenv()))
      if (!is.logical(r)) stop("Mængden C skal være en betingelse i x og y, fx x^2 + abs(y) <= 2.", call. = FALSE)
      if (length(r) == 1) rep(r, length(x)) else r
    }
    sup <- find_int_support(test, "Mængden C")
    xv <- sup$x; yv <- sup$y
    n <- nrow(sup$pts)
    M <- outer(xv, yv, function(x, y) as.numeric(test(x, y))) / n
    pts <- sup$pts[order(sup$pts$x, sup$pts$y), ]
    ctex <- if (n <= 30) sprintf("C = \\{%s\\}", paste(sprintf("(%s, %s)", fmt(pts$x), fmt(pts$y)), collapse = ",\\ ")) else sprintf("|C| = %d", n)
    steps <- c(steps, list(
      step(sprintf("Find punkterne i \\(C\\): \\(x\\) og \\(y\\) er hele tal, der opfylder \\(%s\\). Prøv alle heltal (her fra \\(-%d\\) til \\(%d\\)). Så kan \\(x\\) kun være \\(%s\\), og \\(y\\) kun \\(%s\\):",
                   to_tex(cl), sup$R, sup$R, paste(fmt(xv), collapse = ", "), paste(fmt(yv), collapse = ", ")), ctex),
      step(sprintf("Punktet vælges helt tilfældigt, så alle %d punkter har samme sandsynlighed %s:", n,
                   book_ref("lige")),
           sprintf("p_{X,Y}(x, y) = \\begin{cases} \\frac{1}{|C|} = \\frac{1}{%d} & (x, y) \\in C \\\\ 0 & \\text{ellers} \\end{cases}", n))))
    code_tab <- sprintf("joint <- outer(x, y, function(x, y) %s) / %d   # 1/|C| i hvert punkt af C", set_cond, n)
  } else if (!is.null(p_expr)) {
    pl <- tryCatch(parse_safe(p_expr, c("x", "y", "c")),
                   error = function(e) stop(sprintf("p(x, y): %s", conditionMessage(e)), call. = FALSE))
    if (is.null(xv) || is.null(yv)) {
      f1 <- function(x, y) { r <- eval(pl, list2env(list(x = x, y = y, c = 1), parent = baseenv())); as.numeric(r) }
      sup <- find_int_support(f1, "p(x, y)")
      if (is.null(xv)) xv <- sup$x
      if (is.null(yv)) yv <- sup$y
      steps <- c(steps, list(step(sprintf("Værdierne af \\(x\\) og \\(y\\) er fundet ved at prøve alle heltal fra \\(-%d\\) til \\(%d\\) og beholde dem, hvor formlen ikke er 0:", sup$R, sup$R),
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
      if (!is.finite(s1) || s1 <= 0) stop("Summen af formlen med c = 1 er ikke positiv, så c kan ikke findes.",
                                          call. = FALSE)
      cval <- 1 / s1
      steps <- c(steps, list(step("Find \\(c\\): alle sandsynligheder skal summere til 1. Sæt alle par \\((x, y)\\) ind og læg sammen:",
                                  sprintf("\\sum_x \\sum_y %s = c \\cdot %s = 1 \\quad\\Rightarrow\\quad c = %s",
                                          ptex_f, ptex(s1), ptex(cval)))))
      answers <- c(answers, list(answer("c", cval)))
      M <- ev(cval)
    } else {
      M <- ev(0)
    }
    has_cond <- any(c("<", "<=", ">", ">=", "==", "!=") %in% all.names(pl))
    steps <- c(list(step(sprintf("Den simultane PMF %s er givet ved en formel. Sæt hvert par \\((x, y)\\) ind (se tabellen)%s:", book_ref("simultan_pmf"),
                                 if (has_cond) ". En betingelse i parentes er 1, når den er sand, og 0 ellers" else ""),
                         sprintf("p_{X,Y}(x, y) = %s, \\quad x \\in \\{%s\\},\\ y \\in \\{%s\\}", ptex_f,
                                 paste(fmt(xv), collapse = ", "), paste(fmt(yv), collapse = ", ")))),
               steps)
    code_tab <- sprintf("joint <- outer(x, y, function(x, y) %s)", if ("c" %in% all.vars(pl)) sub("\\bc\\b", rnum(1 / sum(ev(1))), p_expr, perl = TRUE) else p_expr)
  } else {
    if (!identical(dim(M), c(length(xv), length(yv)))) {
      stop(sprintf("Tabellen skal have %d rækker (én for hver x) og %d tal i hver række (én for hver y).", length(xv), length(yv)), call. = FALSE)
    }
    steps <- c(steps, list(step(sprintf("Den simultane PMF %s: cellen i række \\(x\\) og søjle \\(y\\) er \\(p_{X,Y}(x, y) = P(X = x, Y = y)\\) (se tabellen).", book_ref("simultan_pmf")))))
    if (anyNA(M)) {
      if (!is.null(px) && length(px) != length(xv)) stop(sprintf("P_X skal have %d tal, ét for hver x.", length(xv)), call. = FALSE)
      if (!is.null(py) && length(py) != length(yv)) stop(sprintf("P_Y skal have %d tal, ét for hver y.", length(yv)), call. = FALSE)
      fj <- fill_joint(M, xv, yv, px, py)
      M <- fj$M
      steps <- c(steps, list(step("Udfyld de manglende celler én ad gangen. Brug en række (eller søjle) med kun én ukendt celle: cellerne i rækken summerer til marginalen.",
                                  sprintf("\\begin{aligned} %s \\end{aligned}", paste(fj$steps, collapse = " \\\\ ")))))
    }
  }
  if (anyDuplicated(xv) || anyDuplicated(yv)) stop("Værdierne af x og y må ikke gentages.", call. = FALSE)
  if (any(!is.finite(M))) stop("Alle celler skal være tal.", call. = FALSE)
  if (any(M < -1e-12)) stop("Sandsynlighederne må ikke være negative. Tjek tabellen (og marginalerne, hvis celler er udfyldt ud fra dem).", call. = FALSE)
  M[M < 0] <- 0
  if (abs(sum(M) - 1) > 1e-8) stop(sprintf("Sandsynlighederne summerer til %s, ikke 1. Tjek tabellen.", fmt_txt(sum(M))), call. = FALSE)
  PX <- rowSums(M); PY <- colSums(M)
  for (chk in list(list(g = px, c = PX, n = "P_X"), list(g = py, c = PY, n = "P_Y"))) {
    if (!is.null(chk$g) && length(chk$g) == length(chk$c) && max(abs(chk$g - chk$c)) > 1e-8) {
      stop(sprintf("Den givne %s passer ikke med tabellen (tabellen giver %s).", chk$n, paste(ptxt(chk$c), collapse = ", ")), call. = FALSE)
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
    step(sprintf("Marginalen for \\(X\\) %s: læg hver række sammen (loven om total sandsynlighed):", book_ref("marginal_pmf")), marg_rows(xv, PX, TRUE, "P_X", "x")),
    step("Marginalen for \\(Y\\): læg hver søjle sammen:", marg_rows(yv, PY, FALSE, "P_Y", "y"))))
  EX <- sum(xv * PX); EY <- sum(yv * PY)
  VX <- sum(xv^2 * PX) - EX^2; VY <- sum(yv^2 * PY) - EY^2
  EXY <- sum(outer(xv, yv) * M)
  CXY <- EXY - EX * EY
  steps <- c(steps, list(
    step(sprintf("Middelværdi og varians af hver variabel ud fra dens marginal %s:", book_ref("forventning")),
         tpl("E[X] = \\sum x\\,P_X(x) = `ex`, \\quad \\operatorname{Var}(X) = E[X^2] - (E[X])^2 = `x2` - `ex`^2 = `vx`",
             ex = EX, x2 = sum(xv^2 * PX), vx = VX)),
    step(NULL,
         tpl("E[Y] = \\sum y\\,P_Y(y) = `ey`, \\quad \\operatorname{Var}(Y) = E[Y^2] - (E[Y])^2 = `y2` - `ey`^2 = `vy`",
                   ey = EY, y2 = sum(yv^2 * PY), vy = VY))))
  G <- expand.grid(i = seq_along(xv), j = seq_along(yv))
  nz <- which(M[cbind(G$i, G$j)] != 0 & xv[G$i] != 0 & yv[G$j] != 0)
  exy_terms <- if (length(nz) && length(nz) <= 9) paste(vapply(nz, function(k) sprintf("%s \\cdot %s \\cdot %s", fmtp(xv[G$i[k]]), fmtp(yv[G$j[k]]), ptex(M[G$i[k], G$j[k]])), ""), collapse = " + ")
  steps <- c(steps, list(step(sprintf("Kovarians %s. Først \\(E[XY] = \\sum_x \\sum_y xy\\,p_{X,Y}(x, y)\\), hvor celler med \\(x = 0\\) eller \\(y = 0\\) giver 0:", book_ref("kovarians")),
    paste0("E[XY] = ", if (!is.null(exy_terms)) paste(exy_terms, "= ") else "", fmt(EXY), ",\\qquad ",
           tpl("\\operatorname{Cov}(X, Y) = E[XY] - E[X]E[Y] = `exy` - `ex` \\cdot `ey` = `c`", exy = EXY, ex = EX,
               ey = fmtp(EY), c = CXY)))))

  # Uafhængighed: p(x, y) = P_X(x)P_Y(y) i alle celler
  D <- abs(M - outer(PX, PY))
  if (max(D) < 1e-10) {
    steps <- c(steps, list(step(sprintf("Uafhængighed %s: tjek \\(p_{X,Y}(x, y) = P_X(x)P_Y(y)\\) i alle celler. Det gælder overalt, fx:", book_ref("uafh_disk2")),
      sprintf("p_{X,Y}(%s, %s) = %s = %s \\cdot %s = P_X(%s)P_Y(%s)", fmt(xv[1]), fmt(yv[1]), ptex(M[1, 1]),
              ptex(PX[1]), ptex(PY[1]), fmt(xv[1]), fmt(yv[1]))),
      step("Altså er \\(X\\) og \\(Y\\) uafhængige.")))
    indep <- TRUE
  } else {
    k <- which(D > 1e-10, arr.ind = TRUE)[1, ]
    steps <- c(steps, list(step(sprintf("Uafhængighed %s: det er nok at finde én celle, hvor \\(p_{X,Y}(x, y) \\ne P_X(x)P_Y(y)\\):", book_ref("uafh_disk2")),
      sprintf("p_{X,Y}(%s, %s) = %s \\ne %s = %s \\cdot %s = P_X(%s)P_Y(%s)", fmt(xv[k[1]]), fmt(yv[k[2]]),
              ptex(M[k[1], k[2]]),
              ptex(PX[k[1]] * PY[k[2]]), ptex(PX[k[1]]), ptex(PY[k[2]]), fmt(xv[k[1]]), fmt(yv[k[2]]))),
      step(if (CXY != 0) "Altså er \\(X\\) og \\(Y\\) ikke uafhængige (det ses også af, at \\(\\operatorname{Cov}(X, Y) \\ne 0\\))." else
             "Altså er \\(X\\) og \\(Y\\) ikke uafhængige, selvom \\(\\operatorname{Cov}(X, Y) = 0\\). Kovarians 0 er ikke nok til uafhængighed.")))
    indep <- FALSE
  }
  answers <- c(answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", VX), answer("E[Y]", EY), answer("\\operatorname{Var}(Y)", VY),
                             answer("\\operatorname{Cov}(X, Y)", CXY),
                             answer("X \\text{ og } Y \\text{ uafhængige}", if (indep) "\\text{yes}" else "\\text{no}",
                                    rel = ":")))
  code <- c(sprintf("x <- c(%s); y <- c(%s)", paste(rnum(xv), collapse = ", "), paste(rnum(yv), collapse = ", ")),
            code_tab %||% sprintf("joint <- matrix(c(%s), nrow = %d, byrow = TRUE)   # rækker = x, søjler = y",
                                  paste(rnum(as.vector(t(M))), collapse = ", "), length(xv)),
            "px <- rowSums(joint); py <- colSums(joint)   # marginaler",
            "EX <- sum(x * px); EY <- sum(y * py)",
            "sum(outer(x, y) * joint) - EX * EY   # Cov(X, Y)",
            "all(abs(joint - outer(px, py)) < 1e-12)   # uafhængige?")

  grid <- expand.grid(x = xv, y = yv)
  pj <- as.vector(M)
  jq <- joint_questions(grid, pj, questions, list(term = "p_{X,Y}(x, y)", VX = VX, VY = VY, CXY = CXY, indep = FALSE))
  res <- new_result(c(answers, jq$answers), c(steps, jq$steps), code = c(code, jq$code), table = joint_table(M, xv, yv))
  res$extra <- jq$extra
  res$main <- 0
  res$table_caption <- "Den simultane tabel: rækkerne er x, søjlerne er y, og hver celle er P(X = x, Y = y). Sidste søjle og nederste række er marginalerne P(X = x) og P(Y = y) (rækkesummer og søjlesummer)."
  res
}

# Tabel skrevet som tekst: én række pr. linje (eller adskilt med ;), tal adskilt med mellemrum
# eller komma. ? er en ukendt celle.
parse_joint_table <- function(text, nx, ny) {
  lines <- trimws(strsplit(gsub(";", "\n", text %||% "", fixed = TRUE), "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) != nx) stop(sprintf("Tabellen har %d rækker, men der er %d værdier af x. Skriv én række pr. x (linjeskift eller ;).", length(lines), nx), call. = FALSE)
  rows <- lapply(seq_along(lines), function(i) {
    ln <- trimws(lines[i])
    # Komma er skilletegn, medmindre tallene er adskilt med mellemrum og kommaet sidder inde i et tal (0,05)
    comma_dec <- grepl("[[:space:]]", ln) && !grepl(",[[:space:]]|[[:space:]],", ln) && grepl("[0-9],[0-9]", ln)
    parts <- if (comma_dec) strsplit(gsub(",", ".", ln, fixed = TRUE), "[[:space:]]+")[[1]] else strsplit(ln, "[,[:space:]]+")[[1]]
    parts <- parts[nzchar(parts)]
    if (length(parts) != ny) stop(sprintf("Række %d har %d tal, men der er %d værdier af y.", i, length(parts), ny),
                                  call. = FALSE)
    vapply(parts, function(p) if (p == "?") NA_real_ else parse_num(p, sprintf("Række %d", i)), numeric(1))
  })
  matrix(unlist(rows), nrow = nx, byrow = TRUE)
}
