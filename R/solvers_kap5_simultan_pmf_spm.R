# Simultan PMF: spørgsmålene, som Joint PMF (table or formula) selv besvarer (2.1.2027) ------------------
#
# P(A) med cellerne og deres værdier (og markeret i tabellen), standardfordelingen af X, Y eller g(X, Y) med
# begrundelse i fire trin, betinget PMF for alle x (eller y) som én tabel, og uafhængighed med én celle, der ikke
# passer. Resten af spørgsmålene deles med "To uafhængige variable" (joint_questions). solve_joint_pmf giver hvert
# spørgsmål en overskrift, svarene først og resten ("Also computed") i en foldet gruppe.

# Hændelse skrevet som på papiret → R: |x| = y, x = -1 og y = 0, x = 1 or y = 1
norm_event <- function(s) {
  t <- trimws(norm_math(s %||% ""))
  if (!nzchar(t)) return(t)
  t <- gsub("\\|([^|=<>&!]+)\\|", "abs(\\1)", t, perl = TRUE)
  t <- gsub("\\s+(og|and|AND)\\s+", " & ", t, perl = TRUE)
  t <- gsub("\\s+(eller|or|OR)\\s+", " | ", t, perl = TRUE)
  t <- gsub("(?<![=<>!])=(?!=)", "==", t, perl = TRUE)
  if (is.null(tryCatch(str2lang(t), error = function(e) NULL))) {
    stop(sprintf("Could not read the event \"%s\". Write it as in R, e.g. abs(x) == y & y > 0 (== for equals, & for and, | for or).", s),
         call. = FALSE)
  }
  t
}

# En marginal givet i opgaven: tal (numerisk vektor eller "1/2, 1/2") eller en formel i x (eller y), fx (2*x^2 + 1)/7.
# Giver list(p = værdierne i vals, expr = formlen som udtryk eller NULL), eller NULL når feltet er tomt
given_marg <- function(g, vals, var, what) {
  if (is.null(g)) return(NULL)
  e <- NULL
  if (is.numeric(g)) {
    p <- g
  } else {
    s <- trimws(g)
    if (!nzchar(s)) return(NULL)
    e <- tryCatch(str2lang(norm_math(s)), error = function(err) NULL)
    if (!is.null(e) && var %in% all.vars(e)) {
      e <- tryCatch(parse_safe(s, var), error = function(err) stop(sprintf("%s: %s", what, conditionMessage(err)), call. = FALSE))
      p <- make_fun_vars(s, var)(setNames(list(vals), var))
      if (length(p) == 1) p <- rep(p, length(vals))
    } else {
      e <- NULL
      p <- parse_vec(s, what)
    }
  }
  if (length(p) != length(vals)) {
    stop(sprintf("%s must have %d numbers, one for each %s, or be a formula in %s.", what, length(vals), var, var), call. = FALSE)
  }
  list(p = as.numeric(p), expr = e)
}

# Hvilke celler i gitteret (x, y) opfylder hændelsen?
grid_hits <- function(expr, grid, what) {
  h <- make_fun_vars(expr, c("x", "y"))(list(x = grid$x, y = grid$y))
  if (!is.logical(h)) stop(sprintf("%s must be a condition in x and y, e.g. x < 2 & y > 1.", what), call. = FALSE)
  if (length(h) == 1) h <- rep(h, nrow(grid))
  h[is.na(h)] <- FALSE
  h
}

# Brøk med decimaltal (4 betydende cifre): \frac{1}{7} \approx 0.1429, eller kun tallet, når det er kort
frac_dec_tex <- function(v) {
  t <- ptex(v)
  if (grepl("frac", t, fixed = TRUE)) paste(t, "\\approx", fmt(v, 4)) else t
}

# Fælles nævner for cellerne (21 i Vinter 2023/24), når tabellen har brøker; ellers NA
cell_den <- function(M) {
  p <- M[M > 0]
  if (!length(p) || !has_frac(p)) return(NA)
  fr <- lapply(p, as_fraction, max_den = 1000)
  if (any(vapply(fr, is.null, TRUE))) return(NA)
  D <- Reduce(function(a, b) a / gcd(a, b) * b, vapply(fr, `[`, 0, 2))
  if (D > 1000) NA else D
}
over_den <- function(v, D, txt = FALSE) {
  if (is.na(D) || abs(v) < 1e-15) return(if (txt) ptxt(v) else ptex(v))
  k <- round(v * D)
  if (txt) sprintf("%d/%d", as.integer(k), as.integer(D)) else sprintf("\\frac{%d}{%d}", as.integer(k), as.integer(D))
}
# Summen over fælles nævner, så forkortet og med decimaltal: \frac{13}{21} \approx 0.619
den_total_tex <- function(v, D) {
  if (is.na(D)) return(frac_dec_tex(v))
  dec <- ptex(v)
  paste(unique(c(over_den(v, D), val_tex(v), if (!grepl("frac", dec, fixed = TRUE)) dec)), collapse = " = ") |>
    paste0(if (grepl("frac", dec, fixed = TRUE)) paste(" \\approx", fmt(v, 4)) else "")
}

# P(A): cellerne i hændelsen med deres værdier, og tabellen med cellerne markeret ●
jp_prob <- function(a, xv, yv, M, D) {
  grid <- expand.grid(x = xv, y = yv)
  pj <- as.vector(M)
  hit <- grid_hits(a, grid, "The event")
  pA <- sum(pj[hit])
  idx <- which(hit & pj > 0)
  lhs <- sprintf("P(%s)", var_tex(a))
  chain <- if (!length(idx)) "0" else if (length(idx) <= 8) {
    c(paste(sprintf("p(%s, %s)", fmt(grid$x[idx]), fmt(grid$y[idx])), collapse = " + "),
      if (length(idx) > 1) paste(vapply(pj[idx], over_den, "", D = D), collapse = " + "), den_total_tex(pA, D))
  } else {
    c(sprintf("\\sum_{(x, y) \\in A} p(x, y)"), den_total_tex(pA, D))
  }
  tab <- joint_table(M, xv, yv, fmtf = function(v) vapply(v, over_den, "", D = D, txt = TRUE))
  ij <- arrayInd(which(matrix(hit, length(xv))), c(length(xv), length(yv)))
  for (k in seq_len(nrow(ij))) tab[ij[k, 1], ij[k, 2] + 1] <- paste("●", tab[ij[k, 1], ij[k, 2] + 1])
  tex <- paste(c(lhs, chain), collapse = " = ")
  steps <- c(list(step("Add \\(p(x, y) = p_{X,Y}(x, y)\\) over the cells in the event. They are marked ● in the table:",
                       tex, table = tab)),
             union_step(a, function(e) sum(pj[grid_hits(e, grid, "The event")]), ptex))
  list(steps = steps, answers = list(answer(lhs, pA)), code = sprintf("sum(joint[outer(x, y, function(x, y) %s)])", a),
       paper_tex = tex)
}

# Genkend en marginal som Bernoulli, Binomial(n, p) eller diskret uniform, med begrundelsen i fire trin:
# a. værdimængden, b. hvorfor, c. parameteren, d. kontrol af alle sandsynligheder. Bernoulli vises kun som Bernoulli
# (ikke Binomial(1, p)). Passer ingen: found = FALSE og grunden (fx den første værdi, hvor Binomial ikke passer).
# Er tallene decimaltal med mindst to decimaler, og passer de inden for en halv enhed på sidste decimal, kan de være
# afrundede: så står der "consistent with".
recognize_marginal <- function(vals, p, name) {
  keep <- p > 1e-12
  vals <- vals[keep]; p <- p[keep]
  o <- order(vals); vals <- vals[o]; p <- p[o]
  range_st <- step(sprintf("The range of \\(%s\\) (the values with positive probability):", name),
                   sprintf("R_%s = \\{%s\\}", name, paste(fmt(vals), collapse = ", ")))
  dec <- which(vapply(1:6, function(d) all(abs(p - round(p, d)) < 1e-9), TRUE))
  tol <- if (!length(dec) || dec[1] < 2) 1e-9 else 0.5 * 10^-dec[1]
  pw <- function(v) { t <- ptex(v); if (grepl("frac", t, fixed = TRUE)) sprintf("\\left(%s\\right)", t) else t }
  fit <- function(f) { d <- max(abs(p - f)); if (d < 1e-9) "exact" else if (d < tol) "approx" else "no" }
  rows_tex <- function(f, ftex, how) {
    rel <- if (how == "exact") "=" else "\\approx"
    sprintf("\\begin{aligned} %s \\end{aligned}", paste(sprintf("P_%s(%s) &= %s %s %s = %s", name, fmt(vals), vapply(p, ptex, ""), rel, ftex,
                                                           vapply(f, ptex, "")), collapse = " \\\\ "))
  }
  done <- function(dist, steps, how) {
    concl <- if (how == "exact") sprintf("Hence \\(%s \\sim %s\\).", name, dist) else
      sprintf("The numbers in the table are rounded, so \\(%s\\) is consistent with \\(%s\\).", name, dist)
    list(found = TRUE, dist = dist, approx = how == "approx", steps = c(list(range_st), steps, list(step(concl))))
  }
  if (length(vals) == 2 && all(vals == c(0, 1))) {
    q <- p[2]
    f <- c(1 - q, q)
    return(done(sprintf("\\text{Bernoulli}(%s)", ptex(q)), list(
      step(sprintf("\\(%s\\) only takes the values 0 and 1, so \\(%s\\) is a Bernoulli variable %s.", name, name, book_ref("speciel_disk"))),
      step("The parameter is the probability of the value 1:", sprintf("p = P(%s = 1) = %s", name, frac_dec_tex(q))),
      step(sprintf("Check every value against \\(P(%s = k) = p^k (1 - p)^{1 - k}\\):", name),
           rows_tex(f, c(sprintf("%s^{0} \\cdot %s^{1}", pw(q), pw(1 - q)), sprintf("%s^{1} \\cdot %s^{0}", pw(q), pw(1 - q))), "exact"))),
      "exact"))
  }
  reasons <- character()
  n <- length(vals) - 1
  if (n >= 2 && all(vals == 0:n)) {
    EY <- sum(vals * p); q <- EY / n
    f <- dbinom(0:n, n, q)
    ftex <- sprintf("\\binom{%d}{%d} %s^{%d} \\cdot %s^{%d}", n, 0:n, pw(q), 0:n, pw(1 - q), n - 0:n)
    how <- fit(f)
    if (how != "no") {
      return(done(sprintf("\\text{Binomial}(%d, %s)", n, ptex(q)), list(
        step(sprintf("\\(R_%s = \\{0, 1, \\dots, n\\}\\) with \\(n = %d\\), so try \\(\\text{Binomial}(n, p)\\) %s. The range alone is not enough: every probability must fit the formula \\(\\binom{n}{k} p^k (1 - p)^{n - k}\\).",
                     name, n, book_ref("speciel_disk"))),
        step(sprintf("\\(E[%s] = np\\), so the parameter is:", name), sprintf("p = E[%s]/n = %s/%d = %s", name, fmt(EY), n, frac_dec_tex(q))),
        step("Check every value:", rows_tex(f, ftex, how))), how))
    }
    k <- which(abs(p - f) >= tol)[1]
    reasons <- sprintf("\\(R_%s = \\{0, \\dots, %d\\}\\), but the only candidate \\(\\text{Binomial}(%d, %s)\\) (with \\(p = E[%s]/n\\)) does not fit: \\(P(%s = %s) = %s\\), but the formula gives \\(%s = %s\\).",
                       name, n, n, ptex(q), name, name, fmt(vals[k]), ptex(p[k]), ftex[k], ptex(f[k]))
  } else if (length(vals) == 1) {
    reasons <- sprintf("\\(%s\\) takes only the value %s, so it is constant.", name, fmt(vals))
  } else {
    reasons <- sprintf("\\(R_%s\\) is not \\(\\{0, 1\\}\\) or \\(\\{0, 1, \\dots, n\\}\\), so \\(%s\\) is not Bernoulli or Binomial.", name, name)
  }
  if (length(vals) >= 2 && max(abs(p - 1 / length(vals))) < 1e-9) {
    dist <- sprintf("\\text{discrete uniform on } \\{%s\\}", paste(fmt(vals), collapse = ", "))
    return(done(dist, list(
      step(sprintf("All %d values of \\(%s\\) have the same probability, so \\(%s\\) is discrete uniform %s.", length(vals), name, name, book_ref("speciel_disk"))),
      step("The parameter is the set of values:", sprintf("R_%s = \\{%s\\}", name, paste(fmt(vals), collapse = ", "))),
      step("Check every value:", rows_tex(rep(1 / length(vals), length(vals)), sprintf("\\frac{1}{%d}", length(vals)), "exact"))), "exact"))
  }
  if (length(vals) >= 2) reasons <- c(reasons, "The probabilities are not all equal, so it is not discrete uniform either.")
  reason <- paste(reasons, collapse = " ")
  list(found = FALSE, reason = reason, steps = list(range_st, step(paste("No special distribution:", reason))))
}

# Svaret for en genkendt (eller ikke genkendt) fordeling
rec_answer <- function(lab, rec) {
  if (!rec$found) return(answer(lab, "\\text{no special distribution}", rel = ":"))
  if (rec$approx) answer(lab, paste("\\text{consistent with }", rec$dist), rel = ":") else answer(lab, rec$dist, rel = "\\sim")
}

# "Which special distribution does X / Y / g(X, Y) have?"
jp_sdist <- function(a, grid, pj) {
  a0 <- trimws(a)
  if (toupper(a0) %in% c("X", "Y")) {
    v <- tolower(a0); name <- toupper(a0)
    vals <- sort(unique(grid[[v]]))
    p <- vapply(vals, function(t) sum(pj[grid[[v]] == t]), 0)
    lead <- list()
  } else {
    z <- make_fun_vars(a0, c("x", "y"))(list(x = grid$x, y = grid$y))
    if (!is.numeric(z)) stop("Which special distribution: write X, Y or a numeric expression in x and y, e.g. abs(x) + y.", call. = FALSE)
    if (length(z) == 1) z <- rep(z, nrow(grid))
    ok <- is.finite(z) & pj > 0
    zr <- round(z[ok], 10); vals <- sort(unique(zr))
    p <- vapply(vals, function(t) sum(pj[ok][zr == t]), 0)
    name <- "Z"
    lead <- list(step(sprintf("The PMF of \\(Z = %s\\): for each value \\(z\\), add the cells with \\(%s = z\\):", var_tex(a0), var_tex(a0)),
                      sprintf("\\begin{aligned} %s \\end{aligned}", paste(sprintf("P_Z(%s) &= %s", fmt(vals), vapply(p, ptex, "")), collapse = " \\\\ "))))
  }
  rec <- recognize_marginal(vals, p, name)
  lab <- if (name == "Z") var_tex(a0) else name
  # Begrundelsen til afskrift: a. værdimængden, b. hvorfor, c. parameteren, d. kontrollen
  why <- if (rec$found) {
    st <- rec$steps
    paste(c(sprintf("a. \\(%s\\).", st[[1]]$tex), sprintf("b. %s", st[[2]]$text),
            sprintf("c. \\(%s\\).", st[[3]]$tex), "d. All the probabilities fit the formula."), collapse = " ")
  } else rec$reason
  list(steps = c(lead, rec$steps), answers = list(rec_answer(lab, rec)), code = character(), why = why)
}

# Betinget PMF for alle x (given = "x": P(Y | X)) eller for alle y (given = "y": P(X | Y)) som én tabel.
# Er p(x, y) og marginalen givet ved formler (p = N/c₁ og P = N₂/c₂), vises også formlen, når den passer i alle punkter.
jp_cond_all <- function(given, xv, yv, M, D, forms = NULL) {
  byx <- given == "x"
  G <- if (byx) "X" else "Y"; Fr <- if (byx) "Y" else "X"; g <- tolower(G); f <- tolower(Fr)
  gv <- if (byx) xv else yv; fv <- if (byx) yv else xv
  Mg <- if (byx) M else t(M)   # rækker = den givne variabel
  Pg <- rowSums(Mg)
  lab <- sprintf("P_{%s|%s}(%s \\mid %s)", Fr, G, f, g)
  steps <- list(step(sprintf("Conditional PMF %s: divide each cell by the marginal of the value you condition on:", book_ref("betinget_pmf")),
                     sprintf("%s = \\frac{p_{X,Y}(x, y)}{P_%s(%s)}", lab, G, g)))
  tab <- data.frame(check.names = FALSE, v = fmt_txt(gv))
  names(tab) <- sprintf("%s \\ %s", g, f)
  C <- Mg / ifelse(Pg > 0, Pg, NA)
  for (j in seq_along(fv)) {
    tab[[fmt_txt(fv[j])]] <- vapply(seq_along(gv), function(i) {
      if (Pg[i] <= 0) return("—")
      sprintf("(%s)/(%s) = %s", over_den(Mg[i, j], D, txt = TRUE), ptxt(Pg[i]), ptxt(C[i, j]))
    }, "")
  }
  tab[["Sum"]] <- ifelse(Pg > 0, "1", "—")
  steps <- c(steps, list(step(sprintf("One row for each \\(%s\\): the cell in column \\(%s\\) is \\(%s\\), and each row sums to 1:", g, f, lab), table = tab)))
  undef <- which(Pg <= 0)
  if (length(undef)) {
    steps <- c(steps, list(step(sprintf("\\(P_%s(%s) = 0\\), so \\(P_{%s|%s}(%s \\mid %s)\\) is not defined for \\(%s = %s\\).", G,
                                        paste(fmt(gv[undef]), collapse = ", "), Fr, G, f, paste(fmt(gv[undef]), collapse = ", "), g,
                                        paste(fmt(gv[undef]), collapse = ", ")))))
  }
  # Formlen, når både p(x, y) og marginalen er brøker med en konstant nævner
  strip <- function(e) { while (is.call(e) && identical(e[[1]], as.name("("))) e <- e[[2]]; e }
  split_den <- function(e) {
    e <- strip(e)
    if (is.call(e) && identical(e[[1]], as.name("/")) && is.numeric(e[[3]])) list(N = strip(e[[2]]), c = e[[3]]) else list(N = e, c = 1)
  }
  if (!is.null(forms$p) && !is.null(forms$m) && !("c" %in% all.vars(forms$p))) {
    a <- split_den(forms$p); b <- split_den(forms$m)
    k <- a$c / b$c
    den <- if (abs(k - 1) < 1e-12) b$N else if (abs(k - round(k)) < 1e-12) call("*", round(k), call("(", b$N)) else NULL
    if (!is.null(den)) {
      grid <- expand.grid(x = xv, y = yv)
      fC <- make_fun_vars(deparse1(call("/", a$N, den)), c("x", "y"))(list(x = grid$x, y = grid$y))
      want <- as.vector(if (byx) C else t(C))
      okp <- is.finite(want)
      if (length(fC) == 1) fC <- rep(fC, nrow(grid))
      if (all(abs(fC[okp] - want[okp]) < 1e-9)) {
        steps <- c(steps, list(step(sprintf("With the formulas for \\(p_{X,Y}(x, y)\\) and \\(P_%s(%s)\\) (checked in every cell):", G, g),
                                    sprintf("%s = \\frac{%s}{%s} = \\frac{%s}{%s}", lab, to_tex(forms$p), to_tex(forms$m), to_tex(a$N), to_tex(den)))))
      }
    }
  }
  def <- which(Pg > 0)
  same <- all(apply(C[def, , drop = FALSE], 2, function(col) max(col) - min(col) < 1e-9))
  val <- if (same) {
    sprintf("\\begin{cases} %s \\end{cases} \\text{ for all } %s", paste(sprintf("%s & %s = %s", vapply(C[def[1], ], ptex, ""), f, fmt(fv)), collapse = " \\\\ "), g)
  } else "\\text{see the table}"
  code <- if (byx) "joint / rowSums(joint)   # P(Y = y | X = x), one row per x" else "t(t(joint) / colSums(joint))   # P(X = x | Y = y), one column per y"
  list(steps = steps, answers = list(answer(lab, val, rel = if (same) "=" else ":")), code = code,
       why = sprintf("\\(%s = p_{X,Y}(x, y)/P_%s(%s)\\), see the table.", lab, G, g), C = C, def = def, given = given)
}

# Er Z = a(X, Y) og W = b(X, Y) uafhængige (standard: X og Y)? Bruger den betingede PMF, hvis den er beregnet.
# Ved nej vises én celle, der ikke passer (helst et 0), og at én værdi med P(W | Z = z) = P(W) ikke er nok.
jp_indep <- function(a, b, xv, yv, M, cond = NULL) {
  a <- trimws(a %||% ""); b <- trimws(b %||% "")
  if (!nzchar(a)) a <- "x"
  if (!nzchar(b)) b <- "y"
  xy <- a == "x" && b == "y"
  grid <- expand.grid(x = xv, y = yv); pj <- as.vector(M)
  nv <- function(e) { r <- make_fun_vars(e, c("x", "y"))(list(x = grid$x, y = grid$y)); if (length(r) == 1) rep(r, nrow(grid)) else r }
  z <- round(nv(a), 10); w <- round(nv(b), 10)
  zs <- sort(unique(z[pj > 0])); ws <- sort(unique(w[pj > 0]))
  Mzw <- outer(seq_along(zs), seq_along(ws), Vectorize(function(i, j) sum(pj[z == zs[i] & w == ws[j]])))
  PZ <- rowSums(Mzw); PW <- colSums(Mzw)
  Zt <- var_tex(a); Wt <- var_tex(b)
  Zn <- if (xy) "X" else "Z"; Wn <- if (xy) "Y" else "W"
  lab <- sprintf("%s \\text{ and } %s \\text{ independent}", Zt, Wt)
  def_txt <- if (xy) "" else sprintf(" Here \\(Z = %s\\) and \\(W = %s\\).", Zt, Wt)
  rule <- sprintf("\\(%s\\) and \\(%s\\) are independent if and only if \\(p_{%s,%s}(%s, %s) = P_%s(%s)P_%s(%s)\\) for all \\(%s\\) and \\(%s\\) %s.%s",
                  Zn, Wn, Zn, Wn, tolower(Zn), tolower(Wn), Zn, tolower(Zn), Wn, tolower(Wn), tolower(Zn), tolower(Wn), book_ref("uafh_disk2"), def_txt)
  ok <- abs(Mzw - outer(PZ, PW)) < 1e-9
  indep <- all(ok)
  steps <- list()
  if (xy && !is.null(cond)) {
    gv <- if (cond$given == "x") "x" else "y"; G <- toupper(gv); Fr <- if (G == "X") "Y" else "X"
    Pm <- if (G == "X") colSums(M) else rowSums(M)
    eq <- all(apply(cond$C[cond$def, , drop = FALSE], 1, function(r) max(abs(r - Pm)) < 1e-9))
    if (eq) {
      steps <- list(step(sprintf("Use the conditional PMF from above. It is the same for every \\(%s\\), and it equals the marginal:", gv),
                         paste(sprintf("P_%s(%s) = %s", Fr, fmt(if (G == "X") yv else xv), vapply(Pm, ptex, "")), collapse = ",\\quad ")),
                    step(sprintf("\\(P_{%s|%s}(%s \\mid %s) = P_%s(%s)\\) for all \\(%s\\) and \\(%s\\), so \\(X\\) and \\(Y\\) are independent %s.",
                                 Fr, G, tolower(Fr), gv, Fr, tolower(Fr), gv, tolower(Fr), book_ref("uafh_disk2"))))
      return(list(steps = steps, answers = list(answer(lab, "\\text{yes}", rel = ":")),
                  code = "all(abs(joint - outer(rowSums(joint), colSums(joint))) < 1e-12)   # independent?",
                  why = sprintf("\\(P_{%s|%s}(%s \\mid %s) = P_%s(%s)\\) for all \\(x\\) and \\(y\\).", Fr, G, tolower(Fr), gv, Fr, tolower(Fr))))
    }
  }
  cells <- expand.grid(j = seq_along(ws), i = seq_along(zs))
  itab <- data.frame(check.names = FALSE, "(z, w)" = sprintf("(%s, %s)", fmt_txt(zs[cells$i]), fmt_txt(ws[cells$j])),
                     "joint" = ptxt(Mzw[cbind(cells$i, cells$j)]), "product" = ptxt((PZ %o% PW)[cbind(cells$i, cells$j)]),
                     "Equal?" = ifelse(ok[cbind(cells$i, cells$j)], "✓", "✗"))
  names(itab) <- c(sprintf("(%s, %s)", tolower(Zn), tolower(Wn)), sprintf("P(%s = %s, %s = %s)", Zn, tolower(Zn), Wn, tolower(Wn)),
                   sprintf("P(%s = %s) · P(%s = %s)", Zn, tolower(Zn), Wn, tolower(Wn)), "Equal?")
  if (indep) {
    steps <- list(step(paste(rule, "Compare every cell:"), table = itab, fold = nrow(itab) > 12),
                  step(sprintf("All cells agree, so \\(%s\\) and \\(%s\\) are independent.", Zn, Wn)))
    why <- sprintf("\\(p_{%s,%s}(%s, %s) = P_%s(%s)P_%s(%s)\\) in every cell.", Zn, Wn, tolower(Zn), tolower(Wn), Zn, tolower(Zn), Wn, tolower(Wn))
  } else {
    bad <- which(!ok, arr.ind = TRUE)
    zero <- bad[Mzw[bad] == 0, , drop = FALSE]
    k <- if (nrow(zero)) zero[1, ] else bad[1, ]
    zk <- fmt(zs[k[1]]); wk <- fmt(ws[k[2]])
    cell <- sprintf("p_{%s,%s}(%s, %s) = %s \\ne %s \\cdot %s = %s = P_%s(%s) P_%s(%s)", Zn, Wn, zk, wk, frac_dec_tex(Mzw[k[1], k[2]]), ptex(PZ[k[1]]),
                    ptex(PW[k[2]]), frac_dec_tex(PZ[k[1]] * PW[k[2]]), Zn, zk, Wn, wk)
    Cz <- Mzw / PZ
    one <- which(apply(Cz, 1, function(r) max(abs(r - PW)) < 1e-9))
    note <- if (length(one)) {
      sprintf("Note: for \\(%s = %s\\), \\(P(%s = %s \\mid %s = %s) = P(%s = %s)\\) for all \\(%s\\). One value is not enough: it must hold for every value of \\(%s\\).",
              Zn, fmt(zs[one[1]]), Wn, tolower(Wn), Zn, fmt(zs[one[1]]), Wn, tolower(Wn), tolower(Wn), Zn)
    } else {
      sprintf("It must hold in every cell. One cell that agrees, or one value with \\(P(%s = %s \\mid %s = %s) = P(%s = %s)\\), is not enough.",
              Wn, tolower(Wn), Zn, tolower(Zn), Wn, tolower(Wn))
    }
    steps <- list(step(paste(rule, "One cell that does not agree:"), cell), step(note),
                  step(sprintf("Hence \\(%s\\) and \\(%s\\) are not independent.", Zn, Wn)))
    why <- paste0(sub("^ ", "", def_txt), if (nzchar(def_txt)) " ", sprintf("One cell does not agree: \\(%s\\).", cell))
  }
  code <- if (xy) "all(abs(joint - outer(rowSums(joint), colSums(joint))) < 1e-12)   # independent?" else
    c(sprintf("z <- outer(x, y, function(x, y) %s); w <- outer(x, y, function(x, y) %s)", a, b),
      "zw <- tapply(joint, list(z, w), sum); zw[is.na(zw)] <- 0",
      "all(abs(zw - outer(rowSums(zw), colSums(zw))) < 1e-12)   # independent?")
  list(steps = steps, answers = list(answer(lab, if (indep) "\\text{yes}" else "\\text{no}", rel = ":")), code = code, why = why)
}

# Overskriften til et spørgsmål (vist over dets første trin)
jp_q_title <- function(qq) {
  a <- qq$a %||% ""; b <- qq$b %||% ""
  ev <- function(s) var_tex(norm_event(s))
  gx <- function(s) var_tex(s)
  sv <- function(s) if (toupper(trimws(s)) %in% c("X", "Y")) toupper(trimws(s)) else gx(s)
  t <- switch(qq$type,
    prob = sprintf("\\(P(%s)\\)", ev(a)),
    cond = sprintf("\\(P(%s \\mid %s)\\)", ev(a), ev(b)),
    indep = sprintf("are \\(\\{%s\\}\\) and \\(\\{%s\\}\\) independent?", ev(a), ev(b)),
    expect = sprintf("\\(E[%s]\\)", gx(a)),
    var = sprintf("\\(\\operatorname{Var}(%s)\\)", gx(a)),
    dist = sprintf("the distribution of \\(Z = %s\\)", gx(a)),
    joint = sprintf("the joint PMF of \\((%s, %s)\\)", gx(a), gx(if (nzchar(trimws(b))) b else "y")),
    cov = sprintf("\\(\\operatorname{Cov}(%s, %s)\\)", gx(a), gx(b)),
    corr = sprintf("\\(\\rho(%s, %s)\\)", gx(a), gx(b)),
    condx = sprintf("\\(P_{X|Y}(x \\mid %s)\\)", a),
    condy = sprintf("\\(P_{Y|X}(y \\mid %s)\\)", a),
    condyall = "\\(P_{Y|X}(y \\mid x)\\) for all \\(x\\)",
    condxall = "\\(P_{X|Y}(x \\mid y)\\) for all \\(y\\)",
    sdist = sprintf("which special distribution does \\(%s\\) have?", sv(a)),
    indepxy = sprintf("are \\(%s\\) and \\(%s\\) independent?", gx(if (nzchar(trimws(a))) a else "x"), gx(if (nzchar(trimws(b))) b else "y")),
    cov0 = "find the parameter with \\(\\operatorname{Cov}(X, Y) = 0\\)",
    qq$type)
  paste0(toupper(substr(t, 1, 1)), substr(t, 2, nchar(t)))
}

# Sæt overskriften "Question i: …" på spørgsmålets første trin
jp_head <- function(st, i, qq) {
  h <- sprintf("Question %d: %s", i, jp_q_title(qq))
  if (!length(st)) return(list(step(NULL, heading = h)))
  st[[1]]$heading <- h
  st
}

# Boksen "Write this on paper": for hvert spørgsmål begrundelsen (synlig, den skal med i besvarelsen) og svaret.
# outs: spørgsmålenes resultater, list(answers, why, paper_tex)
jp_paper <- function(outs) {
  one <- function(a) paste(a$label, a$rel %||% "=", if (is.numeric(a$value)) frac_dec_tex(a$value) else a$value)
  lines <- lapply(seq_along(outs), function(i) {
    o <- outs[[i]]
    list(text = paste(c(sprintf("Question %d.", i), o$why, if (!length(o$answers)) "See the steps and the table."), collapse = " "),
         tex = o$paper_tex %||% if (length(o$answers)) paste(vapply(o$answers, one, ""), collapse = ",\\quad "))
  })
  step(NULL, paper = list(intro = "The answer to each question, in order:", lines = lines))
}

# Er et spørgsmål udfyldt? Nogle typer har ingen felter
jp_q_filled <- function(qq) qq$type %in% c("condyall", "condxall", "indepxy", "cov0") || nzchar(trimws(qq$a %||% ""))
