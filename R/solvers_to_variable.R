# To uafhængige diskrete variable --------------------------------------------------------
#
# Givet marginalerne for X og Y og uafhængighed er den simultane PMF et produkt:
#   P(X = x, Y = y) = P(X = x) · P(Y = y)
# Uden spørgsmål gives E[X], Var(X), E[Y], Var(Y) og den simultane tabel. Spørgsmål er en
# liste af list(type, a, b), hvor type er
#   "prob": P(A) med A = a i x og y      "cond": P(A | B)
#   "dist": fordelingen af Z = a          "cov":  Cov(U, V) med U = a og V = b
# Den gamle form med event_expr, cond_expr og z_expr virker stadig.
#
# En variabel angives som list(kind = "dist", dist = "poisson", P = list(lambda = 1))
# eller list(kind = "liste", x = c(...), p = c(...)).

marginal_values <- function(spec, what) {
  if (spec$kind == "liste") {
    if (length(spec$x) != length(spec$p)) stop(sprintf("%s: der er %d værdier men %d sandsynligheder.", what, length(spec$x), length(spec$p)), call. = FALSE)
    if (any(spec$p < 0) || abs(sum(spec$p) - 1) > 1e-8) stop(sprintf("%s: sandsynlighederne skal være ≥ 0 og summere til 1.", what), call. = FALSE)
    return(list(x = spec$x, p = spec$p, cut = 0, name = "\\text{egen liste}"))
  }
  dv <- disc_values(spec$dist, spec$P, tol = 1e-12, max_n = 400)
  c(dv, list(name = dist_name_tex(spec$dist, spec$P)))
}

legacy_two_questions <- function(event_expr, cond_expr, z_expr) {
  qs <- list()
  if (nzchar(trimws(event_expr))) qs <- c(qs, list(list(type = "prob", a = event_expr)))
  if (nzchar(trimws(cond_expr))) qs <- c(qs, list(list(type = "prob", a = cond_expr)))
  if (nzchar(trimws(event_expr)) && nzchar(trimws(cond_expr))) qs <- c(qs, list(list(type = "cond", a = event_expr, b = cond_expr)))
  if (nzchar(trimws(z_expr))) qs <- c(qs, list(list(type = "dist", a = z_expr)))
  qs
}

solve_two_indep <- function(X, Y, event_expr = "", cond_expr = "", z_expr = "", questions = NULL) {
  if (is.null(questions)) questions <- legacy_two_questions(event_expr, cond_expr, z_expr)
  mx <- marginal_values(X, "X"); my <- marginal_values(Y, "Y")
  grid <- expand.grid(x = mx$x, y = my$x)
  pj <- as.vector(outer(mx$p, my$p))
  vars <- c("x", "y")
  EX <- sum(mx$x * mx$p); VX <- sum(mx$x^2 * mx$p) - EX^2
  EY <- sum(my$x * my$p); VY <- sum(my$x^2 * my$p) - EY^2

  steps <- list(
    step(paste("X og Y er uafhængige, så den simultane sandsynlighedsfunktion er produktet af marginalerne", book_ref("uafh_sv")) |> paste0(":"),
         sprintf("P(X = x, Y = y) = P(X = x)\\,P(Y = y), \\quad X \\sim %s, \\; Y \\sim %s", mx$name, my$name)),
    step(paste("Middelværdi og varians af hver variabel ud fra dens egen PMF", book_ref("forventning")) |> paste0(":"),
         tpl("E[X] = `ex`, \\ \\operatorname{Var}(X) = `vx`, \\qquad E[Y] = `ey`, \\ \\operatorname{Var}(Y) = `vy`", ex = EX, vx = VX, ey = EY, vy = VY)))
  if (mx$cut > 0 || my$cut > 0) {
    steps <- c(steps, list(step(sprintf("\\(X\\) og \\(Y\\) kan tage uendeligt mange værdier. Beregningen bruger værdierne op til \\(x = %s\\) og \\(y = %s\\), hvor resten har sandsynlighed under \\(10^{-12}\\).",
                                        fmt_txt(max(mx$x)), fmt_txt(max(my$x))))))
  }
  answers <- list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", VX), answer("E[Y]", EY), answer("\\operatorname{Var}(Y)", VY))
  marg_code <- function(spec, m, v) {
    if (spec$kind == "liste") {
      sprintf("%s <- c(%s); p%s <- c(%s)", v, paste(rnum(m$x), collapse = ", "), v, paste(rnum(m$p), collapse = ", "))
    } else {
      sprintf("%s <- %s:%s; p%s <- %s", v, min(m$x), max(m$x), v, DISC_DISTS[[spec$dist]]$r_d(v, spec$P))
    }
  }
  code <- c(marg_code(X, mx, "x"), marg_code(Y, my, "y"),
            "joint <- outer(px, py)   # P(X = x, Y = y) ved uafhængighed")

  ev_hits <- function(expr, what) {
    h <- make_fun_vars(expr, vars)(list(x = grid$x, y = grid$y))
    if (!is.logical(h)) stop(sprintf("%s skal være en betingelse i x og y, fx x < 2 & y > 1.", what), call. = FALSE)
    h[is.na(h)] <- FALSE
    h
  }
  num_vals <- function(expr, what) {
    v <- make_fun_vars(expr, vars)(list(x = grid$x, y = grid$y))
    if (!is.numeric(v)) stop(sprintf("%s skal være et taludtryk i x og y, fx x + y eller 2*x - 5*y.", what), call. = FALSE)
    v
  }
  list_terms <- function(hit) {
    idx <- which(hit & pj > 0)
    if (!length(idx) || length(idx) > 6) return(NULL)
    paste(sprintf("P(%s, %s)", fmt(grid$x[idx]), fmt(grid$y[idx])), collapse = " + ")
  }
  empty <- function(s) is.null(s) || !nzchar(trimws(s))

  extra <- list()
  for (qq in questions) {
    a <- qq$a %||% ""; b <- qq$b %||% ""
    if (empty(a)) next
    if (qq$type == "prob") {
      hit <- ev_hits(a, "Hændelsen")
      pA <- sum(pj[hit]); lt <- list_terms(hit)
      steps <- c(steps, list(step("Læg sandsynlighederne sammen for alle par (x, y), der opfylder hændelsen:",
                                  paste0(sprintf("P(%s) = \\sum P(X = x)P(Y = y)", var_tex(a)),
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
    } else if (qq$type == "dist") {
      z <- num_vals(a, "Z")
      ok <- is.finite(z) & pj > 0
      zr <- round(z[ok], 10)
      zs <- sort(unique(zr))
      pz <- vapply(zs, function(v) sum(pj[ok][zr == v]), numeric(1))
      EZ <- sum(zs * pz); VZ <- sum(zs^2 * pz) - EZ^2
      zt <- var_tex(a)
      steps <- c(steps, list(
        step(sprintf("Fordelingen af \\(Z = %s\\): for hver mulig værdi \\(z\\) lægges sandsynlighederne for de par sammen, der giver \\(z\\):", to_tex(str2lang(a))),
             sprintf("P(Z = z) = \\sum_{(x, y):\\; %s = z} P(X = x)P(Y = y)", zt)),
        step("Middelværdi og varians af Z ud fra dens fordeling:",
             tpl("E[Z] = `e`, \\quad \\operatorname{Var}(Z) = E[Z^2] - (E[Z])^2 = `v`", e = EZ, v = VZ))))
      answers <- c(answers, list(answer(sprintf("E[%s]", zt), EZ), answer(sprintf("\\operatorname{Var}(%s)", zt), VZ)))
      shown <- seq_len(min(40, length(zs)))
      extra <- c(extra, list(list(title = sprintf("Fordelingen af Z = %s%s", a, if (length(zs) > 40) " (de første 40 værdier)" else ""),
                                  df = data.frame(check.names = FALSE, z = zs[shown], "P(Z = z)" = pz[shown]))))
      code <- c(code, sprintf("z <- outer(x, y, function(x, y) %s)", a), "tapply(joint, z, sum)   # fordelingen af Z")
    } else if (qq$type == "cov") {
      if (empty(b)) next
      U <- num_vals(a, "U"); V <- num_vals(b, "V")
      EU <- sum(U * pj); EV <- sum(V * pj); EUV <- sum(U * V * pj)
      cv <- EUV - EU * EV
      Ut <- var_tex(a); Vt <- var_tex(b)
      # Er U og V lineære i x og y? Så vises kovarians-regnereglen med Var(X) og Var(Y)
      lin <- function(expr) {
        f <- make_fun_vars(expr, vars)
        e <- function(x, y) f(list(x = x, y = y))
        k <- c(e(0, 0), e(1, 0) - e(0, 0), e(0, 1) - e(0, 0))
        tx <- c(0.37, -1.3, 2.9); ty <- c(1.7, 0.4, -2.2)
        if (max(abs(e(tx, ty) - (k[1] + k[2] * tx + k[3] * ty))) < 1e-9) k else NULL
      }
      ku <- lin(a); kv <- lin(b)
      if (!is.null(ku) && !is.null(kv)) {
        steps <- c(steps, list(step("Kovarians-regnereglen. Konstanter forsvinder, og \\(\\operatorname{Cov}(X, Y) = 0\\), fordi \\(X\\) og \\(Y\\) er uafhængige:",
          tpl("\\operatorname{Cov}(`u`,\\ `v`) = `a``c`\\operatorname{Var}(X) + `b``d`\\operatorname{Var}(Y) = `ac` \\cdot `vx` + `bd` \\cdot `vy` = `r`",
              u = Ut, v = Vt, a = fmtp(ku[2]), c = paste0(" \\cdot ", fmtp(kv[2]), " \\, "), b = fmtp(ku[3]), d = paste0(" \\cdot ", fmtp(kv[3]), " \\, "),
              ac = fmtp(ku[2] * kv[2]), vx = VX, bd = fmtp(ku[3] * kv[3]), vy = VY, r = cv))))
      } else {
        steps <- c(steps, list(step("Kovarians via definitionen \\(\\operatorname{Cov}(U, V) = E[UV] - E[U]E[V]\\), med middelværdierne regnet i den simultane tabel:",
          tpl("\\operatorname{Cov}(`u`,\\ `v`) = `euv` - `eu` \\cdot `ev` = `r`", u = Ut, v = Vt, euv = EUV, eu = fmtp(EU), ev = fmtp(EV), r = cv))))
      }
      answers <- c(answers, list(answer(sprintf("\\operatorname{Cov}(%s,\\ %s)", Ut, Vt), cv)))
      code <- c(code, sprintf("U <- outer(x, y, function(x, y) %s); V <- outer(x, y, function(x, y) %s)", a, b),
                "sum(U * V * joint) - sum(U * joint) * sum(V * joint)   # Cov(U, V)")
    }
  }

  # Simultan tabel med marginaler, når den er lille nok til at læse
  tab <- NULL
  if (length(mx$x) <= 8 && length(my$x) <= 8) {
    M <- outer(mx$p, my$p)
    tab <- data.frame(check.names = FALSE, "x \\ y" = as.character(mx$x))
    for (j in seq_along(my$x)) tab[[fmt_txt(my$x[j])]] <- M[, j]
    tab[["P(X = x)"]] <- mx$p
    tab <- rbind(tab, c(list("P(Y = y)"), as.list(my$p), list(1)))
    attr(tab, "margins") <- TRUE
  }
  res <- new_result(answers, steps, code = code, table = tab,
                    notes = if (is.null(tab)) list("Den simultane tabel er for stor til at vise. Brug spørgsmålene til at spørge ind til den."))
  res$extra <- extra
  res$main <- 0
  if (!is.null(tab)) {
    res$table_caption <- "Den simultane tabel: rækkerne er x, søjlerne er y, og hver celle er P(X = x, Y = y) = P(X = x)·P(Y = y), fordi X og Y er uafhængige. Sidste søjle og nederste række er marginalerne P(X = x) og P(Y = y)."
  }
  res
}
