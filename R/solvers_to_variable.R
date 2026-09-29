# To uafhængige diskrete variable --------------------------------------------------------
#
# Givet marginalerne for X og Y og uafhængighed er den simultane PMF et produkt:
#   P(X = x, Y = y) = P(X = x) · P(Y = y)
# Hændelser skrives som betingelser i x og y, fx "x < 2 & y > 1" eller "x + y == 2".
# Z = g(X, Y) samles til en ny fordeling ved at lægge sandsynligheder med samme z sammen.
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

solve_two_indep <- function(X, Y, event_expr = "", cond_expr = "", z_expr = "") {
  mx <- marginal_values(X, "X"); my <- marginal_values(Y, "Y")
  grid <- expand.grid(x = mx$x, y = my$x)
  pj <- as.vector(outer(mx$p, my$p))
  vars <- c("x", "y")
  steps <- list(
    step("X og Y er uafhængige, så den simultane sandsynlighedsfunktion er produktet af marginalerne:",
         sprintf("P(X = x, Y = y) = P(X = x)\\,P(Y = y), \\quad X \\sim %s, \\; Y \\sim %s", mx$name, my$name)))
  if (mx$cut > 0 || my$cut > 0) {
    steps <- c(steps, list(step(sprintf("X og Y kan tage uendeligt mange værdier. Beregningen bruger værdierne op til x = %s og y = %s, hvor resten har sandsynlighed under 10⁻¹².",
                                        fmt_txt(max(mx$x)), fmt_txt(max(my$x))))))
  }
  answers <- list()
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
  list_terms <- function(hit) {
    idx <- which(hit & pj > 0)
    if (!length(idx) || length(idx) > 6) return(NULL)
    paste(sprintf("P(%s, %s)", fmt(grid$x[idx]), fmt(grid$y[idx])), collapse = " + ")
  }
  ev_tex <- function(expr) gsub("\\by\\b", "Y", gsub("\\bx\\b", "X", to_tex(str2lang(expr)), perl = TRUE), perl = TRUE)

  hitA <- NULL
  if (nzchar(trimws(event_expr))) {
    hitA <- ev_hits(event_expr, "Hændelsen A")
    pA <- sum(pj[hitA])
    lt <- list_terms(hitA)
    steps <- c(steps, list(step("Læg sandsynlighederne sammen for alle par (x, y), der opfylder A:",
                                paste0(sprintf("P(%s) = \\sum_{(x, y) \\in A} P(X = x)P(Y = y)", ev_tex(event_expr)),
                                       if (!is.null(lt)) paste(" =", lt), " = ", fmt(pA)))))
    answers <- c(answers, list(answer(sprintf("P(%s)", ev_tex(event_expr)), pA)))
    code <- c(code, sprintf("sum(joint[outer(x, y, function(x, y) %s)])", event_expr))
  }
  if (nzchar(trimws(cond_expr))) {
    hitB <- ev_hits(cond_expr, "Betingelsen B")
    pB <- sum(pj[hitB])
    if (pB <= 0) stop("P(B) = 0, så der kan ikke betinges på B.", call. = FALSE)
    steps <- c(steps, list(step("Sandsynligheden for betingelsen:", sprintf("P(%s) = %s", ev_tex(cond_expr), fmt(pB)))))
    answers <- c(answers, list(answer(sprintf("P(%s)", ev_tex(cond_expr)), pB)))
    if (!is.null(hitA)) {
      pAB <- sum(pj[hitA & hitB])
      lt <- list_terms(hitA & hitB)
      steps <- c(steps, list(step("Betinget sandsynlighed: kun par, der opfylder både A og B, tæller i tælleren:",
        sprintf("P(%s \\mid %s) = \\frac{P(A \\cap B)}{P(B)} = \\frac{%s%s}{%s} = %s", ev_tex(event_expr), ev_tex(cond_expr),
                if (!is.null(lt)) paste(lt, "= ") else "", fmt(pAB), fmt(pB), fmt(pAB / pB)))))
      answers <- c(answers, list(answer(sprintf("P(%s \\mid %s)", ev_tex(event_expr), ev_tex(cond_expr)), pAB / pB)))
    }
  }

  extra <- list()
  if (nzchar(trimws(z_expr))) {
    z <- make_fun_vars(z_expr, vars)(list(x = grid$x, y = grid$y))
    if (!is.numeric(z)) stop("Z skal være et taludtryk i x og y, fx x + y eller abs(x) + y.", call. = FALSE)
    ok <- is.finite(z) & pj > 0
    zr <- round(z[ok], 10)
    zs <- sort(unique(zr))
    pz <- vapply(zs, function(v) sum(pj[ok][zr == v]), numeric(1))
    EZ <- sum(zs * pz); VZ <- sum(zs^2 * pz) - EZ^2
    ztex <- gsub("\\by\\b", "Y", gsub("\\bx\\b", "X", to_tex(str2lang(z_expr)), perl = TRUE), perl = TRUE)
    steps <- c(steps, list(
      step("Fordelingen af Z: for hver mulig værdi z lægges sandsynlighederne for de par sammen, der giver z:",
           sprintf("P(Z = z) = \\sum_{(x, y):\\; %s = z} P(X = x)P(Y = y)", ztex)),
      step("Middelværdi og varians af Z ud fra dens fordeling:",
           tpl("E[Z] = `e`, \\quad \\operatorname{Var}(Z) = E[Z^2] - (E[Z])^2 = `v`", e = EZ, v = VZ))))
    answers <- c(answers, list(answer(sprintf("E[%s]", ztex), EZ), answer(sprintf("\\operatorname{Var}(%s)", ztex), VZ)))
    shown <- seq_len(min(40, length(zs)))
    extra <- c(extra, list(list(title = sprintf("Fordelingen af Z = %s%s", z_expr, if (length(zs) > 40) " (de første 40 værdier)" else ""),
                                df = data.frame(check.names = FALSE, z = zs[shown], "P(Z = z)" = pz[shown]))))
    code <- c(code, sprintf("z <- outer(x, y, function(x, y) %s)", z_expr), "tapply(joint, z, sum)   # fordelingen af Z")
  }

  # Simultan tabel med marginaler, når den er lille nok til at læse
  tab <- NULL
  if (length(mx$x) <= 8 && length(my$x) <= 8) {
    M <- outer(mx$p, my$p)
    tab <- data.frame(check.names = FALSE, "x \\ y" = as.character(mx$x))
    for (j in seq_along(my$x)) tab[[fmt_txt(my$x[j])]] <- M[, j]
    tab[["P(X = x)"]] <- mx$p
    tab <- rbind(tab, c(list("P(Y = y)"), as.list(my$p), list(1)))
  }
  res <- new_result(answers, steps, code = code, table = tab,
                    notes = if (is.null(tab)) list("Den simultane tabel er for stor til at vise. Brug hændelser og Z til at spørge ind til den."))
  res$extra <- extra
  res
}
