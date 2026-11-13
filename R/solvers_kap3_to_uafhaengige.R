# To uafhængige diskrete variable --------------------------------------------------------
#
# Givet marginalerne for X og Y og uafhængighed er den simultane PMF et produkt:
#   P(X = x, Y = y) = P(X = x) · P(Y = y)
# Uden spørgsmål gives E[X], Var(X), E[Y], Var(Y) og den simultane tabel. Spørgsmål er en
# liste af list(type, a, b), hvor type er
#   "prob": P(A) med A = a i x og y      "cond": P(A | B)   (se joint_questions i solvers_kap5_simultan_pmf.R)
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
  if (nzchar(trimws(event_expr)) && nzchar(trimws(cond_expr))) qs <- c(qs,
      list(list(type = "cond", a = event_expr, b = cond_expr)))
  if (nzchar(trimws(z_expr))) qs <- c(qs, list(list(type = "dist", a = z_expr)))
  qs
}

solve_two_indep <- function(X, Y, event_expr = "", cond_expr = "", z_expr = "", questions = NULL) {
  if (is.null(questions)) questions <- legacy_two_questions(event_expr, cond_expr, z_expr)
  mx <- marginal_values(X, "X"); my <- marginal_values(Y, "Y")
  grid <- expand.grid(x = mx$x, y = my$x)
  pj <- as.vector(outer(mx$p, my$p))
  EX <- sum(mx$x * mx$p); VX <- sum(mx$x^2 * mx$p) - EX^2
  EY <- sum(my$x * my$p); VY <- sum(my$x^2 * my$p) - EY^2

  steps <- list(
    step(paste("X og Y er uafhængige, så den simultane sandsynlighedsfunktion er produktet af marginalerne",
               book_ref("uafh_sv")) |> paste0(":"),
         sprintf("P(X = x, Y = y) = P(X = x)\\,P(Y = y), \\quad X \\sim %s, \\; Y \\sim %s", mx$name, my$name)),
    step(paste("Middelværdi og varians af hver variabel ud fra dens egen PMF", book_ref("forventning")) |> paste0(":"),
         tpl("E[X] = `ex`, \\ \\operatorname{Var}(X) = `vx`, \\qquad E[Y] = `ey`, \\ \\operatorname{Var}(Y) = `vy`",
             ex = EX, vx = VX, ey = EY, vy = VY)))
  if (mx$cut > 0 || my$cut > 0) {
    steps <- c(steps, list(step(sprintf("\\(X\\) og \\(Y\\) kan tage uendeligt mange værdier. Beregningen bruger værdierne op til \\(x = %s\\) og \\(y = %s\\), hvor resten har sandsynlighed under \\(10^{-12}\\).",
                                        fmt_txt(max(mx$x)), fmt_txt(max(my$x))))))
  }
  answers <- list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", VX), answer("E[Y]", EY),
                  answer("\\operatorname{Var}(Y)", VY))
  marg_code <- function(spec, m, v) {
    if (spec$kind == "liste") {
      sprintf("%s <- c(%s); p%s <- c(%s)", v, paste(rnum(m$x), collapse = ", "), v, paste(rnum(m$p), collapse = ", "))
    } else {
      sprintf("%s <- %s:%s; p%s <- %s", v, min(m$x), max(m$x), v, DISC_DISTS[[spec$dist]]$r_d(v, spec$P))
    }
  }
  code <- c(marg_code(X, mx, "x"), marg_code(Y, my, "y"),
            "joint <- outer(px, py)   # P(X = x, Y = y) ved uafhængighed")

  jq <- joint_questions(grid, pj, questions, list(term = "P(X = x)P(Y = y)", VX = VX, VY = VY, CXY = 0, indep = TRUE))
  steps <- c(steps, jq$steps); answers <- c(answers, jq$answers); code <- c(code, jq$code); extra <- jq$extra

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
