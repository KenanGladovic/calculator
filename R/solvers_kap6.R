# Kapitel 6: min og maks, summer og tilfældige summer af uafhængige variable ---------------
#
# Parametre må være tal eller navne (lambda1, p, q …), så opgaver som "for alle λ₁, λ₂ > 0"
# kan løses symbolsk. Navne vises med græske bogstaver og indeks (lambda1 -> λ₁).
#   solve_minmax(): Y = min eller max af uafhængige X₁, …, Xₙ fra samme familie
#     ({min > y} = ∩{Xᵢ > y} og {max ≤ y} = ∩{Xᵢ ≤ y}, Sætning A′)
#   solve_sum():    S = X₁ + … + Xₙ med genkendt fordeling (Sætning B og Poisson-summer)
#   solve_random_sum(): V = Σ Yᵢ med et tilfældigt antal led N (eller N + 1, når i starter i 0)

# Parameter skrevet af brugeren: tal eller navn
par_item <- function(s) {
  s <- trimws(s)
  m <- regmatches(s, regexec("^([A-Za-z]+)_?([0-9]*)$", s))[[1]]
  if (length(m) && !(s %in% c(SAFE_CONSTS, "e"))) {
    base <- m[2]; idx <- m[3]
    b <- if (base %in% GREEK) paste0("\\", base) else base
    return(list(name = TRUE, tex = if (nzchar(idx)) sprintf("%s_{%s}", b, idx) else b, txt = s, v = NA_real_))
  }
  v <- parse_num(s, "Parameteren")
  list(name = FALSE, tex = val_tex(v), txt = s, v = v)
}
par_list <- function(text, what = "Parametrene") {
  parts <- trimws(strsplit(text %||% "", if (grepl(";", text, fixed = TRUE)) ";" else ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  if (!length(parts)) stop(sprintf("%s mangler. Skriv fx 2, 3 eller lambda1, lambda2.", what), call. = FALSE)
  lapply(parts, par_item)
}
all_num <- function(ps) all(!vapply(ps, `[[`, TRUE, "name"))
pvals <- function(ps) vapply(ps, `[[`, 0, "v")

# Sum og produkt som TeX: tal lægges sammen, navne står som de er (λ₁ + λ₂ eller nλ)
par_sum_tex <- function(ps) {
  if (all_num(ps)) return(val_tex(sum(pvals(ps))))
  nums <- Filter(function(p) !p$name, ps); nm <- Filter(function(p) p$name, ps)
  parts <- vapply(nm, `[[`, "", "tex")
  if (length(nums)) parts <- c(parts, val_tex(sum(pvals(nums))))
  paste(parts, collapse = " + ")
}
# Står der + eller − uden for parenteser og klammer? Så er udtrykket en sum og skal i parentes
top_pm <- function(t) {
  depth <- 0
  for (ch in strsplit(t, "")[[1]][-1]) {
    if (ch %in% c("(", "{")) depth <- depth + 1
    if (ch %in% c(")", "}")) depth <- depth - 1
    if (depth == 0 && ch %in% c("+", "-")) return(TRUE)
  }
  FALSE
}
paren <- function(t) if (top_pm(t)) sprintf("(%s)", t) else t
# Parameteren foran y: tallet 1 skrives ikke (e^{-y}, ikke e^{-1y}), et navn står med mellemrum (e^{-\lambda_1 y})
is_one <- function(p) !p$name && abs(p$v - 1) < 1e-12
ytimes <- function(p) if (is_one(p)) "" else if (p$name) paste0(p$tex, " ") else p$tex

MINMAX_FAMILIES <- list(
  exponential = list(label = "Exponential(λ)", par = "\\lambda", ex = "lambda1, lambda2"),
  geometric   = list(label = "Geometric(p)", par = "p", ex = "p, q"),
  uniform     = list(label = "Uniform(0, θ)", par = "\\theta", ex = "1, 1")
)

# ps: parametre for hver variabel. Er n_txt givet (iid), er der n ens variable med parameteren ps[[1]]
solve_minmax <- function(family, par_txt, op = c("min", "max"), n_txt = "") {
  op <- match.arg(op)
  fam <- MINMAX_FAMILIES[[family]]
  if (is.null(fam)) stop("Ukendt fordeling.", call. = FALSE)
  ps <- par_list(par_txt)
  iid <- nzchar(trimws(n_txt %||% ""))
  if (iid) {
    if (length(ps) != 1) stop("Med n ens variable skrives kun én parameter, fx lambda.", call. = FALSE)
    nn <- par_item(n_txt)
    if (!nn$name && (nn$v < 1 || abs(nn$v - round(nn$v)) > 1e-9)) stop("n skal være et helt tal ≥ 1 (eller et navn som n).", call. = FALSE)
    ntex <- nn$tex
    k <- if (nn$name) NA else round(nn$v)
  } else {
    k <- length(ps); ntex <- as.character(k)
  }
  p1 <- ps[[1]]
  Xs <- if (iid) sprintf("X_1, \\dots, X_{%s}", ntex) else paste(sprintf("X_{%d}", seq_along(ps)), collapse = ", ")
  dist_tex <- function(p) sprintf("\\text{%s}(%s)", sub("\\(.*", "", fam$label), p$tex)
  if (iid) dists <- sprintf("X_i \\sim %s", dist_tex(p1))
  else dists <- paste(sprintf("X_{%d} \\sim %s", seq_along(ps), vapply(ps, dist_tex, "")), collapse = ",\\; ")
  steps <- list(step(sprintf("%s er uafhængige:", paste0("\\(", Xs, "\\)")), sprintf("%s, \\qquad Y = \\%s\\{%s\\}", dists, op, Xs)))
  answers <- list(); code <- character()
  # Produkt over variablene som TeX: ∏ med iid, ellers faktor for faktor
  prod_tex <- function(f) if (iid) sprintf(if (top_pm(f(p1))) "\\left(%s\\right)^{%s}" else "%s^{%s}", f(p1), ntex) else paste(vapply(ps, function(p) paren(f(p)), ""), collapse = " \\cdot ")
  num <- all_num(ps) && (!iid || !is.na(k))
  vals <- if (iid) rep(p1$v, if (is.na(k)) 1 else k) else pvals(ps)

  if (op == "min") {
    steps <- c(steps, list(step(sprintf("Minimum er større end \\(y\\), præcis når alle er større end \\(y\\). Hændelserne \\(\\{X_i > y\\}\\) er uafhængige %s, så sandsynligheden er et produkt:", sheet_ref("saetning_a2")),
                                sprintf("P(Y > y) = P(%s) = %s", if (iid) sprintf("X_1 > y, \\dots, X_{%s} > y", ntex) else paste(sprintf("X_{%d} > y", seq_along(ps)), collapse = ",\\ "),
                                        if (iid) sprintf("P(X_1 > y)^{%s}", ntex) else paste(sprintf("P(X_{%d} > y)", seq_along(ps)), collapse = " \\cdot ")))))
  } else {
    steps <- c(steps, list(step(sprintf("Maksimum er højst \\(y\\), præcis når alle er højst \\(y\\). Hændelserne \\(\\{X_i \\le y\\}\\) er uafhængige %s, så CDF'en er et produkt:", sheet_ref("saetning_a2")),
                                sprintf("F_Y(y) = P(%s) = %s", if (iid) sprintf("X_1 \\le y, \\dots, X_{%s} \\le y", ntex) else paste(sprintf("X_{%d} \\le y", seq_along(ps)), collapse = ",\\ "),
                                        if (iid) sprintf("F_{X_1}(y)^{%s}", ntex) else paste(sprintf("F_{X_{%d}}(y)", seq_along(ps)), collapse = " \\cdot ")))))
  }

  if (family == "exponential") {
    lam_sum <- if (iid) (if (p1$name || is.na(k)) sprintf("%s%s", ntex, p1$tex) else val_tex(k * p1$v)) else par_sum_tex(ps)
    if (op == "min") {
      steps <- c(steps, list(
        step(sprintf("For en eksponentialfordelt variabel er \\(P(X > y) = e^{-\\lambda y}\\) for \\(y \\ge 0\\) %s. Sæt ind, og brug \\(e^a e^b = e^{a + b}\\):", book_ref("exponential")),
             sprintf("P(Y > y) = %s = e^{-(%s)y}, \\quad y \\ge 0", prod_tex(function(p) sprintf("e^{-%sy}", ytimes(p))), lam_sum)),
        step("Det er halen af en eksponentialfordeling, så \\(Y\\) er eksponentialfordelt med summen af raterne:",
             sprintf("F_Y(y) = 1 - e^{-(%s)y}, \\quad Y \\sim \\text{Exponential}(%s), \\quad E[Y] = \\frac{1}{%s}", lam_sum, lam_sum, lam_sum))))
      answers <- c(answers, list(answer("Y", sprintf("\\text{Exponential}(%s)", lam_sum), rel = "\\sim"),
                                 answer("F_Y(y)", cases_tex(list(c(sprintf("1 - e^{-(%s)y}", lam_sum), "y \\ge 0"), c("0", "\\text{ellers}"))))))
      if (num) answers <- c(answers, list(answer("E[Y]", 1 / sum(vals))))
      else answers <- c(answers, list(answer("E[Y]", sprintf("\\frac{1}{%s}", lam_sum))))
    } else {
      Ft <- prod_tex(function(p) sprintf("1 - e^{-%sy}", ytimes(p)))
      steps <- c(steps, list(step(sprintf("For en eksponentialfordelt variabel er \\(F_X(y) = 1 - e^{-\\lambda y}\\) for \\(y \\ge 0\\) %s. Sæt ind:", book_ref("exponential")),
                                  sprintf("F_Y(y) = %s, \\quad y \\ge 0", Ft))))
      answers <- c(answers, list(answer("F_Y(y)", cases_tex(list(c(Ft, "y \\ge 0"), c("0", "\\text{ellers}"))))))
      if (num) {
        E <- integrate(function(y) 1 - vapply(y, function(t) prod(1 - exp(-vals * t)), 0), 0, Inf)$value
        steps <- c(steps, list(step("Middelværdien af en ikke-negativ variabel er \\(E[Y] = \\int_0^\\infty P(Y > y)\\,dy = \\int_0^\\infty (1 - F_Y(y))\\,dy\\):", tpl("E[Y] = `e`", e = E))))
        answers <- c(answers, list(answer("E[Y]", E, exact_tex = recognize_constant(E))))
      }
    }
  } else if (family == "geometric") {
    qs_tex <- prod_tex(function(p) sprintf("1 - %s", p$tex))
    if (op == "min") {
      r_tex <- sprintf("1 - %s", if (iid) sprintf("(1 - %s)^{%s}", p1$tex, ntex) else paste(vapply(ps, function(p) sprintf("(1 - %s)", p$tex), ""), collapse = ""))
      steps <- c(steps, list(
        step(sprintf("For \\(X \\sim \\text{Geometric}(p)\\) (antal forsøg) er \\(P(X > k) = (1 - p)^k\\) for \\(k = 0, 1, 2, \\dots\\) %s. Sæt ind:", book_ref("speciel_disk")),
             sprintf("P(Y > k) = %s = \\Big(%s\\Big)^k", prod_tex(function(p) sprintf("(1 - %s)^k", p$tex)), qs_tex)),
        step("Det er halen af en geometrisk fordeling med \\(1 - p_Y\\) lig produktet ovenfor:",
             sprintf("Y \\sim \\text{Geometric}(p_Y), \\qquad p_Y = %s", r_tex))))
      answers <- c(answers, list(answer("Y", sprintf("\\text{Geometric}(%s)", r_tex), rel = "\\sim")))
      if (num) { pY <- 1 - prod(1 - vals); answers <- c(answers, list(answer("p_Y", pY), answer("E[Y]", 1 / pY))) }
    } else {
      Ft <- prod_tex(function(p) sprintf("1 - (1 - %s)^k", p$tex))
      steps <- c(steps, list(step(sprintf("For \\(X \\sim \\text{Geometric}(p)\\) er \\(F_X(k) = 1 - (1 - p)^k\\) for \\(k = 1, 2, \\dots\\) %s:", book_ref("speciel_disk")),
                                  sprintf("F_Y(k) = %s, \\qquad P(Y = k) = F_Y(k) - F_Y(k - 1)", Ft))))
      answers <- c(answers, list(answer("F_Y(k)", Ft)))
      if (num) {
        ks <- 1:2000; FY <- vapply(ks, function(t) prod(1 - (1 - vals)^t), 0)
        E <- sum(1 - c(0, FY[-length(FY)]))
        answers <- c(answers, list(answer("E[Y]", E)))
      }
    }
  } else {
    if (op == "min") {
      Ft <- prod_tex(function(p) if (is_one(p)) "1 - y" else sprintf("1 - \\frac{y}{%s}", p$tex))
      steps <- c(steps, list(step(sprintf("For \\(X \\sim \\text{Uniform}(0, \\theta)\\) er \\(P(X > y) = 1 - y/\\theta\\) for \\(0 \\le y \\le \\theta\\) %s:", book_ref("uniform")),
                                  sprintf("P(Y > y) = %s, \\qquad F_Y(y) = 1 - %s", Ft, Ft))))
      answers <- c(answers, list(answer("F_Y(y)", sprintf("1 - %s", Ft))))
    } else {
      Ft <- prod_tex(function(p) if (is_one(p)) "y" else sprintf("\\frac{y}{%s}", p$tex))
      steps <- c(steps, list(step(sprintf("For \\(X \\sim \\text{Uniform}(0, \\theta)\\) er \\(F_X(y) = y/\\theta\\) for \\(0 \\le y \\le \\theta\\) %s:", book_ref("uniform")),
                                  sprintf("F_Y(y) = %s", Ft))))
      answers <- c(answers, list(answer("F_Y(y)", Ft)))
    }
    if (num) {
      th <- vals; hi <- if (op == "min") min(th) else max(th)
      Fy <- function(y) if (op == "min") 1 - prod(pmax(0, 1 - y / th)) else prod(pmin(1, y / th))
      E <- integrate(function(y) 1 - vapply(y, Fy, 0), 0, hi)$value
      steps <- c(steps, list(step("Middelværdien af en ikke-negativ variabel: \\(E[Y] = \\int_0^\\infty (1 - F_Y(y))\\,dy\\):", tpl("E[Y] = `e`", e = E))))
      answers <- c(answers, list(answer("E[Y]", E)))
    }
  }
  if (num) {
    r <- switch(family, exponential = sprintf("rexp(N, %s)", "rate"), geometric = "rgeom(N, p) + 1", uniform = "runif(N, 0, theta)")
    rr <- vapply(seq_along(vals), function(i) switch(family, exponential = sprintf("rexp(N, %s)", rnum(vals[i])),
                                                     geometric = sprintf("rgeom(N, %s) + 1", rnum(vals[i])), uniform = sprintf("runif(N, 0, %s)", rnum(vals[i]))), "")
    code <- c("set.seed(1); N <- 1e5   # kontrol ved simulering", sprintf("y <- p%s(%s)", op, paste(rr, collapse = ", ")), "mean(y)   # tæt på E[Y]")
  }
  res <- new_result(answers, steps, code = if (length(code)) code)
  res$main <- 0
  res
}

# Summer af uafhængige variable fra samme familie --------------------------------------------
SUM_FAMILIES <- list(
  poisson   = list(label = "Poisson(λ)", pars = "λ for hver", ex = "2, 3"),
  binomial  = list(label = "Binomial(n, p), samme p", pars = "n for hver", ex = "3, 5", extra = "p"),
  bernoulli = list(label = "Bernoulli(p), samme p", pars = "antal n", ex = "10", extra = "p"),
  gamma     = list(label = "Gamma(α, λ), samme λ", pars = "α for hver", ex = "1, 2", extra = "λ"),
  exponential = list(label = "Exponential(λ), samme λ", pars = "antal n", ex = "2", extra = "λ"),
  normal    = list(label = "Normal N(μ, σ²)", pars = "μ for hver", ex = "1, 2", extra2 = "σ² for hver"),
  geometric = list(label = "Geometric(p), samme p", pars = "antal n", ex = "3", extra = "p")
)

solve_sum <- function(family, par_txt, extra_txt = "", extra2_txt = "") {
  fam <- SUM_FAMILIES[[family]]
  ps <- par_list(par_txt)
  ex <- if (!is.null(fam$extra)) par_item(extra_txt)
  st <- par_sum_tex(ps)
  k <- length(ps)
  count_n <- family %in% c("bernoulli", "exponential", "geometric")
  if (count_n) {
    if (k != 1) stop("Skriv antallet n af led (ét tal eller et navn).", call. = FALSE)
    nn <- ps[[1]]; ntex <- nn$tex
  }
  Xs <- if (count_n) sprintf("X_1 + \\dots + X_{%s}", ntex) else paste(sprintf("X_{%d}", seq_len(k)), collapse = " + ")
  name <- sub("\\(.*", "", fam$label)
  dist1 <- switch(family,
    poisson = paste(sprintf("X_{%d} \\sim \\text{Poisson}(%s)", seq_len(k), vapply(ps, `[[`, "", "tex")), collapse = ",\\; "),
    binomial = paste(sprintf("X_{%d} \\sim \\text{Binomial}(%s, %s)", seq_len(k), vapply(ps, `[[`, "", "tex"), ex$tex), collapse = ",\\; "),
    gamma = paste(sprintf("X_{%d} \\sim \\text{Gamma}(%s, %s)", seq_len(k), vapply(ps, `[[`, "", "tex"), ex$tex), collapse = ",\\; "),
    normal = {
      s2 <- par_list(extra2_txt, "Varianserne")
      if (length(s2) != k) stop("Skriv én varians for hver variabel.", call. = FALSE)
      paste(sprintf("X_{%d} \\sim N(%s, %s)", seq_len(k), vapply(ps, `[[`, "", "tex"), vapply(s2, `[[`, "", "tex")), collapse = ",\\; ")
    },
    bernoulli = sprintf("X_i \\sim \\text{Bernoulli}(%s)", ex$tex),
    exponential = sprintf("X_i \\sim \\text{Exponential}(%s)", ex$tex),
    geometric = sprintf("X_i \\sim \\text{Geometric}(%s)", ex$tex))
  res_d <- switch(family,
    poisson = sprintf("\\text{Poisson}(%s)", st),
    binomial = sprintf("\\text{Binomial}(%s, %s)", st, ex$tex),
    bernoulli = sprintf("\\text{Binomial}(%s, %s)", ntex, ex$tex),
    gamma = sprintf("\\text{Gamma}(%s, %s)", st, ex$tex),
    exponential = sprintf("\\text{Gamma}(%s, %s)", ntex, ex$tex),
    normal = sprintf("N(%s,\\ %s)", st, par_sum_tex(s2)),
    geometric = sprintf("\\text{Pascal}(%s, %s)", ntex, ex$tex))
  why <- switch(family,
    poisson = sprintf("En sum af uafhængige Poisson-variable er Poisson med summen af parametrene %s.", book_ref("summer")),
    binomial = sprintf("En sum af uafhængige binomialfordelte med samme \\(p\\) er binomialfordelt: antal succeser i alle forsøg tilsammen %s.", book_ref("summer")),
    bernoulli = sprintf("\\(n\\) uafhængige Bernoulli-forsøg med samme \\(p\\): summen er antal succeser, altså binomialfordelt %s.", book_ref("summer")),
    gamma = sprintf("Gamma-variable med samme rate lægges sammen ved at lægge formparametrene sammen %s.", sheet_ref("saetning_b")),
    exponential = sprintf("\\(\\text{Exponential}(\\lambda) = \\text{Gamma}(1, \\lambda)\\), så summen af \\(n\\) uafhængige er \\(\\text{Gamma}(n, \\lambda)\\) %s.", sheet_ref("saetning_b")),
    normal = sprintf("En sum af uafhængige normalfordelte er normalfordelt, og middelværdier og varianser lægges sammen %s.", book_ref("summer")),
    geometric = sprintf("Summen af \\(n\\) uafhængige \\(\\text{Geometric}(p)\\) er antal forsøg til den \\(n\\)'te succes, altså \\(\\text{Pascal}(n, p)\\) %s.", book_ref("summer")))
  steps <- list(step("De uafhængige variable:", sprintf("%s, \\qquad S = %s", dist1, Xs)),
                step(why, sprintf("S \\sim %s", res_d)))
  answers <- list(answer("S", res_d, rel = "\\sim"))
  # E og Var, når alle parametre er tal
  vals <- pvals(ps); nums <- all_num(ps) && (is.null(ex) || !ex$name)
  if (nums) {
    e <- if (!is.null(ex)) ex$v
    ES <- switch(family, poisson = sum(vals), binomial = sum(vals) * e, bernoulli = vals * e, gamma = sum(vals) / e,
                 exponential = vals / e, normal = sum(vals), geometric = vals / e)
    VS <- switch(family, poisson = sum(vals), binomial = sum(vals) * e * (1 - e), bernoulli = vals * e * (1 - e), gamma = sum(vals) / e^2,
                 exponential = vals / e^2, normal = if (all_num(s2)) sum(pvals(s2)) else NA, geometric = vals * (1 - e) / e^2)
    steps <- c(steps, list(step(sprintf("Middelværdi og varians lægges sammen (uafhængige) %s:", book_ref("linearitet")),
                                tpl("E[S] = `e`, \\qquad \\operatorname{Var}(S) = `v`", e = ES, v = VS))))
    answers <- c(answers, list(answer("E[S]", ES), answer("\\operatorname{Var}(S)", VS)))
  }
  res <- new_result(answers, steps)
  res$main <- 0
  res
}

# Tilfældig sum V = Σ Yᵢ, hvor antallet af led er N (start i 1) eller N + 1 (start i 0) ------------
solve_random_sum <- function(N, Y, start = 1) {
  mom <- function(d) if (d$kind == "liste") c(sum(d$x * d$p), sum(d$x^2 * d$p) - sum(d$x * d$p)^2) else {
    s <- dist_spec(d$dist); c(s$mean(d$P), s$var(d$P))
  }
  mN <- mom(N); mY <- mom(Y)
  EK <- mN[1] + (start == 0); VK <- mN[2]
  EV <- EK * mY[1]; VV <- EK * mY[2] + VK * mY[1]^2
  nm <- function(d) if (d$kind == "liste") "\\text{egen liste}" else dist_name_tex(d$dist, d$P)
  K <- if (start == 0) "N + 1" else "N"
  steps <- list(
    step(sprintf("\\(V\\) er en sum med et tilfældigt antal led. Summen starter i \\(i = %d\\), så der er \\(%s\\) led. \\(N\\) og alle \\(Y_i\\) er uafhængige:", start, K),
         sprintf("V = \\sum_{i=%d}^{N} Y_i, \\qquad N \\sim %s, \\quad Y_i \\sim %s", start, nm(N), nm(Y))),
    step(sprintf("Betinget på antallet af led er \\(E[V \\mid N] = (%s)\\,E[Y]\\). Loven om total forventning %s:", K, book_ref("itereret")),
         tpl("E[V] = E[`k`]\\,E[Y] = `ek` \\cdot `ey` = `ev`", k = K, ek = EK, ey = mY[1], ev = EV)),
    step(sprintf("Loven om total varians %s, med \\(\\operatorname{Var}(V \\mid N) = (%s)\\operatorname{Var}(Y)\\):", book_ref("total_varians"), K),
         tpl("\\operatorname{Var}(V) = E[`k`]\\operatorname{Var}(Y) + \\operatorname{Var}(`k`)\\,(E[Y])^2 = `ek` \\cdot `vy` + `vk` \\cdot `ey`^2 = `vv`",
             k = K, ek = EK, vy = mY[2], vk = VK, ey = fmtp(mY[1]), vv = VV)))
  res <- new_result(list(answer("E[V]", EV), answer("\\operatorname{Var}(V)", VV)), steps)
  res$main <- 0
  res
}
