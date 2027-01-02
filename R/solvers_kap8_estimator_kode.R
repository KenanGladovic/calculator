# Kapitel 8: læsning af en estimator som i opgaven, og R-koden til bias, varians og MSE ----------------
#
# estim_read(): "(x1 + ... + x600)/1800" → "(S)/1800", som resten af koden regner med.
# estim_read_tex(): estimatoren som TeX til "Read as" under feltet.
# estim_code(): R-koden med parametrene som variable, samme udregning som i trinnene, og en simulering.

# Estimatoren med x1 + ... + xn skrevet som S (summen af alle) eller som en udskrevet delsum. n: tal eller bogstav.
# X1, X_1, Xbar og S^2 (stikprøvevariansen, som i noterne) kan også bruges. compact: en delsum bliver til SUM50 (til visning)
estim_read <- function(txt, n, compact = FALSE) {
  t <- trimws(norm_math(txt %||% ""))
  if (!nzchar(t)) return("")
  n_num <- suppressWarnings(as.numeric(n))
  t <- gsub("\\b[Xx]bar\\b|[Xx]\u0304", "xbar", t, perl = TRUE)
  t <- gsub("\\bX_?(\\d+|n)\\b|\\bx_(\\d+|n)\\b", "x\\1\\2", t, perl = TRUE)
  t <- gsub("\\bX\\b", "x", t, perl = TRUE)
  t <- gsub("\\bS\\s*\\^\\s*2\\b", "s2", t, perl = TRUE)
  re <- "x1((?:\\s*\\+\\s*x\\d+)*)\\s*\\+\\s*(?:\\.\\s*\\.\\s*\\.|\u2026|\u22ef)\\s*\\+\\s*x(\\d+|n)\\b"
  repeat {
    m <- regexpr(re, t, perl = TRUE)
    if (m < 0) break
    st <- attr(m, "capture.start"); ln <- attr(m, "capture.length")
    mid <- substr(t, st[1], st[1] + ln[1] - 1); last <- substr(t, st[2], st[2] + ln[2] - 1)
    before <- substr(t, 1, m - 1); after <- substr(t, m + attr(m, "match.length"), nchar(t))
    if (grepl("[*/^-]\\s*$", before) || grepl("^\\s*[*/^]", after)) {
      stop("The estimator: put brackets around the sum, e.g. (x1 + ... + xn)/n.", call. = FALSE)
    }
    ids <- as.numeric(regmatches(mid, gregexpr("\\d+", mid))[[1]])
    if (!identical(ids, seq_along(ids) + 1)) {
      stop("The estimator: the dots must count one at a time, e.g. x1 + x2 + ... + xn. Write other sums in full.", call. = FALSE)
    }
    all_n <- last == "n" || identical(as.numeric(last), n_num)
    if (!all_n && is.na(n_num)) stop("The estimator: with n as a letter, the sum must end in xn: (x1 + ... + xn)/n.", call. = FALSE)
    if (!all_n && as.numeric(last) > n_num) {
      stop(sprintf("The estimator: there are only n = %s observations, so the last one is x%s.", n, n), call. = FALSE)
    }
    new <- if (all_n) "S" else if (compact) paste0("SUM", last) else paste0("x", seq_len(as.integer(last)), collapse = " + ")
    t <- paste0(before, new, after)
  }
  t
}

# sum(x) og mean(x) er S og xbar. Bruges for fordelinger, der ikke regnes som en tæthed
estim_plain_sums <- function(t) gsub("\\bmean\\(\\s*x\\s*\\)", "xbar", gsub("\\bsum\\(\\s*x\\s*\\)", "S", t, perl = TRUE), perl = TRUE)

# Estimatoren, som siden har læst den, eller NULL når den ikke kan læses (fejlen vises i resultatet)
estim_read_tex <- function(txt, n, dist) {
  tryCatch({
    t <- estim_read(txt, n, compact = TRUE)
    if (!nzchar(t)) return(NULL)
    n_sym <- !grepl("^[0-9]", n)
    if (est_uses_mean(t) && dist %in% c("uniform", "exp_mean", "unif_ab", "custom")) {
      return(est_mean_parse(t, n_sym, if (n_sym) quote(n) else as.numeric(n))$T_tex)
    }
    s <- est_show(estim_plain_sums(t))
    s <- gsub("\\\\sum X_i", sprintf("\\\\sum_{i=1}^{%s} X_i", if (n_sym) "n" else n), s)
    s <- gsub("SUM(\\d+)", "\\\\sum_{i=1}^{\\1} X_i", s, perl = TRUE)
    gsub("(?<![A-Za-z])x(?:_\\{(\\d+)\\}|_?(\\d+))", " X_{\\1\\2}", s, perl = TRUE)
  }, error = function(e) NULL)
}

# R-kode ---------------------------------------------------------------------------------------
# En kodelinje med kommentaren i en fast kolonne
code_line <- function(line, comment, width = 34) sprintf("%-*s # %s", as.integer(width) - 1L, line, comment)

# Eksempelværdier for parametrene og én stikprøve med n observationer
ESTIM_CODE <- list(
  values = c(lambda = 2, p = 0.4, mu = 1, sigma = 2, theta = 2),
  sample = c(poisson = "rpois(n, lambda)", bernoulli = "rbinom(n, size = 1, prob = p)", binomial = "rbinom(n, size = m, prob = p)",
             normal = "rnorm(n, mean = mu, sd = sigma)", exp_mean = "rexp(n, rate = 1/theta)", uniform = "runif(n, min = 0, max = theta)")
)

# Det, der estimeres, som R-kode. Har det flere led, får det parentes, fordi det trækkes fra
paren_code <- function(e) if (is_fn(e, "+") || is_fn(e, "-")) paste0("(", deparse1(e), ")") else deparse1(e)

# Et tal eller et udtryk i n som kode. "" når det er neutralt (1 som faktor, 0 som led)
code_const <- function(q, neutral) {
  v <- vapply(c(3, 7, 12), function(nn) as.numeric(eval(q, list2env(list(n = nn), parent = baseenv()))), 0)
  if (any(abs(v - v[1]) > 1e-12)) return(paste0("(", deparse1(q), ")"))
  if (abs(v[1] - neutral) < 1e-12) "" else if (v[1] < 0 || grepl("/", rnum_code(v[1]))) paste0("(", rnum_code(v[1]), ")") else rnum_code(v[1])
}

# E, B, V og MSE for T = k·X̄ + c ud fra EX og VX
code_linear <- function(k, c0, th, s, ex = "EX", vx = "VX") {
  kt <- code_const(k, 1); ct <- code_const(c0, 0)
  c(code_line(sprintf("E%s <- %s%s%s", s, if (nzchar(kt)) paste0(kt, " * ") else "", ex, if (nzchar(ct)) paste(" +", ct) else ""), "expected value"),
    code_line(sprintf("B%s <- E%s - %s", s, s, th), "bias"),
    code_line(sprintf("V%s <- %s%s / n", s, if (nzchar(kt)) paste0(kt, "^2 * ") else "", vx), "variance"),
    code_line(sprintf("MSE%s <- V%s + B%s^2", s, s, s), "mean squared error"))
}

# Σ aᵢXᵢ + c med koefficienterne fra estimator_coefs
code_coefs <- function(cf, th, s) {
  r <- rle(signif(cf$a, 13)); fr <- vapply(r$values, rnum_code, "")
  a <- if (length(fr) == 1) sprintf("rep(%s, n)", fr)
       else if (length(cf$a) > 8 && length(fr) < length(cf$a)) sprintf("rep(c(%s), times = c(%s))", paste(fr, collapse = ", "), paste(r$lengths, collapse = ", "))
       else sprintf("c(%s)", paste(vapply(cf$a, rnum_code, ""), collapse = ", "))
  ct <- if (abs(cf$c) > 1e-15) paste(" +", rnum_code(cf$c)) else ""
  list(lines = c(code_line(sprintf("a%s <- %s", s, a), "the numbers in front of X1, ..., Xn"),
                 code_line(sprintf("E%s <- sum(a%s) * EX%s", s, s, ct), "expected value"),
                 code_line(sprintf("B%s <- E%s - %s", s, s, th), "bias"),
                 code_line(sprintf("V%s <- sum(a%s^2) * VX", s, s), "variance"),
                 code_line(sprintf("MSE%s <- V%s + B%s^2", s, s, s), "mean squared error")),
       sim = sprintf("sum(a%s * X)%s", s, ct))
}

# Estimatoren i xbar, xbar² og s2 (koefficienterne fra solve_estimator_sym som udtryk i n)
code_sym <- function(co, linear, th, s) {
  if (linear) return(code_linear(co$c1, co$c0, th, s))
  led <- function(q, t) { k <- code_const(q, 1); if (code_const(q, 0) == "") NULL else if (nzchar(k)) paste(k, "*", t) else t }
  c0 <- code_const(co$c0, 0)
  sum <- paste(c(led(co$c1, "EX"), led(co$c2, "(VX/n + EX^2)"), led(co$c3, "VX"), if (nzchar(c0)) c0), collapse = " + ")
  c(code_line(sprintf("E%s <- %s", s, sum), "expected value"), code_line(sprintf("B%s <- E%s - %s", s, s, th), "bias"))
}

# Estimatoren regnet på en stikprøve X
code_on_sample <- function(txt) {
  e <- do.call(substitute, list(str2lang(txt), list(S = quote(sum(X)), xbar = quote(mean(X)), s2 = quote(var(X)))))
  deparse1(e)
}

# Hele koden for en standardfordeling. parts: list(lines, sim) pr. estimator, th: det, der estimeres, som R-kode
estim_code <- function(dist, n, m, th, parts) {
  Sy <- ESTIM_SYM[[dist]]
  pars <- ESTIM_CODE$values[Sy$par]
  s <- if (length(parts) > 1) as.character(seq_along(parts)) else ""
  n_sym <- is.na(suppressWarnings(as.numeric(n)))
  c(if (n_sym) code_line("n <- 10", "example value") else sprintf("n <- %s", rnum(as.numeric(n))),
    if (dist == "binomial") sprintf("m <- %s", rnum(m)),
    code_line(sprintf("%s <- %s", names(pars), rnum(pars)), "example value, the formulas hold for all"),
    code_line(sprintf("EX <- %s", deparse1(Sy$M)), "E[X1]"),
    code_line(sprintf("VX <- %s", deparse1(Sy$V)), "Var(X1)"),
    unlist(lapply(parts, `[[`, "lines")),
    estim_code_show(parts, s),
    "# Check by simulation",
    unlist(lapply(seq_along(parts), function(j) c(
      sprintf("est%s <- replicate(10000, {", s[j]), sprintf("  X <- %s", ESTIM_CODE$sample[[dist]]), sprintf("  %s", parts[[j]]$sim), "})",
      code_line(sprintf("mean(est%s) - %s", s[j], th), "close to the bias"),
      code_line(sprintf("mean((est%s - %s)^2)", s[j], th), "close to the MSE")))))
}

# Linjen, der skriver resultaterne ud: c(B, V, MSE), eller kun B når variansen ikke er regnet
estim_code_show <- function(parts, s) {
  vapply(seq_along(parts), function(j) {
    if (any(startsWith(parts[[j]]$lines, "MSE"))) sprintf("c(B%s, V%s, MSE%s)", s[j], s[j], s[j]) else sprintf("B%s", s[j])
  }, "")
}
