# Kapitel 8: maksimum likelihood (MLE) -----------------------------------------------------------
#
# solve_mle(): MLE for standardfordelinger (lukkede formler) eller en egen tæthed/PMF med
# parameteren theta. For en egen tæthed vises fremgangsmåden: L(θ), ℓ(θ), ℓ′(θ) = 0, θ̂ og ℓ″(θ).

# MLE ------------------------------------------------------------------------------------------
MLE_CLOSED <- list(
  bernoulli = list(label = "Bernoulli(p)", par = "p", est = function(x) mean(x), tex = "\\hat p = \\bar x",
                   l = "\\ell(p) = \\sum x_i \\ln p + \\left(n - \\sum x_i\\right)\\ln(1 - p)"),
  binomial = list(label = "Binomial(m, p), m known", par = "p", est = function(x, m) mean(x) / m, tex = "\\hat p = \\frac{\\bar x}{m}", l = "\\ell(p) = \\text{const} + \\sum x_i \\ln p + \\left(nm - \\sum x_i\\right)\\ln(1 - p)"),
  poisson = list(label = "Poisson(λ)", par = "\\lambda", est = function(x) mean(x), tex = "\\hat\\lambda = \\bar x",
                 l = "\\ell(\\lambda) = -n\\lambda + \\sum x_i \\ln\\lambda - \\sum \\ln(x_i!)"),
  geometric = list(label = "Geometric(p)", par = "p", est = function(x) 1 / mean(x), tex = "\\hat p = \\frac{1}{\\bar x}", l = "\\ell(p) = n\\ln p + \\left(\\sum x_i - n\\right)\\ln(1 - p)"),
  exponential = list(label = "Exponential(λ)", par = "\\lambda", est = function(x) 1 / mean(x), tex = "\\hat\\lambda = \\frac{1}{\\bar x}", l = "\\ell(\\lambda) = n\\ln\\lambda - \\lambda\\sum x_i"),
  normal = list(label = "Normal N(μ, σ²)", par = "\\mu, \\sigma^2", est = NULL,
                tex = "\\hat\\mu = \\bar x, \\quad \\hat\\sigma^2 = \\frac{1}{n}\\sum (x_i - \\bar x)^2",
                l = "\\ell(\\mu, \\sigma^2) = -\\frac{n}{2}\\ln(2\\pi\\sigma^2) - \\frac{1}{2\\sigma^2}\\sum (x_i - \\mu)^2"),
  uniform = list(label = "Uniform(0, θ)", par = "\\theta", est = function(x) max(x), tex = "\\hat\\theta = \\max\\{x_1, \\dots, x_n\\}", l = "L(\\theta) = \\theta^{-n} \\text{ for } \\theta \\ge \\max x_i, \\text{ otherwise } 0")
)

# ln f skrevet ud med logaritmereglerne, som i hånden: ln(ab) = ln a + ln b, ln(a/b) = ln a − ln b,
# ln(a^b) = b ln a og ln(e^u) = u. Så bliver ℓ'(θ) pæn, fx 1/(θ + 1) + ln x
log_expand <- function(e) {
  e <- strip_paren(e)
  # Uden theta skrives logaritmen ikke ud (ln √(2π) og ln(x!) bliver stående)
  if (!"theta" %in% all.vars(e)) return(call("log", e))
  if (is_fn(e, "*")) return(call("+", log_expand(e[[2]]), log_expand(e[[3]])))
  if (is_fn(e, "/")) return(call("-", log_expand(e[[2]]), log_expand(e[[3]])))
  if (is_fn(e, "^")) return(call("*", e[[3]], log_expand(e[[2]])))
  if (is_fn(e, "exp")) return(e[[2]])
  if (is_fn(e, "sqrt")) return(call("*", 0.5, log_expand(e[[2]])))
  call("log", e)
}

# Fjern led som 0 og faktorer 1 efter D(), fx 0 + 1/(theta + 1) + log(x) * 1
simplify_d <- function(e) {
  if (!is.call(e)) return(e)
  e[-1] <- lapply(as.list(e)[-1], simplify_d)
  isn <- function(z, v) is.numeric(z) && length(z) == 1 && z == v
  if (is_fn(e, "+") && length(e) == 3) { if (isn(e[[2]], 0)) return(e[[3]]); if (isn(e[[3]], 0)) return(e[[2]]) }
  if (is_fn(e, "-") && length(e) == 3 && isn(e[[3]], 0)) return(e[[2]])
  if (is_fn(e, "-") && length(e) == 3 && isn(e[[2]], 0)) return(call("-", e[[3]]))
  # 1/(-a) = -1/a
  if (is_fn(e, "/") && is_fn(strip_paren(e[[3]]), "-") && length(strip_paren(e[[3]])) == 2) return(call("-", call("/", e[[2]], strip_paren(e[[3]])[[2]])))
  if (is_fn(e, "*")) { if (isn(e[[2]], 1)) return(e[[3]]); if (isn(e[[3]], 1)) return(e[[2]]); if (isn(e[[2]], 0) || isn(e[[3]], 0)) return(0) }
  if (is_fn(e, "(") && !is.call(e[[2]])) return(e[[2]])
  e
}

# ℓ(θ) = Σᵢ ln f(xᵢ; θ) samlet over observationerne, som i hånden: et led uden x bliver n · leddet,
# og et led "noget i θ · noget i x" bliver "noget i θ · Σ noget i xᵢ". Summerne får symbolerne
# SUM1, SUM2, … med deres TeX og værdi. Giver NULL, hvis θ og x ikke kan skilles ad i et led.
mle_aggregate <- function(lf, x) {
  terms <- list()
  flat <- function(e) {
    e <- strip_paren(e)
    if (is_fn(e, "*")) return(c(flat(e[[2]]), flat(e[[3]])))
    if (is_fn(e, "/")) return(c(flat(e[[2]]), list(call("/", 1, call("(", e[[3]])))))
    list(e)
  }
  prodl <- function(fs) if (!length(fs)) 1 else Reduce(function(a, b) call("*", a, b), fs)
  mixed <- function(f) all(c("x", "theta") %in% all.vars(f))
  # En faktor (u ± v)² med både x og θ ganges ud: u² ± 2uv + v² (fx (x − θ)² i en normalfordeling)
  square_out <- function(f) {
    f <- strip_paren(f)
    if (!is_fn(f, "^") || !identical(f[[3]], 2) || !mixed(f)) return(f)
    b <- strip_paren(f[[2]])
    if (!(is_fn(b, "+") || is_fn(b, "-")) || length(b) != 3) return(f)
    u <- b[[2]]; v <- b[[3]]
    call("+", call(as.character(b[[1]]), call("^", u, 2), call("*", call("*", 2, u), v)), call("^", v, 2))
  }
  add_terms <- function(e, s) {
    e <- strip_paren(e)
    if (is_fn(e, "+") && length(e) == 3) { add_terms(e[[2]], s); add_terms(e[[3]], s); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 3) { add_terms(e[[2]], s); add_terms(e[[3]], -s); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 2) { add_terms(e[[2]], -s); return(invisible()) }
    add_factors(flat(e), s, spread = FALSE)
  }
  # Et produkt med en sum, der blander x og θ, ganges ind i parentesen, så leddene kan skilles ad.
  # spread = TRUE markerer led, der er opstået ved at gange ud: deres talfaktorer samles bagefter
  add_factors <- function(fs, s, spread) {
    for (k in seq_along(fs)) {
      g <- square_out(fs[[k]])
      if (mixed(g) && (is_fn(g, "+") || is_fn(g, "-"))) {
        rest <- fs[-k]
        part <- function(a, sg) {
          a <- strip_paren(a)
          if (is_fn(a, "+") && length(a) == 3) { part(a[[2]], sg); part(a[[3]], sg) }
          else if (is_fn(a, "-") && length(a) == 3) { part(a[[2]], sg); part(a[[3]], -sg) }
          else if (is_fn(a, "-") && length(a) == 2) part(a[[2]], -sg)
          else add_factors(c(flat(a), rest), s * sg, spread = TRUE)
        }
        part(g, 1)
        return(invisible())
      }
    }
    terms[[length(terms) + 1]] <<- list(s = s, fs = fs, spread = spread)
  }
  add_terms(lf, 1)
  sums <- list(); out <- list()
  for (t in terms) {
    fs <- t$fs
    # Fortegn inde i en faktor (fx -x^2) flyttes ud foran leddet
    for (k in seq_along(fs)) {
      while (is_fn(fs[[k]], "-") && length(fs[[k]]) == 2) { t$s <- -t$s; fs[[k]] <- strip_paren(fs[[k]][[2]]) }
    }
    if (t$spread) {
      # Talfaktorerne ganges sammen (2 · ½ = 1), så leddet står som i hånden
      isnum <- vapply(fs, function(f) !length(all.vars(f)), logical(1))
      k <- prod(vapply(fs[isnum], function(f) as.numeric(eval(f, baseenv())), 0))
      if (k < 0) { t$s <- -t$s; k <- -k }
      fs <- c(if (abs(k - 1) > 1e-12) list(num_expr(k)), fs[!isnum])
    }
    hx <- vapply(fs, function(f) "x" %in% all.vars(f), logical(1))
    xp <- fs[hx]; tp <- fs[!hx]
    if (length(xp) && any(vapply(xp, function(f) "theta" %in% all.vars(f), logical(1)))) return(NULL)
    if (!length(xp)) { coef <- quote(n); ctex <- "n" } else {
      xe <- prodl(xp); key <- deparse1(xe)
      if (is.null(sums[[key]])) {
        sym <- sprintf("SUM%d", length(sums) + 1)
        xt <- to_tex(do.call(substitute, list(xe, list(x = as.symbol("x_i")))))
        xt <- sub("^\\\\ln\\\\left\\(x_i\\\\right\\)$", "\\\\ln x_i", xt)
        if (top_pm(xt)) xt <- sprintf("\\left(%s\\right)", xt)   # Σ(x_i − 1), ikke Σ x_i − 1
        val <- sum(vapply(x, function(xi) as.numeric(eval(xe, list2env(list(x = xi), parent = baseenv()))), 0))
        sums[[key]] <- list(sym = sym, tex = sprintf("\\sum_{i=1}^{n} %s", xt), val = val, e = xe)
      }
      coef <- as.symbol(sums[[key]]$sym); ctex <- sums[[key]]$tex
    }
    out[[length(out) + 1]] <- list(s = t$s, coef = coef, ctex = ctex, tp = if (length(tp)) prodl(tp) else NULL)
  }
  # ℓ som R-udtryk (i theta, n og SUMk) og som TeX
  expr <- NULL; tex <- ""
  for (o in out) {
    term <- if (is.null(o$tp)) o$coef else call("*", o$coef, call("(", o$tp))
    expr <- if (is.null(expr)) (if (o$s > 0) term else call("-", term)) else call(if (o$s > 0) "+" else "-", expr, term)
    tt <- mle_term_tex(o)
    tex <- if (!nzchar(tex)) paste0(if (o$s < 0) "-" else "", tt) else paste(tex, if (o$s > 0) "+" else "-", tt)
  }
  list(expr = expr, tex = tex, sums = sums, terms = out)
}

# Ét led i ℓ som TeX uden fortegn: n står foran (n ln θ); en sum står bagved
# (θ Σ ln x_i, (θ − 1) Σ ln x_i, \frac{1}{2θ²} Σ x_i²)
mle_term_tex <- function(o) {
  if (is.null(o$tp)) return(o$ctex)
  tpt <- to_tex(o$tp)
  tpt <- gsub("\\\\ln\\\\left\\(\\\\theta\\\\right\\)", "\\\\ln\\\\theta", tpt)
  tpt <- gsub("\\\\frac\\{1\\}\\{\\\\left\\(([^()]*)\\\\right\\)\\}", "\\\\frac{1}{\\1}", tpt, perl = TRUE)
  if (is_fn(strip_paren(o$tp), "+") || is_fn(strip_paren(o$tp), "-")) sprintf("\\left(%s\\right) %s", tpt, o$ctex)
  else if (o$ctex == "n") sprintf("n\\,%s", tpt) else sprintf("%s %s", tpt, o$ctex)
}

# L(θ) for et generelt n, samlet som i hånden. Hvert led i ℓ bliver en faktor i L:
# ln θ · Σ xᵢ → θ^{Σ xᵢ}, n ln θ → θⁿ, (θ − 1) Σ ln xᵢ → ∏ xᵢ^{θ − 1}, −Σ ln(xᵢ!) → 1/∏ xᵢ!,
# og resten (fx −nθ) samles i eksponenten af e
mle_L_general_tex <- function(agg) {
  num <- character(); den <- character(); expo <- character()
  xi <- function(e) to_tex(do.call(substitute, list(e, list(x = as.symbol("x_i")))))
  wrap <- function(t, e) if (is.symbol(e) || is.numeric(e) || is_fn(e, "factorial")) t else sprintf("\\left(%s\\right)", t)
  for (o in agg$terms) {
    sm <- if (identical(o$coef, quote(n))) NULL else agg$sums[[which(vapply(agg$sums, `[[`, "", "sym") == as.character(o$coef))]]
    tp <- if (is.null(o$tp)) NULL else strip_paren(o$tp)
    h <- if (!is.null(sm)) strip_paren(sm$e) else NULL
    put <- function(t) if (o$s > 0) num <<- c(num, t) else den <<- c(den, t)
    if (is.null(tp)) {
      # ± Σ h(xᵢ): med h = ln u er det ln ∏ u(xᵢ)
      if (is_fn(h, "log")) put(sprintf("\\prod_{i=1}^{n} %s", wrap(xi(h[[2]]), h[[2]])))
      else expo <- c(expo, paste0(if (o$s < 0) "-" else if (length(expo)) "+" else "", o$ctex))
    } else if (is_fn(tp, "log")) {
      # ln g · (n eller Σ h) = ln g^{n eller Σ h}
      g <- tp[[2]]
      put(sprintf("%s^{%s}", wrap(to_tex(g), g), o$ctex))
    } else if (!is.null(h) && is_fn(h, "log") && "theta" %in% all.vars(tp)) {
      # (udtryk i θ) · Σ ln u(xᵢ) = ln ∏ u(xᵢ)^{udtryk i θ}
      ex <- to_tex(tp)
      if (o$s < 0) ex <- if (is_fn(tp, "+") || is_fn(tp, "-")) sprintf("-\\left(%s\\right)", ex) else paste0("-", ex)
      num <- c(num, sprintf("\\prod_{i=1}^{n} %s^{%s}", wrap(xi(h[[2]]), h[[2]]), ex))
    } else {
      expo <- c(expo, paste0(if (o$s < 0) "-" else if (length(expo)) "+" else "", mle_term_tex(o)))
    }
  }
  top <- c(num, if (length(expo)) sprintf("e^{%s}", paste(expo, collapse = " ")))
  tt <- if (length(top)) paste(top, collapse = " \\cdot ") else "1"
  if (length(den)) sprintf("\\frac{%s}{%s}", tt, paste(den, collapse = " \\cdot ")) else tt
}

# Erstat SUMk med deres TeX (efter ms_tex eller to_tex)
mle_sum_tex <- function(t, sums) {
  # Summen binder stærkere end gange, så den skal ikke i parentes. En overflødig parentes om
  # SUMk fra ms_tex (fx \frac{\left(SUM1\right)}{n}) fjernes først
  for (s in sums) t <- gsub(sprintf("\\left(%s\\right)", s$sym), s$sym, t, fixed = TRUE)
  for (s in rev(sums)) t <- gsub(s$sym, s$tex, t, fixed = TRUE)
  t
}

# Udtryk i theta som TeX. (A)^{-1} skrives som brøk
mle_ms_tex <- function(e) {
  t <- tryCatch(with_var("theta", ms_tex(ms_of(e, function(z) NA))), error = function(err) to_tex(e))
  t <- gsub("([A-Za-z0-9}]+) \\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{\\1}{\\2}", t, perl = TRUE)
  t <- gsub("\\\\left\\(([^()]*)\\\\right\\)\\^\\{-1\\}", "\\\\frac{1}{\\1}", t, perl = TRUE)
  t <- gsub("-\\\\theta \\+ 1", "1 - \\\\theta", t)
  t
}

# ℓ'(θ) = a θ^p + b θ^q = 0 (to led med hver sin potens af θ) giver θ^(p − q) = −b/a.
# Fx n/θ − Σx²/θ³ = 0 ⇒ θ = √(Σx²/n). Giver et udtryk for θ eller NULL
mle_two_power <- function(dg) {
  ms <- tryCatch(with_var("theta", ms_of(dg, function(z) NA)), error = function(e) NULL)
  if (is.null(ms) || length(ms) != 2) return(NULL)
  split <- lapply(ms, function(m) {
    p <- 0; rest <- m$f
    for (nm in names(m$f)) {
      fc <- m$f[[nm]]
      if (!is.null(fc$base) && identical(fc$base, as.symbol("theta")) && slin_is_const(fc[["e"]])) { p <- slin_c(fc[["e"]]); rest[[nm]] <- NULL }
      else if (is.null(fc$base) || "theta" %in% all.vars(fc$base)) return(NULL)
    }
    list(p = p, rest = with_var("theta", mono_expr(mono(m$k, rest))))
  })
  if (any(vapply(split, is.null, logical(1)))) return(NULL)
  if (split[[1]]$p < split[[2]]$p) split <- rev(split)   # så p − q > 0 og θ = (−b/a)^(1/(p − q))
  d <- split[[1]]$p - split[[2]]$p
  if (abs(d) < 1e-12) return(NULL)
  ratio <- call("/", call("-", split[[2]]$rest), call("(", split[[1]]$rest))
  ratio <- tryCatch(with_var("theta", ms_expr(ms_of(ratio, function(z) NA))), error = function(e) ratio)
  if (abs(d - 1) < 1e-12) return(ratio)
  pretty_bound(call("^", call("(", ratio), 1 / d))
}

# ℓ'(θ) = a/θ + c/(1 − θ) = 0 (fx Geometric og Bernoulli) ⇒ a(1 − θ) = −cθ ⇒ θ = a/(a − c).
# Giver et udtryk for θ eller NULL
mle_odds <- function(dg) {
  terms <- list()
  add <- function(e, s) {
    e <- strip_paren(e)
    if (is_fn(e, "+") && length(e) == 3) { add(e[[2]], s); add(e[[3]], s); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 3) { add(e[[2]], s); add(e[[3]], -s); return(invisible()) }
    if (is_fn(e, "-") && length(e) == 2) { add(e[[2]], -s); return(invisible()) }
    terms[[length(terms) + 1]] <<- list(s = s, e = e)
  }
  add(dg, 1)
  if (length(terms) != 2) return(NULL)
  a <- NULL; c <- NULL
  for (t in terms) {
    e <- t$e
    # n * (1/theta) som n/theta
    if (is_fn(e, "*") && is_fn(strip_paren(e[[3]]), "/") && identical(strip_paren(e[[3]])[[2]], 1)) e <- call("/", e[[2]], strip_paren(e[[3]])[[3]])
    if (!is_fn(e, "/")) return(NULL)
    num <- e[[2]]; den <- strip_paren(e[[3]])
    if ("theta" %in% all.vars(num)) return(NULL)
    sg <- function(z) if (t$s > 0) z else call("-", z)
    if (identical(den, quote(theta))) a <- sg(num)
    else if (identical(den, quote(1 - theta))) c <- sg(num)
    else return(NULL)
  }
  if (is.null(a) || is.null(c)) return(NULL)
  call("/", a, call("(", call("-", a, call("(", c))))
}

# L(θ) for de konkrete data: c·ln g(θ) bliver g(θ)^c, resten står i eksponenten af e
mle_L_tex <- function(agg, n) {
  vals <- lapply(agg$terms, function(o) o$s * (if (identical(o$coef, quote(n))) n else agg$sums[[which(vapply(agg$sums, `[[`, "", "sym") == as.character(o$coef))]]$val))
  pows <- character(); expo <- NULL; const <- 0
  for (k in seq_along(agg$terms)) {
    tp <- agg$terms[[k]]$tp; c <- vals[[k]]
    if (is.null(tp)) { const <- const + c; next }
    tp <- strip_paren(tp)
    if (is_fn(tp, "log") && "theta" %in% all.vars(tp)) {
      g <- tp[[2]]; gt <- to_tex(g)
      base <- if (is.symbol(g)) gt else sprintf("\\left(%s\\right)", gt)
      pows <- c(pows, if (abs(c - 1) < 1e-12) base else sprintf("%s^{%s}", base, val_tex(c)))
    } else if (!"theta" %in% all.vars(tp)) {
      const <- const + c * eval(tp, baseenv())
    } else {
      term <- call("*", c, call("(", tp))
      expo <- if (is.null(expo)) term else call("+", expo, term)
    }
  }
  # Konstanten foran: et meget lille eller stort tal skrives som e^{…} (ellers ville det stå som 0)
  ec <- exp(const)
  parts <- c(if (abs(const) > 1e-12) (if (ec < 1e-4 || ec > 1e6) sprintf("e^{%s}", fmt(const)) else recognize_constant(ec) %||% fmt(ec)), pows,
             if (!is.null(expo)) sprintf("e^{%s}", mle_ms_tex(expo)))
  if (!length(parts)) "1" else paste(parts, collapse = " \\cdot ")
}

# Numerisk maksimum, ℓ samlet over observationerne og θ isoleret, for data x.
# err: "" (ok), "na" (ℓ er ikke endelig nogen steder) eller "edge" (maksimum ved kanten)
mle_custom_core <- function(fl, lf, x, th_lo, th_hi) {
  ell <- function(t) vapply(t, function(t1) sum(log(vapply(x, function(xi) as.numeric(eval(fl, list2env(list(x = xi, theta = t1), parent = baseenv()))), 0))), 0)
  g <- seq(th_lo, th_hi, length.out = 2001)
  lv <- suppressWarnings(ell(g)); lv[!is.finite(lv)] <- NA
  out <- list(x = x, g = g, lv = lv, err = "", agg = NULL, dg = NULL, ht = NULL, v = NULL, th = NA)
  if (all(is.na(lv))) { out$err <- "na"; return(out) }
  i <- which.max(lv)
  o <- optimize(function(t) { v <- suppressWarnings(ell(t)); if (is.finite(v)) v else -1e300 }, c(g[max(1, i - 2)], g[min(length(g), i + 2)]), maximum = TRUE, tol = 1e-12)
  out$th <- th <- o$maximum
  if (i == 1 || i == length(g)) out$err <- "edge"
  agg <- tryCatch(mle_aggregate(lf, x), error = function(e) NULL)
  out$agg <- agg
  if (is.null(agg)) return(out)
  n <- length(x)
  data_sub <- function(e) do.call(substitute, list(e, c(list(n = n), setNames(lapply(agg$sums, `[[`, "val"), vapply(agg$sums, `[[`, "", "sym")))))
  dg <- tryCatch(simplify_d(D(agg$expr, "theta")), error = function(e) NULL)
  out$dg <- dg
  if (is.null(dg) || out$err != "") return(out)
  cands <- tryCatch(sym_inverse(dg, "theta", start = 0), error = function(e) list())
  tp <- tryCatch(mle_two_power(dg), error = function(e) NULL)
  if (!is.null(tp)) cands <- c(cands, list(list(h = tp)))
  od <- tryCatch(mle_odds(dg), error = function(e) NULL)
  if (!is.null(od)) cands <- c(cands, list(list(h = od)))
  for (cd in cands) {
    v <- tryCatch(as.numeric(eval(data_sub(cd$h), baseenv())), error = function(e) NA)
    if (is.finite(v) && abs(v - th) < 1e-6 * max(1, abs(th))) {
      ht <- if (is_fn(cd$h, "sqrt")) sprintf("\\sqrt{%s}", mle_sum_tex(mle_ms_tex(cd$h[[2]]), agg$sums)) else mle_sum_tex(mle_ms_tex(cd$h), agg$sums)
      # Kendte former skrives også med stikprøvegennemsnittet
      ht <- switch(ht, "\\frac{\\sum_{i=1}^{n} x_i}{n}" = paste(ht, "= \\bar x"),
                   "\\frac{n}{\\sum_{i=1}^{n} x_i}" = paste(ht, "= \\frac{1}{\\bar x}"),
                   "\\frac{n}{n + \\sum_{i=1}^{n} \\left(x_i - 1\\right)}" = paste(ht,
                       "= \\frac{n}{\\sum_{i=1}^{n} x_i} = \\frac{1}{\\bar x}"), ht)
      out$ht <- ht
      out$v <- v
      break
    }
  }
  out
}

# E[X̄] ved linearitet med n indsat: (1/n)(E[X_1] + ... + E[X_n]) = (1/n) · n·mu = mu (kun E[X_1] for n = 1)
mle_lin_tex <- function(n, mu) {
  if (n == 1) return(sprintf("E[X_1] = %s", mu))
  ex <- if (n == 2) "E[X_1] + E[X_2]" else sprintf("E[X_1] + \\dots + E[X_{%d}]", n)
  sprintf("\\frac{1}{%d}\\left(%s\\right) = \\frac{1}{%d} \\cdot %d%s = %s", n, ex, n, n, mu, mu)
}
MLE_LIN_WHY <- "Linearity of expectation: \\(E[aX + bY] = aE[X] + bE[Y]\\), and all \\(X_i\\) have the same mean."

# Boksen "Write this on paper" for N(μ, σ²): estimaterne med tal, s² og argumentet for (u)biased med n indsat
mle_paper_normal <- function(x) {
  n <- length(x); xbar <- mean(x); ss <- sum((x - xbar)^2)
  intro <- sprintf("Model: \\(X_1, \\dots, X_n\\) independent \\(N(\\mu, \\sigma^2)\\). From the data: \\(n = %d\\), \\(\\sum x_i = %s\\) and \\(\\sum (x_i - \\bar x)^2 = %s\\).",
                   n, fmt(sum(x)), fmt(ss))
  s2 <- if (n > 1) {
    list(text = "Not the ML estimate. Used in t tests and confidence intervals.",
         tex = tpl("s^2 = \\frac{1}{n-1}\\sum (x_i - \\bar x)^2 = \\frac{`s`}{`k`} = `v`", s = ss, k = n - 1, v = ss / (n - 1)))
  } else {
    list(text = "Not the ML estimate. Used in t tests and confidence intervals. With \\(n = 1\\), \\(n - 1 = 0\\), so \\(s^2\\) is not defined.",
         tex = "s^2 = \\frac{1}{n-1}\\sum (x_i - \\bar x)^2 \\quad \\text{is not defined for } n = 1")
  }
  fac <- sprintf("\\frac{%d}{%d}", n - 1, n)
  biased <- if (n > 1) {
    list(text = "\\(\\hat\\sigma^2_{ML}\\) is biased. \\(S^2\\) is unbiased, \\(E[S^2] = \\sigma^2\\), and \\(\\hat\\sigma^2_{ML} = \\frac{n-1}{n} S^2\\). Hence",
         tex = sprintf("E[\\hat\\sigma^2_{ML}] = %s E[S^2] = %s\\sigma^2 \\ne \\sigma^2", fac, fac),
         why = "\\(S^2 = \\frac{1}{n-1}\\sum (X_i - \\bar X)^2\\), so \\(\\sum (X_i - \\bar X)^2 = (n-1)S^2\\) and \\(\\hat\\sigma^2_{ML} = \\frac{1}{n}(n-1)S^2\\).")
  } else {
    list(text = "\\(\\hat\\sigma^2_{ML}\\) is biased. With \\(n = 1\\), \\(\\hat\\sigma^2_{ML} = (x_1 - \\bar x)^2 = 0\\) for all data. Hence",
         tex = "E[\\hat\\sigma^2_{ML}] = 0 \\ne \\sigma^2")
  }
  bias <- list(text = "Bias:", tex = if (n > 1) {
    sprintf("E[\\hat\\sigma^2_{ML}] - \\sigma^2 = %s\\sigma^2 - \\sigma^2 = -\\frac{\\sigma^2}{n} = -\\frac{\\sigma^2}{%d}", fac, n)
  } else "E[\\hat\\sigma^2_{ML}] - \\sigma^2 = 0 - \\sigma^2 = -\\frac{\\sigma^2}{n} = -\\sigma^2")
  lines <- list(
    list(tex = tpl("\\hat\\mu_{ML} = \\frac{1}{n}\\sum x_i = \\frac{`s`}{`n`} = `v`", s = sum(x), n = n, v = xbar),
         why = "Set \\(\\frac{\\partial \\ell}{\\partial \\mu} = \\frac{1}{\\sigma^2}\\sum (x_i - \\mu) = 0\\), and solve for \\(\\mu\\)."),
    list(tex = tpl("\\hat\\sigma^2_{ML} = \\frac{1}{n}\\sum (x_i - \\bar x)^2 = \\frac{`s`}{`n`} = `v`", s = ss, n = n, v = ss / n),
         why = "Set \\(\\frac{\\partial \\ell}{\\partial \\sigma^2} = -\\frac{n}{2\\sigma^2} + \\frac{1}{2\\sigma^4}\\sum (x_i - \\hat\\mu)^2 = 0\\), and solve for \\(\\sigma^2\\)."),
    s2,
    list(text = "\\(\\hat\\mu_{ML}\\) is unbiased, since by linearity",
         tex = sprintf("E[\\hat\\mu_{ML}] = E[\\bar X] = %s", mle_lin_tex(n, "\\mu")), why = MLE_LIN_WHY),
    biased, bias)
  step(NULL, paper = list(intro = intro, lines = lines))
}

# Boksen for de andre kendte modeller: estimatet med tal og argumentet for (u)biased, når det er kendt
mle_paper_closed <- function(model, M, x, n, xbar, m, th) {
  est <- sub(" = .*", "", M$tex)
  ins <- switch(model,
    bernoulli = , poisson = if (!is.null(x)) tpl(" = \\frac{`s`}{`n`}", s = sum(x), n = n) else "",
    binomial = tpl(" = \\frac{`a`}{`b`}", a = xbar, b = m),
    geometric = , exponential = tpl(" = \\frac{1}{`a`}", a = xbar),
    uniform = "")
  intro <- if (is.null(x)) sprintf("From the data: \\(n = %d\\) and \\(\\bar x = %s\\).", n, fmt(xbar))
           else sprintf("From the data: \\(n = %d\\) and \\(\\sum x_i = %s\\).", n, fmt(sum(x)))
  lines <- list(list(tex = sprintf("%s%s = %s", M$tex, ins, fmt(th))))
  unb <- function(mu) list(text = sprintf("\\(%s\\) is unbiased, since by linearity", est),
                           tex = sprintf("E[%s] = E[\\bar X] = %s", est, mle_lin_tex(n, mu)), why = MLE_LIN_WHY)
  arg <- switch(model,
    bernoulli = unb("p"), poisson = unb("\\lambda"),
    binomial = list(text = sprintf("\\(%s\\) is unbiased, since by linearity, with \\(E[X_i] = mp\\),", est),
                    tex = if (n == 1) tpl("E[\\hat p] = \\frac{1}{`m`} E[X_1] = \\frac{1}{`m`} \\cdot `m`p = p", m = m)
                          else tpl("E[\\hat p] = \\frac{1}{`m`} E[\\bar X] = \\frac{1}{`m`} \\cdot \\frac{1}{`n`}\\left(E[X_1] + \\dots + E[X_{`n`}]\\right) = \\frac{1}{`m`} \\cdot \\frac{1}{`n`} \\cdot `n` \\cdot `m`p = p", m = m, n = n),
                    why = MLE_LIN_WHY),
    exponential = if (n > 1) {
      list(text = sprintf("\\(%s = 1/\\bar X\\) is biased. For \\(n > 1\\), \\(E[1/\\bar X] = \\frac{n\\lambda}{n-1}\\). Hence", est),
           tex = sprintf("E[%s] = \\frac{%d\\lambda}{%d} \\ne \\lambda", est, n, n - 1),
           why = sprintf("\\(\\sum X_i \\sim \\text{Gamma}(n, \\lambda)\\) %s, and \\(E[1/T] = \\frac{\\lambda}{n-1}\\) for \\(T \\sim \\text{Gamma}(n, \\lambda)\\) with \\(n > 1\\). So \\(E[1/\\bar X] = n E[1/T]\\). Note that \\(E[1/\\bar X] \\ne 1/E[\\bar X]\\).",
                         sheet_ref("saetning_b")))
    } else {
      list(text = sprintf("\\(%s = 1/X_1\\) is biased. With \\(n = 1\\), \\(E[1/X_1] = \\int_0^\\infty \\frac{1}{x}\\lambda e^{-\\lambda x}\\,dx = \\infty\\). Hence", est),
           tex = sprintf("E[%s] = \\infty \\ne \\lambda", est))
    },
    uniform = NULL,
    list(text = sprintf("Whether \\(%s\\) is unbiased is not covered on this page. If the problem asks, find \\(E[%s]\\) by hand.", est, est)))
  args <- if (model == "uniform") mle_uniform_lines(n) else list(arg)
  step(NULL, paper = list(intro = intro, lines = c(lines, args)))
}

# Uniform(0, θ): θ̂ = max Xᵢ er biased. CDF og PDF for maksimum, E[θ̂] = nθ/(n + 1) med n indsat, bias og den unbiased version
mle_uniform_lines <- function(n) {
  et <- if (n == 1) "\\frac{\\theta}{2}" else sprintf("\\frac{%d\\theta}{%d}", n, n + 1)
  list(
    list(text = "\\(\\hat\\theta = \\max X_i\\) is biased. For \\(0 \\le t \\le \\theta\\), by independence, the CDF and the PDF of the maximum are",
         tex = "F(t) = P(X_1 \\le t) \\cdots P(X_n \\le t) = \\left(\\frac{t}{\\theta}\\right)^n, \\qquad f(t) = F'(t) = \\frac{n t^{n-1}}{\\theta^n}",
         why = "\\(\\max X_i \\le t\\) exactly when every \\(X_i \\le t\\), and \\(P(X_i \\le t) = t/\\theta\\) for \\(X_i \\sim \\text{Uniform}(0, \\theta)\\)."),
    list(text = "Hence",
         tex = "E[\\hat\\theta] = \\int_0^\\theta t \\cdot \\frac{n t^{n-1}}{\\theta^n}\\,dt = \\frac{n}{\\theta^n} \\cdot \\frac{\\theta^{n+1}}{n+1} = \\frac{n\\theta}{n+1}",
         why = "\\(\\int_0^\\theta t^n\\,dt = \\frac{\\theta^{n+1}}{n+1}\\)."),
    list(text = sprintf("With \\(n = %d\\):", n), tex = sprintf("E[\\hat\\theta] = %s \\ne \\theta", et)),
    list(text = "Bias:", tex = sprintf("E[\\hat\\theta] - \\theta = %s - \\theta = -\\frac{\\theta}{n+1} = -\\frac{\\theta}{%d}", et, n + 1)),
    list(text = "So \\(\\hat\\theta\\) underestimates \\(\\theta\\) on average. An unbiased estimator is",
         tex = if (n == 1) "\\frac{n+1}{n}\\max X_i = 2X_1" else sprintf("\\frac{n+1}{n}\\max X_i = \\frac{%d}{%d}\\max X_i", n + 1, n),
         why = "By linearity \\(E\\left[\\frac{n+1}{n}\\hat\\theta\\right] = \\frac{n+1}{n} \\cdot \\frac{n\\theta}{n+1} = \\theta\\)."))
}

solve_mle <- function(model, x = NULL, n = NA, xbar = NA, m = NA, f_expr = "", th_lo = NA, th_hi = NA) {
  steps <- list(); answers <- list(); code <- character()
  if (model != "custom") {
    M <- MLE_CLOSED[[model]]
    if (is.null(x)) {
      if (!model %in% c("bernoulli", "binomial", "poisson", "geometric", "exponential") || is.na(n) || is.na(xbar)) {
        stop("Write the data, or n and x̄ (works for Bernoulli, Binomial, Poisson, Geometric and Exponential).",
             call. = FALSE)
      }
      x <- NULL
    } else { n <- length(x); xbar <- mean(x) }
    steps <- c(steps, list(
      step(sprintf("Model: \\(X_1, \\dots, X_n\\) independent \\(%s\\). Log-likelihood %s:",
                   sub("θ", "\\\\theta", sub("λ", "\\\\lambda", M$label)), book_ref("mle")), M$l),
      step("Differentiate, set equal to 0, and solve. The result is the known formula:", M$tex)))
    if (model == "normal") {
      s2ml <- mean((x - xbar)^2)
      steps <- c(steps, list(mle_paper_normal(x)))
      answers <- list(answer("\\hat\\mu_{ML}", xbar), answer("\\hat\\sigma^2_{ML}", s2ml), answer("s^2", var(x)))
      code <- c(sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")), "mean(x)                  # ML estimate of mu",
                "mean((x - mean(x))^2)    # ML estimate, divides by n", "var(x)                   # s^2, divides by n - 1")
    } else {
      th <- if (model == "binomial") { if (is.na(m)) stop("Write m.", call. = FALSE); xbar / m } else if (model == "uniform") max(x) else M$est(if (is.null(x)) xbar else x)
      steps <- c(steps, list(mle_paper_closed(model, M, x, n, xbar, m, th)))
      answers <- list(answer(sprintf("\\hat{%s}_{ML}", M$par), th))
      code <- c(if (!is.null(x)) sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
                switch(model, bernoulli = , poisson = "mean(x)", binomial = sprintf("mean(x) / %s", rnum(m)),
                       geometric = , exponential = "1 / mean(x)", uniform = "max(x)"))
    }
    res <- new_result(answers, steps, code = code)
    res$main <- 0
    return(res)
  }
  # Egen tæthed eller PMF med parameteren theta. Data er valgfrie: uden data vises
  # fremgangsmåden for et generelt n, og formlen tjekkes på eksempeldata
  fl <- tryCatch(parse_safe(f_expr, c("x", "theta")),
                 error = function(e) stop(sprintf("f(x; θ): %s", conditionMessage(e)), call. = FALSE))
  if (!"theta" %in% all.vars(fl)) stop("The PDF must contain the parameter theta.", call. = FALSE)
  if (is.na(th_lo)) th_lo <- -10; if (is.na(th_hi)) th_hi <- 10
  lf <- log_expand(fl)
  has_data <- !is.null(x) && length(x) > 0
  if (has_data) {
    core <- mle_custom_core(fl, lf, x, th_lo, th_hi)
    if (core$err == "na") stop("The log-likelihood is not finite for any θ in the search interval. Correct the interval for θ.",
                               call. = FALSE)
    if (core$err == "edge") stop(sprintf("The maximum lies at the edge of the search interval [%s, %s]. Widen the interval for θ.", fmt_txt(th_lo), fmt_txt(th_hi)), call. = FALSE)
  } else {
    # Eksempeldata, kun til at tjekke formlen for θ̂ og fortegnet af ℓ''
    core <- NULL
    for (xs in list(c(1, 2, 4), c(0.2, 0.4, 0.7), c(0.5, 1.5, 3), c(-1, 0.5, 2))) {
      cc <- tryCatch(mle_custom_core(fl, lf, xs, th_lo, th_hi), error = function(e) NULL)
      if (!is.null(cc) && cc$err == "" && !is.null(cc$ht)) { core <- cc; break }
    }
    if (is.null(core)) {
      agg0 <- tryCatch(mle_aggregate(lf, c(1, 2, 4)), error = function(e) NULL)
      if (is.null(agg0)) stop("θ and x cannot be separated in \\(\\ln f\\), so the MLE can only be found numerically. Write the observations.", call. = FALSE)
      core <- list(agg = agg0, ht = NULL, dg = tryCatch(simplify_d(D(agg0$expr, "theta")), error = function(e) NULL),
                   x = c(1, 2, 4))
    }
  }
  agg <- core$agg; n <- if (has_data) length(x) else NA
  ftex <- to_tex(fl)
  fxi <- to_tex(do.call(substitute, list(fl, list(x = as.symbol("x_i")))))
  steps <- list()
  recipe <- sprintf("Method for the MLE %s: (1) the likelihood \\(L(\\theta) = \\prod_{i=1}^{n} f(x_i; \\theta)\\), (2) the log-likelihood \\(\\ell(\\theta) = \\ln L(\\theta)\\) written out with the rules for logarithms, (3) the likelihood equation \\(\\ell'(\\theta) = 0\\), (4) isolate \\(\\theta\\), (5) check that \\(\\ell''(\\hat\\theta) < 0\\), so it is a maximum.", book_ref("mle"))
  answers <- list()
  if (has_data) answers <- list(answer("\\hat\\theta_{ML}", core$th, exact = FALSE,
                                       exact_tex = recognize_constant(core$th)))

  if (is.null(agg)) {
    # θ og x kan ikke skilles ad: kun numerisk (kræver data)
    steps <- c(steps, list(step(sprintf("Likelihood: the product of the PDF (or the PMF) at the observations \\(x_1, \\dots, x_{%d}\\):", n),
                                sprintf("L(\\theta) = \\prod_{i=1}^{%d} f(x_i; \\theta), \\quad f(x; \\theta) = %s", n, ftex))))
    dl <- tryCatch(simplify_d(D(lf, "theta")), error = function(e) NULL)
    if (!is.null(dl)) steps <- c(steps, list(step("Differentiate \\(\\ln f\\) with respect to \\(\\theta\\), and set the sum equal to 0:",
      sprintf("\\ell'(\\theta) = \\sum_{i=1}^{%d} %s = 0", n, { t <- to_tex(do.call(substitute, list(dl, list(x = as.symbol("x_i"))))); if (is_fn(dl, "+") || is_fn(dl, "-")) sprintf("\\left(%s\\right)", t) else t }))))
    steps <- c(steps, list(step("Solve numerically (the maximum of \\(\\ell\\), see the plot):", tpl("\\hat\\theta_{ML} = `t`", t = core$th))))
  } else {
    data_sub <- function(e) do.call(substitute, list(e, c(list(n = n), setNames(lapply(agg$sums, `[[`, "val"), vapply(agg$sums, `[[`, "", "sym")))))
    # (1) L(θ)
    steps <- c(steps, list(step(sprintf("Likelihood %s: the product of the PDF (or the PMF) at \\(x_1, \\dots, x_n\\). Collect the factors with the rules for powers (\\(a^{x_1} \\cdots a^{x_n} = a^{\\sum x_i}\\)):", book_ref("mle")),
                                sprintf("L(\\theta) = \\prod_{i=1}^{n} f(x_i; \\theta) = \\prod_{i=1}^{n} %s = %s",
                                        if (top_pm(fxi)) sprintf("\\left(%s\\right)", fxi) else fxi,
                                        mle_L_general_tex(agg)))))
    if (has_data) steps <- c(steps, list(step(sprintf("With the data (\\(n = %d\\)):", n), sprintf("L(\\theta) = %s", mle_L_tex(agg, n)))))
    # (2) ℓ(θ)
    steps <- c(steps, list(step("Log-likelihood: take \\(\\ln\\), and use \\(\\ln(ab) = \\ln a + \\ln b\\), \\(\\ln(a^b) = b \\ln a\\) and \\(\\ln e^u = u\\):",
                                sprintf("\\ell(\\theta) = \\ln L(\\theta) = %s", mle_sum_tex(agg$tex, agg$sums)))))
    if (has_data) steps <- c(steps, list(step(sprintf("With the data (\\(n = %d\\)%s):", n, paste0(vapply(agg$sums, function(s) sprintf(", \\(%s = %s\\)", s$tex, fmt(s$val)), ""), collapse = "")),
                                              sprintf("\\ell(\\theta) = %s", mle_ms_tex(data_sub(agg$expr))))))
    dg <- core$dg
    if (!is.null(dg)) {
      steps <- c(steps,
                 list(step("The likelihood equation: differentiate \\(\\ell\\) with respect to \\(\\theta\\), and set equal to 0:",
                                  sprintf("\\ell'(\\theta) = %s = 0", mle_sum_tex(mle_ms_tex(dg), agg$sums)))))
      if (!is.null(core$ht)) {
        ht <- core$ht
        steps <- c(steps, list(step(if (has_data) "Isolate \\(\\theta\\). This gives the MLE for a general \\(n\\), and with the data:" else "Isolate \\(\\theta\\). This gives the MLE for a general \\(n\\):",
                                    if (has_data) sprintf("\\hat\\theta_{ML} = %s = %s", ht, fmt(core$v)) else sprintf("\\hat\\theta_{ML} = %s", ht))))
        answers <- c(answers, list(answer("\\hat\\theta_{ML}\\ (\\text{formula})", ht)))
      } else if (has_data) {
        steps <- c(steps, list(step("\\(\\theta\\) cannot be isolated with the rules here. Solve the equation numerically (the maximum of \\(\\ell\\), see the plot):", tpl("\\hat\\theta_{ML} = `t`", t = core$th))))
      } else {
        steps <- c(steps, list(step("\\(\\theta\\) cannot be isolated with the rules here. Write the observations, and \\(\\hat\\theta\\) is found numerically.")))
      }
      # (5) ℓ''(θ)
      d2 <- tryCatch(simplify_d(D(dg, "theta")), error = function(e) NULL)
      if (!is.null(d2)) {
        th_chk <- if (has_data) core$th else core$v
        v2 <- if (is.null(th_chk) || !is.finite(th_chk)) NA else
          tryCatch(as.numeric(eval(do.call(substitute, list(d2, c(list(n = length(core$x), theta = th_chk), setNames(lapply(core$agg$sums, `[[`, "val"), vapply(core$agg$sums, `[[`, "", "sym"))))), baseenv())), error = function(e) NA)
        d2tex <- mle_sum_tex(mle_ms_tex(d2), agg$sums)
        txt <- if (!is.finite(v2)) "Second-order check: differentiate again, and insert \\(\\hat\\theta\\). If \\(\\ell''(\\hat\\theta) < 0\\), it is a maximum:"
          else if (v2 < 0 && has_data) sprintf("Second-order check: differentiate again. With the data \\(\\ell''(\\hat\\theta) = %s < 0\\), so \\(\\hat\\theta\\) is a maximum:", fmt(v2))
          else if (v2 < 0) sprintf("Second-order check: differentiate again, and insert \\(\\hat\\theta\\). The sign is negative (checked with example data \\(x = %s\\): \\(\\ell''(\\hat\\theta) = %s\\)), so \\(\\hat\\theta\\) is a maximum. Explain the sign by hand from the expression:", paste(rnum(core$x), collapse = ", "), fmt(v2))
          else sprintf("Second-order check: \\(\\ell''(\\hat\\theta) = %s\\) is not negative, so \\(\\hat\\theta\\) is not a maximum. Check the PDF and the interval for θ.", fmt(v2))
        steps <- c(steps, list(step(txt, sprintf("\\ell''(\\theta) = %s", d2tex))))
      }
    }
    if (has_data) steps <- c(steps, list(step("Check: the maximum of \\(\\ell\\) found numerically (see the plot):", tpl("\\hat\\theta_{ML} = `t`", t = core$th))))
  }
  if (!has_data) {
    res <- new_result(answers, steps, code = c("# Write the observations to get the number:", "x <- c(...)",
                                               sprintf("ell <- function(theta) sum(log(%s))", deparse1(fl)),
                                               sprintf("optimize(ell, c(%s, %s), maximum = TRUE)$maximum", rnum(th_lo),
                                                       rnum(th_hi))),
                      notes = list(recipe))
    res$main <- 0
    return(res)
  }
  g <- core$g; lv <- core$lv; th <- core$th
  code <- c(sprintf("x <- c(%s)", paste(rnum(x), collapse = ", ")),
            sprintf("ell <- function(theta) sum(log(%s))", deparse1(fl)),
            sprintf("optimize(ell, c(%s, %s), maximum = TRUE)$maximum", rnum(th_lo), rnum(th_hi)))
  res <- new_result(answers, steps, code = code,
    plot = function() {
      plot(g, lv, type = "l", lwd = 2, col = COL_INK, xlab = expression(theta), ylab = "log-likelihood",
           bty = "l", las = 1)
      abline(v = th, lty = 2, lwd = 2, col = COL_MARK)
    }, plot_caption = "<b>Log-likelihood \\(\\ell(\\theta)\\).</b> The dashed line is the maximum, \\(\\hat\\theta_{ML}\\).",
    notes = list(recipe))
  res$main <- 0
  res
}
