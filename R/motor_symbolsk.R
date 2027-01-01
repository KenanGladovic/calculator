# Symbolsk regning til transformationer ----------------------------------------------
# Kun base R. Tre dele:
#   1. Parametre som symboler (λ, θ …): navne i udtrykkene får selv en testværdi.
#   2. Symbolsk invers: løs y = g(x) for x ved at "skrælle" g af, ét trin ad gangen.
#   3. Forenkling af f_X(h(y))·|h'(y)| med potensreglerne, fx e^{a ln b} = b^a.
# Resultatet tjekkes altid numerisk mod den numeriske f_Y. Fejler tjekket, bruges det ikke.

# 1. Parametre som symboler ------------------------------------------------------------

SYM_TEST_VALUE <- 3

# Navne i et udtryk, som ikke er x, y, c eller en kendt konstant
expr_names <- function(txt) {
  if (is.null(txt) || !nzchar(trimws(txt))) return(character())
  e <- tryCatch(str2lang(trimws(txt)), error = function(err) NULL)
  if (is.null(e)) return(character())
  nm <- setdiff(all.vars(e), c("x", "y", "c", "e", SAFE_CONSTS))
  nm[grepl("^[A-Za-z][A-Za-z0-9_]*$", nm)]
}

# Giv nye navne en testværdi. attr(consts, "auto") husker hvilke, så siden kan sige det
auto_consts <- function(texts, consts = list()) {
  new <- setdiff(unique(unlist(lapply(texts, expr_names))), names(consts))
  auto <- attr(consts, "auto")
  for (n in new) consts[[n]] <- SYM_TEST_VALUE
  attr(consts, "auto") <- unique(c(auto, new))
  consts
}

# Parametre til en standardfordeling, hvor et felt må være et navn, fx lambda
split_params <- function(spec, raw, consts = list()) {
  is_name <- vapply(raw, function(t) {
    t <- trimws(t %||% "")
    grepl("^[A-Za-z][A-Za-z0-9_]*$", t) && !t %in% c(SAFE_CONSTS, "e")
  }, logical(1))
  if (!any(is_name)) return(list(P = parse_params(spec, raw), consts = consts))
  consts <- auto_consts(unlist(lapply(raw[is_name], trimws)), consts)
  P <- list()
  for (nm in names(raw)) P[[nm]] <- if (is_name[[nm]]) trimws(raw[[nm]]) else parse_num_c(raw[[nm]], nm, consts)
  list(P = P, consts = consts)
}

# 2. Symbolsk invers -----------------------------------------------------------------

is_num <- function(e) is.numeric(e) && length(e) == 1
is_fn <- function(e, f) is.call(e) && identical(e[[1]], as.symbol(f))
strip_paren <- function(e) {
  while (is_fn(e, "(")) e <- e[[2]]
  e
}
has_var <- function(e, v) v %in% all.vars(e)

# Byggeklodser, der folder tal sammen, så trinnene ser pæne ud.
# Et rent tal-udtryk som -1/2 regnes ud først, så y / (-1/2) bliver til -2y
as_num <- function(e) {
  if (is_num(e)) return(e)
  # Kun brøker foldes til tal (-1/2 bliver -0.5). ln(4), √2 osv. bliver stående, så svaret er eksakt
  if (is.call(e) && !length(all.vars(e))) {
    v <- tryCatch(eval(e, baseenv()), error = function(err) NULL)
    if (is_num(v) && is.finite(v) && !is.null(rat(v))) return(v)
  }
  NULL
}
num_lang <- function(v) {
  r <- rat(abs(v))
  e <- if (is.null(r) || r[2] == 1) abs(v) else call("/", r[1], r[2])
  if (v < 0) call("-", e) else e
}
sx_plus <- function(a, b) {
  if (is_num(a) && is_num(b)) return(a + b)
  if (is_num(b) && b == 0) return(a)
  if (is_num(b) && b < 0) return(call("-", a, -b))
  call("+", a, b)
}
sx_minus <- function(a, b) {
  if (is_num(a) && is_num(b)) return(a - b)
  if (is_num(b) && b == 0) return(a)
  if (is_num(b) && b < 0) return(call("+", a, -b))
  call("-", a, b)
}
sx_neg <- function(a) {
  if (is_num(a)) return(-a)
  if (is_fn(a, "-") && length(a) == 2) return(a[[2]])
  call("-", a)
}
sx_mul <- function(a, b) {
  av <- as_num(a); bv <- as_num(b)
  if (!is.null(av) && !is.null(bv)) return(av * bv)
  if (!is.null(bv)) { tmp <- a; a <- b; b <- tmp; av <- bv }     # tallet først: -2y, ikke y · (-2)
  if (!is.null(av) && av == 1) return(b)
  if (!is.null(av) && av == -1) return(sx_neg(b))
  if (!is.null(av)) return(call("*", av, b))
  call("*", a, b)
}
sx_div <- function(a, b) {
  bv <- as_num(b)
  if (!is.null(bv) && bv == 1) return(a)
  if (!is.null(bv) && bv != 0) {
    inv <- 1 / bv
    if (abs(inv - round(inv)) < 1e-12) return(sx_mul(round(inv), a))   # y / (1/2) = 2y
    av <- as_num(a)
    if (!is.null(av)) return(num_lang(av / bv))
    if (bv < 0) return(sx_neg(call("/", a, num_lang(-bv))))
    return(call("/", a, num_lang(bv)))
  }
  call("/", a, b)
}
sx_pow <- function(a, p) if (is_num(p) && p == 1) a else call("^", a, p)
sx_log <- function(a) if (is_fn(a, "exp")) a[[2]] else call("log", a)
sx_exp <- function(a) if (is_fn(a, "log") && length(a) == 2) a[[2]] else call("exp", a)

# Løs y = g(x) for x. Giver en liste af kandidater list(h, eqs), hvor eqs er ligningerne
# undervejs som par c(venstre, højre) i TeX. Lige potenser og |x| giver to kandidater (±).
# x må kun stå ét sted i g; ellers er der ingen kandidater.
sym_inverse <- function(g, v = "x", start = quote(y)) {
  out <- list()
  eq <- function(l, r) c(to_tex(l), if (is.symbol(r) && identical(as.character(r), v)) v else to_tex(r))
  go <- function(lhs, rhs, eqs) {
    rhs <- strip_paren(rhs)
    if (is.symbol(rhs)) {
      if (identical(as.character(rhs), v)) out[[length(out) + 1]] <<- list(h = lhs, eqs = eqs)
      return(invisible())
    }
    if (!is.call(rhs)) return(invisible())
    f <- as.character(rhs[[1]])
    a <- as.list(rhs)[-1]
    nx <- vapply(a, has_var, logical(1), v = v)
    if (sum(nx) != 1) return(invisible())
    i <- which(nx)
    xa <- a[[i]]
    o <- if (length(a) == 2) a[[3 - i]]
    nxt <- function(l) go(l, xa, c(eqs, list(eq(l, strip_paren(xa)))))
    switch(f,
      "+" = if (length(a) == 1) nxt(lhs) else nxt(sx_minus(lhs, o)),
      "-" = if (length(a) == 1) nxt(sx_neg(lhs)) else if (i == 1) nxt(sx_plus(lhs, o)) else nxt(sx_minus(o, lhs)),
      "*" = nxt(sx_div(lhs, o)),
      "/" = if (i == 1) nxt(sx_mul(lhs, o)) else nxt(sx_div(o, lhs)),
      "^" = if (i == 1) {
        r <- sx_pow(lhs, sx_div(1, o))
        nxt(r)
        if (is_num(o) && o %% 2 == 0) nxt(sx_neg(r))
      } else nxt(sx_div(sx_log(lhs), sx_log(o))),
      "exp" = nxt(sx_log(lhs)),
      "log" = if (length(a) == 1) nxt(sx_exp(lhs)),
      "sqrt" = nxt(sx_pow(lhs, 2)),
      "abs" = { nxt(lhs); nxt(sx_neg(lhs)) },
      invisible())
  }
  g <- strip_paren(g)
  go(start, g, list(eq(start, g)))
  out
}

# Vælg den kandidat, der faktisk er den inverse på stykket [a, b]: h(g(x)) = x
pick_inverse <- function(cands, g, pc, consts = list()) {
  xt <- seq(pc$a, pc$b, length.out = 6)[2:5]
  gv <- g(xt)
  for (cd in cands) {
    hv <- tryCatch(suppressWarnings(eval(cd$h, list2env(c(list(y = gv), consts), parent = baseenv()))),
                   error = function(e) NA)
    if (length(hv) == 1) hv <- rep(hv, length(xt))
    if (all(is.finite(hv)) && max(abs(hv - xt)) <= 1e-6 * max(1, abs(xt))) return(cd)
  }
  NULL
}

# Ligningerne som én blok, venstrestillet ved lighedstegnet
inverse_tex <- function(eqs) {
  rows <- vapply(eqs, function(p) paste(p[1], "&=", p[2]), "")
  if (length(eqs) == 1) return(sprintf("\\begin{aligned} %s \\end{aligned}", rows))
  last <- eqs[[length(eqs)]]
  rows[length(rows)] <- paste(last[2], "&=", last[1])
  sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))
}

# 3. Forenkling -------------------------------------------------------------------------

# Variablen, der forenkles i (y, eller x_1 før der skiftes til y), og de potensregler,
# der faktisk blev brugt, så trinnet kan nævne netop dem
SYMV <- new.env()
SYMV$v <- "y"
SYMV$rules <- character()
with_var <- function(v, expr) {
  old <- SYMV$v
  SYMV$v <- v
  on.exit(SYMV$v <- old)
  expr
}
use_rule <- function(r) SYMV$rules <- union(SYMV$rules, r)
RULE_TEX <- c(
  pow_exp = "\\((e^a)^b = e^{ab}\\)",
  mul_exp = "\\(e^a \\cdot e^b = e^{a+b}\\)",
  eln     = "\\(e^{a \\ln b} = b^a\\)",
  mul_pow = "\\(b^p \\cdot b^q = b^{p+q}\\)",
  pow_pow = "\\((b^p)^q = b^{pq}\\)")
rules_text <- function(r) {
  r <- intersect(names(RULE_TEX), r)
  if (!length(r)) return("")
  s <- unname(RULE_TEX[r])
  if (length(s) == 1) s else paste(paste(s[-length(s)], collapse = ", "), "and", s[length(s)])
}
# Et udtryk skrives som en sum af monomier. Et monomium er k · Π base^eksponent, hvor
# eksponenten er en lineær kombination af symboler ("lin"), fx -λ/2 - 1. Faktoren ".EXP"
# samler e^{…}. Samme base lægger eksponenterne sammen, og e^{a ln b} bliver til b^a.

slin_c <- function(l) if ("." %in% names(l)) l[["."]] else 0
slin_is_const <- function(l) all(names(l) == ".")
slin_is_num <- function(l, v) slin_is_const(l) && abs(slin_c(l) - v) < 1e-12
slin_has_y <- function(l) any(vapply(setdiff(names(l), "."), function(k) has_var(str2lang(k), SYMV$v), logical(1)))

slin_add <- function(a, b) {
  n <- union(names(a), names(b))
  r <- setNames(vapply(n,
                       function(k) (if (k %in% names(a)) a[[k]] else 0) + (if (k %in% names(b)) b[[k]] else 0), 0), n)
  r[abs(r) > 1e-12]
}

prod_key <- function(parts) paste(sort(parts), collapse = " * ")

slin_mul <- function(a, b) {
  out <- numeric()
  for (i in names(a)) for (j in names(b)) {
    key <- if (i == ".") j else if (j == ".") i else
      prod_key(c(strsplit(i, " * ", fixed = TRUE)[[1]], strsplit(j, " * ", fixed = TRUE)[[1]]))
    out <- slin_add(out, setNames(a[[i]] * b[[j]], key))
  }
  out
}

slin_of <- function(e) {
  e <- strip_paren(e)
  if (is_num(e)) return(c(. = e))
  if (is.symbol(e)) return(setNames(1, as.character(e)))
  if (is.call(e)) {
    f <- as.character(e[[1]])
    if (f == "+") return(if (length(e) == 2) slin_of(e[[2]]) else slin_add(slin_of(e[[2]]), slin_of(e[[3]])))
    if (f == "-") return(if (length(e) == 2) -slin_of(e[[2]]) else slin_add(slin_of(e[[2]]), -slin_of(e[[3]])))
    if (f %in% c("*", "/")) {
      a <- slin_of(e[[2]])
      b <- slin_of(e[[3]])
      if (f == "*" && slin_is_const(a)) return(slin_c(a) * b)
      if (f == "*" && slin_is_const(b)) return(slin_c(b) * a)
      if (f == "/" && slin_is_const(b) && slin_c(b) != 0) return(a / slin_c(b))
      if (f == "*") return(slin_mul(a, b))
    }
  }
  setNames(1, paste(deparse(e), collapse = ""))
}

rat <- function(m) {
  if (abs(m - round(m)) < 1e-12) return(c(round(m), 1))
  as_fraction(m, max_den = 1000)
}

slin_to_expr <- function(l) {
  if (!length(l)) return(0)
  keys <- c(setdiff(names(l), "."), intersect(names(l), "."))
  out <- NULL
  for (k in keys) {
    m <- abs(l[[k]])
    r <- rat(m)
    term <- if (k == ".") {
      if (is.null(r)) m else if (r[2] == 1) r[1] else call("/", r[1], r[2])
    } else {
      t <- str2lang(k)
      top <- if (is.null(r)) call("*", m, t) else if (r[1] == 1) t else call("*", r[1], t)
      if (!is.null(r) && r[2] != 1) call("/", top, r[2]) else top
    }
    neg <- l[[k]] < 0
    out <- if (is.null(out)) (if (neg) call("-", term) else term) else call(if (neg) "-" else "+", out, term)
  }
  out
}

num_tex <- function(m) {
  r <- rat(m)
  if (is.null(r)) fmt(m) else if (r[2] == 1) as.character(r[1]) else sprintf("\\frac{%s}{%s}", r[1], r[2])
}
sym_tex <- function(k) gsub(" \\cdot ", " ", to_tex(str2lang(k)), fixed = TRUE)

slin_tex <- function(l) {
  if (!length(l)) return("0")
  keys <- c(setdiff(names(l), "."), intersect(names(l), "."))
  out <- ""
  for (i in seq_along(keys)) {
    k <- keys[i]
    m <- abs(l[[k]])
    r <- rat(m)
    term <- if (k == ".") num_tex(m) else {
      s <- sym_tex(k)
      if (is.null(r)) paste(fmt(m), s) else if (r[2] == 1) (if (r[1] == 1) s else paste0(r[1], s)) else
        sprintf("\\frac{%s%s}{%s}", if (r[1] == 1) "" else r[1], s, r[2])
    }
    neg <- l[[k]] < 0
    out <- if (i == 1) paste0(if (neg) "-" else "", term) else paste(out, if (neg) "-" else "+", term)
  }
  out
}

mono <- function(k = 1, f = list()) list(k = k, f = f)
atom <- function(base, e = c(. = 1)) {
  f <- list()
  f[[paste(deparse(base), collapse = "")]] <- list(base = base, e = e)
  mono(1, f)
}

mono_mul <- function(a, b) {
  f <- a$f
  for (key in names(b$f)) {
    if (!is.null(f[[key]])) {
      if (key == ".EXP") use_rule("mul_exp") else if (has_var(f[[key]]$base, SYMV$v)) use_rule("mul_pow")
      f[[key]][["e"]] <- slin_add(f[[key]][["e"]], b$f[[key]][["e"]])
      if (!length(f[[key]][["e"]])) f[[key]] <- NULL
    } else f[[key]] <- b$f[[key]]
  }
  mono(a$k * b$k, f)
}

mono_pow <- function(m, lp) {
  if (!slin_is_num(lp, 1)) {
    for (fc in m$f) {
      if (is.null(fc$base)) use_rule("pow_exp")
      else if (has_var(fc$base, SYMV$v) && !slin_is_num(fc[["e"]], 1)) use_rule("pow_pow")
    }
  }
  if (slin_is_const(lp)) {
    p <- slin_c(lp)
    if (m$k < 0 && p != round(p)) return(NULL)
    f <- lapply(m$f, function(fc) { fc[["e"]] <- p * fc[["e"]]; fc })
    return(mono(m$k^p, f))
  }
  f <- lapply(m$f, function(fc) { fc[["e"]] <- slin_mul(fc[["e"]], lp); fc })
  if (m$k != 1) {
    if (m$k <= 0) return(NULL)
    f[[as.character(m$k)]] <- list(base = m$k, e = lp)
  }
  mono(1, f)
}

mono_sig <- function(m) {
  keys <- sort(names(m$f))
  paste(vapply(keys, function(k) { l <- m$f[[k]][["e"]]; l <- l[sort(names(l))]; paste0(k, "^", paste(names(l), l, collapse = ",")) }, ""), collapse = "|")
}

ms_combine <- function(ms) {
  out <- list()
  for (m in ms) {
    s <- mono_sig(m)
    if (!is.null(out[[s]])) out[[s]]$k <- out[[s]]$k + m$k else out[[s]] <- m
  }
  out <- Filter(function(m) abs(m$k) > 1e-12, out)
  unname(out)
}
ms_neg <- function(ms) lapply(ms, function(m) { m$k <- -m$k; m })
ms_add <- function(a, b) ms_combine(c(a, b))
ms_mul <- function(a, b) ms_combine(unlist(lapply(a, function(x) lapply(b, function(y) mono_mul(x, y))), recursive = FALSE))

fac_free <- function(fc) !is.null(fc$base) && !has_var(fc$base, SYMV$v) && !slin_has_y(fc[["e"]])
mono_has_y <- function(m) !all(vapply(m$f, fac_free, logical(1)))

fac_expr <- function(fc) {
  if (is.null(fc$base)) return(call("exp", slin_to_expr(fc[["e"]])))
  if (slin_is_num(fc[["e"]], 1)) fc$base else call("^", fc$base, slin_to_expr(fc[["e"]]))
}

mono_expr <- function(m) {
  r <- rat(abs(m$k))
  coef <- if (is.null(r)) abs(m$k) else if (r[2] == 1) r[1] else call("/", r[1], r[2])
  facs <- lapply(unname(m$f), fac_expr)
  e <- if (!length(facs)) coef else {
    x <- Reduce(function(a, b) call("*", a, b), facs)
    if (identical(coef, 1)) x else call("*", coef, x)
  }
  if (m$k < 0) call("-", e) else e
}

ms_order <- function(ms) c(Filter(mono_has_y, ms), Filter(Negate(mono_has_y), ms))

ms_expr <- function(ms) {
  ms <- ms_order(ms)
  if (!length(ms)) return(0)
  out <- mono_expr(ms[[1]])
  for (m in ms[-1]) out <- if (m$k < 0) call("-", out, mono_expr(mono(-m$k, m$f))) else call("+", out, mono_expr(m))
  out
}

base_tex <- function(b, paren) {
  t <- to_tex(b)
  if (is.symbol(b) || is_num(b) || !paren) t else paste0("\\left(", t, "\\right)")
}

# Faktorer sat sammen som i hånden: intet mellemrum efter et heltal (6x_1^{3}, 2x_1, 4e^{-4y})
join_prod <- function(parts) {
  out <- ""
  for (p in parts) out <- if (!nzchar(out)) p else if (grepl("^-?[0-9]+$", out)) paste0(out, p) else paste(out, p)
  out
}

sym_pow_tex <- function(base, e_tex) sprintf("%s^{%s}", base_tex(base, is.call(base)), e_tex)

mono_tex <- function(m) {
  r <- rat(abs(m$k))
  kn <- if (is.null(r)) fmt(abs(m$k)) else as.character(r[1])
  kd <- if (is.null(r)) "1" else as.character(r[2])
  cnum <- character(); cden <- character(); rest <- character()
  for (fc in m$f) {
    e <- fc[["e"]]
    if (is.null(fc$base)) {
      rest <- c(rest, sprintf("e^{%s}", slin_tex(e)))
    } else if (fac_free(fc) && slin_is_num(e, 1)) {
      cnum <- c(cnum, base_tex(fc$base, is.call(fc$base)))
    } else if (fac_free(fc) && slin_is_num(e, -1)) {
      cden <- c(cden, base_tex(fc$base, FALSE))
    } else if (is.symbol(fc$base) && slin_is_const(e) && slin_c(e) < 0 && slin_c(e) == round(slin_c(e))) {
      # Negativ heltalspotens af et bogstav går i nævneren: \frac{1}{2x_1}, ikke \frac{1}{2} x_1^{-1}
      p <- -slin_c(e)
      cden <- c(cden, if (p == 1) to_tex(fc$base) else sym_pow_tex(fc$base, p))
    } else if (slin_is_num(e, 1)) {
      # En sum skal i parentes, også når den kun står med en koefficient eller et minus foran: -\frac{1}{2}(4 - 4y)
      sum_base <- is_fn(strip_paren(fc$base), "+") || is_fn(strip_paren(fc$base), "-")
      rest <- c(rest, base_tex(fc$base, is.call(fc$base) && (length(m$f) > 1 || (m$k != 1 && sum_base))))
    } else {
      rest <- c(rest, sym_pow_tex(fc$base, slin_tex(e)))
    }
  }
  num <- c(if (kn != "1" || !length(cnum)) kn, cnum)
  den <- c(if (kd != "1") kd, cden)
  coef <- if (length(den)) sprintf("\\frac{%s}{%s}", join_prod(num), join_prod(den)) else join_prod(num)
  if (coef == "1" && length(rest)) coef <- ""
  out <- join_prod(c(if (nzchar(coef)) coef, rest))
  paste0(if (m$k < 0) "-" else "", out)
}

# Er en sum af monomier et polynomium i y, samles leddene: -\frac12(4 - 4y) + 2 = 2y. Ellers uændret
ms_collect_poly <- function(ms, sgn) {
  p <- tryCatch(poly_of(do.call(substitute, list(ms_expr(ms), list(y = quote(x))))), error = function(e) NULL)
  if (is.null(p)) return(ms)
  ms2 <- tryCatch(ms_of(do.call(substitute, list(poly_expr(p), list(x = quote(y)))), sgn), error = function(e) NULL)
  ms2 %||% ms
}

ms_tex <- function(ms) {
  ms <- ms_order(ms)
  if (!length(ms)) return("0")
  out <- mono_tex(ms[[1]])
  for (m in ms[-1]) out <- if (m$k < 0) paste(out, "-", mono_tex(mono(-m$k, m$f))) else paste(out, "+", mono_tex(m))
  out
}

ms_inv <- function(ms) {
  if (length(ms) == 1) {
    m <- ms[[1]]
    if (m$k == 0) stop("Division by 0.", call. = FALSE)
    return(list(mono(1 / m$k, lapply(m$f, function(fc) { fc[["e"]] <- -fc[["e"]]; fc }))))
  }
  list(atom(ms_expr(ms), c(. = -1)))
}

ms_pow <- function(b, p) {
  if (has_var(p, SYMV$v)) return(list(atom(call("^", ms_expr(b), p))))
  lp <- slin_of(p)
  if (!length(b)) return(list(mono(0)))
  if (length(b) == 1) {
    r <- mono_pow(b[[1]], lp)
    if (!is.null(r)) return(list(r))
  }
  # "Gang ud": (x + 1)^2 = (x + 1)(x + 1) ganges ud, når det er slået til (SYMV$expand)
  if (isTRUE(SYMV$expand) && slin_is_const(lp)) {
    p <- slin_c(lp)
    if (p == round(p) && p >= 2 && p <= 10) {
      out <- b
      for (i in seq_len(p - 1)) out <- ms_mul(out, b)
      return(out)
    }
  }
  list(atom(ms_expr(b), lp))
}

# e^{sum}: led af formen k·ln(B) bliver til B^k, resten samles i e^{…}
ms_exp <- function(ms) {
  out <- mono(1)
  rest <- numeric()
  for (m in ms) {
    is_log <- vapply(m$f, function(fc) is_fn(fc$base, "log") && slin_is_num(fc[["e"]], 1), logical(1))
    others <- m$f[!is_log]
    if (sum(is_log) == 1 && all(vapply(others, fac_free, logical(1)))) {
      lp <- slin_of(mono_expr(mono(m$k, others)))
      use_rule("eln")
      out <- mono_mul(out, atom(m$f[is_log][[1]]$base[[2]], lp))
    } else {
      rest <- slin_add(rest, slin_of(mono_expr(m)))
    }
  }
  if (length(rest)) {
    f <- list()
    f[[".EXP"]] <- list(base = NULL, e = rest)
    out <- mono_mul(out, mono(1, f))
  }
  list(out)
}

ms_of <- function(e, sgn) {
  e <- strip_paren(e)
  if (is_num(e)) return(list(mono(e)))
  # Rene tal-udtryk: et pænt tal (fx 3/2), ellers én blok (fx √(2π)), så der ikke kommer decimaler
  if (is.call(e) && all(all.vars(e) %in% "pi")) {
    v <- tryCatch(eval(e, baseenv()), error = function(err) NA)
    if (is_num(v) && is.finite(v) && !is.null(rat(v))) return(list(mono(rat(v)[1] / rat(v)[2])))
    if (!is_fn(e, "-") && !is_fn(e, "/") && !is_fn(e, "*")) return(list(atom(e)))
  }
  if (is.symbol(e)) return(list(atom(e)))
  f <- as.character(e[[1]])
  a <- as.list(e)[-1]
  rec <- function(x) ms_of(x, sgn)
  switch(f,
    "+" = if (length(a) == 1) rec(a[[1]]) else ms_add(rec(a[[1]]), rec(a[[2]])),
    "-" = if (length(a) == 1) ms_neg(rec(a[[1]])) else ms_add(rec(a[[1]]), ms_neg(rec(a[[2]]))),
    "*" = ms_mul(rec(a[[1]]), rec(a[[2]])),
    "/" = ms_mul(rec(a[[1]]), ms_inv(rec(a[[2]]))),
    "^" = ms_pow(rec(a[[1]]), a[[2]]),
    "sqrt" = ms_pow(rec(a[[1]]), call("/", 1, 2)),
    "exp" = ms_exp(rec(a[[1]])),
    "log" = list(atom(call("log", ms_expr(rec(a[[1]]))))),
    "abs" = {
      s <- sgn(a[[1]])
      if (is.na(s)) list(atom(call("abs", ms_expr(rec(a[[1]]))))) else if (s > 0) rec(a[[1]]) else ms_neg(rec(a[[1]]))
    },
    {
      # Andre funktioner: et pænt tal, hvis de ikke har variable (fx gamma(3) = 2), ellers en blok
      if (!length(all.vars(e))) {
        v <- eval(e, baseenv())
        if (is_num(v) && is.finite(v) && !is.null(rat(v))) return(list(mono(rat(v)[1] / rat(v)[2])))
      }
      list(atom(e))
    })
}

# Punkter inde i (lo, hi) til tjek og fortegn
y_pts <- function(lo, hi) {
  if (is.finite(lo) && is.finite(hi)) return(lo + (hi - lo) * c(0.13, 0.37, 0.61, 0.89))
  if (is.finite(lo)) return(lo + c(0.3, 1, 2.5, 7))
  if (is.finite(hi)) return(hi - c(0.3, 1, 2.5, 7))
  c(-3, -0.7, 0.4, 2.2)
}

# f_Y(y) = Σ f_X(h_i(y)) |h_i'(y)| symbolsk og forenklet. NULL, hvis det ikke lykkes,
# eller hvis det forenklede udtryk ikke stemmer med den numeriske f_Y.
sym_fY <- function(f_lang, hs, consts, ylo, yhi, fY, cval = NULL) {
  pts <- y_pts(ylo, yhi)
  ev <- function(e) {
    v <- suppressWarnings(eval(e, list2env(c(list(y = pts), consts), parent = baseenv())))
    if (length(v) == 1) rep(v, length(pts)) else v
  }
  sgn <- function(e) {
    v <- tryCatch(ev(e), error = function(err) NA)
    if (any(!is.finite(v))) NA else if (all(v > 0)) 1 else if (all(v < 0)) -1 else NA
  }
  terms <- list()
  for (h in hs) {
    dh <- tryCatch(D(h, "y"), error = function(e) NULL)
    if (is.null(dh)) return(NULL)
    fh <- do.call(substitute, list(f_lang, c(list(x = call("(", h)), if (!is.null(cval)) list(c = snap(cval)))))
    s <- sgn(dh)
    if (is.na(s)) return(NULL)
    terms <- c(terms, list(call("*", fh, if (s > 0) dh else call("-", call("(", dh)))))
  }
  total <- Reduce(function(a, b) call("+", a, b), terms)
  ms <- tryCatch(ms_of(total, sgn), error = function(e) NULL)
  if (is.null(ms)) return(NULL)
  ms <- ms_collect_poly(ms, sgn)
  ex <- ms_expr(ms)
  ok <- tryCatch({
    a <- ev(ex)
    b <- fY(pts)
    all(is.finite(a)) && max(abs(a - b)) <= 1e-6 * max(1, abs(b))
  }, error = function(e) FALSE)
  if (!ok) return(NULL)
  list(tex = ms_tex(ms), expr = ex)
}

# Potenser med halve eksponenter som kvadratrod, til afskrift: θ^{1/2} → √θ, θ^{3/2} → θ√θ, og et led med negative
# eksponenter som brøk: \frac{1}{3} θ^{-1/2} x^{3} → \frac{x^{3}}{3 √θ}. Led, der ikke er et rent produkt af en
# koefficient og potenser (fx med \left( … \right)), får kun kvadratrødderne
tex_pretty_pow <- function(t) {
  base_re <- "([A-Za-z]|\\\\[A-Za-z]+|[A-Za-z]_\\{?[0-9]+\\}?)"
  exp_re <- "(-?[0-9]+|-?\\\\frac\\{[0-9]+\\}\\{[0-9]+\\})"
  ev <- function(s) { neg <- startsWith(s, "-"); s <- sub("^-", "", s)
    v <- if (startsWith(s, "\\frac")) { d <- as.numeric(regmatches(s, gregexpr("[0-9]+", s))[[1]]); d[1] / d[2] } else as.numeric(s)
    if (neg) -v else v }
  pw <- function(b, k) {
    if (abs(k - 1) < 1e-12) return(b)
    if (abs(k * 2 - round(k * 2)) < 1e-12 && round(k * 2) %% 2 == 1) {
      w <- (round(k * 2) - 1) / 2
      return(paste0(if (w == 1) paste0(b, " ") else if (w > 1) sprintf("%s^{%d} ", b, w), sprintf("\\sqrt{%s}", b)))
    }
    sprintf("%s^{%s}", b, val_tex(k))
  }
  term <- function(s) {
    f <- strsplit(s, " ", fixed = TRUE)[[1]]
    coef <- 1; num <- character(); den <- character()
    for (x in f) {
      if (grepl("^-?([0-9]+|\\\\frac\\{[0-9]+\\}\\{[0-9]+\\})$", x)) { coef <- coef * ev(x); next }
      m <- regmatches(x, regexec(sprintf("^%s(\\^\\{%s\\})?$", base_re, exp_re), x))[[1]]
      if (!length(m)) return(NULL)
      k <- if (nzchar(m[3])) ev(m[4]) else 1
      if (k < 0) den <- c(den, pw(m[2], -k)) else num <- c(num, pw(m[2], k))
    }
    if (!length(den)) return(NULL)
    fr <- as_fraction(abs(coef)) %||% c(abs(coef), 1)
    top <- paste(c(if (fr[1] != 1 || !length(num)) fmt(fr[1]), num), collapse = " ")
    bot <- paste(c(if (fr[2] != 1) fmt(fr[2]), den), collapse = " ")
    sprintf("%s\\frac{%s}{%s}", if (coef < 0) "-" else "", top, bot)
  }
  # Leddene adskilles af " + " og " - ". Dele med \\left( … \\right) røres ikke
  parts <- strsplit(gsub(" ([+-]) ", "\001\\1\001", t), "\001", fixed = TRUE)[[1]]
  out <- vapply(parts, function(p) {
    if (p %in% c("+", "-") || grepl("\\left", p, fixed = TRUE)) return(p)
    r <- tryCatch(term(p), error = function(e) NULL)
    if (is.null(r)) p else r
  }, "")
  t <- paste(out, collapse = " ")
  # Halve eksponenter, der er tilbage (også inde i parenteser)
  rpl <- c("\\\\sqrt{\\1}", "\\1 \\\\sqrt{\\1}", "\\1^{2} \\\\sqrt{\\1}")
  for (i in 1:3) t <- gsub(sprintf("%s\\^\\{\\\\frac\\{%d\\}\\{2\\}\\}", base_re, 2 * i - 1), rpl[i], t, perl = TRUE)
  t
}

# Forenkl et udtryk i x (fx g(x)·f_X(x) = sin(x)/3 · 3e^{-3x} = sin(x)e^{-3x}) og tjek det numerisk mod
# check(x) i punkter inde i (lo, hi). NULL, hvis forenklingen fejler eller ikke stemmer
sym_simplify_x <- function(e, lo, hi, check) {
  pts <- y_pts(lo, hi)
  sgn <- function(a) {
    v <- tryCatch(suppressWarnings(eval(a, list2env(list(x = pts), parent = SAFE_ENV))), error = function(err) NA)
    if (length(v) == 1) v <- rep(v, length(pts))
    if (any(!is.finite(v))) NA else if (all(v > 0)) 1 else if (all(v < 0)) -1 else NA
  }
  ms <- tryCatch(with_var("x", ms_of(e, sgn)), error = function(err) NULL)
  if (is.null(ms)) return(NULL)
  ex <- with_var("x", ms_expr(ms))
  ok <- tryCatch({
    a <- suppressWarnings(eval(ex, list2env(list(x = pts), parent = SAFE_ENV)))
    if (length(a) == 1) a <- rep(a, length(pts))
    b <- check(pts)
    all(is.finite(a)) && max(abs(a - b)) <= 1e-9 * max(1, abs(b))
  }, error = function(err) FALSE)
  if (!ok) return(NULL)
  tex <- tex_pretty_pow(with_var("x", ms_tex(ms)))
  # Pænere til afskrift: (sin(x)) → sin(x), (x + 2)^{1/2} → √(x + 2)
  tex <- gsub("\\\\left\\(\\\\(sin|cos|tan)\\\\left\\(([A-Za-z0-9 +-]+)\\\\right\\)\\\\right\\)", "\\\\\\1(\\2)", tex)
  tex <- gsub("\\\\(sin|cos|tan)\\\\left\\(([A-Za-z0-9 +-]+)\\\\right\\)", "\\\\\\1(\\2)", tex)
  tex <- gsub("\\\\left\\(([^\\\\{}]+)\\\\right\\)\\^\\{\\\\frac\\{1\\}\\{2\\}\\}", "\\\\sqrt{\\1}", tex)
  list(tex = tex, expr = ex)
}
