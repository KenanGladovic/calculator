# Multiple choice-tjek: sådan er input læst (vises lige under de to tekstfelter) ---------------------------------
#
# Visningen bruger samme parser som beregningen (mc_scenario_blocks, mc_parse_scenario, mc_parse_claims,
# mc_claim_lang, mc_tex og for hændelser mce_parse/mce_tex), så den aldrig viser noget andet end det, der regnes på.
# Den bygger ingen fordelinger med simulering og regner ingen påstande. Resultatet er en liste af rækker:
#   list(tex = TeX, note = tekst (må indeholde \( \)), table = data.frame, nr = påstandens nummer,
#        error = grunden, raw = brugerens tekst, unknown = ukendte navne)
# Modulet (R/mod_vaerktoej_mc.R) laver HTML ud af rækkerne og escaper al tekst.

mcv_err_msg <- function(e) sub("^Cannot read the line '.*'\\. ", "", conditionMessage(e))

# De vigtigste tal for en standardfordeling, fx "mean 2, variance 9, sd 3". Parametre, der ikke er tal
# (fx theta), står som symboler
mcv_dist_summary <- function(call) {
  if (!is.call(call)) return(NULL)
  nm <- tolower(as.character(call[[1]]))
  a <- as.list(call)[-1]
  val <- function(tmpl) {
    e <- do.call(substitute, list(tmpl, setNames(a[seq_len(min(length(a), 2))], c("p1", "p2")[seq_len(min(length(a), 2))])))
    v <- tryCatch(eval(e, baseenv()), error = function(err) NULL)
    if (is.numeric(v) && length(v) == 1 && is.finite(v)) val_tex(v) else to_tex(e)
  }
  it <- function(label, tmpl) sprintf("%s \\(%s\\)", label, val(tmpl))
  need <- c(n = 2, normal = 2, exponential = 1, poisson = 1, geometric = 1, pascal = 2, binomial = 2, bernoulli = 1,
            uniform = 2, gamma = 2, chisq = 1, t = 1)
  if (!nm %in% names(need) || length(a) < need[[nm]]) return(NULL)
  parts <- switch(nm,
    n = , normal = c(it("mean", quote(p1)), it("variance", quote(p2)), it("sd", quote(sqrt(p2)))),
    exponential = c(it("rate \\(\\lambda\\) =", quote(p1)), it("mean", quote(1 / p1))),
    poisson = c(it("mean = variance =", quote(p1)), "values \\(0, 1, 2, \\ldots\\)"),
    geometric = c("counts trials: values \\(1, 2, 3, \\ldots\\)", it("mean", quote(1 / p1))),
    pascal = c(sprintf("counts trials: values \\(%s, %s + 1, \\ldots\\)", val(quote(p1)), val(quote(p1))), it("mean", quote(p1 / p2))),
    binomial = c(sprintf("values \\(0, 1, \\ldots, %s\\)", val(quote(p1))), it("mean", quote(p1 * p2))),
    bernoulli = c("values \\(0\\) and \\(1\\)", it("\\(P(X = 1)\\) =", quote(p1))),
    uniform = c(sprintf("on \\((%s, %s)\\)", val(quote(p1)), val(quote(p2))), it("mean", quote((p1 + p2) / 2))),
    gamma = c(it("shape \\(\\alpha\\) =", quote(p1)), it("rate \\(\\lambda\\) =", quote(p2)), it("mean", quote(p1 / p2))),
    chisq = c(it("mean", quote(p1)), it("variance", quote(2 * p1))),
    t = c("symmetric around \\(0\\)", it("degrees of freedom", quote(p1))))
  paste(parts, collapse = ", ")
}

# En betingelse som TeX: "0 < x < 2" og "otherwise"
mcv_cond_tex <- function(cond) {
  c0 <- trimws(cond)
  if (tolower(gsub("\\s+", "", c0)) %in% MC_OTHERWISE) return("\\text{otherwise}")
  ops <- c("<=" = "\\le", ">=" = "\\ge", "<" = "<", ">" = ">")
  parts <- strsplit(c0, "(<=|>=|<|>)", perl = TRUE)[[1]]
  found <- regmatches(c0, gregexpr("<=|>=|<|>", c0))[[1]]
  if (length(parts) != length(found) + 1) return(sprintf("\\text{%s}", c0))
  side <- vapply(parts, function(p) tryCatch(to_tex(str2lang(trimws(p))), error = function(e) trimws(p)), "")
  out <- side[1]
  for (k in seq_along(found)) out <- paste(out, ops[[found[k]]], side[k + 1])
  out
}

# Stykkerne fra en blok som gaffelforskrift
mcv_cases_tex <- function(b) {
  lhs <- switch(b$kind, cdf = sprintf("F_{%s}(x)", b$name), pdf = sprintf("f_{%s}(x)", b$name), b$name)
  rows <- vapply(b$rows, function(r) {
    f <- tryCatch(to_tex(str2lang(gsub("\\|([^|]+)\\|", "abs(\\1)", r[1]))), error = function(e) sprintf("\\text{%s}", r[1]))
    sprintf("%s & %s", f, mcv_cond_tex(r[2]))
  }, "")
  sprintf("%s = \\begin{cases} %s \\end{cases}", lhs, paste(rows, collapse = " \\\\ "))
}

MCV_PARAM_TEX <- c(pos = "%s > 0", unit = "%s \\in (0, 1)", int = "%s \\in \\{1, 2, 3, \\ldots\\}", big = "%s \\to \\infty",
                   real = "%s \\in \\mathbb{R}")

# Én linje (efter blokkene er oversat) som række
mcv_scen_row <- function(ln, sp, blocks) {
  blk <- Filter(function(b) identical(b$line, ln), blocks)
  if (grepl("^parameter\\s", ln)) {
    nm <- regmatches(ln, regexec("^parameter\\s+([A-Za-z][A-Za-z0-9_]*)", ln))[[1]][2]
    kind <- sp$params[[nm]]
    return(list(tex = sprintf(MCV_PARAM_TEX[[kind]], to_tex(as.symbol(nm))),
                note = if (kind == "big") "only large values count (the limit)" else "several values are tried"))
  }
  if (grepl("^(uafh(æ|ae)ngige|independent)\\s*:", ln)) {
    nms <- trimws(strsplit(sub("^[^:]*:", "", ln), ",", fixed = TRUE)[[1]]); nms <- nms[nzchar(nms)]
    return(list(tex = paste(vapply(nms, function(v) to_tex(as.symbol(v)), ""), collapse = ", "), note = "are independent"))
  }
  if (grepl("^\\(", ln)) {
    vars <- regmatches(ln, regexec("^\\(\\s*([A-Za-z]\\w*)\\s*,\\s*([A-Za-z]\\w*)", ln))[[1]][2:3]
    tb <- Filter(function(t) identical(t$vars, vars), sp$tables)[[1]]
    return(list(tex = sprintf("(%s, %s) \\text{ joint table}", vars[1], vars[2]), table = mc_table_df(tb),
                note = sprintf("the probabilities sum to %s; the marginals are in the last row and column", fmt_txt(sum(tb$p)))))
  }
  if (grepl("^[A-Za-z]\\w*\\s*~", ln)) {
    nm <- sub("\\s*~.*$", "", ln)
    call <- sp$dists[[nm]]
    fn <- if (is.call(call)) tolower(as.character(call[[1]])) else ""
    if (length(blk)) {
      note <- if (fn == "pmf") "the CDF only jumps, so X is discrete" else NULL
      return(list(tex = mcv_cases_tex(blk[[1]]), note = note))
    }
    # Fordelingen prøves bygget med tal (uden simulering), så fx Uniform(2, 1) eller et ukendt navn vises som fejl her
    if (!fn %in% c("pdf", "cdf") && !length(setdiff(all.vars(call), c("pi")))) mc_build_rv(call)
    if (fn == "pmf") {
      x <- tryCatch(eval(call[[2]], baseenv()), error = function(e) NULL); p <- tryCatch(eval(call[[3]], baseenv()), error = function(e) NULL)
      tab <- if (is.numeric(x) && is.numeric(p) && length(x) == length(p)) {
        df <- as.data.frame(t(c(fmt_txt(x))), stringsAsFactors = FALSE)
        df <- rbind(df, fmt_txt(p)); names(df) <- paste0("c", seq_along(x))
        cbind(data.frame(" " = c("x", sprintf("P(%s = x)", nm)), check.names = FALSE), df)
      }
      return(list(tex = sprintf("%s \\text{ has the PMF}", nm), table = tab,
                  note = if (is.numeric(x) && is.numeric(p)) sprintf("mean \\(%s\\)", val_tex(sum(x * p)))))
    }
    if (fn %in% c("pdf", "cdf")) {
      lhs <- if (fn == "pdf") sprintf("f_{%s}(x)", nm) else sprintf("F_{%s}(x)", nm)
      return(list(tex = sprintf("%s = %s \\text{ for } %s < x < %s", lhs, to_tex(call[[2]]), to_tex(call[[3]]), to_tex(call[[4]]))))
    }
    return(list(tex = sprintf("%s \\sim %s", nm, mc_tex(call)), note = mcv_dist_summary(call)))
  }
  # Afledt variabel
  nm <- sub("\\s*=.*$", "", ln)
  if (length(blk)) return(list(tex = mcv_cases_tex(blk[[1]]), note = "derived variable"))
  list(tex = sprintf("%s = %s", nm, to_tex(sp$derived[[nm]])), note = "derived variable")
}

# Variable (blokke), der hverken står på en fælles independent:-linje eller i samme tabel
mcv_not_independent <- function(sp) {
  blocks <- c(as.list(names(sp$dists)), lapply(sp$tables, `[[`, "vars"))
  if (length(blocks) < 2) return(NULL)
  pairs <- character()
  for (ij in combn(length(blocks), 2, simplify = FALSE)) {
    a <- blocks[[ij[1]]]; b <- blocks[[ij[2]]]
    ok <- any(vapply(sp$indep, function(g) any(a %in% g) && any(b %in% g), logical(1)))
    if (!ok) pairs <- c(pairs, sprintf("%s and %s", a[1], b[1]))
  }
  if (length(pairs)) pairs else NULL
}

mc_view_scenario <- function(text) {
  text <- mc_greek(norm_math(text %||% ""))
  if (!nzchar(trimws(text))) return(list())
  if (mc_is_events(text)) return(mcv_events_scenario(text))
  if (mc_is_markov(text)) return(mcv_markov_scenario(text))
  bl <- tryCatch(mc_scenario_blocks(text), error = function(e) e)
  if (inherits(bl, "error")) return(list(list(error = conditionMessage(bl), raw = "")))
  # Linjerne læses én ad gangen oven på de gode linjer før dem, så kun den dårlige linje markeres
  good <- character(); rows <- list()
  for (ln in mc_lines(bl$text)) {
    err <- tryCatch({ mc_parse_scenario(paste(c(good, ln), collapse = "\n")); NULL }, error = mcv_err_msg)
    if (is.null(err)) {
      sp <- mc_parse_scenario(paste(c(good, ln), collapse = "\n"))
      r <- tryCatch(mcv_scen_row(ln, sp, bl$blocks), error = function(e) list(error = mcv_err_msg(e), raw = ln))
      if (is.null(r$error)) good <- c(good, ln)
      rows <- c(rows, list(r))
    } else {
      rows <- c(rows, list(list(error = err, raw = ln)))
    }
  }
  if (length(good)) {
    sp <- mc_parse_scenario(paste(good, collapse = "\n"))
    ni <- mcv_not_independent(sp)
    if (length(ni)) rows <- c(rows, list(list(note = sprintf("Not declared independent: %s. Statements that need both cannot be checked.",
                                                             paste(ni, collapse = "; ")))))
  }
  rows
}

# Hændelser: hver linje læst med mce_parse
mcv_events_scenario <- function(text) {
  L <- mc_lines(text)
  lapply(L, function(ln) {
    if (grepl("^\\s*(events|hændelser|haendelser)\\s*:", ln, ignore.case = TRUE)) {
      ev <- trimws(strsplit(sub("^[^:]*:", "", ln), "[,;[:space:]]+")[[1]]); ev <- ev[nzchar(ev)]
      return(list(tex = paste(ev, collapse = ", "), note = sprintf("events, %d atoms (at most 4 events)", 2^length(ev))))
    }
    if (grepl("^\\s*(independent|uafhængige|uafhaengige)\\s*:", ln, ignore.case = TRUE)) {
      nm <- trimws(strsplit(sub("^[^:]*:", "", ln), "[,;[:space:]]+")[[1]])
      return(list(tex = paste(nm[nzchar(nm)], collapse = ", "), note = "are independent"))
    }
    tryCatch(list(tex = mce_tex(mce_parse(ln))), error = function(e) list(error = conditionMessage(e), raw = ln))
  })
}

# Markovkæde: A viser matricen med rækkesummer, tilstande og start (diagram = TRUE: modulet tegner diagrammet),
# B viser antagelserne i ord
mcv_markov_scenario <- function(text) {
  sc <- tryCatch(mkc_scenario(text, check_rows = FALSE), error = function(e) e)
  if (inherits(sc, "error")) return(list(list(error = conditionMessage(sc), raw = "")))
  if (sc$mode == "B") {
    rows <- list(list(note = "Any finite Markov chain. The tool looks for a counterexample among small chains; a statement without one is only true if a theorem says so."))
    for (k in seq_along(sc$assume)) rows <- c(rows, list(list(note = paste("Assumption:", mkc_english(sc$assume[[k]]$e, sc$assume[[k]]$probs)))))
    return(rows)
  }
  P <- sc$P; rs <- rowSums(P)
  tab <- data.frame(from = sc$states, check.names = FALSE)
  for (k in seq_along(sc$states)) tab[[sc$states[k]]] <- vapply(P[, k], mk_txt, "")
  tab[["sum"]] <- ifelse(abs(rs - 1) > 1e-8, paste(vapply(rs, mk_txt, ""), "≠ 1"), "1")
  rows <- list(list(tex = "P", note = sprintf("transition matrix with %d states (rows: from, columns: to)", length(sc$states)),
                    table = tab, diagram = all(abs(rs - 1) <= 1e-8) && all(P >= 0)))
  bad <- which(abs(rs - 1) > 1e-8)
  if (length(bad)) rows <- c(rows, list(list(error = sprintf("The row for state %s sums to %s, not 1. Each row of P must sum to 1.",
                                                             sc$states[bad[1]], mk_txt(rs[bad[1]])), raw = "")))
  st <- sc$start
  rows <- c(rows, list(if (is.null(st) || !length(st)) {
    list(note = "No start given. Statements such as P(X2 = 1) without a condition need a start: add start: X0 = 3.")
  } else {
    t0 <- attr(st, "t") %||% 0
    if (sum(st == 1) == 1) list(tex = sprintf("X_{%s} = %s", t0, sc$states[st == 1]), note = "the start")
    else list(tex = sprintf("X_{%s} \\sim (%s)", t0, paste(vapply(st, mk_txt, ""), collapse = ", ")), note = "the start distribution")
  }))
  rows
}

# Påstande ------------------------------------------------------------------------------------------------------
MCV_OPS <- c("==", "!=", "<", "<=", ">", ">=", "~", "+", "-", "*", "/", "^", "(", "|", "||", "&&", "&", "!", "%in%", "%%", "c")
MCV_PREDICATES <- c("uafh", "samme", "kontinuert", "diskret")
MCV_DISTS <- c("chisq", "bernoulli", "binomial", "geometric", "pascal", "poisson", "uniform", "exponential", "gamma", "n",
               "normal", "t")
# Navne, der foreslås ved en stavefejl ("Did you mean cor?")
MCV_SUGGEST <- c("E", "Var", "sd", "Cov", "cor", "P", "quantile", "median", "independent", "same", "continuous", "discrete",
                 "R", "mean_n", "exp", "log", "sqrt", "abs", "min", "max")

mcv_fun_names <- function(e) {
  if (!is.call(e)) return(character())
  f <- if (is.symbol(e[[1]])) as.character(e[[1]]) else ""
  c(f, unlist(lapply(as.list(e)[-1], mcv_fun_names)))
}

mcv_suggest <- function(f) {
  d <- adist(tolower(f), tolower(MCV_SUGGEST))
  if (min(d) <= 2) sprintf(" Did you mean %s?", MCV_SUGGEST[which.min(d)]) else ""
}

# Korte forklaringer, hvor notationen let misforstås
mcv_claim_notes <- function(e) {
  out <- character()
  f <- if (is.call(e)) as.character(e[[1]]) else ""
  zero <- function(x) is.numeric(x) && length(x) == 1 && x == 0
  if (f %in% c("<", ">", "==") && (is_fn(e[[2]], "Cov") || is_fn(e[[2]], "cor")) && zero(e[[3]])) {
    out <- c(out, switch(f, "<" = "negatively correlated", ">" = "positively correlated", "==" = "uncorrelated (not the same as independent)"))
  }
  fs <- mcv_fun_names(e)
  if ("samme" %in% fs) out <- c(out, "same distribution (not that the variables are equal)")
  if ("uafh" %in% fs) out <- c(out, "independent")
  if ("|" %in% fs) out <- c(out, "| means \"given\"")
  if ("mean_n" %in% fs) out <- c(out, "mean of n independent copies")
  if (length(out)) paste(out, collapse = "; ") else NULL
}

mc_view_claims <- function(text, scenario = "") {
  scenario <- mc_greek(norm_math(scenario %||% ""))
  claims <- mc_parse_claims(mc_greek(norm_math(text %||% "")))
  events <- mc_is_events(scenario)
  if (!events && mc_is_markov(scenario)) return(mcv_markov_claims(claims, scenario))
  known <- if (events) {
    ln <- grep("^\\s*(events|hændelser|haendelser)\\s*:", mc_lines(scenario), ignore.case = TRUE, value = TRUE)[1]
    ev <- trimws(strsplit(sub("^[^:]*:", "", ln), "[,;[:space:]]+")[[1]]); c(ev[nzchar(ev)], "empty", "S", "Omega")
  } else tryCatch({
    sp <- mc_parse_scenario(scenario)
    c(sp$order, names(sp$params), names(sp$derived))
  }, error = function(e) NULL)
  lapply(claims, function(cl) {
    row <- list(nr = cl$nr, raw = cl$txt)
    if (events) {
      e <- tryCatch(mce_parse(cl$txt), error = function(err) err)
      if (inherits(e, "error")) return(c(row, list(error = conditionMessage(e))))
      row$tex <- mce_tex(e)
      vars <- setdiff(all.vars(e), c("c", "pi"))
    } else {
      e <- tryCatch(mc_claim_lang(cl$txt), error = function(err) NULL)
      if (is.null(e)) return(c(row, list(error = "check brackets and signs such as == and <=. A double inequality 1 <= X <= 2 must be written 1 <= X and X <= 2.")))
      f <- if (is.call(e)) as.character(e[[1]]) else ""
      if (!f %in% c("==", "!=", "<", "<=", ">", ">=", "~", MCV_PREDICATES)) {
        return(c(row, list(error = "a claim must be a comparison (==, <, …), a distribution claim (~) or independent(), same(), continuous(), discrete().")))
      }
      allowed <- c(MC_QFUNS, MCV_OPS, MCV_PREDICATES, MCV_DISTS, "mean_n", "R", "set", "set_open", "interval", SAFE_FUNS)
      bad <- setdiff(unique(mcv_fun_names(e)), allowed)
      bad <- bad[!tolower(bad) %in% MCV_DISTS & nzchar(bad)]
      if (length(bad)) return(c(row, list(error = sprintf("unknown function %s().%s", bad[1], mcv_suggest(bad[1])))))
      row$tex <- mc_tex(e)
      row$note <- mcv_claim_notes(e)
      # Symboler på højre side af ~ (fx N) og indre funktionsnavne er ikke variable
      vars <- all.vars(e)
    }
    if (!is.null(known)) {
      unk <- setdiff(vars, c(known, "pi", "Inf", "x", "T", "F"))
      if (length(unk)) row$unknown <- unk
    }
    row
  })
}

# Markovkæde: hver påstand i almindeligt engelsk, læst med samme parser som beregningen
mcv_markov_claims <- function(claims, scenario) {
  sc <- tryCatch(mkc_scenario(scenario, check_rows = FALSE), error = function(e) NULL)
  general <- !is.null(sc) && sc$mode == "B"
  lapply(claims, function(cl) {
    row <- list(nr = cl$nr, raw = cl$txt)
    p <- tryCatch(mkc_parse(cl$txt, if (!general && !is.null(sc)) sc$states, general), error = function(e) e)
    if (inherits(p, "error")) return(c(row, list(error = conditionMessage(p))))
    c(row, list(note = mkc_claim_english(p, general)))
  })
}
