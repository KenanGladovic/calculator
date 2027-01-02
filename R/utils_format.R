# Formatering af tal og formler ----------------------------------------------

DIGITS <- 6

# Tal som tekst (til tabeller og fejlbeskeder)
fmt_txt <- function(x, digits = DIGITS) {
  vapply(x, function(v) {
    if (is.na(v)) return("–")
    if (is.infinite(v)) return(if (v > 0) "Inf" else "-Inf")
    if (v != 0 && (abs(v) < 1e-4 || abs(v) >= 1e12)) {
      return(formatC(v, digits = digits - 1, format = "e"))
    }
    format(signif(v, digits), scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
  }, character(1))
}

# Tal som TeX (til formler og mellemregninger)
fmt <- function(x, digits = DIGITS) {
  vapply(x, function(v) {
    if (is.na(v)) return("\\text{–}")
    if (is.infinite(v)) return(if (v > 0) "\\infty" else "-\\infty")
    if (v != 0 && (abs(v) < 1e-4 || abs(v) >= 1e12)) {
      ex <- floor(log10(abs(v)))
      m <- signif(v / 10^ex, digits)
      return(sprintf("%s \\cdot 10^{%d}", format(m, drop0trailing = TRUE), ex))
    }
    format(signif(v, digits), scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
  }, character(1))
}

# Tal i parentes hvis negativt (til indsætning i formler: 3 - (-2))
fmtp <- function(x) ifelse(x < 0, paste0("(", fmt(x), ")"), fmt(x))

# Eksakt brøk hvis tallet (næsten) er en brøk med lille nævner, ellers NULL
as_fraction <- function(x, max_den = 10000, tol = 1e-10) {
  if (!is.finite(x) || abs(x - round(x)) < tol) return(NULL)
  for (d in 2:max_den) {
    n <- round(x * d)
    if (abs(x - n / d) < tol * max(1, abs(x))) {
      g <- gcd(abs(n), d)
      return(c(n / g, d / g))
    }
  }
  NULL
}
gcd <- function(a, b) if (b == 0) a else gcd(b, a %% b)

frac_tex <- function(x) {
  f <- as_fraction(x)
  if (is.null(f)) return(NULL)
  sgn <- if (f[1] < 0) "-" else ""
  sprintf("%s\\frac{%d}{%d}", sgn, abs(f[1]), f[2])
}

# Skabelon: `navn` erstattes med værdien. Tal formateres med fmt().
tpl <- function(.tpl, ...) {
  vals <- list(...)
  out <- .tpl
  for (nm in names(vals)) {
    v <- vals[[nm]]
    s <- if (is.numeric(v)) fmt(v) else as.character(v)
    out <- gsub(paste0("`", nm, "`"), s, out, fixed = TRUE)
  }
  out
}

# R-kode med tal (uden TeX)
rnum <- function(x) {
  vapply(x, function(v) {
    if (is.infinite(v)) return(if (v > 0) "Inf" else "-Inf")
    format(v, digits = 15, scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
  }, character(1))
}

# Et tal til R-kode, hvor et langt decimaltal skrives som brøk: 1/6 i stedet for 0.166666666666667
rnum_code <- function(x) {
  r <- rnum(x)
  if (nchar(r) <= 8) return(r)
  f <- as_fraction(x)
  if (is.null(f)) r else sprintf("%d/%d", f[1], f[2])
}

# R-udtryk -> TeX, så brugerens egne formler vises pænt i mellemregningerne
GREEK <- c("alpha", "beta", "gamma", "delta", "lambda", "mu", "sigma", "theta", "pi")

# Fjern en overflødig ydre parentes, fx i en brøks tæller
unparen <- function(x) if (is.call(x) && identical(x[[1]], as.symbol("("))) x[[2]] else x

to_tex <- function(e) {
  if (is.character(e)) e <- str2lang(e)
  prec <- function(x) {
    if (!is.call(x)) return(10)
    switch(as.character(x[[1]]), "+" = 1, "-" = if (length(x) == 2) 3 else 1,
           "*" = 2, "/" = 2, "^" = 4, 10)
  }
  wrap <- function(x, p) {
    s <- to_tex(x)
    if (prec(x) < p) paste0("\\left(", s, "\\right)") else s
  }
  if (is.numeric(e)) return(fmt(e))
  if (is.logical(e)) return(if (e) "1" else "0")
  if (is.symbol(e)) {
    s <- as.character(e)
    if (s == "Inf") return("\\infty")
    if (s %in% GREEK) return(paste0("\\", s))
    return(s)
  }
  fn <- as.character(e[[1]])
  a <- as.list(e)[-1]
  switch(fn,
    "(" = paste0("\\left(", to_tex(a[[1]]), "\\right)"),
    "+" = paste(to_tex(a[[1]]), "+", wrap(a[[2]], 1)),
    # Unært minus: parentes kun om summer, ikke om produkter (-x·e^x, ikke -(x·e^x))
    "-" = if (length(a) == 1) paste0("-", wrap(a[[1]], 2)) else paste(to_tex(a[[1]]), "-", wrap(a[[2]], 2)),
    # Tal foran et udtryk skrives uden prik, som i hånden: 2x og -½ln(x), men 2 · 3 og c · x²
    "*" = {
      lt <- wrap(a[[1]], 2); rt <- wrap(a[[2]], 2)
      if (!length(all.vars(a[[1]])) && length(all.vars(a[[2]])) && !grepl("^[-0-9]", rt)) paste0(lt, rt) else paste(lt, "\\cdot", rt)
    },
    # Minus foran brøken: -\frac{1}{2}, ikke \frac{-1}{2}
    "/" = {
      num <- unparen(a[[1]])
      if (is.call(num) && identical(num[[1]], as.symbol("-")) && length(num) == 2) {
        sprintf("-\\frac{%s}{%s}", to_tex(unparen(num[[2]])), to_tex(unparen(a[[2]])))
      } else sprintf("\\frac{%s}{%s}", to_tex(num), to_tex(unparen(a[[2]])))
    },
    "^" = sprintf("{%s}^{%s}", wrap(a[[1]], 5), to_tex(a[[2]])),
    "exp" = sprintf("e^{%s}", to_tex(a[[1]])),
    "sqrt" = sprintf("\\sqrt{%s}", to_tex(a[[1]])),
    "log" = sprintf("\\ln\\left(%s\\right)", to_tex(a[[1]])),
    "sin" = sprintf("\\sin\\left(%s\\right)", to_tex(a[[1]])),
    "cos" = sprintf("\\cos\\left(%s\\right)", to_tex(a[[1]])),
    "tan" = sprintf("\\tan\\left(%s\\right)", to_tex(a[[1]])),
    "abs" = sprintf("\\left|%s\\right|", to_tex(a[[1]])),
    "ceiling" = sprintf("\\lceil %s \\rceil", to_tex(a[[1]])),
    "floor" = sprintf("\\lfloor %s \\rfloor", to_tex(a[[1]])),
    "choose" = sprintf("\\binom{%s}{%s}", to_tex(a[[1]]), to_tex(a[[2]])),
    "factorial" = sprintf("%s!", wrap(a[[1]], 5)),
    "gamma" = sprintf("\\Gamma\\left(%s\\right)", to_tex(a[[1]])),
    "<=" = paste(to_tex(a[[1]]), "\\le", to_tex(a[[2]])),
    ">=" = paste(to_tex(a[[1]]), "\\ge", to_tex(a[[2]])),
    "<" = paste(to_tex(a[[1]]), "<", to_tex(a[[2]])),
    ">" = paste(to_tex(a[[1]]), ">", to_tex(a[[2]])),
    "==" = paste(to_tex(a[[1]]), "=", to_tex(a[[2]])),
    "!=" = paste(to_tex(a[[1]]), "\\neq", to_tex(a[[2]])),
    "%%" = paste(wrap(a[[1]], 3), "\\bmod", wrap(a[[2]], 3)),
    "%in%" = paste(to_tex(a[[1]]), "\\in", to_tex(a[[2]])),
    "c" = sprintf("\\{%s\\}", paste(vapply(a, to_tex, character(1)), collapse = ", ")),
    ":" = sprintf("\\{%s, \\ldots, %s\\}", to_tex(a[[1]]), to_tex(a[[2]])),
    "&" = paste(to_tex(a[[1]]), "\\;\\text{and}\\;", to_tex(a[[2]])),
    "|" = paste(to_tex(a[[1]]), "\\;\\text{or}\\;", to_tex(a[[2]])),
    sprintf("\\operatorname{%s}\\left(%s\\right)", fn,
            paste(vapply(a, to_tex, character(1)), collapse = ", "))
  )
}

# Kort liste af led: "a + b + c" eller "a + b + ... + z" hvis mange
sum_tex <- function(terms, max_terms = 8) {
  if (length(terms) <= max_terms) return(paste(terms, collapse = " + "))
  paste(c(terms[1:3], "\\cdots", terms[length(terms)]), collapse = " + ")
}

# Tal og små byggeklodser som TeX ---------------------------------------------------

# Tal som TeX, som eksakt brøk når det er muligt (1/6 i stedet for 0.166667)
val_tex <- function(v) {
  fr <- if (is.finite(v)) frac_tex(v)
  if (is.null(fr)) fmt(v) else fr
}

# Sandsynlighed som TeX: korte decimaltal (0.15) som de står, ellers brøk (1/18)
ptex <- function(v) {
  if (abs(v * 1e4 - round(v * 1e4)) < 1e-8) return(fmt(v))
  fr <- frac_tex(v)
  if (is.null(fr)) fmt(v) else fr
}

# Samme som tekst til tabeller
ptxt <- function(v) vapply(v, function(t) {
  if (!is.finite(t) || abs(t * 1e4 - round(t * 1e4)) < 1e-8) return(fmt_txt(t))
  f <- as_fraction(t, 1000, 1e-10)
  if (is.null(f)) fmt_txt(t) else sprintf("%d/%d", f[1], f[2])
}, "")

# Konstant som TeX: brøk, eller brøk delt med √(2π) eller √π, ellers decimaltal
ctex <- function(C) {
  if (!is.null(frac_tex(C)) || abs(C - round(C)) < 1e-12) return(val_tex(C))
  for (r in list(list(v = sqrt(2 * pi), tex = "\\sqrt{2\\pi}"), list(v = sqrt(pi), tex = "\\sqrt{\\pi}"))) {
    k <- snap(C * r$v, 1e-9)
    if (abs(k - C * r$v) < 1e-9 && (abs(k - round(k)) < 1e-12 || !is.null(frac_tex(k)))) {
      return(sprintf("\\frac{%s}{%s}", val_tex(k), r$tex))
    }
  }
  fmt(C)
}

# Stykkevis formel: rows er en liste af c(udtryk, betingelse)
cases_tex <- function(rows) {
  sprintf("\\begin{cases} %s \\end{cases}",
          paste(vapply(rows, function(r) paste(r[1], "&", r[2]), ""), collapse = " \\\\ "))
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

# Koefficient gange et TeX-udtryk, fx "\frac{3}{10}\lambda"
coef_tex <- function(k, t) {
  if (abs(k) < 1e-15) return("0")
  if (abs(k - 1) < 1e-12) return(t)
  if (abs(k + 1) < 1e-12) return(paste0("-", t))
  sep <- if (grepl("^\\\\frac|^[0-9]", t) || top_pm(t)) " \\cdot " else " "
  paste0(val_tex(k), sep, if (top_pm(t)) sprintf("\\left(%s\\right)", t) else t)
}

# x og y bliver til X og Y i en TeX-streng, også i 2x (men ikke i \max eller exp)
up_xy <- function(tex) gsub("(?<![A-Za-z\\\\])y(?![A-Za-z])", "Y",
                            gsub("(?<![A-Za-z\\\\])x(?![A-Za-z])", "X", tex, perl = TRUE), perl = TRUE)

# Udtryk i x (og y) som TeX med store bogstaver: x^2 -> {X}^{2}
var_tex <- function(expr) up_xy(to_tex(str2lang(expr)))

# Pæne tal: brøker og kendte konstanter ---------------------------------------------

# Snap et tal til en pæn brøk, hvis det næsten er én
snap <- function(v, tol = 1e-7) {
  if (!is.finite(v)) return(v)
  if (abs(v) < tol) return(0)
  if (abs(v - round(v)) < tol * max(1, abs(v))) return(round(v))
  fr <- as_fraction(v, max_den = 1000, tol = tol)
  if (!is.null(fr)) fr[1] / fr[2] else v
}

# Lille brøk (nævner højst maxden) eller NULL. Store nævnere ville "genkende" alt.
small_frac <- function(x, maxden = 60) {
  if (abs(x - round(x)) < 1e-10) return(round(x))
  f <- as_fraction(x, maxden, 1e-10)
  if (is.null(f)) NULL else f[1] / f[2]
}

# Genkend en konstant: brøk, eller brøk gange π, e, √2, √3, ln 2 osv. Ellers NULL
recognize_constant <- function(v) {
  if (!is.finite(v)) return(NULL)
  if (abs(v - round(v)) < 1e-10) return(fmt(round(v)))
  if (!is.null(small_frac(v, 1000))) return(val_tex(small_frac(v, 1000)))
  known <- list(list(k = pi, tex = "\\pi"), list(k = exp(1), tex = "e"), list(k = sqrt(2), tex = "\\sqrt{2}"),
                list(k = sqrt(3), tex = "\\sqrt{3}"), list(k = log(2), tex = "\\ln 2"),
                list(k = log(3), tex = "\\ln 3"),
                list(k = pi^2, tex = "\\pi^2"), list(k = sqrt(pi), tex = "\\sqrt{\\pi}"))
  for (c in known) {
    s <- small_frac(v / c$k)
    if (!is.null(s) && s != 0) {
      coef <- if (s == 1) "" else if (s == -1) "-" else val_tex(s)
      return(paste0(coef, c$tex))
    }
  }
  # a + b·π, a + b·e eller a + b·ln 2 med små brøker (fx e - 2 eller 4 ln 2 - 7/4 fra partiel integration)
  for (c in known[c(1, 2, 5, 6)]) for (b in c(-6:-1, 1:6)) {
    a <- small_frac(v - b * c$k, 12)
    if (!is.null(a)) {
      bt <- if (b == 1) c$tex else if (b == -1) paste0("-", c$tex) else paste0(b, c$tex)
      at <- val_tex(a)
      return(if (abs(a) < 1e-12) bt else if (a > 0) paste(bt, "+", at) else paste(bt, "-", val_tex(-a)))
    }
  }
  # Polynomium i e af grad 2, fx e² − 2e + 1 = E[e^{X+Y}] for to uafhængige Uniform(0, 1)
  e1 <- exp(1)
  for (b2 in c(-4:-1, 1:4)) for (b1 in -6:6) {
    a <- small_frac(v - b2 * e1^2 - b1 * e1, 12)
    if (!is.null(a)) {
      term <- function(k, tex, first) {
        if (k == 0) return("")
        mag <- if (abs(k) == 1 && nzchar(tex)) "" else val_tex(abs(k))
        paste0(if (k < 0) (if (first) "-" else " - ") else if (first) "" else " + ", mag, tex)
      }
      return(paste0(term(b2, "e^{2}", TRUE), term(b1, "e", FALSE), term(a, "", FALSE)))
    }
  }
  NULL
}

# Et tal i anden, med parentes om brøker og negative tal: (1/3)^2
sq_tex <- function(v) {
  t <- ptex(v)
  if (v < 0 || grepl("frac", t, fixed = TRUE)) sprintf("\\left(%s\\right)^2", t) else paste0(t, "^2")
}
