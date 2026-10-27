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
    "&" = paste(to_tex(a[[1]]), "\\;\\text{og}\\;", to_tex(a[[2]])),
    "|" = paste(to_tex(a[[1]]), "\\;\\text{eller}\\;", to_tex(a[[2]])),
    sprintf("\\operatorname{%s}\\left(%s\\right)", fn,
            paste(vapply(a, to_tex, character(1)), collapse = ", "))
  )
}

# Kort liste af led: "a + b + c" eller "a + b + ... + z" hvis mange
sum_tex <- function(terms, max_terms = 8) {
  if (length(terms) <= max_terms) return(paste(terms, collapse = " + "))
  paste(c(terms[1:3], "\\cdots", terms[length(terms)]), collapse = " + ")
}
