# Indlæsning af input -------------------------------------------------------
#
# Alle talfelter er tekstfelter, så man kan skrive brøker og udtryk som
# "1/3", "0.2^2", "choose(5,2)/32" eller "1 - exp(-2)".
# Udtryk tjekkes mod en hvidliste, så man får en klar fejlbesked i stedet for
# en kryptisk R-fejl.

SAFE_FUNS <- c(
  "+", "-", "*", "/", "^", "(", ":", "%%", "%in%",
  "==", "!=", "<", ">", "<=", ">=", "&", "|", "!",
  "sqrt", "exp", "log", "log2", "log10", "abs",
  "choose", "factorial", "gamma", "beta", "lgamma", "lchoose",
  "sin", "cos", "tan", "floor", "ceiling", "round",
  "min", "max", "pmin", "pmax", "sum", "prod", "ifelse", "c",
  "pnorm", "dnorm", "qnorm", "pexp", "dexp", "punif", "dunif",
  "dbinom", "pbinom", "dpois", "ppois", "dgamma", "pgamma",
  "qchisq", "pchisq", "dchisq", "qt", "pt", "dt"
)
SAFE_CONSTS <- c("pi", "Inf", "TRUE", "FALSE")

# Miljøet, felterne regnes i. qt, pt og dt bindes til stats' versioner, fordi registret har sin egen
# qt() (opgavetyper), som ellers ville skygge for t-fraktilen.
# Felterne regnes med baseenv() som forælder. Statistikfunktionerne fra listen (pnorm, pbinom, qt …) ligger i
# stats og bindes her, så de findes. qt, pt og dt skal være stats-udgaverne, fordi registrets qt() ellers skygger
SAFE_ENV <- local({
  stat_funs <- intersect(SAFE_FUNS, getNamespaceExports("stats"))
  list2env(mget(stat_funs, envir = asNamespace("stats")), parent = baseenv())
})

check_expr <- function(e, vars = character()) {
  if (is.numeric(e) || is.logical(e)) return(invisible(TRUE))
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (!nm %in% c(vars, SAFE_CONSTS)) {
      # Typiske fejl: exp^(...) i stedet for exp(...), og e i stedet for exp(1)
      if (nm %in% SAFE_FUNS) {
        stop(sprintf("%s is a function and needs brackets. E.g. e^(-4x) is written exp(-4*x), and √x as sqrt(x).", nm),
             call. = FALSE)
      }
      if (nm == "e") stop("Write e^(…) as exp(…), e.g. exp(-4*x). The number e alone is written exp(1).", call. = FALSE)
      hint <- if (length(vars)) paste0(" Allowed variables: ", paste(vars, collapse = ", "), ".") else ""
      stop(sprintf("Unknown name '%s'.%s", nm, hint), call. = FALSE)
    }
    return(invisible(TRUE))
  }
  if (is.call(e)) {
    if (!is.symbol(e[[1]])) stop("Invalid expression.", call. = FALSE)
    fn <- as.character(e[[1]])
    if (fn %in% c("=", "<-")) stop("Use == for equal to, e.g. x == 1 (a single = does not work).", call. = FALSE)
    if (fn %in% c("&&", "||")) stop(sprintf("Use %s instead of %s, e.g. x >= 0 & y >= 0.", substr(fn, 1, 1), fn),
                                    call. = FALSE)
    if (!fn %in% SAFE_FUNS) {
      stop(sprintf("The function '%s' is not allowed here.", fn), call. = FALSE)
    }
    for (a in as.list(e)[-1]) check_expr(a, vars)
    return(invisible(TRUE))
  }
  stop("Invalid expression.", call. = FALSE)
}

# Tegn, der følger med, når man kopierer fra en PDF eller en webside, oversat til tastaturets tegn.
# Samme liste står i www/app.js (MATH_CHARS), som retter tegnene i selve feltet.
MATH_CHARS <- c("−" = "-", "–" = "-", "—" = "-", "×" = "*", "·" = "*", "⋅" = "*",
                "≤" = "<=", "≥" = ">=", "≠" = "!=", "²" = "^2", "³" = "^3",
                "∼" = "~", " " = " ", "⌈" = "ceiling(", "⌉" = ")", "⌊" = "floor(", "⌋" = ")")
norm_math <- function(text) {
  if (!is.character(text)) return(text)
  for (k in names(MATH_CHARS)) text <- gsub(k, MATH_CHARS[[k]], text, fixed = TRUE)
  text
}

parse_safe <- function(text, vars = character()) {
  text <- trimws(norm_math(text))
  if (!nzchar(text)) stop("The field is empty.", call. = FALSE)
  e <- tryCatch(
    str2lang(text),
    error = function(err) {
      tip <- if (grepl("[0-9][a-zA-Z(]", text)) " Remember * between a number and a variable, e.g. 2*x." else ""
      stop(sprintf("Cannot read '%s'.%s", text, tip), call. = FALSE)
    }
  )
  check_expr(e, vars)
  e
}

# Ét tal. Komma accepteres som decimaltegn ("0,25").
parse_num <- function(text, what = "value") {
  if (is.numeric(text)) return(text)
  # Komma er decimaltegn i et rent tal, men skiller argumenter i fx qchisq(0.975, 35)
  text <- trimws(norm_math(text))
  if (!grepl("(", text, fixed = TRUE)) text <- gsub(",", ".", text, fixed = TRUE)
  e <- tryCatch(parse_safe(text), error = function(err) {
    stop(sprintf("%s: %s", what, conditionMessage(err)), call. = FALSE)
  })
  v <- eval(e, SAFE_ENV)
  if (!is.numeric(v) || length(v) != 1 || is.na(v)) {
    stop(sprintf("%s must be a single number.", what), call. = FALSE)
  }
  v
}

# Liste af tal. Adskil med komma eller mellemrum. Bruges ";" som skilletegn,
# må komma bruges som decimaltegn. "1:6" giver 1, 2, ..., 6.
parse_vec <- function(text, what = "liste") {
  text <- trimws(text)
  if (!nzchar(text)) stop(sprintf("%s is empty.", what), call. = FALSE)
  parts <- if (grepl(";", text, fixed = TRUE)) {
    gsub(",", ".", strsplit(text, ";", fixed = TRUE)[[1]], fixed = TRUE)
  } else {
    strsplit(text, "[,[:space:]]+")[[1]]
  }
  parts <- trimws(parts)
  parts <- parts[nzchar(parts)]
  out <- unlist(lapply(parts, function(p) {
    e <- tryCatch(parse_safe(p), error = function(err) {
      stop(sprintf("%s: %s", what, conditionMessage(err)), call. = FALSE)
    })
    eval(e, SAFE_ENV)
  }))
  if (!is.numeric(out) || anyNA(out)) stop(sprintf("%s must consist of numbers.", what), call. = FALSE)
  out
}

# Heltal med tjek
parse_int <- function(text, what = "value", min = -Inf) {
  v <- parse_num(text, what)
  if (abs(v - round(v)) > 1e-9) stop(sprintf("%s must be an integer.", what), call. = FALSE)
  v <- round(v)
  if (v < min) stop(sprintf("%s must be at least %s.", what, min), call. = FALSE)
  v
}

parse_prob <- function(text, what = "probability") {
  v <- parse_num(text, what)
  if (v < -1e-12 || v > 1 + 1e-12) stop(sprintf("%s must lie between 0 and 1 (got %s).", what, fmt_txt(v)),
                                        call. = FALSE)
  min(max(v, 0), 1)
}

# Funktion af én variabel ud fra et udtryk, fx "3*x^2" -> function(x).
# `consts` er faste værdier (fx c = 3), som udtrykket også må bruge.
make_fun <- function(text, var = "x", consts = list()) {
  e <- parse_safe(text, c(var, names(consts)))
  env <- list2env(consts, parent = SAFE_ENV)
  f <- function(v) {
    env[[var]] <- v
    out <- eval(e, env)
    if (length(out) == 1 && length(v) > 1) out <- rep(out, length(v))
    if (length(out) != length(v)) {
      out <- vapply(v, function(vi) { env[[var]] <- vi; as.numeric(eval(e, env)) }, numeric(1))
    }
    as.numeric(out)
  }
  attr(f, "expr") <- e
  f
}

`%||%` <- function(a, b) if (is.null(a)) b else a

expr_has_var <- function(text, name) {
  e <- tryCatch(str2lang(text), error = function(err) NULL)
  !is.null(e) && name %in% all.names(e)
}

# Funktion af flere variable, fx "x + y" med vars = c("x", "y"). Kaldes med en navngiven liste.
make_fun_vars <- function(text, vars, consts = list()) {
  e <- parse_safe(text, c(vars, names(consts)))
  function(vals) {
    env <- list2env(c(vals, consts), parent = baseenv())
    out <- eval(e, env)
    n <- length(vals[[1]])
    if (length(out) == 1 && n > 1) out <- rep(out, n)
    out
  }
}

# Parametre skrevet som "lambda = 2, alpha = 3" -> list(lambda = 2, alpha = 3)
parse_consts <- function(text) {
  text <- trimws(text %||% "")
  if (!nzchar(text)) return(list())
  parts <- trimws(strsplit(text, if (grepl(";", text, fixed = TRUE)) ";" else ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  out <- list()
  for (p in parts) {
    kv <- trimws(strsplit(p, "=", fixed = TRUE)[[1]])
    if (length(kv) != 2 || !grepl("^[A-Za-z][A-Za-z0-9_]*$", kv[1])) {
      stop(sprintf("Parameters are written as name = value, e.g. lambda = 2. Cannot read '%s'.", p), call. = FALSE)
    }
    if (kv[1] %in% c("x", "y", "c")) stop(sprintf("'%s' cannot be used as a parameter name.", kv[1]), call. = FALSE)
    out[[kv[1]]] <- parse_num(kv[2], kv[1])
  }
  out
}

# Tal der må bruge parametrene, fx grænsen "theta"
parse_num_c <- function(text, what, consts = list()) {
  if (!length(consts)) return(parse_num(text, what))
  text <- gsub(",", ".", trimws(text), fixed = TRUE)
  e <- tryCatch(parse_safe(text, names(consts)),
                error = function(err) stop(sprintf("%s: %s", what, conditionMessage(err)), call. = FALSE))
  v <- eval(e, list2env(consts, parent = baseenv()))
  if (!is.numeric(v) || length(v) != 1 || is.na(v)) stop(sprintf("%s must be a single number.", what), call. = FALSE)
  v
}
