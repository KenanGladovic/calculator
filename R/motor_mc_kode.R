# Læs Monte Carlo-kode uden at køre den (siden Simulering, tilstanden "R code: which integral?") --------------
#
# Koden parses med parse(text = ) og gennemgås som kaldstræ. Kun hvidlistede funktioner er tilladt, og intet
# af brugerens tekst evalueres: konstanter regnes med parse_safe() i SAFE_ENV, og g(x) laves med make_fun().
# Hver r*()-kald bliver til et pladsholder-symbol (.R1, .R2 …) med sin fordeling. Variable sættes ind, til det
# sidste mean(...)-udtryk kun indeholder pladsholdere og tal. Præcis én simuleret variabel er understøttet.

MCK_RFUNS <- c("rexp", "runif", "rnorm", "rgamma", "rbinom", "rpois", "rgeom", "rnbinom")
MCK_OUT_FUNS <- c("mean", "var", "sd", "print", "set.seed", "length")
MCK_ASSIGN <- c("=", "<-")

mck_stop <- function(...) stop(sprintf(...), call. = FALSE)

# R's egne argumentnavne og standardværdier
MCK_FORMALS <- list(
  rexp = function(n, rate = 1) NULL,
  runif = function(n, min = 0, max = 1) NULL,
  rnorm = function(n, mean = 0, sd = 1) NULL,
  rgamma = function(n, shape, rate = 1, scale = 1 / rate) NULL,
  rbinom = function(n, size, prob) NULL,
  rpois = function(n, lambda) NULL,
  rgeom = function(n, prob) NULL,
  rnbinom = function(n, size, prob, mu) NULL
)

# Alle funktionskald i koden skal stå på hvidlisten, før der regnes på noget
mck_check_calls <- function(e) {
  if (!is.call(e)) return(invisible())
  h <- e[[1]]
  if (!is.symbol(h)) mck_stop("The code uses a construction this page does not read. The code is never run.")
  f <- as.character(h)
  ok <- c(SAFE_FUNS, MCK_RFUNS, MCK_OUT_FUNS, MCK_ASSIGN, "{")
  if (!f %in% ok) {
    mck_stop("The code uses %s(), which this page does not read (the code is never run). Allowed: assignments, set.seed(), %s, mean(), var(), sd() and the functions from the input rules.",
             f, paste0(MCK_RFUNS, "()", collapse = ", "))
  }
  for (a in as.list(e)[-1]) if (!missing(a)) mck_check_calls(a)
  invisible()
}

# Sæt kendte variable ind: konstanter som tal, simulerede variable som deres udtryk i parentes
mck_subst <- function(e, defs) {
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (nzchar(nm) && !is.null(defs[[nm]])) {
      d <- defs[[nm]]
      return(if (is.numeric(d)) d else call("(", d))
    }
    return(e)
  }
  if (!is.call(e)) return(e)
  for (i in seq_along(e)[-1]) if (!is.null(e[[i]])) e[[i]] <- mck_subst(e[[i]], defs)
  e
}

mck_has_rand <- function(e) any(grepl("^\\.R[0-9]+$", all.vars(e)))

# Et konstant udtryk som tal (kun hvidlistede funktioner, ingen ukendte navne)
mck_const <- function(e, what) {
  txt <- paste(deparse(e), collapse = " ")
  v <- tryCatch(eval(parse_safe(txt), SAFE_ENV), error = function(err)
    mck_stop("Cannot read %s: %s", what, conditionMessage(err)))
  if (!is.numeric(v) || length(v) != 1 || !is.finite(v)) mck_stop("%s must be a single number.", what)
  v
}

# Et r*()-kald som fordeling i [IPSR]'s parametrisering. shift: R tæller fiaskoer, så K = X − shift
mck_dist <- function(cl) {
  f <- as.character(cl[[1]])
  m <- tryCatch(match.call(MCK_FORMALS[[f]], cl), error = function(err)
    mck_stop("Cannot read the arguments of %s: %s", paste(deparse(cl), collapse = ""), conditionMessage(err)))
  args <- as.list(m)[-1]
  if (any(vapply(args, mck_has_rand, TRUE))) {
    mck_stop("%s uses another simulated variable as a parameter (Y given X). Use the mode \"In two stages: Y given X\" for that.",
             paste(deparse(cl), collapse = ""))
  }
  val <- function(nm, default = NULL) {
    if (is.null(args[[nm]])) {
      if (is.null(default)) mck_stop("%s() is missing the argument %s.", f, nm)
      return(default)
    }
    mck_const(args[[nm]], sprintf("the argument %s of %s()", nm, f))
  }
  n <- val("n")
  out <- switch(f,
    rexp = list(dist = "exponential", P = list(lambda = val("rate", 1))),
    runif = list(dist = "uniform", P = list(a = val("min", 0), b = val("max", 1))),
    rnorm = { s <- val("sd", 1); list(dist = "normal", P = list(mu = val("mean", 0), sigma2 = s^2), sd = s) },
    rgamma = {
      lam <- if (!is.null(args[["scale"]])) 1 / val("scale") else val("rate", 1)
      list(dist = "gamma", P = list(alpha = val("shape"), lambda = lam), scale = !is.null(args[["scale"]]))
    },
    rbinom = { sz <- val("size"); p <- val("prob")
      if (sz == 1) list(dist = "bernoulli", P = list(p = p)) else list(dist = "binomial", P = list(n = sz, p = p)) },
    rpois = list(dist = "poisson", P = list(lambda = val("lambda"))),
    rgeom = list(dist = "geometric", P = list(p = val("prob")), shift = 1),
    rnbinom = {
      if (!is.null(args[["mu"]])) mck_stop("rnbinom() with mu is not supported. Write it with size and prob.")
      m0 <- val("size"); list(dist = "pascal", P = list(m = m0, p = val("prob")), shift = m0)
    })
  out$shift <- out$shift %||% 0
  out$n <- n
  out$call <- paste(deparse(cl), collapse = "")
  out$fun <- f
  chk <- dist_spec(out$dist)$check
  if (is.function(chk)) chk(out$P)
  bad <- switch(out$dist, exponential = out$P$lambda <= 0, normal = out$P$sigma2 <= 0, gamma = out$P$alpha <= 0 || out$P$lambda <= 0,
                poisson = out$P$lambda <= 0, geometric = , pascal = , bernoulli = , binomial = out$P$p <= 0 || out$P$p > 1,
                uniform = out$P$a >= out$P$b, FALSE)
  if (isTRUE(bad)) mck_stop("The parameters in %s are not valid.", out$call)
  out
}

# Erstat r*()-kald med pladsholdere (indefra), og husk fordelingerne i env$rv
mck_take_r <- function(e, env) {
  if (!is.call(e)) return(e)
  for (i in seq_along(e)[-1]) if (!is.null(e[[i]])) e[[i]] <- mck_take_r(e[[i]], env)
  f <- as.character(e[[1]])
  if (f %in% MCK_RFUNS) {
    env$k <- env$k + 1
    nm <- paste0(".R", env$k)
    env$rv[[nm]] <- mck_dist(e)
    return(as.symbol(nm))
  }
  e
}

# Læs koden: list(rv = fordelingen, sym = pladsholderen, outputs = list(list(text, expr)), seed)
mck_parse <- function(code) {
  code <- norm_math(code)
  ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(err) {
    msg <- sub("^<text>:", "line ", conditionMessage(err))
    mck_stop("Cannot read the R code (%s). Check brackets and commas.", gsub("\n.*", "", msg))
  })
  if (!length(ex)) mck_stop("Write the R code in the field.")
  for (e in ex) mck_check_calls(e)
  env <- new.env(); env$k <- 0; env$rv <- list()
  defs <- list(); outputs <- list(); seed <- NULL
  for (e in ex) {
    if (is.call(e) && as.character(e[[1]]) == "{") mck_stop("Write one statement per line, without { }.")
    if (is.call(e) && as.character(e[[1]]) %in% MCK_ASSIGN) {
      lhs <- e[[2]]
      if (!is.symbol(lhs)) mck_stop("Only simple assignments like X = ... are read.")
      rhs <- mck_take_r(mck_subst(e[[3]], defs), env)
      defs[[as.character(lhs)]] <- if (mck_has_rand(rhs)) rhs else mck_const(rhs, as.character(lhs))
      next
    }
    if (is.call(e) && as.character(e[[1]]) == "set.seed") { seed <- paste(deparse(e), collapse = ""); next }
    if (is.call(e) && as.character(e[[1]]) == "print") e <- e[[2]]
    if (is.symbol(e) || is.numeric(e)) next
    outputs <- c(outputs, list(list(text = paste(deparse(e, width.cutoff = 200), collapse = " "),
                                    expr = mck_take_r(mck_subst(e, defs), env))))
  }
  main <- Position(function(o) "mean" %in% all.names(o$expr), outputs)
  if (is.na(main)) mck_stop("The code must end with mean(...), e.g. mean(Y). That is the line that approximates the integral.")
  used <- unique(unlist(lapply(outputs, function(o) grep("^\\.R[0-9]+$", all.vars(o$expr), value = TRUE))))
  if (length(used) > 1) {
    mck_stop("The code simulates two independent variables (%s). This page explains one simulated variable. For Y given X, use \"In two stages: Y given X\".",
             paste(vapply(env$rv[used], `[[`, "", "call"), collapse = " and "))
  }
  if (!length(used)) mck_stop("mean(...) does not use a simulated variable.")
  list(rv = env$rv[[used]], sym = used, outputs = outputs, main = main, seed = seed)
}

# R tæller fiaskoer i rgeom/rnbinom. Står der K + shift overalt, er variablen [IPSR]'s Geometric/Pascal
mck_lift_shift <- function(e, sym, shift) {
  s <- as.symbol(sym)
  rep_node <- function(x) {
    y <- x
    while (is.call(y) && identical(y[[1]], as.symbol("("))) y <- y[[2]]
    if (is.call(y) && identical(y[[1]], as.symbol("+")) && length(y) == 3) {
      a <- y[[2]]; b <- y[[3]]
      while (is.call(a) && identical(a[[1]], as.symbol("("))) a <- a[[2]]
      while (is.call(b) && identical(b[[1]], as.symbol("("))) b <- b[[2]]
      if (identical(a, s) && is.numeric(b) && b == shift) return(quote(.B))
      if (identical(b, s) && is.numeric(a) && a == shift) return(quote(.B))
    }
    if (is.call(x)) for (i in seq_along(x)[-1]) if (!is.null(x[[i]])) x[[i]] <- rep_node(x[[i]])
    x
  }
  out <- rep_node(e)
  if (sym %in% all.vars(out)) NULL else out
}

# Del hovedudtrykket i k · mean(h) + d. h er udtrykket i pladsholderen
mck_affine <- function(e) {
  means <- list()
  find <- function(x) {
    if (is.call(x) && identical(x[[1]], as.symbol("mean"))) { means[[length(means) + 1]] <<- x; return(quote(.M)) }
    if (is.call(x)) for (i in seq_along(x)[-1]) if (!is.null(x[[i]])) x[[i]] <- find(x[[i]])
    x
  }
  outer <- find(e)
  if (length(means) != 1) mck_stop("The last line must contain mean(...) exactly once.")
  if (length(means[[1]]) != 2) mck_stop("Write mean(Y) with one argument.")
  if (mck_has_rand(outer)) mck_stop("Only numbers may stand outside mean(...), e.g. 5 * mean(Y).")
  at <- function(m) {
    txt <- paste(deparse(outer), collapse = " ")
    eval(parse_safe(txt, ".M"), list2env(list(.M = m), parent = SAFE_ENV))
  }
  d <- at(0); k <- at(1) - d
  if (!is.finite(k) || abs(at(2) - (d + 2 * k)) > 1e-9 * max(1, abs(k))) mck_stop("The expression outside mean(...) must be a factor or a constant, e.g. (b - a) * mean(Y).")
  list(h = means[[1]][[2]], k = k, d = d)
}

# Fjern parenteser, der ikke behøves: om navne, tal og funktionskald (de kom med, da variable blev sat ind)
MCK_OPS <- c("+", "-", "*", "/", "^", "<", ">", "<=", ">=", "==", "!=", "&", "|", "!", ":", "%%")
mck_unparen <- function(e, top = TRUE) {
  if (!is.call(e)) return(e)
  if (identical(e[[1]], as.symbol("("))) {
    inner <- mck_unparen(e[[2]], top)
    if (top || !is.call(inner) || !as.character(inner[[1]]) %in% MCK_OPS) return(inner)
    return(call("(", inner))
  }
  for (i in seq_along(e)[-1]) if (!is.null(e[[i]])) e[[i]] <- mck_unparen(e[[i]], FALSE)
  e
}
