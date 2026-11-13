# Ombryd lange linjer efter et komma. Koden må ikke ændre betydning: det tjekkes ved at
# sammenligne det parsede udtrykstræ (og kommentarerne og strengene) før og efter.
#
# Forsigtige regler, så resultatet aldrig bliver grimmere end før:
#   - der brydes kun mellem de yderste argumenter på linjen (mindste parentesdybde)
#   - linjer med flere sætninger adskilt af ; røres ikke
#   - små kald som num(3, "k") deles ikke
#   - fortsættelsen flugter med første argument i kaldet
#
# Brug: Rscript tools/ombryd_linjer.R 120 R/mod_kap5.R   (flere filer eller en mappe må gives)
#       Rscript tools/ombryd_linjer.R 120 --clean-only R/solvers_kap5_kovarians.R   (kun brud, der giver to linjer under grænsen)
args <- commandArgs(TRUE)
CLEAN_ONLY <- "--clean-only" %in% args   # bryd kun, når ét brud giver to linjer under grænsen
args <- setdiff(args, "--clean-only")
LIMIT <- as.integer(args[1])
paths <- unlist(lapply(args[-1], function(p) if (dir.exists(p)) list.files(p, pattern = "\\.R$", full.names = TRUE) else p))

read_u <- function(f) readLines(f, encoding = "UTF-8", warn = FALSE)
OPEN <- c("'('" = 1, "'['" = 1, "LBB" = 2, "'{'" = 1)
CLOSE <- c("')'", "']'", "'}'")
MIN_SPAN <- 60     # et kald skal fylde mindst så meget på linjen, før det deles
MIN_REST <- 12     # og der skal være mindst så meget tilbage til den nye linje

# Ét gennemløb: hver lang linje brydes højst én gang. Returnerer de nye linjer og antal brud
wrap_pass <- function(L) {
  tf <- tempfile(fileext = ".R"); on.exit(unlink(tf))
  writeLines(L, tf, useBytes = TRUE)
  p <- suppressWarnings(getParseData(parse(tf, keep.source = TRUE, encoding = "UTF-8")))
  p <- p[p$terminal, ]
  # Linjer, der er en del af et token over flere linjer (strenge), røres ikke
  multi <- p[p$line2 > p$line1, ]
  locked <- unique(unlist(Map(seq, multi$line1, multi$line2)))
  long <- setdiff(which(nchar(L) > LIMIT), locked)
  n_breaks <- 0
  for (i in rev(long)) {
    tk <- p[p$line1 == i, ]
    tk <- tk[order(tk$col1), ]
    if (!nrow(tk) || any(tk$token == "';'")) next
    len <- nchar(L[i])
    base <- len - nchar(sub("^ +", "", L[i]))
    depth <- 0
    open_col <- integer(); open_id <- integer(); close_col <- numeric()   # parenteser åbnet på denne linje
    cand <- list()
    for (k in seq_len(nrow(tk))) {
      t <- tk$token[k]
      if (t %in% names(OPEN)) {
        for (j in seq_len(OPEN[[t]])) {
          close_col <- c(close_col, Inf)
          open_col <- c(open_col, tk$col2[k]); open_id <- c(open_id, length(close_col))
        }
        depth <- depth + OPEN[[t]]
      } else if (t %in% CLOSE) {
        depth <- depth - 1
        if (length(open_id)) {
          close_col[open_id[length(open_id)]] <- tk$col1[k]
          open_col <- open_col[-length(open_col)]; open_id <- open_id[-length(open_id)]
        }
      } else if (t == "','") {
        rest <- sub("^ +", "", substr(L[i], tk$col1[k] + 1, len))
        if (nchar(rest) < MIN_REST || grepl("^[])#]", rest)) next
        own <- length(open_col) > 0
        cand[[length(cand) + 1]] <- list(col = tk$col1[k], depth = depth, rest = rest,
                                         start = if (own) open_col[length(open_col)] else NA,
                                         id = if (own) open_id[length(open_id)] else NA)
      }
    }
    if (!length(cand)) next
    d <- min(vapply(cand, `[[`, 0, "depth"))
    cand <- Filter(function(c) c$depth == d, cand)
    # Kaldet om kommaet skal være stort nok til, at det giver mening at dele det
    cand <- Filter(function(c) is.na(c$id) || min(close_col[c$id], len) - c$start >= MIN_SPAN, cand)
    if (!length(cand)) next
    fits <- Filter(function(c) c$col <= LIMIT, cand)
    pick <- if (length(fits)) fits[[length(fits)]] else cand[[1]]
    indent <- if (is.na(pick$start)) base else if (pick$start > 70) base + 4 else pick$start
    head <- sub(" +$", "", substr(L[i], 1, pick$col))
    tail <- paste0(strrep(" ", indent), pick$rest)
    if (nchar(tail) >= len || nchar(head) >= len) next
    if (CLEAN_ONLY && (nchar(head) > LIMIT || nchar(tail) > LIMIT || indent - base > 40)) next
    L <- append(L[-i], c(head, tail), after = i - 1)
    n_breaks <- n_breaks + 1
  }
  list(L = L, n = n_breaks)
}

ast <- function(L) {
  tf <- tempfile(fileext = ".R"); on.exit(unlink(tf))
  writeLines(L, tf, useBytes = TRUE)
  ex <- parse(tf, keep.source = TRUE, encoding = "UTF-8")
  pd <- suppressWarnings(getParseData(ex))
  list(code = lapply(ex, function(e) deparse(e, control = "all")), comments = pd$text[pd$token == "COMMENT"],
       strings = pd$text[pd$token == "STR_CONST"])
}

total <- 0
for (f in paths) {
  L0 <- read_u(f); L <- L0; n <- 0
  repeat { r <- wrap_pass(L); if (!r$n) break; L <- r$L; n <- n + r$n }
  if (!n) next
  a0 <- ast(L0); a1 <- ast(L)
  if (!identical(a0$code, a1$code) || !identical(a0$comments, a1$comments) || !identical(a0$strings, a1$strings)) {
    stop("Udtrykstræet ændrede sig i ", f, " – filen er ikke skrevet")
  }
  writeLines(L, f, useBytes = TRUE)
  cat(sprintf("%-34s %4d brud, linjer over %d: %3d -> %3d\n", basename(f), n, LIMIT, sum(nchar(L0) > LIMIT), sum(nchar(L) > LIMIT)))
  total <- total + n
}
cat("I alt", total, "brud. Udtrykstræ, kommentarer og strenge er uændrede i alle filer.\n")
