# Nummererede spørgsmål og afsnit i resultatet ------------------------------------------------------
#
# En side med mange spørgsmål kan vise resultatet i afsnit: først noget fælles (fx "The chain"), så ét afsnit pr.
# spørgsmål (Q1, Q2, …) og til sidst "About …". Solveren bygger afsnittene med result_section() og question_section()
# og samler dem med sections_result(). res$answers og res$steps er de samme svar og trin i én liste, som på de andre
# sider. Visningen står i R/utils_result.R (sections_tag), boksene til venstre i R/ui_helpers.R (fold = TRUE).
# Spørgsmålstyperne skal have short og title (funktioner af felterne a, b og c).

# Mangler spørgsmålet et felt? Et felt må være tomt, når dets eksempel starter med "empty"
q_missing <- function(types, q) {
  any(vapply(c("a", "b", "c"), function(f) {
    spec <- types[[q$type]][[f]]
    !is.null(spec) && !startsWith(spec[2], "empty") && !nzchar(trimws(q[[f]] %||% ""))
  }, TRUE))
}

# Spørgsmålets navn ud fra felterne, fx "P(reach 4 from 2)" (what = "short") eller "Probability of reaching 4 from 2"
q_name <- function(types, q, what = "short") {
  t <- types[[q$type]]
  if (q_missing(types, q)) return(t$label)
  f <- function(k) trimws(q[[k]] %||% "")
  t[[what]](f("a"), f("b"), f("c"))
}

result_section <- function(key, title, nr = NULL, answers = list(), steps = list(), message = NULL, error = FALSE) {
  list(key = key, title = title, nr = nr, answers = answers, steps = steps, message = message, error = error)
}

# Regn ét spørgsmål med solve(q). Et tomt felt eller en fejl giver en besked i spørgsmålets eget afsnit.
# sec$out er det, solve() gav (fx koden), og sec$q_error er fejlen til feltet (question_errors)
question_section <- function(types, q, nr, solve) {
  key <- paste0("q", q$row %||% nr)
  sec <- result_section(key, q_name(types, q, "title"), nr)
  if (q_missing(types, q)) {
    sec$message <- "Fill in the empty fields of this question."
    return(sec)
  }
  out <- tryCatch(solve(q), error = function(e) e)
  if (inherits(out, "error")) {
    sec$message <- conditionMessage(out); sec$error <- TRUE
    sec$q_error <- list(q = nr, row = q$row, field = out[["field"]], message = sec$message)
    return(sec)
  }
  sec$answers <- out$answers; sec$steps <- out$steps; sec$out <- out
  sec
}

# Et trin, et tidligere spørgsmål allerede viser (samme formel), erstattes af en henvisning, fx "See Q3, step 2."
share_steps <- function(secs) {
  id <- function(s) if (!is.null(s$tex)) s$tex else s[c("text", "paper")]
  seen <- list()
  for (k in seq_along(secs)) {
    own <- secs[[k]]$steps; out <- list(); new <- list(); at <- NULL
    for (i in seq_along(own)) {
      hit <- Filter(function(x) identical(x$id, id(own[[i]])), seen)
      if (!length(hit)) {
        out <- c(out, own[i]); at <- NULL
        if (is.null(own[[i]]$see)) new <- c(new, list(list(id = id(own[[i]]), sec = k, nr = length(out))))
        next
      }
      h <- hit[[1]]
      # To trin i træk fra samme spørgsmål bliver til én henvisning
      joined <- !is.null(at) && at$sec == h$sec && at$to + 1 == h$nr
      at <- list(sec = h$sec, from = if (joined) at$from else h$nr, to = h$nr)
      s <- step(sprintf("See Q%d, %s.", secs[[h$sec]]$nr, if (at$from == at$to) sprintf("step %d", at$to) else sprintf("steps %d\u2013%d", at$from, at$to)))
      s$see <- secs[[h$sec]]$key
      out[[length(out) + if (joined) 0 else 1]] <- s
    }
    secs[[k]]$steps <- out; seen <- c(seen, new)
  }
  secs
}

# first og about er afsnit, questions en liste af question_section()
sections_result <- function(first, questions, about, ...) {
  questions <- share_steps(questions)
  all <- c(list(first), questions, list(about))
  res <- new_result(do.call(c, lapply(c(questions, list(about)), `[[`, "answers")), do.call(c, lapply(all, `[[`, "steps")), ...)
  res$sections <- list(first = first, questions = questions, about = about)
  res$q_errors <- Filter(Negate(is.null), lapply(questions, `[[`, "q_error"))
  res
}
