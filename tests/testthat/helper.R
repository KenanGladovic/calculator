# Fælles opsætning for alle testfiler. testthat indlæser helper*.R før testene.
# Kør med: testthat::test_dir("tests/testthat") fra projektmappen

library(shiny)
library(bslib)
old <- setwd(file.path("..", ".."))   # så notes/ kan findes
for (f in list.files("R", full.names = TRUE)) source(f, encoding = "UTF-8")
setwd(old)

# Værdien af svar nummer i
v <- function(res, i = 1) res$answers[[i]]$value

# Find et svar ud fra dets label
ans <- function(r, pat) {
  lbl <- vapply(r$answers, function(a) a$label, "")
  i <- grep(pat, lbl, fixed = TRUE)
  if (!length(i)) stop("Intet svar med label ", pat)
  r$answers[[i[1]]]$value
}

# Et spørgsmål i en "spørgsmål som rækker"-liste (kapitel 3–5)
q5 <- function(type, a, b = "") list(type = type, a = a, b = b)

# Alle trin i rækkefølge, også dem i en foldet gruppe (step(..., sub = list(summary, steps)))
flat_steps <- function(steps) {
  unlist(lapply(steps, function(s) c(list(s), if (!is.null(s$sub)) flat_steps(s$sub$steps))), recursive = FALSE)
}

# Fejlen i det første spørgsmål med en fejl (sider med afsnit: fejlen stopper kun sit eget spørgsmål)
q_err <- function(r) r$q_errors[[1]]$message
