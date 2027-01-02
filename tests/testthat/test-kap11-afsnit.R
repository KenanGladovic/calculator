# Markovkæder i afsnit: nummererede spørgsmål, "See Q3", fejl i ét spørgsmål og rækkefølgen af boksene (2.1.2027)

sq <- function(type, a = "", b = "", c = "", ...) list(type = type, a = a, b = b, c = c, ...)
W24 <- matrix(c(1, 0, 0, 0, 0.4, 0, 0.6, 0, 0, 0.4, 0, 0.6, 0, 0, 0, 1), 4, byrow = TRUE)   # Vinter 2023/24 Opg 9
START2 <- c(0, 1, 0, 0)
OTTE <- list(sq("prob", "X5 = 3"), sq("prob", "X4 > 1, X4 < 4"), sq("absorb", "4", "2"), sq("endval", "2"),
             sq("certain", "2"), sq("tabs", "2"), sq("mean", "5"), sq("dist", "5"))
sec_txt <- function(x) paste(vapply(x$steps, function(s) paste(c(s$text, s$tex), collapse = " "), ""), collapse = "\n")

test_that("afsnittene har spørgsmålenes numre og navne, og svarene er de samme som før", {
  r <- solve_markov(W24, pi0 = START2, questions = OTTE); S <- r$sections
  expect_identical(vapply(S$questions, `[[`, 0L, "nr"), 1:8)
  expect_identical(S$questions[[3]]$title, "Probability of reaching 4 from 2")
  expect_identical(q_name(MARKOV_QUESTIONS, OTTE[[3]]), "P(reach 4 from 2)")
  expect_equal(S$questions[[3]]$answers[[1]]$value, 9 / 19)
  expect_equal(S$questions[[4]]$answers[[1]]$value, 46 / 19)
  # Svarene og trinnene i én liste er netop afsnittenes
  expect_identical(r$answers, do.call(c, lapply(c(S$questions, list(S$about)), `[[`, "answers")))
  expect_identical(length(r$steps), sum(lengths(lapply(c(list(S$first), S$questions, list(S$about)), `[[`, "steps"))))
  # Kæden: matricen og diagrammet. Grænsefordelingens boks hører til About the chain
  expect_match(sec_txt(S$first), "P = ", fixed = TRUE)
  expect_match(S$first$steps[[2]]$figure, "<svg", fixed = TRUE)
  expect_true(any(vapply(S$about$steps, function(s) !is.null(s$paper), TRUE)))
})

test_that("langsigtet sandsynlighed har sin egen boks i sit eget afsnit", {
  P <- rbind(c(0, 0.1, 0.9), c(0.7, 0, 0.3), c(0.4, 0.6, 0))
  S <- solve_markov(P, questions = list(sq("prob", "X2 = 1 | X0 = 1"), sq("long", "2")))$sections
  expect_null(S$questions[[1]]$steps[[1]]$paper)
  expect_match(S$questions[[2]]$steps[[1]]$paper$intro, "Long-run", fixed = TRUE)
})

test_that("fælles trin vises én gang, og de andre spørgsmål henviser", {
  S <- solve_markov(W24, pi0 = START2, questions = OTTE)$sections$questions
  expect_match(sec_txt(S[[1]]), "P^{5}", fixed = TRUE)
  expect_match(sec_txt(S[[4]]), "See Q3 for the system of equations", fixed = TRUE)
  expect_match(sec_txt(S[[5]]), "See Q4, step 1.", fixed = TRUE)
  expect_match(sec_txt(S[[7]]), "See Q1, step 1.", fixed = TRUE)   # fordelingen af X5
  expect_identical(S[[7]]$steps[[1]]$see, "q1")
  # Omvendt rækkefølge: absorption efter "where the chain ends"
  S <- solve_markov(W24, questions = list(sq("endval", "2"), sq("absorb", "4", "2")))$sections$questions
  expect_match(sec_txt(S[[1]]), "0.6\\,a_{3 \\to 4}", fixed = TRUE)
  expect_match(sec_txt(S[[2]]), "See Q1 for the system of equations", fixed = TRUE)
  expect_equal(S[[2]]$answers[[1]]$value, 9 / 19)
  # Det samme spørgsmål to gange: kun en henvisning
  S <- solve_markov(W24, questions = list(sq("prob", "X3 = 3 | X0 = 2"), sq("prob", "X3 = 3 | X0 = 2")))$sections$questions
  expect_identical(sec_txt(S[[2]]), "See Q1, steps 1–2.")
})

test_that("en fejl eller et tomt felt hører til ét spørgsmål, og numrene skrider ikke", {
  r <- solve_markov(W24, questions = list(sq("prob", "X2 = 3", row = 4), sq("prob", row = 9), sq("hit", "2", row = 7), sq("absorb", "4", "2", row = 2)))
  S <- r$sections$questions
  expect_true(S[[1]]$error); expect_match(S[[1]]$message, "initial distribution", fixed = TRUE)
  expect_false(S[[2]]$error); expect_match(S[[2]]$message, "Fill in", fixed = TRUE)
  expect_match(S[[3]]$message, "Fill in", fixed = TRUE)
  expect_identical(S[[4]]$nr, 4L); expect_identical(S[[4]]$key, "q2"); expect_equal(S[[4]]$answers[[1]]$value, 9 / 19)
  expect_length(r$q_errors, 1); expect_identical(r$q_errors[[1]]$row, 4)
  html <- as.character(render_calc(r))
  expect_match(html, "Check input: ", fixed = TRUE); expect_false(grepl("result-error", html, fixed = TRUE))
})

test_that("et vej-spørgsmål ødelægger ikke de symbolske formler i det næste", {
  m <- parse_markov("1-p p 0\n1-p 0 p\n0 0 1", "", list(p = 0.5))
  r <- solve_markov(m$P, m$states, c(1, 0, 0), list(sq("prob", "X0 = 1, X1 = 2, X2 = 3"), sq("hit", "1", "3")), sym = markov_sym(m$cells, list(p = 0.5)))
  expect_length(r$q_errors, 0)
  expect_match(r$sections$questions[[2]]$answers[[2]]$label, "(p)", fixed = TRUE)
})

test_that("resultatet: åbne og lukkede afsnit, og About the chain er åben uden spørgsmål", {
  open <- function(n) {
    h <- as.character(render_calc(solve_markov(W24, pi0 = START2, questions = OTTE[seq_len(n)])))
    c(alle = lengths(regmatches(h, gregexpr("<details class=\"sec\"", h))), aabne = lengths(regmatches(h, gregexpr("<details class=\"sec\"[^>]*open", h))),
      about = grepl("<details class=\"sec-about\"[^>]*open", h))
  }
  expect_equal(open(0), c(alle = 2, aabne = 2, about = 1))
  expect_equal(open(2), c(alle = 4, aabne = 4, about = 0))
  expect_equal(open(8), c(alle = 10, aabne = 1, about = 0))
})

test_that("valglisten: grupper, korte navne og en linje om, hvornår spørgsmålet bruges", {
  h <- as.character(q_row(NS("m"), 1, MARKOV_QUESTIONS, fold = TRUE))
  expect_identical(lengths(regmatches(h, gregexpr("<optgroup", h))), 5L)
  expect_true(all(nchar(vapply(MARKOV_QUESTIONS, `[[`, "", "label")) <= 27))
  expect_true(all(vapply(MARKOV_QUESTIONS, function(t) is.function(t$short) && is.function(t$title) && nzchar(t$when), TRUE)))
  for (k in names(MARKOV_QUESTIONS)) expect_true(exists(paste0("markov_q_", k), mode = "function"))
  # De andre sider er uændrede
  expect_false(grepl("details|data-when|q-tool", as.character(q_row(NS("m"), 1, CDISC_QUESTIONS))))
})

test_that("otte spørgsmål: numrene passer sammen de tre steder, også efter sletning, flytning og kopi", {
  server <- function(input, output, session) {
    qs <- question_rows_server(input, session, MARKOV_QUESTIONS, n_default = 8, fold = TRUE)
  }
  testServer(server, {
    for (i in 1:8) do.call(session$setInputs, setNames(OTTE[[i]], paste0(c("qtype", "qa", "qb", "qc"), i)))
    # Navnet til venstre, svaret øverst og overskriften over trinnene
    tre <- function() {
      r <- solve_markov(W24, pi0 = START2, questions = qs()); h <- as.character(render_calc(r))
      top <- regmatches(h, gregexpr("q-answer\" href=\"#\" data-key=\"q\\d+\">\\s*<span class=\"q-nr\">Q\\d+", h))[[1]]
      sec <- regmatches(h, gregexpr("class=\"sec\" data-key=\"q\\d+\"[^>]*>\\s*<summary>\\s*<span class=\"sec-title\">\\s*<span class=\"q-nr\">Q\\d+", h))[[1]]
      pair <- function(x) sub(".*data-key=\"q(\\d+)\".*>Q(\\d+)$", "\\1:\\2", gsub("\n", " ", x))
      left <- sprintf("%d:%d", as.integer(vapply(qs(), `[[`, 0, "row")), seq_along(qs()))
      expect_identical(pair(top), left); expect_identical(pair(sec), left)
      vapply(qs(), function(q) as.integer(q$row), 0L)
    }
    expect_identical(tre(), 1:8)
    session$setInputs(qrm3 = 1)
    expect_identical(tre(), c(1L, 2L, 4:8))
    session$setInputs(qorder = c(1, 2, 5, 4, 6, 7, 8))
    expect_identical(tre(), c(1L, 2L, 5L, 4L, 6:8))
    session$setInputs(qdup = list(row = 5))
    do.call(session$setInputs, setNames(OTTE[[5]], paste0(c("qtype", "qa", "qb", "qc"), 9)))
    expect_identical(tre(), c(1L, 2L, 5L, 9L, 4L, 6:8))
    session$setInputs(qrm9 = 1)
    expect_identical(tre(), c(1L, 2L, 5L, 4L, 6:8))
  })
})
