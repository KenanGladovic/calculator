# Noter og opslagsværk ---------------------------------------------------------------
#
# Noterne ligger som markdown i notes/. Hver "## Overskrift {#id}" bliver et
# afsnit, som kan søges i og vises ved siden af de relevante beregnere.
# Matematik skrives med $...$ og $$...$$ og tegnes af KaTeX i browseren.

md_with_math <- function(md) {
  store <- character()
  protect <- function(pattern, text) {
    m <- gregexpr(pattern, text, perl = TRUE)
    hits <- regmatches(text, m)[[1]]
    for (h in hits) {
      key <- sprintf("MATHTOKEN%dX", length(store) + 1)
      store[key] <<- h
      text <- sub(h, key, text, fixed = TRUE)
    }
    text
  }
  # Kode i `backticks` må gerne indeholde $, så den gemmes væk først
  code_m <- gregexpr("`[^`\\n]+`", md, perl = TRUE)
  code_spans <- regmatches(md, code_m)[[1]]
  regmatches(md, code_m) <- list(sprintf("CODETOKEN%dX", seq_along(code_spans)))
  md <- protect("\\$\\$[\\s\\S]+?\\$\\$", md)
  md <- protect("\\$[^$\\n]+?\\$", md)
  for (i in rev(seq_along(code_spans))) md <- sub(sprintf("CODETOKEN%dX", i), code_spans[i], md, fixed = TRUE)
  html <- commonmark::markdown_html(md, extensions = TRUE)
  for (key in rev(names(store))) {
    safe <- gsub("&", "&amp;", store[[key]], fixed = TRUE)
    safe <- gsub("<", "&lt;", safe, fixed = TRUE)
    safe <- gsub(">", "&gt;", safe, fixed = TRUE)
    html <- sub(key, safe, html, fixed = TRUE)
  }
  html
}

load_notes <- function(dir = "notes") {
  files <- sort(list.files(dir, pattern = "\\.md$", full.names = TRUE))
  secs <- list()
  for (f in files) {
    lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
    chapter <- sub("^#\\s+", "", lines[grepl("^#\\s", lines)][1])
    starts <- which(grepl("^##\\s", lines))
    ends <- c(starts[-1] - 1, length(lines))
    for (i in seq_along(starts)) {
      head <- sub("^##\\s+", "", lines[starts[i]])
      id <- sub(".*\\{#([^}]+)\\}\\s*$", "\\1", head)
      title <- trimws(sub("\\{#[^}]+\\}\\s*$", "", head))
      body <- paste(lines[(starts[i] + 1):ends[i]], collapse = "\n")
      secs[[id]] <- list(id = id, chapter = chapter, title = title, body = body,
                         html = md_with_math(body))
    }
  }
  secs
}

NOTES <- load_notes()

note_section_tag <- function(s, show_chapter = FALSE) {
  tags$section(class = "note", `data-note` = s$id,
    tags$h3(s$title),
    if (show_chapter) tags$p(class = "note-chapter", s$chapter),
    HTML(s$html)
  )
}

# Fold-ud-panel med formler under en beregner
formula_panel <- function(ids) {
  ids <- ids[ids %in% names(NOTES)]
  tags$details(class = "formulas",
    tags$summary("Formulas and definitions"),
    lapply(NOTES[ids], note_section_tag)
  )
}

search_notes <- function(query) {
  q <- tolower(trimws(query))
  if (!nzchar(q)) return(NOTES)
  words <- strsplit(q, "\\s+")[[1]]
  Filter(function(s) {
    hay <- tolower(paste(s$title, s$chapter, s$body))
    all(vapply(words, function(w) grepl(w, hay, fixed = TRUE), logical(1)))
  }, NOTES)
}
