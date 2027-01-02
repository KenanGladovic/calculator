# Boksen "Find λ / p from the problem text" ---------------------------------------------------
#
# Foldet sektion under parameterfelterne på de to sider Special distributions. Alt indhold kommer fra FIND_PARAMETER
# (R/solvers_find_parameter.R). Boksen læser sidens felter, men ændrer dem kun, når der trykkes på knappen.

# Ét felt med plads til fejlen lige under
find_field_ui <- function(ns, id, w, key) {
  f <- FIND_FIELDS[[key]]
  if (f$type == "check") return(checkboxInput(ns(id), f$label, FALSE))
  tagList(num_input(ns(id), find_label(w, key), placeholder = f$ph), uiOutput(ns(paste0("err_", id))))
}

# Boksen til én fordeling, eller NULL når fordelingen ikke har λ eller p at finde. Den bygges forfra, når fordelingen
# skifter, så den er lukket og tom igen
find_param_box <- function(ns, dist) {
  F <- FIND_PARAMETER[[dist]]
  if (is.null(F)) return(NULL)
  sym <- find_symbol(F$par)
  way_id <- paste0("way_", dist)
  known <- setdiff(names(find_dist(dist)$params), F$par)
  tags$div(class = "find-box",
    input_section(sprintf("Find %s from the problem text", sym), open = FALSE, hint = "optional",
      selectInput(ns(way_id), "The problem tells me", setNames(names(F$ways), vapply(F$ways, `[[`, "", "label"))),
      if (length(known)) tags$p(class = "input-hint", sprintf("%s is read from the field above.", sub(" .*", "", find_dist(dist)$params[[known]]$label))),
      lapply(names(F$ways), function(k) {
        w <- F$ways[[k]]
        id <- function(f) paste(dist, k, f, sep = "_")
        conditionalPanel(cond_js(ns, way_id, k),
          lapply(w$fields, function(f) find_field_ui(ns, id(f), w, f)),
          if (!is.null(w$hint)) tags$p(class = "input-hint", w$hint),
          if (w$unit) textInput(ns(id("unit")), "Unit of time (optional, only for the text)", placeholder = "e.g. years"))
      }),
      tags$div(`aria-live` = "polite", uiOutput(ns("result"))),
      conditionalPanel("output.ready", ns = ns,
        actionButton(ns(paste0("use_", dist)), sprintf("Use this %s", sym), class = "btn-sm btn-outline-primary"),
        tags$span(class = "find-status", `aria-live` = "polite", uiOutput(ns("status"), inline = TRUE)))))
}

find_param_ui <- function(id) uiOutput(NS(id)("box"))

# Trinnene som nummererede linjer, og bemærkningen om rate og gennemsnit
find_lines_tag <- function(r) {
  # Tegnet efter en formel flyttes ind i den, så et punktum ikke knækker alene ned på næste linje
  lines <- gsub("\\\\\\)([.,:])", "\\1\\\\)", r$lines)
  tagList(tags$ol(class = "steps find-steps", lapply(lines, tags$li)),
          if (!is.null(r$note)) tags$p(class = "input-hint", tags$strong("Note: "), r$note))
}

# dist: den valgte fordeling (reaktiv), raw: teksten i sidens parameterfelter (reaktiv), set(par, text): udfylder feltet
find_param_server <- function(id, dist, raw, set, dists = names(FIND_PARAMETER)) {
  moduleServer(id, function(input, output, session) {
    output$box <- renderUI(find_param_box(session$ns, dist()))
    # Resultatet, NULL (et felt er tomt) eller en find_error. Fejl bliver i boksen
    found <- reactive({
      d <- dist()
      F <- FIND_PARAMETER[[d]]
      w <- input[[paste0("way_", d)]]
      if (is.null(F) || is.null(w) || is.null(F$ways[[w]])) return(NULL)
      val <- function(f) input[[paste(d, w, f, sep = "_")]]
      keys <- F$ways[[w]]$fields
      tryCatch(find_from_raw(d, w, lapply(setNames(keys, keys), val), raw(), val("unit")), find_error = identity)
    })
    ok <- reactive({ r <- found(); !is.null(r) && !inherits(r, "find_error") })
    err_tag <- function(msg) tags$p(class = "find-error", role = "alert", tags$strong("Check input: "), msg)
    output$ready <- reactive(ok())
    output$result <- renderUI({
      r <- found()
      if (ok()) find_lines_tag(r) else if (inherits(r, "find_error") && !nzchar(r$field)) err_tag(conditionMessage(r))
    })
    # Er feltet på siden og boksen ens? Regnes hver gang, så "Not used yet" kommer af sig selv, når et af dem ændres
    output$status <- renderUI({
      if (!ok()) return(NULL)
      r <- found()
      now <- tryCatch(parse_num(raw()[[r$par]] %||% "", r$par), error = function(e) NA_real_)
      same <- function(x) is.finite(now) && abs(now - x) < 1e-9 * max(1, abs(x))
      if (same(r$value)) return(sprintf("✓ The field %s has this value.", find_symbol(r$par)))
      # λ er en rate: står gennemsnittet selv i feltet, er det den typiske fejl
      if (r$par == "lambda" && identical(input[[paste0("way_", dist())]], "mean") && same(r$want)) {
        return("Not used yet. The field λ now holds the average, not the rate.")
      }
      "Not used yet"
    })
    for (o in c("ready", "result", "status")) outputOptions(output, o, suspendWhenHidden = FALSE)
    lapply(dists, function(d) {
      observeEvent(input[[paste0("use_", d)]], {
        if (identical(d, dist()) && ok()) set(found()$par, found()$text)
      })
      ways <- FIND_PARAMETER[[d]]$ways
      lapply(names(ways), function(w) lapply(ways[[w]]$fields, function(f) {
        fid <- paste(d, w, f, sep = "_")
        output[[paste0("err_", fid)]] <- renderUI({
          r <- found()
          if (inherits(r, "find_error") && identical(r$field, f) && identical(d, dist()) && identical(w, input[[paste0("way_", d)]])) {
            err_tag(conditionMessage(r))
          }
        })
      }))
    })
  })
}
