# Fælles byggeklodser til beregnersider ------------------------------------------

calc_page <- function(ns, inputs, note_ids = character(), plot = TRUE, intro = NULL, plot_open = FALSE) {
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(width = 330, open = "always", inputs),
    if (!is.null(intro)) tags$p(class = "page-intro", intro),
    result_area(ns, plot, plot_open),
    formula_panel(note_ids)
  )
}

# Tekstfelt til tal (brøker og udtryk tilladt)
num_input <- function(id, label, value = "", placeholder = NULL) {
  textInput(id, label, value = value, placeholder = placeholder)
}

# Parameterfelter til en fordeling
dist_param_inputs <- function(ns, spec) {
  lapply(names(spec$params), function(nm) {
    p <- spec$params[[nm]]
    num_input(ns(paste0("par_", nm)), p$label, p$default)
  })
}

read_dist_params <- function(input, spec) {
  raw <- lapply(names(spec$params), function(nm) {
    v <- input[[paste0("par_", nm)]]
    if (is.null(v)) spec$params[[nm]]$default else v
  })
  names(raw) <- names(spec$params)
  raw
}

# Valgfrie felter: et tomt felt giver NA (tal) eller NULL (liste)
opt_num <- function(txt, what) {
  if (is.null(txt) || !nzchar(trimws(txt))) NA else parse_num(txt, what)
}
opt_vec <- function(txt, what) {
  if (is.null(txt) || !nzchar(trimws(txt))) NULL else parse_vec(txt, what)
}

# Betingelse til conditionalPanel: er input `id` en af værdierne? negate = TRUE: ingen af dem
cond_js <- function(ns, id, values, negate = FALSE) {
  sprintf("%s[%s].includes(input['%s'])", if (negate) "!" else "", paste0("'", values, "'", collapse = ","), ns(id))
}

# Felterne til Y's parametre givet X = x (simulering i to trin og total varians),
# og de udtryk i x, brugeren har skrevet i dem
y_given_x_inputs <- function(ns, ydist) {
  pars <- Y_GIVEN_X[[ydist]]$params
  do.call(layout_columns, c(list(col_widths = if (length(pars) == 1) 12 else c(6, 6)),
    lapply(names(pars), function(nm) textInput(ns(paste0("y_", nm)), pars[[nm]], Y_GIVEN_X_DEFAULTS[[ydist]][[nm]]))))
}
read_y_given_x <- function(input, ydist) {
  pars <- names(Y_GIVEN_X[[ydist]]$params)
  lapply(setNames(pars, pars), function(nm) input[[paste0("y_", nm)]] %||% Y_GIVEN_X_DEFAULTS[[ydist]][[nm]])
}

# Interval skrevet som en ulighed: [ a ] [≤] X [<] [ b ]. Tegnene skifter ved klik (www/app.js).
# Inputs: a, b, a_op og b_op ("le" eller "lt").
interval_row_ui <- function(ns, a = "", b = "", a_op = "le", b_op = "le", var = "X") {
  ops <- c("≤" = "le", "<" = "lt")
  tags$div(class = "form-group interval",
    tags$label(class = "control-label", `for` = ns("a"), "Interval"),
    tags$div(class = "interval-row",
      tags$div(class = "iv-num", num_input(ns("a"), NULL, a, placeholder = "a")),
      tags$div(class = "iv-op", selectInput(ns("a_op"), NULL, ops, selected = a_op, selectize = FALSE, width = "40px")),
      tags$span(class = "interval-x", var),
      tags$div(class = "iv-op", selectInput(ns("b_op"), NULL, ops, selected = b_op, selectize = FALSE, width = "40px")),
      tags$div(class = "iv-num", num_input(ns("b"), NULL, b, placeholder = "b"))))
}

# Rækker, der kan tilføjes og fjernes ---------------------------------------------------
# Bruges til oplysningerne under To hændelser og til spørgsmålene på de andre sider.
# container: id på det element, rækkerne står i. add: id på knappen, der tilføjer en række.
# row_prefix og rm_prefix: række nr. i har id row_prefix + i, og dens ×-knap rm_prefix + i.
# make_row(i) bygger række nr. i. Returnerer en reaktiv vektor med numrene på de rækker,
# der står på siden lige nu.
# order og dup (valgfri): inputs fra knapperne "Move up/down" (rækkenumrene i den nye rækkefølge) og "Duplicate"
# (rækken, der kopieres). Kopien står lige efter rækken og laves med make_row(i, from = rækken)
dynamic_rows <- function(input, session, container, add, row_prefix, rm_prefix, make_row, n_default = 0,
                         order = NULL, dup = NULL) {
  ns <- session$ns
  rows <- reactiveVal(seq_len(n_default))
  watch_rm <- function(i) {
    force(i)
    observeEvent(input[[paste0(rm_prefix, i)]], {
      removeUI(paste0("#", ns(paste0(row_prefix, i))))
      rows(setdiff(rows(), i))
    }, ignoreInit = TRUE, once = TRUE)
  }
  for (i in seq_len(n_default)) watch_rm(i)
  n_made <- n_default
  observeEvent(input[[add]], {
    n_made <<- n_made + 1
    insertUI(paste0("#", ns(container)), "beforeEnd", make_row(n_made))
    rows(c(rows(), n_made))
    watch_rm(n_made)
  })
  if (!is.null(order)) observeEvent(input[[order]], {
    o <- as.integer(unlist(input[[order]]))
    rows(c(intersect(o, rows()), setdiff(rows(), o)))
  })
  if (!is.null(dup)) observeEvent(input[[dup]], {
    from <- as.integer(input[[dup]]$row)
    req(from %in% rows())
    n_made <<- n_made + 1
    insertUI(paste0("#", ns(paste0(row_prefix, from))), "afterEnd", make_row(n_made, from))
    rows(append(rows(), n_made, after = match(from, rows())))
    watch_rm(n_made)
  })
  rows
}

# Spørgsmål som rækker ----------------------------------------------------------------
# Brugeren tilføjer kun de spørgsmål, opgaven stiller ("+ Add question"), og fjerner
# dem med ×. types er en navngiven liste: værdi -> list(label, a = c(forled, eksempel),
# b og c = c(forled, eksempel) eller NULL). c er et tredje felt (fx værdier pr. tilstand på Markovkæder). Forled og eksempel skifter med typen (www/app.js).
# En type uden a (fx "Coefficient of determination r²") har ingen felter: rækken er kun valget.
# fold = TRUE: rækken er en boks, der kan lukkes, med "Q3 · P(reach 4 from 2)" som overskrift, en linje om, hvornår
# spørgsmålet bruges (when), og knapperne Move up, Move down og Duplicate. Typerne skal have short og title (q_name)
q_row <- function(ns, i, types, type = names(types)[1], a = "", b = "", c = "", fold = FALSE, nr = i) {
  has_c <- any(vapply(types, function(t) !is.null(t[["c"]]), TRUE))
  sel <- ns(paste0("qtype", i))
  # Forled og eksempel for et felt, tomme når typen ikke bruger feltet
  pre_ph <- function(f) if (is.null(f)) c("", "") else f
  opt <- function(k) {
    t <- types[[k]]
    tags$option(value = k, selected = if (k == type) NA,
                `data-pa` = pre_ph(t$a)[1], `data-pha` = pre_ph(t$a)[2],
                `data-pb` = pre_ph(t$b)[1], `data-phb` = pre_ph(t$b)[2],
                `data-pc` = if (has_c) pre_ph(t[["c"]])[1], `data-phc` = if (has_c) pre_ph(t[["c"]])[2],
                `data-when` = if (fold) t$when, t$label)
  }
  # Typer med group samles i grupper i listen (optgroup), i den rækkefølge grupperne først optræder
  grp <- vapply(types, function(t) t[["group"]] %||% "", "")
  opts <- if (all(grp == "")) lapply(names(types), opt) else
    lapply(unique(grp), function(g) tags$optgroup(label = g, lapply(names(types)[grp == g], opt)))
  t0 <- types[[type]]
  field <- function(key, pre, ph, val, hidden = FALSE) {
    tags$div(class = "q-field", `data-field` = key, hidden = if (hidden) NA,
      tags$span(class = "q-pre", pre),
      tags$input(id = ns(paste0("q", key, i)), type = "text", class = "form-control shiny-input-text",
                 value = val, placeholder = ph, `aria-label` = pre))
  }
  select <- tags$select(id = sel, class = "form-select q-type", `aria-label` = if (fold) "Type of question" else sprintf("Question %d", i), opts)
  rm_btn <- tags$button(id = ns(paste0("qrm", i)), type = "button", class = "btn action-button fact-rm",
                        `aria-label` = sprintf("Remove question %d", if (fold) nr else i), title = "Remove", "×")
  fields <- tagList(
    field("a", pre_ph(t0$a)[1], pre_ph(t0$a)[2], a, hidden = is.null(t0$a)),
    field("b", pre_ph(t0$b)[1], pre_ph(t0$b)[2], b, hidden = is.null(t0$b)),
    # Et tredje felt og fejlen ved rækkens felter (question_errors) kun på sider, der bruger dem
    if (has_c) field("c", pre_ph(t0[["c"]])[1], pre_ph(t0[["c"]])[2], c, hidden = is.null(t0[["c"]])),
    if (has_c) uiOutput(ns(paste0("qerr", i))))
  id <- ns(paste0("qrow", i))
  if (!fold) return(tags$div(id = id, class = "q-row", tags$div(class = "q-top", select, rm_btn), fields))
  tool <- function(act, label) tags$button(type = "button", class = "btn q-tool", `data-act` = act, label)
  tags$div(id = id, class = "q-row q-fold", `data-row` = i,
    tags$details(class = "q-box", open = NA,
      tags$summary(class = "q-head", sprintf("Q%d · %s", nr, q_name(types, list(type = type, a = a, b = b, c = c)))),
      tags$div(class = "q-body", select, tags$p(class = "q-when", t0$when), fields,
        tags$div(class = "q-tools", tool("up", "Move up"), tool("down", "Move down"), tool("dup", "Duplicate")))),
    rm_btn)
}

question_rows_ui <- function(ns, types, defaults = list(), hint = NULL, fold = FALSE) {
  tagList(
    tags$div(id = ns("questions"), class = "q-rows",
      lapply(seq_along(defaults),
             function(i) q_row(ns, i, types, defaults[[i]]$type, defaults[[i]]$a %||% "", defaults[[i]]$b %||% "", fold = fold))),
    actionButton(ns("qadd"), "+ Add question", class = "btn-sm btn-outline-primary fact-add"),
    if (!is.null(hint)) tags$p(class = "input-hint", hint))
}

# Returnerer en reaktiv liste af list(type, a, b) for de rækker, der står på siden
# (med fold = TRUE i den rækkefølge, boksene står i, og med overskrifterne sendt til www/app.js)
question_rows_server <- function(input, session, types, n_default = 0, fold = FALSE) {
  val <- function(key, i) input[[paste0("q", key, i)]] %||% ""
  make_row <- function(i, from = NULL) {
    if (is.null(from)) return(q_row(session$ns, i, types, fold = fold))
    q_row(session$ns, i, types, input[[paste0("qtype", from)]], val("a", from), val("b", from), val("c", from), fold = fold)
  }
  rows <- dynamic_rows(input, session, "questions", "qadd", "qrow", "qrm",
                       make_row, n_default, order = if (fold) "qorder", dup = if (fold) "qdup")
  qs <- reactive(lapply(rows(), function(i) {
    type <- input[[paste0("qtype", i)]] %||% names(types)[1]
    q <- list(type = type, a = if (is.null(types[[type]]$a)) "" else input[[paste0("qa", i)]] %||% "",
              b = if (is.null(types[[type]]$b)) "" else input[[paste0("qb", i)]] %||% "")
    if (any(vapply(types, function(t) !is.null(t[["c"]]), TRUE))) {
      q$row <- i
      if (!is.null(types[[type]][["c"]])) q[["c"]] <- input[[paste0("qc", i)]] %||% ""
    }
    q
  }))
  if (fold) observe({
    heads <- lapply(seq_along(qs()), function(nr) list(row = qs()[[nr]]$row, nr = nr, name = q_name(types, qs()[[nr]])))
    session$sendCustomMessage("q-heads", list(container = session$ns("questions"), heads = heads))
  })
  qs
}

# Fejlen ved et spørgsmåls felter: res$q_errors er list(row, field, message) fra solveren
question_errors <- function(output, qs, res) {
  made <- integer()
  observe(for (i in setdiff(vapply(qs(), `[[`, 0, "row"), made)) local({
    row <- i
    made <<- c(made, row)
    output[[paste0("qerr", row)]] <- renderUI({
      r <- res()
      e <- if (!inherits(r, "calc_error")) Filter(function(x) identical(as.numeric(x$row), as.numeric(row)), r$q_errors)
      if (length(e)) field_error_tag(e[[1]]$message)
    })
    # Også når spørgsmålets boks er lukket
    outputOptions(output, paste0("qerr", row), suspendWhenHidden = FALSE)
  }))
}

# En kort fejl lige under et felt
field_error_tag <- function(msg) tags$p(class = "field-error", role = "alert", tags$strong("Check input: "), msg)

# Kort påmindelse. Alle inputregler står samlet på startsiden.
input_hint <- tags$p(class = "input-hint", "Fractions and expressions work, e.g. 1/3. All input rules are under Start.")

# Sektion i sidepanelet, der kan foldes sammen. Valgfrie felter ligger i lukkede sektioner,
# så siden ikke virker rodet, men de er ét klik væk.
input_section <- function(title, ..., open = TRUE, hint = NULL) {
  tags$details(class = "input-section", open = if (open) NA,
    tags$summary(tags$span(class = "input-section-title", title),
                 if (!is.null(hint)) tags$span(class = "input-section-hint", hint)),
    tags$div(class = "input-section-body", ...)
  )
}
