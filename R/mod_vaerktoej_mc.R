# Værktøjer → Multiple choice-tjek (se docs/PLAN_multiple_choice.md og R/solvers_vaerktoej_mc.R) ----------------

MC_EXAMPLE_SCEN <- "X ~ N(2, 9)\nY ~ N(0, 1)\nZ ~ N(0, 1)\nuafhængige: X, Y, Z"
MC_EXAMPLE_CLAIMS <- paste(
  "1: E(X^2) == 4", "2: P(Z <= -1.96) == 1 - P(Z >= 1.96)", "3: fraktil(Z, 0.5) == 0", "4: X/3 + Y ~ N(2/3, 4)",
  "5: X - Y ~ N(2, 8)", "6: X^2 ~ chisq(1)", "7: ((X - 2)/3)^2 + Y^2 ~ chisq(2)", "8: cor(X, Z) > 0",
  "9: Cov(Y + Z, Y - Z) == 0", "10: cor(X + Y, X + Z) == 1", sep = "\n")

mc_help_table <- function(title, rows) {
  tags$div(class = "input-hint cond-help mc-help",
    tags$strong(title),
    tags$table(class = "cond-table", lapply(rows, function(r) tags$tr(tags$td(r[1]), tags$td(tags$code(r[2]))))))
}

mod_mc_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Scenariet",
        textAreaInput(ns("scen"), "Variable, fordelinger og uafhængighed (én pr. linje)", MC_EXAMPLE_SCEN, rows = 5,
                      resize = "vertical"),
        mc_help_table("Sådan skrives scenariet", list(
          c("fordeling ([IPSR]'s parametre)", "X ~ N(2, 9)   Y ~ Poisson(1)"),
          c("egen PMF", "X ~ pmf(c(-1, 0, 1), c(0.2, 0.3, 0.5))"),
          c("egen tæthed eller CDF", "X ~ pdf(3*x^2, 0, 1)   X ~ cdf(x^3/8, 0, 2)"),
          c("simultan tabel (rækkevis)", "(X, Y) ~ tabel(x = c(0, 1), y = c(0, 1), p = c(...))"),
          c("afledt variabel", "Z = X * abs(Y)"),
          c("uafhængighed (skal skrives)", "uafhængige: X, Y, Z"),
          c("ukendt parameter", "parameter s > 0   parameter p i (0, 1)"),
          c("heltal eller n → ∞", "parameter n heltal >= 1   parameter n stor")))),
      input_section("Udsagnene",
        textAreaInput(ns("claims"), "Én påstand pr. linje, med opgavens nummer", MC_EXAMPLE_CLAIMS, rows = 10,
                      resize = "vertical"),
        mc_help_table("Sådan skrives udsagn", list(
          c("sammenligning", "E(X^2) == 1   Var(2*X - Y) == 3"),
          c("sandsynlighed og givet", "P(X > 0)   P(X == 1 | Y == 0)"),
          c("eller, og", "P(X == 2 eller Y == -1)   P(X > 0 og Y > 0)"),
          c("fordeling", "X - Y ~ N(2, 8)   Y ~ Bernoulli(1/2)"),
          c("Cov, korrelation, fraktil", "Cov(X, Y) < 0   cor(X, Z) > 0   fraktil(Z, 0.5) == 0"),
          c("uafhængige, samme fordeling", "uafh(X, Y)   samme(X, Y/2)"),
          c("kontinuert, diskret", "kontinuert(X^2 + Y^2)   diskret(W)"),
          c("værdimængde", "R(Z) == {0, 1, 2, 4}   R(X) == (0, Inf)"),
          c("gennemsnit af n kopier", "P(mean_n(Y, n) > 2) > 0.9"))),
        tags$p(class = "input-hint",
               "Inde i P() betyder | \"givet\". Skriv \"eller\" og \"og\" som ord. Begrebsudsagn (fx om p-værdien) kan ikke skrives som påstande: se noten \"Multiple choice: typiske fælder\".")),
      input_section("Simulering", open = FALSE, hint = "kun når der ikke findes en eksakt metode",
        layout_columns(col_widths = c(6, 6), num_input(ns("N"), "Antal N", "1000000"),
                       num_input(ns("seed"), "Seed", "1")),
        tags$p(class = "input-hint",
               "Samme seed giver samme resultat. Større N giver færre \"i tvivl\", men tager længere tid.")),
      input_hint),
    note_ids = c("mc-tjek", "mc-faelder"), plot = FALSE,
    intro = "Til \"List uden argumenter alle korrekte udsagn\". Skriv scenariet én gang og hvert udsagn som en påstand. Hvert udsagn får en dom: sikkert sand, sikkert falsk eller i tvivl, med grundlaget (eksakt eller simulering)."
  )
}

mod_mc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      N <- parse_int(input$N, "N", 1000)
      if (N > 1e7) stop("N må højst være 10.000.000.", call. = FALSE)
      solve_mc(input$scen, input$claims, N = N, seed = parse_int(input$seed, "Seed"))
    })) |> debounce(800)
    bind_result(output, res)
  })
}
