# Register over hele pensum ---------------------------------------------------------------
#
# Én kilde til menuen, modul-serverne og forsiden. Et nyt kapitel eller en ny side
# tilføjes KUN her (plus selve modulet i R/mod_*.R):
#
#   reg_page(id, titel, ui-funktion, server-funktion, types = list(qt("opgaveformulering"), ...))
#
# id bruges både som modul-id og som nav-value, så den skal være unik.
# Et kapitel uden sider vises på forsiden som "kommer" med de planlagte opgavetyper,
# men ikke i menuen, så der aldrig er døde links.
#
# Menuen har ét punkt pr. kapitel (bogens mentale model). Delene (title) bruges kun
# til at gruppere kapitelkortene på forsiden.

# Én opgavetype, som den formuleres i eksamensopgaverne. tab = underfane på siden
# keys: ekstra søgeord, der ikke vises (fx danske ord som "overestimerer")
qt <- function(q, hint = NULL, tab = NULL, keys = NULL) list(q = q, hint = hint, tab = tab, keys = keys)

reg_page <- function(id, title, ui, server, types = list()) {
  list(id = id, title = title, ui = ui, server = server, types = types)
}

reg_chapter <- function(nr, title, about, pages = list(), planned = character(), menu = NULL) {
  list(nr = nr, title = title, about = about, pages = pages, planned = planned,
       menu = if (is.null(menu)) paste(nr, title) else menu)
}

PARTS <- list(
  list(title = "Probability", chapters = list(
    reg_chapter("1", "Basic concepts", "Events, conditional probability, independence and Bayes' rule.",
                menu = "1 Probability", list(
      reg_page("two", "Two events", mod_two_events_ui, mod_two_events_server, list(
        qt("P(A), P(B) and one more fact: intersection, union, conditional, independent"))),
      reg_page("three", "Three events", mod_three_events_ui, mod_three_events_server, list(
        qt("Inclusion-exclusion for three events, P(none), P(exactly one)"))),
      reg_page("space", "Finite sample space", mod_space_ui, mod_space_server, list(
        qt("Dice and coins: A = even first roll, B = sum ≥ 10"),
        qt("Are A and B conditionally independent given C?"))),
      reg_page("bayes", "Total probability and Bayes' rule", mod_bayes_ui, mod_bayes_server, list(
        qt("Test and disease: P(ill | positive test)"),
        qt("The law of total probability with a partition"))),
      reg_page("mix", "Total probability and Bayes' rule with distributions", mod_mix_ui, mod_mix_server, list(
        qt("A coin chooses the distribution: P(heads | 4 ≤ X ≤ 7)"),
        qt("A coin chooses the distribution: find the PDF of X")))
    )),
    reg_chapter("2", "Combinatorics", "Counting methods and probability by counting.", list(
      reg_page("komb", "Combinatorics", mod_komb_ui, mod_komb_server, list(
        qt("Number of ways: ordered or unordered, with or without replacement"),
        qt("Arrangements of letters with repetition (multinomial)"))))
    )
  )),
  list(title = "Random variables", chapters = list(
    reg_chapter("3", "Discrete random variables", "PMF, CDF, expected value, variance and special distributions.",
                menu = "3 Discrete", list(
      reg_page("disc", "Special distributions", mod_disc_ui, mod_disc_server, list(
        qt("Binomial, Poisson, Geometric …: P(X ≤ x), E[X], Var(X)"),
        qt("Argue which distribution you would choose to describe the count", "the argument in the first step"),
        qt("Smallest number of trials so that P(…) ≥ q", "Quantile"),
        qt("Find λ or p from an average: on average 500 per year, on average after the fourth trial",
           "Find λ / p from the problem text",
           keys = "find λ from an average find p from an average on average ... per year every fifth percent lambda"))),
      reg_page("cdisc", "Discrete variable with given PMF", mod_custom_disc_ui, mod_custom_disc_server, list(
        qt("P(X = x) = c·x: find c, E[g(X)] and the distribution of g(X)"),
        qt("Distribution given as a step CDF", "Step CDF"),
        qt("Conditional probability for a variable with given PMF: P(X = x | X > 0), P(X ≤ 1 | X ≥ 1)",
           "Conditional on B"))),
      reg_page("twoindep", "Two independent variables", mod_twoindep_ui, mod_twoindep_server, list(
        qt("X and Y independent with given marginals: P(X < 2, Y > 1)"),
        qt("Conditional: P(Y = 2 | X + Y = 2), and the distribution of Z = g(X, Y)")))
    )),
    reg_chapter("4", "Continuous random variables", "PDFs, special distributions and transformations.",
                menu = "4 Continuous", list(
      reg_page("cont", "Special distributions", mod_cont_ui, mod_cont_server, list(
        qt("Normal, exponential, gamma: P(X ≤ x), quantile, f(x)"),
        qt("Argue which distribution you would choose (continuous)", "the argument in the first step"),
        qt("Memoryless property: P(X > s + t | X > s)"),
        qt("Find λ from an average: the average waiting time is 2.5 years, on average 500 per year",
           "Find λ from the problem text", keys = "find λ from an average on average ... per year expected lifetime median lambda rate"))),
      reg_page("ccont", "Continuous variable with given PDF", mod_custom_cont_ui, mod_custom_cont_server, list(
        qt("f(x) = c·…: find c, F(x), P(a < X < b), E[X], median"),
        qt("Distribution given as F(x) = x³", "CDF"),
        qt("Conditional probability for a variable with given PDF: P(X > 3/4 | X > 1/2)", "Events and conditions"),
        qt("Answers with parameters λ, α, θ: check your expression", "Symbolic parameters"))),
      reg_page("trans", "Transformation Y = g(X)", mod_transform_ui, mod_transform_server, list(
        qt("Show that K = ⌈X⌉ is geometric when X ~ Exponential(λ), and find its parameter", "ceiling(x)"),
        qt("Find the probability of K > 7 given X > 6", "Probability P(A | B)"),
        qt("Y = g(X): find f_Y(y), and is Y a known special distribution?"),
        qt("Y = X² or |X| (non-monotone g)")))
    )),
    reg_chapter("5", "Two random variables", "Joint distributions, covariance and conditioning.",
                menu = "5 Two variables", list(
      reg_page("jpmf", "Joint PMF (table or formula)", mod_jpmf_ui, mod_jpmf_server, list(
        qt("Joint PMF given in a table: marginal PMFs, E[X], Cov(X, Y), are X and Y independent?"),
        qt("Which special distribution does Y have? Give the parameters, and explain why", "Which special distribution"),
        qt("Find the conditional PMF P_{Y|X}(y | x) for all x. Are X and Y independent?", "Conditional PMF P(Y | X) for all x"),
        qt("P_X(x) = (2x² + 1)/7 is given. Use it", "Given in the problem"),
        qt("Are Y and |X| independent?", "Are X and Y independent?"),
        qt("P(X = 1 or Y = 2), P(X + Y = 2 | Y = 1)", "Questions"),
        qt("Conditional PMF P_{X|Y}(x | y) and E[X | Y = y]", "Conditional PMF"),
        qt("Let Z = |X|. Give the joint PMF of (Z, Y) as a table", "Joint PMF of (Z, W)"),
        qt("Fill in the missing probabilities in the table from the marginals", "? in the table"),
        qt("Joint PMF given by a formula, e.g. (2x² + y² + 1)/21", "Formula in x and y"),
        qt("Pick a point completely at random from the set C = {(x, y) integers : x² + |y| ≤ 2}",
           "Point chosen at random from a set C"),
        qt("Are the events {X = 1} and {Y = 2} independent?", "Questions"))),
      reg_page("jpdf", "Joint PDF", mod_jpdf_ui, mod_jpdf_server, list(
        qt("Joint PDF on a region, e.g. 0 < y < x < 1: marginal PDF f_X, are X and Y independent?"),
        qt("Compute P(Y ≤ 2X²). Sketch the region of integration", "Probability P(A)"),
        qt("Compute E[XY] or E[X/Y] for a joint PDF", "Expected value"),
        qt("Find the constant c in f(x, y) = c·xy²", "write c in f"),
        qt("Find the marginal f_Y(y) and the conditional PDF f_{X|Y}(x | 1)", "Conditional PDF"),
        qt("Uniform on the unit disc or the square", "f = 1/π or 1"))),
      reg_page("cdfz", "Distribution of Z = g(X, Y) (CDF method)", mod_cdfz_ui, mod_cdfz_server, list(
        qt("Find the distribution of Z = X/(X + Y) for independent Exponential X and Y", "F_Z(z) with z as a letter",
           keys = "vis at Z har en Uniform(0,1)-fordeling kummulative fordelingsfunktion kumulative fordelingsfunktion CDF-metoden"),
        qt("Show that Z has a Uniform(0, 1)-distribution", "Show that Z has the distribution …",
           keys = "vis at Z har en Uniform(0,1)-fordeling"),
        qt("Find the distribution of X = U₁/U₂ for independent Uniform(0, 1)", "Z = X/Y",
           keys = "find fordelingen for X = U1/U2 kvotient brøk"),
        qt("Find the CDF of X + Y or X − Y for independent Exponential variables", "Z = X + Y, Z = X − Y",
           keys = "kummulative fordelingsfunktion sum differens"))),
      reg_page("cov", "Covariance and variance of sums", mod_cov_ui, mod_cov_server, list(
        qt("Compute Cov(2X − 5Y, 7X + 4Y + 1) and Var(2X − Y)"),
        qt("Cov(X + Y, X − Y) with X ~ Exponential(1) and Y ~ Exponential(2) independent"),
        qt("Cov(X − Y², X + Y²) for independent N(0, 1)", "moments"),
        qt("Cov(2X − Y, (X − Y)²) for two independent Exponential(λ)", "covariance with λ, letters as parameters, lambda, theta"),
        qt("Are U and V positively or negatively correlated? ρ(U, V)", "Correlation"))),
      reg_page("totvar", "Conditional expectation and total variance", mod_totvar_ui, mod_totvar_server, list(
        qt("Given X = x, Y ~ N(x, 1): find E[Y] and Var(Y)"),
        qt("The law of total expectation and total variance, E[Y | X] and Var(Y | X)")))
    )),
    reg_chapter("6", "Multiple random variables", "Min and max and sums of independent variables (6.1.1–6.1.2).",
                menu = "6 Multiple variables", list(
      reg_page("minmax", "Min, max and sums", mod_minmax_ui, mod_minmax_server, list(
        qt("Find the distribution of Y = min{X₁, X₂} with X₁ ~ Exponential(λ₁) and X₂ ~ Exponential(λ₂)"),
        qt("Compute the expected value of Y = min{X₁, …, Xₙ} for n independent Exponential(λ)", "n identical variables"),
        qt("Show that Z = min{X, Y} is geometric and find the parameter", "Geometric"),
        qt("Maximum of independent variables: F_max(y) = F₁(y)F₂(y)", "max"),
        qt("Sum of independent Gamma, Exponential, Poisson or Binomial (Sætning B, Ugeseddel 8)", "Sum of independent variables"),
        qt("Random sum V = Σ Yᵢ from i = 0 to X: compute E[V]", "Random sum")))))
  )),
  list(title = "Statistics", chapters = list(
    reg_chapter("7", "Limit theorems",
                "The law of large numbers, the central limit theorem (from the lectures) and convergence (7.2.3–7.2.5).",
                menu = "7 Limits", list(
      reg_page("clt", "Normal approximation (CLT)", mod_clt_ui, mod_clt_server, list(
        qt("The probability of between 490 and 510 fatal accidents with Poisson(500): exact and by normal approximation"),
        qt("At least 3050 traffic accidents with Poisson(3000), 180 or fewer with Poisson(200)"),
        qt("Normal approximation with continuity correction", "corr."),
        qt("How large must n be for X̄ to be at most 0.4 from μ with 95 % certainty?", "Smallest n"))))),
    reg_chapter("8", "Statistical inference", "Estimation, confidence intervals, hypothesis tests and regression.",
                menu = "8 Inference", list(
      reg_page("ttest", "Confidence interval and test", mod_ttest_ui, mod_ttest_server, list(
        qt("Set up a statistical model and test H₀: μ = μ₀ at significance level α (t-test)"),
        qt("Make a 95 % confidence interval for μ, and explain what it describes"),
        qt("Find the p-value and explain what the p-value means", "p-value"),
        qt("One-sided test: H₁: μ > μ₀ or μ < μ₀ with x̄, s² and n given", "x̄, s² and n are given"),
        qt("Test whether a proportion p is 1/2 (z-test), confidence interval for p", "Proportion p"),
        qt("Confidence interval for the variance σ² (the χ² distribution)", "Variance σ²"))),
      reg_page("pivot", "Pivot and confidence interval for θ", mod_pivot_ui, mod_pivot_server, list(
        qt("Find the distribution of Q and explain why Q is a pivot"),
        qt("Show that [3/(12 + z₀.₀₂₅) X̄, 3/(12 − z₀.₀₂₅) X̄] is a 95 % confidence interval for θ, Xᵢ ~ N(4θ, θ²)"),
        qt("Compute the confidence interval from data and test H₀: θ = θ₀ with the interval"),
        qt("Confidence interval for θ when Xᵢ ~ Exponential(θ): θ(X₁ + … + Xₙ) ~ Gamma(n, 1)", "Exponential"))),
      reg_page("estim", "Estimators and MLE", mod_estim_ui, mod_estim_server, list(
        qt("Find the bias and mean squared error (MSE) of the estimator"),
        qt("Xᵢ has PDF 2θ⁻²x for 0 < x < θ: compute E[X₁] and Var(X₁), and decide whether the estimator is unbiased", "Own PDF"),
        qt("Decide which of the two estimators is best", "Estimator 2"),
        qt("Find the maximum likelihood estimate (MLE) of θ", "Maximum likelihood"),
        qt("Compute the MLE of μ and σ² in a normal distribution. Are they unbiased?", "Normal"),
        qt("Xᵢ has PMF θ/4 for x = 1, θ/2 for x = 2 …: find the MLE from the observed values", "PMF given as a table"),
        qt("Find the value of the parameter p for which X₁ has expected value 0", "PMF given as a table"),
        qt("Find the log-likelihood function for a general n, and compute the MLE", "Own PDF"))),
      reg_page("regr", "Simple linear regression", mod_regr_ui, mod_regr_server, list(
        qt("Find the maximum likelihood estimates β̂₀ and β̂₁ of the intercept and the slope"),
        qt("Find the estimated regression line ŷ at x = 2", "Prediction"),
        qt("Set up a suitable model for the data, and find an estimate of y at a given x", "Prediction"),
        qt("Give an estimate of the slope β₁, and give the bias and MSE of the estimate", "Distribution of the slope"),
        qt("Is β̂₁ unbiased? Find Var(β̂₁) and MSE(β̂₁)", "Distribution of the slope",
           keys = "variance of beta1_hat variansen af hældningen fordelingen af beta1_hat"),
        qt("Find the probability that β̂₁ overestimates β₁, or misses it by more than d", "Slope misses by d",
           keys = "overestimerer underestimerer P(beta1_hat > beta1) sandsynligheden for at estimatet er for stort"),
        qt("Compute and interpret the coefficient of determination r²", "Coefficient of determination"),
        qt("Fitted values and residuals", "residuals"))),
      reg_page("crit", "Test with critical value and power", mod_crit_ui, mod_crit_server, list(
        qt("Accept H₀ if X ≤ c: find c so that the test has significance level α = 0.05"),
        qt("Show that c = 0.4247 gives a test with significance level α = 0.05", "c is given"),
        qt("Can you accept H₀ if you have observed the value 2.3?", "Observed value"),
        qt("Compute the power of the test (the probability of a type II error β)", "Parameter under H₁"),
        qt("Test based on only one observation X that is χ²- or exponentially distributed", "Distribution"),
        qt("One observation with PDF 2x under H₀ and 3x² under H₁", "Own PDF")))),
      planned = c(
      "χ², t and F: quantiles and tail probabilities"))
  )),
  list(title = "Markov chains", chapters = list(
    reg_chapter("11.2", "Markov chains", "Transition matrices, classification and long-run behaviour.",
                menu = "11 Markov", list(
      reg_page("markov", "Markov chains", mod_markov_ui, mod_markov_server, list(
        qt("Find P(X₂ = 3 | X₀ = 1) for a Markov chain with transition matrix P", "Probability"),
        qt("Find P(X₁ = 4, X₂ = 4 | X₀ = 3): the probability of a given path", "Probability"),
        qt("Find the distribution of X₂ when X₀ has a given initial distribution", "Distribution of Xₙ"),
        qt("Find E[X₁] or E[X₂ | X₀ = 1]", "Expected value"),
        qt("Find P(X₀ = 1 | X₂ = 2) (Bayes' rule backwards in time)", "X₀ given a later state"),
        qt("Give the classes, and decide whether they are recurrent or transient", "always shown"),
        qt("Is the chain irreducible and aperiodic? Find the period", "always shown"),
        qt("Find the stationary distribution. Is it unique?", "always shown"),
        qt("Does the chain have a limiting distribution? Find lim P(Xₙ = j)", "always shown"),
        qt("Find approximately P(Xₙ = 2) after a long time (in the long run)", "Long-run probability",
           keys = "efter lang tid i det lange løb approksimativ sandsynlighed in the long run approximately"),
        qt("Mean return time to a state, 1/πⱼ", "Mean return time"),
        qt("Expected number of steps from state 3 to state 2 (mean hitting time)", "Mean hitting time"),
        qt("The probability of being absorbed in state 1", "Absorption probability"),
        qt("Expected time to absorption", "Expected time to absorption"),
        qt("Expected selling price: the expected value where the chain ends", "Value where the chain ends",
           keys = "expected selling price where the chain ends absorbed forventet salgspris gevinst"),
        qt("Is the chain absorbed with probability 1?", "Absorbed with certainty?",
           keys = "solgt med sandsynlighed 1 absorption sold for certain"),
        qt("Average value in the long run, e.g. the average cost per day", "Long-run average value",
           keys = "average value in the long run langsigtet gennemsnit"),
        qt("The transition matrix of Yₙ = X₂ₙ", "The chain Yₙ"),
        qt("State transition diagram: write the arrows, and get the matrix and the diagram", "arrows")))))
  ))
)

# Værktøjer på tværs af kapitlerne
TOOLS <- list(
  reg_page("sim", "Simulation", mod_sim_ui, mod_sim_server, list(
    qt("Find E[g(X)] by simulation in R, and give the R code", "E[g(X)]"),
    qt("Find EY and Var(Y) by simulating N outcomes of Y = g(X)", "E[g(X)]"),
    qt("Given X = x, Y is normal with mean x: simulate Y", "In two stages"),
    qt("Simulate Y and compute E[Y] exactly", "In two stages"),
    qt("Compute the integral by Monte Carlo simulation in R", "Integral"),
    qt("What does the law of large numbers say, and how is it used here?", "the theorem in the steps"),
    qt("Explain which integral the R code approximates", "R code: which integral?",
       keys = "hvilket integral approksimerer koden forklar R-koden store tals lov mean(Y) rexp runif Monte Carlo"))),
  reg_page("cas", "Calculator", mod_cas_ui, mod_cas_server, list(
    qt("Simplify an expression, e.g. exp(2 log x) · x³ or (x²)³/x", "Simplify"),
    qt("Expand a bracket, e.g. (x + 1)²", "Expand"),
    qt("Differentiate a function, e.g. x²e⁻ˣ, also several times", "Differentiate"),
    qt("Solve an equation, e.g. e^{2x} − 1 = 3 or x² = 4", "Solve equation"),
    qt("Compute a sum, e.g. Σ 1/2ᵏ or the sum of a PMF", "Sum Σ"),
    qt("Limit, e.g. (1 + 1/n)ⁿ as n → ∞ or sin(x)/x as x → 0", "Limit"),
    qt("Compute a number exactly, e.g. 1/3 + 1/6 or choose(52, 5)", "Compute value"))),
  reg_page("integ", "Integrals", mod_integ_ui, mod_integ_server, list(
    qt("Compute a double integral over a region D, e.g. 0 < y < x < 1", "Double"),
    qt("Volume under the graph of f(x, y): ∬ f(x, y) dy dx", "Double"),
    qt("Area under the graph: ∫ f(x) dx from a to b, with plot", "Single"),
    qt("Antiderivative ∫ g(x) dx, and check of an exact integral, e.g. ∫ x sin x dx", "Single, without limits"),
    qt("Change the order of integration (Fubini): dy dx or dx dy", "Order"))),
  reg_page("draw", "Draw region", mod_draw_ui, mod_draw_server, list(
    qt("Sketch the region of integration"),
    qt("Draw the set {(x, y) : 0 ≤ y ≤ x ≤ 1} or the unit disc x² + y² ≤ 1"),
    qt("Where do the boundaries intersect? The corners of the region", "the corners"),
    qt("Area of a region (for a uniform distribution: PDF = 1/area)", "Area"))),
  reg_page("mc", "Multiple choice check", mod_mc_ui, mod_mc_server, list(
    qt("List, without arguments, all correct statements among the 10 below"),
    qt("Multiple choice: check each statement as certainly true, certainly false or uncertain"),
    qt("Statements about distributions: X - Y ~ N(2, 8), X² ~ χ²(1), Y - X ~ Poisson(1)", "distribution"),
    qt("Statements about E, Var, Cov and correlation for independent variables", "comparison"),
    qt("Statements with a parameter: for all s > 0, when n is very large", "parameter"),
    qt("Statements about events A, B, C: which are necessarily true?", "events",
       keys = "P(A ∪ B) P(A ∩ B ∩ C) subset disjoint partition empty set only some probabilities known"),
    qt("Statements about a given Markov chain: irreducible, recurrent, period, P(X1 = 5 | X0 = 4)", "Markov chain",
       keys = "transition matrix classes absorbing stationary Markov property multiple choice"),
    qt("Statements about all finite Markov chains: which are always true?", "any Markov chain",
       keys = "counterexample general chain irreducible aperiodic limiting distribution theorem"))),
  reg_page("quick", "Quick look-up", mod_quick_ui, mod_quick_server, list(
    qt("Φ(x), Φ⁻¹(p) and binomial coefficient"),
    qt("Smallest n so that 1 − (5/6)ⁿ ≥ 1/2", "Smallest n", tab = "minn"),
    qt("R functions for the distributions: pnorm, dbinom, qgeom, rexp …", "Distributions in R", tab = "rfun")))
)

# Alle færdige sider (til serverne og søgningen)
all_pages <- function() {
  pgs <- list()
  for (pt in PARTS) for (ch in pt$chapters) for (p in ch$pages) pgs[[p$id]] <- c(p, list(chapter = ch$nr, chapter_title = ch$title))
  for (p in TOOLS) pgs[[p$id]] <- c(p, list(chapter = NULL, chapter_title = "Tools"))
  pgs
}

# Menuen: ét punkt pr. kapitel, med bogens nummer ("3 Discrete"), så menuen følger bogen.
# Et kapitel med én side er et direkte link; med flere sider en dropdown med kapitlets
# fulde titel som overskrift. Kapitler uden færdige sider udelades (ingen døde links).
registry_nav <- function() {
  menus <- list()
  for (pt in PARTS) for (ch in pt$chapters) {
    if (!length(ch$pages)) next
    if (length(ch$pages) == 1) {
      p <- ch$pages[[1]]
      menus <- c(menus, list(nav_panel(ch$menu, p$ui(p$id), value = p$id)))
      next
    }
    items <- c(list(nav_item(tags$h6(class = "dropdown-header", sprintf("Ch. %s · %s", ch$nr, ch$title)))),
               lapply(ch$pages, function(p) nav_panel(p$title, p$ui(p$id), value = p$id)))
    menus <- c(menus, list(do.call(nav_menu, c(list(ch$menu), items))))
  }
  tools <- lapply(TOOLS, function(p) nav_panel(p$title, p$ui(p$id), value = p$id))
  c(menus, list(do.call(nav_menu, c(list("Tools"), tools))))
}

registry_servers <- function() {
  for (p in all_pages()) p$server(p$id)
}
