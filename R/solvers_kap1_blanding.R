# Total sandsynlighed og Bayes med fordelinger ----------------------------------------
#
# Klassedeling B_1, …, B_k med P(B_i) (fx krone/plat). Givet B_i har X en kendt fordeling.
# Givet B_i har X en kendt fordeling. Så er
#   P(a ≤ X ≤ b) = Σ w_i P_i(a ≤ X ≤ b)          (loven om total sandsynlighed)
#   P(B_i | a ≤ X ≤ b) = w_i P_i(...) / P(...)    (Bayes)
#   E[X] = Σ w_i E_i[X]
# Eksempel (23/24): krone -> Uniform(0, 5), plat -> Uniform(0, 10), P(krone | 4 ≤ X ≤ 7).

solve_mixture <- function(names, weights, dists, params, a, b) {
  n <- length(weights)
  if (n < 2) stop("Give at least two events B₁, B₂.", call. = FALSE)
  if (a > b) stop("\"from\" must be less than or equal to \"to\".", call. = FALSE)
  liks <- vapply(seq_len(n), function(i) dist_interval_prob(dists[i], params[[i]], a, b), numeric(1))
  means <- vapply(seq_len(n), function(i) dist_spec(dists[i])$mean(params[[i]]), numeric(1))
  vars <- vapply(seq_len(n), function(i) dist_spec(dists[i])$var(params[[i]]), numeric(1))
  tex_names <- sprintf("\\text{%s}", names)
  ev <- tpl("`a` \\le X \\le `b`", a = a, b = b)

  lik_steps <- lapply(seq_len(n), function(i) {
    step(if (i == 1) "The probability of the observed event \\(A\\) given each \\(B_i\\). It is computed from the distribution of \\(X\\) given \\(B_i\\):" else NULL,
         sprintf("P(A \\mid %s) = P_{%s}(%s) = %s", tex_names[i], dist_name_tex(dists[i], params[[i]]), ev,
                 fmt(liks[i])))
  })
  res <- solve_bayes(weights, liks, tex_names)
  EX <- sum(weights * means)
  EX2 <- sum(weights * (vars + means^2))
  V <- EX2 - EX^2
  res$steps <- c(
    list(step("Given each event \\(B_i\\), \\(X\\) has its own distribution:",
              sprintf("X \\mid %s \\sim %s", tex_names,
                      vapply(seq_len(n), function(i) dist_name_tex(dists[i], params[[i]]), "")) |>
                paste(collapse = ", \\quad "))),
    lik_steps, res$steps,
    list(step("Expected value and variance of \\(X\\) (the law of total expectation, with \\(w_i = P(B_i)\\)):",
              tpl("E[X] = \\sum_i w_i E[X \\mid B_i] = `m`, \\quad E[X^2] = \\sum_i w_i (\\operatorname{Var}_i + \\mu_i^2) = `m2`, \\quad \\operatorname{Var}(X) = `v`",
                  m = EX, m2 = EX2, v = V))))
  res$answers <- c(res$answers, list(answer("E[X]", EX), answer("\\operatorname{Var}(X)", V)))
  res$code <- c(sprintf("# P(A | B_i) with A = {%s <= X <= %s}", rnum(a), rnum(b)),
                vapply(seq_len(n), function(i) sprintf("# %s: %s", names[i], gsub("\\\\text\\{|\\}|\\\\", "", dist_name_tex(dists[i], params[[i]]))), ""),
                res$code)
  res
}
