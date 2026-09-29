# Kapitel 1: Sandsynligheder, betinget sandsynlighed og Bayes ---------------------

TWO_KNOWN <- c(
  "P(A ∩ B)" = "snit",
  "P(A ∪ B)" = "forening",
  "P(A | B)" = "a_givet_b",
  "P(B | A)" = "b_givet_a",
  "A og B er uafhængige" = "uafh",
  "A og B er disjunkte" = "disjunkt"
)

TOL <- 1e-9

solve_two_events <- function(pA, pB, known, v = NA) {
  steps <- list()
  pAB <- switch(known,
    snit = {
      steps[[1]] <- step("Fællesmængden er givet.", tpl("P(A \\cap B) = `v`", v = v)); v
    },
    forening = {
      r <- pA + pB - v
      steps[[1]] <- step("Brug additionsreglen P(A ∪ B) = P(A) + P(B) − P(A ∩ B), og isolér fællesmængden.",
                         tpl("P(A \\cap B) = P(A) + P(B) - P(A \\cup B) = `a` + `b` - `v` = `r`", a = pA, b = pB, v = v, r = r)); r
    },
    a_givet_b = {
      r <- v * pB
      steps[[1]] <- step("Multiplikationsreglen: P(A ∩ B) = P(A | B) · P(B).",
                         tpl("P(A \\cap B) = `v` \\cdot `b` = `r`", v = v, b = pB, r = r)); r
    },
    b_givet_a = {
      r <- v * pA
      steps[[1]] <- step("Multiplikationsreglen: P(A ∩ B) = P(B | A) · P(A).",
                         tpl("P(A \\cap B) = `v` \\cdot `a` = `r`", v = v, a = pA, r = r)); r
    },
    uafh = {
      r <- pA * pB
      steps[[1]] <- step("Uafhængighed betyder per definition P(A ∩ B) = P(A) · P(B).",
                         tpl("P(A \\cap B) = `a` \\cdot `b` = `r`", a = pA, b = pB, r = r)); r
    },
    disjunkt = {
      steps[[1]] <- step("Disjunkte hændelser kan ikke indtræffe samtidig.", "P(A \\cap B) = 0"); 0
    }
  )
  if (pAB < -TOL || pAB > min(pA, pB) + TOL || pAB < pA + pB - 1 - TOL) {
    stop(sprintf("Tallene hænger ikke sammen: P(A ∩ B) = %s, men den skal ligge mellem max(0, P(A) + P(B) − 1) = %s og min(P(A), P(B)) = %s.",
                 fmt_txt(pAB), fmt_txt(max(0, pA + pB - 1)), fmt_txt(min(pA, pB))), call. = FALSE)
  }
  pAB <- min(max(pAB, 0), min(pA, pB))
  pU <- pA + pB - pAB
  pAgB <- if (pB > 0) pAB / pB else NA
  pBgA <- if (pA > 0) pAB / pA else NA
  pAnotB <- pA - pAB
  pnotAB <- pB - pAB
  pNone <- 1 - pU
  pAgnotB <- if (pB < 1) pAnotB / (1 - pB) else NA
  indep <- abs(pAB - pA * pB) < 1e-9

  steps <- c(steps, list(
    step("Additionsreglen (inklusion–eksklusion):",
         tpl("P(A \\cup B) = P(A) + P(B) - P(A \\cap B) = `a` + `b` - `ab` = `u`", a = pA, b = pB, ab = pAB, u = pU)),
    step("Betinget sandsynlighed P(A | B) = P(A ∩ B) / P(B):",
         if (is.na(pAgB)) "P(B) = 0 \\Rightarrow P(A \\mid B) \\text{ er ikke defineret}" else
           tpl("P(A \\mid B) = \\frac{`ab`}{`b`} = `r`", ab = pAB, b = pB, r = pAgB)),
    step("Og omvendt:",
         if (is.na(pBgA)) "P(A) = 0 \\Rightarrow P(B \\mid A) \\text{ er ikke defineret}" else
           tpl("P(B \\mid A) = \\frac{`ab`}{`a`} = `r`", ab = pAB, a = pA, r = pBgA)),
    step("Komplementer og de fire \"felter\" i Venn-diagrammet:",
         tpl("\\begin{aligned} P(A \\cap B^c) &= P(A) - P(A \\cap B) = `a1` \\\\ P(A^c \\cap B) &= P(B) - P(A \\cap B) = `a2` \\\\ P(A^c \\cap B^c) &= 1 - P(A \\cup B) = `a3` \\end{aligned}",
             a1 = pAnotB, a2 = pnotAB, a3 = pNone)),
    step(if (indep) "Uafhængighed: P(A ∩ B) = P(A)·P(B), så A og B er uafhængige." else
           "Uafhængighed: P(A ∩ B) ≠ P(A)·P(B), så A og B er afhængige.",
         tpl("P(A)P(B) = `a` \\cdot `b` = `p` \\;`rel`\\; `ab` = P(A \\cap B)",
             a = pA, b = pB, p = pA * pB, ab = pAB, rel = if (indep) "=" else "\\neq"))
  ))

  tab <- data.frame(
    check.names = FALSE,
    " " = c("A", "A<sup>c</sup>", "Sum"),
    "B" = c(pAB, pnotAB, pB),
    "B<sup>c</sup>" = c(pAnotB, pNone, 1 - pB),
    "Sum" = c(pA, 1 - pA, 1)
  )

  new_result(
    answers = list(
      answer("P(A \\cap B)", pAB), answer("P(A \\cup B)", pU),
      answer("P(A \\mid B)", pAgB), answer("P(B \\mid A)", pBgA),
      answer("P(A \\mid B^c)", pAgnotB)
    ),
    steps = steps,
    table = tab,
    code = c(
      sprintf("pA <- %s; pB <- %s", rnum(pA), rnum(pB)),
      sprintf("pAB <- %s", rnum(pAB)),
      "pA + pB - pAB       # P(A ∪ B)",
      "pAB / pB            # P(A | B)",
      "pAB / pA            # P(B | A)",
      "(pA - pAB) / (1 - pB)  # P(A | B^c)",
      "isTRUE(all.equal(pAB, pA * pB))  # uafhængige?"
    )
  )
}

solve_three_events <- function(pA, pB, pC, pAB, pAC, pBC, pABC) {
  u <- pA + pB + pC - pAB - pAC - pBC + pABC
  if (u > 1 + TOL || u < max(pA, pB, pC) - TOL) {
    stop(sprintf("Tallene hænger ikke sammen: P(A ∪ B ∪ C) bliver %s.", fmt_txt(u)), call. = FALSE)
  }
  one <- pA + pB + pC - 2 * (pAB + pAC + pBC) + 3 * pABC
  pair_ind <- abs(pAB - pA * pB) < 1e-9 && abs(pAC - pA * pC) < 1e-9 && abs(pBC - pB * pC) < 1e-9
  all_ind <- pair_ind && abs(pABC - pA * pB * pC) < 1e-9
  new_result(
    answers = list(answer("P(A \\cup B \\cup C)", u), answer("P(\\text{ingen})", 1 - u),
                   answer("P(\\text{præcis én})", one)),
    steps = list(
      step("Inklusion–eksklusion for tre hændelser: læg enkelte til, træk parvise fra, læg den tredobbelte til igen.",
           "P(A \\cup B \\cup C) = P(A) + P(B) + P(C) - P(A \\cap B) - P(A \\cap C) - P(B \\cap C) + P(A \\cap B \\cap C)"),
      step(NULL, tpl("= `a` + `b` + `c` - `ab` - `ac` - `bc` + `abc` = `u`",
                     a = pA, b = pB, c = pC, ab = pAB, ac = pAC, bc = pBC, abc = pABC, u = u)),
      step("Ingen af dem indtræffer:", tpl("P(A^c \\cap B^c \\cap C^c) = 1 - P(A \\cup B \\cup C) = `r`", r = 1 - u)),
      step("Præcis én indtræffer:",
           tpl("\\sum P(\\text{enkelt}) - 2\\sum P(\\text{par}) + 3P(A \\cap B \\cap C) = `r`", r = one)),
      step(if (all_ind) "A, B og C er (gensidigt) uafhængige: alle par og tripletten opfylder produktreglen." else if (pair_ind)
             "Parvist uafhængige, men ikke gensidigt uafhængige: P(A ∩ B ∩ C) ≠ P(A)P(B)P(C)." else
             "Ikke uafhængige: mindst ét par opfylder ikke produktreglen.",
           tpl("P(A)P(B)P(C) = `p` \\quad\\text{vs.}\\quad P(A \\cap B \\cap C) = `abc`", p = pA * pB * pC, abc = pABC))
    ),
    code = sprintf("%s + %s + %s - %s - %s - %s + %s",
                   rnum(pA), rnum(pB), rnum(pC), rnum(pAB), rnum(pAC), rnum(pBC), rnum(pABC))
  )
}

solve_bayes <- function(priors, liks, names = NULL) {
  n <- length(priors)
  if (n < 2) stop("Angiv mindst to hændelser B₁, B₂, …", call. = FALSE)
  if (length(liks) != n) stop(sprintf("Der er %d værdier af P(Bᵢ) men %d værdier af P(A | Bᵢ).", n, length(liks)), call. = FALSE)
  if (any(priors < 0) || any(liks < 0) || any(liks > 1)) stop("Sandsynligheder skal ligge mellem 0 og 1.", call. = FALSE)
  if (abs(sum(priors) - 1) > 1e-8) {
    stop(sprintf("P(Bᵢ) skal summere til 1, fordi B'erne er en klassedeling. Summen er %s.", fmt_txt(sum(priors))), call. = FALSE)
  }
  if (is.null(names) || length(names) != n) names <- paste0("B_{", seq_len(n), "}")
  joint <- priors * liks
  pA <- sum(joint)
  if (pA <= 0) stop("P(A) = 0, så P(Bᵢ | A) er ikke defineret.", call. = FALSE)
  post <- joint / pA
  post_c <- if (pA < 1) priors * (1 - liks) / (1 - pA) else rep(NA, n)

  terms <- sprintf("%s \\cdot %s", fmt(liks), fmt(priors))
  bayes_steps <- lapply(seq_len(n), function(i) {
    step(NULL, tpl("P(`B` \\mid A) = \\frac{P(A \\mid `B`)P(`B`)}{P(A)} = \\frac{`l` \\cdot `p`}{`pa`} = `r`",
                   B = names[i], l = liks[i], p = priors[i], pa = pA, r = post[i]))
  })
  new_result(
    answers = c(list(answer("P(A)", pA)),
                lapply(seq_len(n), function(i) answer(sprintf("P(%s \\mid A)", names[i]), post[i]))),
    steps = c(list(
      step("Loven om total sandsynlighed: B'erne deler udfaldsrummet op, så P(A) er summen over alle veje til A.",
           "P(A) = \\sum_i P(A \\mid B_i)\\,P(B_i)"),
      step(NULL, sprintf("P(A) = %s = %s", sum_tex(terms), fmt(pA))),
      step("Bayes' regel vender betingelsen om:", "P(B_i \\mid A) = \\frac{P(A \\mid B_i)\\,P(B_i)}{P(A)}")
    ), bayes_steps),
    table = data.frame(
      check.names = FALSE,
      "Hændelse" = gsub("\\\\text\\{(.*)\\}", "\\1", gsub("_\\{(.*)\\}", "\\1", names)),
      "P(B<sub>i</sub>)" = priors, "P(A | B<sub>i</sub>)" = liks,
      "P(A ∩ B<sub>i</sub>)" = joint, "P(B<sub>i</sub> | A)" = post,
      "P(B<sub>i</sub> | A<sup>c</sup>)" = post_c
    ),
    code = c(
      sprintf("prior <- c(%s)", paste(rnum(priors), collapse = ", ")),
      sprintf("lik   <- c(%s)   # P(A | B_i)", paste(rnum(liks), collapse = ", ")),
      "pA <- sum(lik * prior)            # total sandsynlighed",
      "post <- lik * prior / pA          # Bayes: P(B_i | A)",
      "post_c <- (1 - lik) * prior / (1 - pA)  # P(B_i | A^c)"
    )
  )
}
