# Kapitel 1: Sandsynligheder, betinget sandsynlighed og Bayes ---------------------

# Den ekstra oplysning ud over P(A) og P(B). Navnet er både menuvalg og feltnavn ("P(A ∪ B) =")
TWO_KNOWN <- c(
  "P(A ∩ B)" = "snit",
  "P(A ∪ B)" = "forening",
  "P(A | B)" = "a_givet_b",
  "P(B | A)" = "b_givet_a",
  "P(A | Bᶜ)" = "a_givet_bc",
  "P(B | Aᶜ)" = "b_givet_ac",
  "P(Aᶜ ∩ Bᶜ), neither of them" = "ingen",
  "P(A ∩ Bᶜ), only A" = "kun_a",
  "P(Aᶜ ∩ B), only B" = "kun_b",
  "P(exactly one of them)" = "praecis_en",
  "A and B are independent" = "uafh",
  "A and B are disjoint" = "disjunkt"
)

TOL <- 1e-9

solve_two_events <- function(pA, pB, known, v = NA) {
  steps <- list()
  pAB <- switch(known,
    snit = {
      steps[[1]] <- step("The intersection is given.", tpl("P(A \\cap B) = `v`", v = v)); v
    },
    forening = {
      r <- pA + pB - v
      steps[[1]] <- step(paste("Use the addition rule \\(P(A \\cup B) = P(A) + P(B) - P(A \\cap B)\\), and isolate the intersection.", book_ref("inklusion")),
                         tpl("P(A \\cap B) = P(A) + P(B) - P(A \\cup B) = `a` + `b` - `v` = `r`", a = pA, b = pB, v = v, r = r)); r
    },
    a_givet_b = {
      r <- v * pB
      steps[[1]] <- step(paste("The multiplication rule: \\(P(A \\cap B) = P(A \\mid B) \\cdot P(B)\\).",
                               book_ref("kaede")),
                         tpl("P(A \\cap B) = `v` \\cdot `b` = `r`", v = v, b = pB, r = r)); r
    },
    b_givet_a = {
      r <- v * pA
      steps[[1]] <- step(paste("The multiplication rule: \\(P(A \\cap B) = P(B \\mid A) \\cdot P(A)\\).",
                               book_ref("kaede")),
                         tpl("P(A \\cap B) = `v` \\cdot `a` = `r`", v = v, a = pA, r = r)); r
    },
    a_givet_bc = {
      if (pB >= 1) stop("P(A | Bᶜ) requires P(B) < 1.", call. = FALSE)
      r <- pA - v * (1 - pB)
      steps[[1]] <- step("The multiplication rule gives the only-A cell: \\(P(A \\cap B^c) = P(A \\mid B^c) \\cdot P(B^c)\\). Subtract it from \\(P(A)\\).",
                         tpl("P(A \\cap B) = P(A) - P(A \\mid B^c)\\,(1 - P(B)) = `a` - `v` \\cdot `nb` = `r`", a = pA, v = v, nb = 1 - pB, r = r)); r
    },
    b_givet_ac = {
      if (pA >= 1) stop("P(B | Aᶜ) requires P(A) < 1.", call. = FALSE)
      r <- pB - v * (1 - pA)
      steps[[1]] <- step("The multiplication rule gives the only-B cell: \\(P(A^c \\cap B) = P(B \\mid A^c) \\cdot P(A^c)\\). Subtract it from \\(P(B)\\).",
                         tpl("P(A \\cap B) = P(B) - P(B \\mid A^c)\\,(1 - P(A)) = `b` - `v` \\cdot `na` = `r`", b = pB, v = v, na = 1 - pA, r = r)); r
    },
    ingen = {
      r <- pA + pB - 1 + v
      steps[[1]] <- step("Neither of them is the complement of the union: \\(P(A \\cup B) = 1 - P(A^c \\cap B^c)\\). Then use the addition rule.",
                         tpl("P(A \\cap B) = P(A) + P(B) - (1 - P(A^c \\cap B^c)) = `a` + `b` - `u` = `r`", a = pA, b = pB, u = 1 - v, r = r)); r
    },
    kun_a = {
      r <- pA - v
      steps[[1]] <- step("\\(A\\) consists of the only-A cell and the intersection: \\(P(A) = P(A \\cap B^c) + P(A \\cap B)\\).",
                         tpl("P(A \\cap B) = P(A) - P(A \\cap B^c) = `a` - `v` = `r`", a = pA, v = v, r = r)); r
    },
    kun_b = {
      r <- pB - v
      steps[[1]] <- step("\\(B\\) consists of the only-B cell and the intersection: \\(P(B) = P(A^c \\cap B) + P(A \\cap B)\\).",
                         tpl("P(A \\cap B) = P(B) - P(A^c \\cap B) = `b` - `v` = `r`", b = pB, v = v, r = r)); r
    },
    praecis_en = {
      r <- (pA + pB - v) / 2
      steps[[1]] <- step("Exactly one = only A + only B: \\(P(\\text{exactly one}) = P(A) + P(B) - 2P(A \\cap B)\\). Isolate the intersection.",
                         tpl("P(A \\cap B) = \\frac{P(A) + P(B) - P(\\text{exactly one})}{2} = \\frac{`a` + `b` - `v`}{2} = `r`", a = pA, b = pB, v = v, r = r)); r
    },
    uafh = {
      r <- pA * pB
      steps[[1]] <- step(paste("Independence means by definition \\(P(A \\cap B) = P(A) \\cdot P(B)\\).",
                               book_ref("uafh")),
                         tpl("P(A \\cap B) = `a` \\cdot `b` = `r`", a = pA, b = pB, r = r)); r
    },
    disjunkt = {
      steps[[1]] <- step("Disjoint events cannot occur at the same time.", "P(A \\cap B) = 0"); 0
    }
  )
  if (pAB < -TOL || pAB > min(pA, pB) + TOL || pAB < pA + pB - 1 - TOL) {
    stop(sprintf("The numbers are inconsistent: P(A ∩ B) = %s, but it must lie between max(0, P(A) + P(B) − 1) = %s and min(P(A), P(B)) = %s.",
                 fmt_txt(pAB), fmt_txt(max(0, pA + pB - 1)), fmt_txt(min(pA, pB))), call. = FALSE)
  }
  two_events_result(pA, pB, pAB, steps)
}

# Fælles del: ud fra P(A), P(B) og P(A ∩ B) findes alt andet, med trin, svar og 2×2-tabel
two_events_result <- function(pA, pB, pAB, steps) {
  pAB <- min(max(pAB, 0), min(pA, pB))
  pU <- pA + pB - pAB
  pAgB <- if (pB > 0) pAB / pB else NA
  pBgA <- if (pA > 0) pAB / pA else NA
  pAnotB <- pA - pAB
  pnotAB <- pB - pAB
  pNone <- 1 - pU
  pAgnotB <- if (pB < 1) pAnotB / (1 - pB) else NA
  pOne <- pAnotB + pnotAB
  indep <- abs(pAB - pA * pB) < 1e-9

  steps <- c(steps, list(
    step(paste("The addition rule (inclusion-exclusion)", book_ref("inklusion")) |> paste0(":"),
         tpl("P(A \\cup B) = P(A) + P(B) - P(A \\cap B) = `a` + `b` - `ab` = `u`", a = pA, b = pB, ab = pAB, u = pU)),
    step(paste("Conditional probability \\(P(A \\mid B) = P(A \\cap B) / P(B)\\)", book_ref("betinget")) |> paste0(":"),
         if (is.na(pAgB)) "P(B) = 0 \\Rightarrow P(A \\mid B) \\text{ is not defined}" else
           tpl("P(A \\mid B) = \\frac{`ab`}{`b`} = `r`", ab = pAB, b = pB, r = pAgB)),
    step("And the other way round:",
         if (is.na(pBgA)) "P(A) = 0 \\Rightarrow P(B \\mid A) \\text{ is not defined}" else
           tpl("P(B \\mid A) = \\frac{`ab`}{`a`} = `r`", ab = pAB, a = pA, r = pBgA)),
    step("Complements and the four \"cells\" of the Venn diagram:",
         tpl("\\begin{aligned} P(A \\cap B^c) &= P(A) - P(A \\cap B) = `a1` \\\\ P(A^c \\cap B) &= P(B) - P(A \\cap B) = `a2` \\\\ P(A^c \\cap B^c) &= 1 - P(A \\cup B) = `a3` \\end{aligned}",
             a1 = pAnotB, a2 = pnotAB, a3 = pNone)),
    step("Exactly one of them is only A plus only B:",
         tpl("P(\\text{exactly one}) = P(A \\cap B^c) + P(A^c \\cap B) = `a1` + `a2` = `r`", a1 = pAnotB,
             a2 = pnotAB, r = pOne)),
    step(if (indep) "Independence: \\(P(A \\cap B) = P(A)P(B)\\), so \\(A\\) and \\(B\\) are independent." else
           "Independence: \\(P(A \\cap B) \\neq P(A)P(B)\\), so \\(A\\) and \\(B\\) are dependent.",
         tpl("P(A)P(B) = `a` \\cdot `b` = `p` \\;`rel`\\; `ab` = P(A \\cap B)",
             a = pA, b = pB, p = pA * pB, ab = pAB, rel = if (indep) "=" else "\\neq"))
  ))

  # Hver celle siger både hvilket felt det er, og hvad sandsynligheden er
  cell <- function(name, lab, x) sprintf("%s%s = %s", if (nzchar(name)) paste0(name, ": ") else "", lab, fmt_txt(x))
  tab <- data.frame(
    check.names = FALSE,
    " " = c("A occurs", "A does not occur (Aᶜ)", "Sum"),
    "B occurs" = c(cell("both", "P(A ∩ B)", pAB), cell("only B", "P(Aᶜ ∩ B)", pnotAB), cell("", "P(B)", pB)),
    "B does not occur (Bᶜ)" = c(cell("only A", "P(A ∩ Bᶜ)", pAnotB), cell("neither", "P(Aᶜ ∩ Bᶜ)", pNone),
                           cell("", "P(Bᶜ)", 1 - pB)),
    "Sum" = c(cell("", "P(A)", pA), cell("", "P(Aᶜ)", 1 - pA), "1")
  )
  attr(tab, "align") <- "left"

  res <- new_result(
    answers = list(
      answer("P(A \\cap B)", pAB), answer("P(A \\cup B)", pU),
      answer("P(A \\mid B)", pAgB), answer("P(B \\mid A)", pBgA),
      answer("P(A \\mid B^c)", pAgnotB),
      answer("P(A^c)", 1 - pA), answer("P(B^c)", 1 - pB),
      answer("P(\\text{neither}) = P(A^c \\cap B^c)", pNone),
      answer("P(\\text{exactly one})", pOne)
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
      "1 - (pA + pB - pAB)    # P(neither)",
      "pA + pB - 2 * pAB      # P(exactly one)",
      "isTRUE(all.equal(pAB, pA * pB))  # independent?"
    )
  )
  # Ingen af svarene er vigtigere end de andre: opgaven kan spørge om hvilken som helst
  res$main <- 0
  res$table_caption <- paste(
    "The four cells: each cell is the probability that the row and the column occur at the same time.",
    "Each row and column adds up to its total, and altogether it gives 1.")
  res
}

# Flere oplysninger ---------------------------------------------------------------
#
# Hver oplysning er en ligning i de fire felter a = P(A ∩ B) (begge), b = P(A ∩ Bᶜ) (kun A),
# c = P(Aᶜ ∩ B) (kun B), d = P(Aᶜ ∩ Bᶜ) (ingen), hvor a + b + c + d = 1. Betingede
# sandsynligheder er også lineære: P(A | B) = v  <=>  a − v(a + c) = 0. Kun uafhængighed
# (ad = bc) er ikke lineær og løses som en andengradsligning.

TWO_FACTS <- c(c("P(A)" = "pA", "P(B)" = "pB", "P(Aᶜ)" = "pAc", "P(Bᶜ)" = "pBc"), TWO_KNOWN)

# coef · (a, b, c, d) = rhs, og ligningen skrevet med felterne
two_fact_eq <- function(type, v) {
  lin <- function(coef, rhs, tex) list(coef = coef, rhs = rhs, tex = tex)
  V <- fmt(v)
  switch(type,
    pA = lin(c(1, 1, 0, 0), v, paste0("P(A) = a + b = ", V)),
    pB = lin(c(1, 0, 1, 0), v, paste0("P(B) = a + c = ", V)),
    pAc = lin(c(0, 0, 1, 1), v, paste0("P(A^c) = c + d = ", V)),
    pBc = lin(c(0, 1, 0, 1), v, paste0("P(B^c) = b + d = ", V)),
    snit = lin(c(1, 0, 0, 0), v, paste0("P(A \\cap B) = a = ", V)),
    forening = lin(c(1, 1, 1, 0), v, paste0("P(A \\cup B) = a + b + c = ", V)),
    ingen = lin(c(0, 0, 0, 1), v, paste0("P(A^c \\cap B^c) = d = ", V)),
    kun_a = lin(c(0, 1, 0, 0), v, paste0("P(A \\cap B^c) = b = ", V)),
    kun_b = lin(c(0, 0, 1, 0), v, paste0("P(A^c \\cap B) = c = ", V)),
    praecis_en = lin(c(0, 1, 1, 0), v, paste0("P(\\text{exactly one}) = b + c =", V)),
    a_givet_b = lin(c(1 - v, 0, -v, 0), 0, paste0("P(A \\mid B) = \\frac{a}{a + c} = ", V)),
    b_givet_a = lin(c(1 - v, -v, 0, 0), 0, paste0("P(B \\mid A) = \\frac{a}{a + b} = ", V)),
    a_givet_bc = lin(c(0, 1 - v, 0, -v), 0, paste0("P(A \\mid B^c) = \\frac{b}{b + d} = ", V)),
    b_givet_ac = lin(c(0, 0, 1 - v, -v), 0, paste0("P(B \\mid A^c) = \\frac{c}{c + d} = ", V)),
    disjunkt = lin(c(1, 0, 0, 0), 0, "\\text{disjoint: } P(A \\cap B) = a = 0"),
    uafh = list(nonlinear = TRUE, tex = "\\text{independent: } a = (a + b)(a + c)"),
    stop("Unknown fact:", type, call. = FALSE))
}

# facts: liste af list(type, v). Tomme værdier (NA) springes over.
solve_two_facts <- function(facts) {
  facts <- Filter(function(f) f$type %in% c("uafh", "disjunkt") || !is.na(f$v), facts)
  types <- vapply(facts, `[[`, "", "type")

  # Den klassiske opgave (P(A), P(B) og én oplysning mere) har sine egne, kortere trin
  other <- setdiff(types, c("pA", "pB"))
  if (length(facts) == 3 && sum(types == "pA") == 1 && sum(types == "pB") == 1 && length(other) == 1) {
    val <- function(t) facts[[which(types == t)]]$v
    return(solve_two_events(val("pA"), val("pB"), other, if (other %in% c("uafh", "disjunkt")) NA else val(other)))
  }

  eqs <- lapply(facts, function(f) two_fact_eq(f$type, f$v))
  lin <- Filter(function(e) is.null(e$nonlinear), eqs)
  indep <- "uafh" %in% types
  M <- rbind(c(1, 1, 1, 1), do.call(rbind, lapply(lin, `[[`, "coef")))
  rhs <- c(1, vapply(lin, `[[`, 0, "rhs"))

  q <- qr(M)
  if (q$rank + indep < 4) {
    stop(sprintf("A fact is missing. The table has three unknown cells, and you have given %d that can be used. Press \"Add fact\".",
                 q$rank - 1 + indep), call. = FALSE)
  }
  if (q$rank == 4) {
    x <- qr.coef(q, rhs)
    if (indep && abs(x[1] * x[4] - x[2] * x[3]) > 1e-9) stop("The facts contradict each other: with them A and B are not independent.", call. = FALSE)
  } else {
    # Rang 3 + uafhængighed: én fri retning n i løsningsrummet. Indsæt x = x0 + t n i ad − bc = 0
    x0 <- qr.coef(q, rhs); x0[is.na(x0)] <- 0
    sv <- svd(M, nv = 4); n <- sv$v[, 4]
    A2 <- n[1] * n[4] - n[2] * n[3]
    A1 <- x0[1] * n[4] + n[1] * x0[4] - x0[2] * n[3] - n[2] * x0[3]
    A0 <- x0[1] * x0[4] - x0[2] * x0[3]
    ts <- if (abs(A2) < 1e-12) -A0 / A1 else {
      disc <- A1^2 - 4 * A2 * A0
      if (disc < -1e-12) numeric(0) else (-A1 + c(-1, 1) * sqrt(max(disc, 0))) / (2 * A2)
    }
    cands <- lapply(ts, function(t) x0 + t * n)
    cands <- Filter(function(x) all(x > -TOL & x < 1 + TOL), cands)
    cands <- cands[!duplicated(round(vapply(cands, `[`, 0, 1), 9))]
    if (!length(cands)) stop("The facts cannot be satisfied when A and B must be independent.", call. = FALSE)
    if (length(cands) > 1) stop(sprintf("There are two solutions: P(A ∩ B) = %s or %s. Add one more fact to choose.",
                                        fmt_txt(cands[[1]][1]), fmt_txt(cands[[2]][1])), call. = FALSE)
    x <- cands[[1]]
  }
  if (max(abs(M %*% x - rhs)) > 1e-9) stop("The facts contradict each other. Remove one of them, or check the numbers.", call. = FALSE)
  if (any(x < -TOL | x > 1 + TOL)) {
    stop(sprintf("The numbers are inconsistent: the cells become both = %s, only A = %s, only B = %s and neither = %s, but they must all lie between 0 and 1.",
                 fmt_txt(x[1]), fmt_txt(x[2]), fmt_txt(x[3]), fmt_txt(x[4])), call. = FALSE)
  }
  x <- pmin(pmax(x, 0), 1)

  steps <- c(
    list(step("Call the four cells of the table \\(a = P(A \\cap B)\\) (both), \\(b = P(A \\cap B^c)\\) (only A), \\(c = P(A^c \\cap B)\\) (only B) and \\(d = P(A^c \\cap B^c)\\) (neither). Together they are the whole sample space:",
              "a + b + c + d = 1")),
    list(step("Write each fact as an equation in the cells:",
              paste0("\\begin{aligned} ", paste(vapply(eqs, function(e) sub(" = ", " &= ", e$tex, fixed = TRUE), ""), collapse = " \\\\ "), " \\end{aligned}"))),
    list(step("Solve the equations:",
              tpl("a = `a`, \\quad b = `b`, \\quad c = `c`, \\quad d = `d`", a = x[1], b = x[2], c = x[3], d = x[4]))),
    list(step("Then \\(P(A)\\) and \\(P(B)\\) are:",
              tpl("P(A) = a + b = `pa`, \\qquad P(B) = a + c = `pb`", pa = x[1] + x[2], pb = x[1] + x[3])))
  )
  two_events_result(x[1] + x[2], x[1] + x[3], x[1], steps)
}

solve_three_events <- function(pA, pB, pC, pAB, pAC, pBC, pABC) {
  u <- pA + pB + pC - pAB - pAC - pBC + pABC
  if (u > 1 + TOL || u < max(pA, pB, pC) - TOL) {
    stop(sprintf("The numbers are inconsistent: P(A ∪ B ∪ C) becomes %s.", fmt_txt(u)), call. = FALSE)
  }
  one <- pA + pB + pC - 2 * (pAB + pAC + pBC) + 3 * pABC
  pair_ind <- abs(pAB - pA * pB) < 1e-9 && abs(pAC - pA * pC) < 1e-9 && abs(pBC - pB * pC) < 1e-9
  all_ind <- pair_ind && abs(pABC - pA * pB * pC) < 1e-9
  pairs <- pAB + pAC + pBC
  two <- pairs - 3 * pABC
  res <- new_result(
    answers = list(answer("P(\\text{at least one})", u), answer("P(\\text{none})", 1 - u),
                   answer("P(\\text{exactly one})", one),
                   answer("P(\\text{all three})", pABC),
                   answer("P(\\text{exactly two})", two),
                   answer("P(\\text{at least two})", two + pABC)),
    steps = list(
      step(paste("Inclusion-exclusion for three events",
                 book_ref("inklusion")) |> paste0(": add the single ones, subtract the pairs, add the triple back."),
           "P(A \\cup B \\cup C) = P(A) + P(B) + P(C) - P(A \\cap B) - P(A \\cap C) - P(B \\cap C) + P(A \\cap B \\cap C)"),
      step(NULL, tpl("= `a` + `b` + `c` - `ab` - `ac` - `bc` + `abc` = `u`",
                     a = pA, b = pB, c = pC, ab = pAB, ac = pAC, bc = pBC, abc = pABC, u = u)),
      step("At least one is the union, and none of them is the complement of the union:",
           tpl("P(A^c \\cap B^c \\cap C^c) = 1 - P(A \\cup B \\cup C) = `r`", r = 1 - u)),
      step("Exactly one occurs: each pair is counted in two single ones, and the triple in three.",
           tpl("P(\\text{exactly one}) = \\sum P(\\text{single}) - 2\\sum P(\\text{pair}) + 3P(A \\cap B \\cap C) = `s` - 2 \\cdot `p` + 3 \\cdot `abc` = `r`",
               s = pA + pB + pC, p = pairs, abc = pABC, r = one)),
      step("Exactly two occur: each pair minus the triple, which is counted in all three pairs.",
           tpl("P(\\text{exactly two}) = \\sum P(\\text{pair}) - 3P(A \\cap B \\cap C) = `p` - 3 \\cdot `abc` = `r`",
               p = pairs, abc = pABC, r = two)),
      step("At least two is exactly two plus all three:",
           tpl("P(\\text{at least two}) = `t` + `abc` = `r`", t = two, abc = pABC, r = two + pABC)),
      step(paste(if (all_ind) "A, B and C are (mutually) independent: all pairs and the triple satisfy the product rule." else if (pair_ind)
             "Pairwise independent, but not mutually independent: \\(P(A \\cap B \\cap C) \\neq P(A)P(B)P(C)\\)." else
             "Not independent: at least one pair does not satisfy the product rule.", book_ref("uafh")),
           tpl("P(A)P(B)P(C) = `p` \\quad\\text{vs.}\\quad P(A \\cap B \\cap C) = `abc`", p = pA * pB * pC, abc = pABC))
    ),
    code = c(sprintf("pA <- %s; pB <- %s; pC <- %s", rnum(pA), rnum(pB), rnum(pC)),
             sprintf("pAB <- %s; pAC <- %s; pBC <- %s; pABC <- %s", rnum(pAB), rnum(pAC), rnum(pBC), rnum(pABC)),
             "u <- pA + pB + pC - pAB - pAC - pBC + pABC   # P(at least one)",
             "1 - u                                        # P(none)",
             "pA + pB + pC - 2 * (pAB + pAC + pBC) + 3 * pABC  # P(exactly one)",
             "(pAB + pAC + pBC) - 3 * pABC                 # P(exactly two)")
  )
  res$main <- 0
  res
}

solve_bayes <- function(priors, liks, names = NULL) {
  n <- length(priors)
  if (n < 2) stop("Give at least two events B₁, B₂, …", call. = FALSE)
  if (length(liks) != n) stop(sprintf("There are %d values of P(Bᵢ) but %d values of P(A | Bᵢ).", n, length(liks)),
                              call. = FALSE)
  if (any(priors < 0) || any(liks < 0) || any(liks > 1)) stop("Probabilities must lie between 0 and 1.", call. = FALSE)
  if (abs(sum(priors) - 1) > 1e-8) {
    stop(sprintf("P(Bᵢ) must sum to 1, because the B's are a partition. The sum is %s.", fmt_txt(sum(priors))),
         call. = FALSE)
  }
  if (is.null(names) || length(names) != n) names <- paste0("B_{", seq_len(n), "}")
  joint <- priors * liks
  pA <- sum(joint)
  if (pA <= 0) stop("P(A) = 0, so P(Bᵢ | A) is not defined.", call. = FALSE)
  post <- joint / pA
  post_c <- if (pA < 1) priors * (1 - liks) / (1 - pA) else rep(NA, n)

  terms <- sprintf("%s \\cdot %s", fmt(liks), fmt(priors))
  bayes_steps <- lapply(seq_len(n), function(i) {
    step(NULL, tpl("P(`B` \\mid A) = \\frac{P(A \\mid `B`)P(`B`)}{P(A)} = \\frac{`l` \\cdot `p`}{`pa`} = `r`",
                   B = names[i], l = liks[i], p = priors[i], pa = pA, r = post[i]))
  })
  res <- new_result(
    answers = c(list(answer("P(A)", pA)),
                lapply(seq_len(n), function(i) answer(sprintf("P(%s \\mid A)", names[i]), post[i])),
                list(answer("P(A^c)", 1 - pA)),
                if (pA < 1) lapply(seq_len(n), function(i) answer(sprintf("P(%s \\mid A^c)", names[i]), post_c[i]))),
    steps = c(list(
      step(paste("The law of total probability", book_ref("total")) |> paste0(": the \\(B_i\\) divide the sample space, so \\(P(A)\\) is the sum over all paths to \\(A\\)."),
           "P(A) = \\sum_i P(A \\mid B_i)\\,P(B_i)"),
      step(NULL, sprintf("P(A) = %s = %s", sum_tex(terms), fmt(pA))),
      step(paste("Bayes' rule", book_ref("bayes"), "reverses the conditioning:"),
           "P(B_i \\mid A) = \\frac{P(A \\mid B_i)\\,P(B_i)}{P(A)}")
    ), bayes_steps,
    if (pA < 1) c(
      list(step("Given that \\(A\\) did not occur: use \\(P(A^c \\mid B_i) = 1 - P(A \\mid B_i)\\) and \\(P(A^c) = 1 - P(A)\\) in Bayes' rule.",
                tpl("P(A^c) = 1 - `pa` = `r`", pa = pA, r = 1 - pA))),
      lapply(seq_len(n), function(i) step(NULL,
        tpl("P(`B` \\mid A^c) = \\frac{(1 - P(A \\mid `B`))P(`B`)}{P(A^c)} = \\frac{`l` \\cdot `p`}{`pa`} = `r`",
            B = names[i], l = 1 - liks[i], p = priors[i], pa = 1 - pA, r = post_c[i]))))),
    table = data.frame(
      check.names = FALSE,
      "Event Bᵢ" = gsub("\\\\text\\{(.*)\\}", "\\1", gsub("_\\{(.*)\\}", "\\1", names)),
      "Prior P(Bᵢ)" = priors, "Likelihood P(A | Bᵢ)" = liks,
      "Branch P(A ∩ Bᵢ)" = joint, "Posterior P(Bᵢ | A)" = post,
      "P(Bᵢ | Aᶜ)" = post_c
    ),
    code = c(
      sprintf("prior <- c(%s)", paste(rnum(priors), collapse = ", ")),
      sprintf("lik   <- c(%s)   # P(A | B_i)", paste(rnum(liks), collapse = ", ")),
      "pA <- sum(lik * prior)            # total probability",
      "post <- lik * prior / pA          # Bayes: P(B_i | A)",
      "post_c <- (1 - lik) * prior / (1 - pA)  # P(B_i | A^c)"
    )
  )
  res$main <- 0
  res$table_caption <- paste(
    "One row per branch of the probability tree: first Bᵢ (prior), then A given Bᵢ (likelihood).",
    "The branch column is the product of the two, and its sum is P(A). The posterior is the branch divided by P(A).")
  res
}
