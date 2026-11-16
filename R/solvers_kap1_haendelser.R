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
      steps[[1]] <- step("Fællesmængden er givet.", tpl("P(A \\cap B) = `v`", v = v)); v
    },
    forening = {
      r <- pA + pB - v
      steps[[1]] <- step(paste("Brug additionsreglen \\(P(A \\cup B) = P(A) + P(B) - P(A \\cap B)\\), og isolér fællesmængden.", book_ref("inklusion")),
                         tpl("P(A \\cap B) = P(A) + P(B) - P(A \\cup B) = `a` + `b` - `v` = `r`", a = pA, b = pB, v = v, r = r)); r
    },
    a_givet_b = {
      r <- v * pB
      steps[[1]] <- step(paste("Multiplikationsreglen: \\(P(A \\cap B) = P(A \\mid B) \\cdot P(B)\\).",
                               book_ref("kaede")),
                         tpl("P(A \\cap B) = `v` \\cdot `b` = `r`", v = v, b = pB, r = r)); r
    },
    b_givet_a = {
      r <- v * pA
      steps[[1]] <- step(paste("Multiplikationsreglen: \\(P(A \\cap B) = P(B \\mid A) \\cdot P(A)\\).",
                               book_ref("kaede")),
                         tpl("P(A \\cap B) = `v` \\cdot `a` = `r`", v = v, a = pA, r = r)); r
    },
    a_givet_bc = {
      if (pB >= 1) stop("P(A | Bᶜ) kræver P(B) < 1.", call. = FALSE)
      r <- pA - v * (1 - pB)
      steps[[1]] <- step("Multiplikationsreglen giver kun-A-feltet: \\(P(A \\cap B^c) = P(A \\mid B^c) \\cdot P(B^c)\\). Træk det fra \\(P(A)\\).",
                         tpl("P(A \\cap B) = P(A) - P(A \\mid B^c)\\,(1 - P(B)) = `a` - `v` \\cdot `nb` = `r`", a = pA, v = v, nb = 1 - pB, r = r)); r
    },
    b_givet_ac = {
      if (pA >= 1) stop("P(B | Aᶜ) kræver P(A) < 1.", call. = FALSE)
      r <- pB - v * (1 - pA)
      steps[[1]] <- step("Multiplikationsreglen giver kun-B-feltet: \\(P(A^c \\cap B) = P(B \\mid A^c) \\cdot P(A^c)\\). Træk det fra \\(P(B)\\).",
                         tpl("P(A \\cap B) = P(B) - P(B \\mid A^c)\\,(1 - P(A)) = `b` - `v` \\cdot `na` = `r`", b = pB, v = v, na = 1 - pA, r = r)); r
    },
    ingen = {
      r <- pA + pB - 1 + v
      steps[[1]] <- step("Ingen af dem er komplementet til foreningen: \\(P(A \\cup B) = 1 - P(A^c \\cap B^c)\\). Brug så additionsreglen.",
                         tpl("P(A \\cap B) = P(A) + P(B) - (1 - P(A^c \\cap B^c)) = `a` + `b` - `u` = `r`", a = pA, b = pB, u = 1 - v, r = r)); r
    },
    kun_a = {
      r <- pA - v
      steps[[1]] <- step("\\(A\\) består af kun-A-feltet og fællesmængden: \\(P(A) = P(A \\cap B^c) + P(A \\cap B)\\).",
                         tpl("P(A \\cap B) = P(A) - P(A \\cap B^c) = `a` - `v` = `r`", a = pA, v = v, r = r)); r
    },
    kun_b = {
      r <- pB - v
      steps[[1]] <- step("\\(B\\) består af kun-B-feltet og fællesmængden: \\(P(B) = P(A^c \\cap B) + P(A \\cap B)\\).",
                         tpl("P(A \\cap B) = P(B) - P(A^c \\cap B) = `b` - `v` = `r`", b = pB, v = v, r = r)); r
    },
    praecis_en = {
      r <- (pA + pB - v) / 2
      steps[[1]] <- step("Præcis én = kun A + kun B: \\(P(\\text{præcis én}) = P(A) + P(B) - 2P(A \\cap B)\\). Isolér fællesmængden.",
                         tpl("P(A \\cap B) = \\frac{P(A) + P(B) - P(\\text{præcis én})}{2} = \\frac{`a` + `b` - `v`}{2} = `r`", a = pA, b = pB, v = v, r = r)); r
    },
    uafh = {
      r <- pA * pB
      steps[[1]] <- step(paste("Uafhængighed betyder per definition \\(P(A \\cap B) = P(A) \\cdot P(B)\\).",
                               book_ref("uafh")),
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
    step(paste("Additionsreglen (inklusion–eksklusion)", book_ref("inklusion")) |> paste0(":"),
         tpl("P(A \\cup B) = P(A) + P(B) - P(A \\cap B) = `a` + `b` - `ab` = `u`", a = pA, b = pB, ab = pAB, u = pU)),
    step(paste("Betinget sandsynlighed \\(P(A \\mid B) = P(A \\cap B) / P(B)\\)", book_ref("betinget")) |> paste0(":"),
         if (is.na(pAgB)) "P(B) = 0 \\Rightarrow P(A \\mid B) \\text{ er ikke defineret}" else
           tpl("P(A \\mid B) = \\frac{`ab`}{`b`} = `r`", ab = pAB, b = pB, r = pAgB)),
    step("Og omvendt:",
         if (is.na(pBgA)) "P(A) = 0 \\Rightarrow P(B \\mid A) \\text{ er ikke defineret}" else
           tpl("P(B \\mid A) = \\frac{`ab`}{`a`} = `r`", ab = pAB, a = pA, r = pBgA)),
    step("Komplementer og de fire \"felter\" i Venn-diagrammet:",
         tpl("\\begin{aligned} P(A \\cap B^c) &= P(A) - P(A \\cap B) = `a1` \\\\ P(A^c \\cap B) &= P(B) - P(A \\cap B) = `a2` \\\\ P(A^c \\cap B^c) &= 1 - P(A \\cup B) = `a3` \\end{aligned}",
             a1 = pAnotB, a2 = pnotAB, a3 = pNone)),
    step("Præcis én af dem er kun A plus kun B:",
         tpl("P(\\text{præcis én}) = P(A \\cap B^c) + P(A^c \\cap B) = `a1` + `a2` = `r`", a1 = pAnotB,
             a2 = pnotAB, r = pOne)),
    step(if (indep) "Uafhængighed: \\(P(A \\cap B) = P(A)P(B)\\), så \\(A\\) og \\(B\\) er uafhængige." else
           "Uafhængighed: \\(P(A \\cap B) \\neq P(A)P(B)\\), så \\(A\\) og \\(B\\) er afhængige.",
         tpl("P(A)P(B) = `a` \\cdot `b` = `p` \\;`rel`\\; `ab` = P(A \\cap B)",
             a = pA, b = pB, p = pA * pB, ab = pAB, rel = if (indep) "=" else "\\neq"))
  ))

  # Hver celle siger både hvilket felt det er, og hvad sandsynligheden er
  cell <- function(name, lab, x) sprintf("%s%s = %s", if (nzchar(name)) paste0(name, ": ") else "", lab, fmt_txt(x))
  tab <- data.frame(
    check.names = FALSE,
    " " = c("A sker", "A sker ikke (Aᶜ)", "Sum"),
    "B sker" = c(cell("begge", "P(A ∩ B)", pAB), cell("kun B", "P(Aᶜ ∩ B)", pnotAB), cell("", "P(B)", pB)),
    "B sker ikke (Bᶜ)" = c(cell("kun A", "P(A ∩ Bᶜ)", pAnotB), cell("ingen", "P(Aᶜ ∩ Bᶜ)", pNone),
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
      answer("P(\\text{ingen}) = P(A^c \\cap B^c)", pNone),
      answer("P(\\text{præcis én})", pOne)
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
      "1 - (pA + pB - pAB)    # P(ingen)",
      "pA + pB - 2 * pAB      # P(præcis én)",
      "isTRUE(all.equal(pAB, pA * pB))  # uafhængige?"
    )
  )
  # Ingen af svarene er vigtigere end de andre: opgaven kan spørge om hvilken som helst
  res$main <- 0
  res$table_caption <- paste(
    "De fire felter: hver celle er sandsynligheden for, at rækken og søjlen sker samtidig.",
    "Hver række og søjle lægger sammen til sin sum, og alt i alt giver det 1.")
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
    praecis_en = lin(c(0, 1, 1, 0), v, paste0("P(\\text{præcis én}) = b + c = ", V)),
    a_givet_b = lin(c(1 - v, 0, -v, 0), 0, paste0("P(A \\mid B) = \\frac{a}{a + c} = ", V)),
    b_givet_a = lin(c(1 - v, -v, 0, 0), 0, paste0("P(B \\mid A) = \\frac{a}{a + b} = ", V)),
    a_givet_bc = lin(c(0, 1 - v, 0, -v), 0, paste0("P(A \\mid B^c) = \\frac{b}{b + d} = ", V)),
    b_givet_ac = lin(c(0, 0, 1 - v, -v), 0, paste0("P(B \\mid A^c) = \\frac{c}{c + d} = ", V)),
    disjunkt = lin(c(1, 0, 0, 0), 0, "\\text{disjunkte: } P(A \\cap B) = a = 0"),
    uafh = list(nonlinear = TRUE, tex = "\\text{uafhængige: } a = (a + b)(a + c)"),
    stop("Ukendt oplysning: ", type, call. = FALSE))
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
    stop(sprintf("Der mangler en oplysning. Tabellen har tre ukendte felter, og du har givet %d, der kan bruges. Tryk på \"Tilføj oplysning\".",
                 q$rank - 1 + indep), call. = FALSE)
  }
  if (q$rank == 4) {
    x <- qr.coef(q, rhs)
    if (indep && abs(x[1] * x[4] - x[2] * x[3]) > 1e-9) stop("Oplysningerne modsiger hinanden: med dem er A og B ikke uafhængige.", call. = FALSE)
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
    if (!length(cands)) stop("Oplysningerne kan ikke opfyldes, når A og B skal være uafhængige.", call. = FALSE)
    if (length(cands) > 1) stop(sprintf("Der er to løsninger: P(A ∩ B) = %s eller %s. Tilføj en oplysning mere for at vælge.",
                                        fmt_txt(cands[[1]][1]), fmt_txt(cands[[2]][1])), call. = FALSE)
    x <- cands[[1]]
  }
  if (max(abs(M %*% x - rhs)) > 1e-9) stop("Oplysningerne modsiger hinanden. Fjern én af dem, eller tjek tallene.", call. = FALSE)
  if (any(x < -TOL | x > 1 + TOL)) {
    stop(sprintf("Tallene hænger ikke sammen: felterne bliver begge = %s, kun A = %s, kun B = %s og ingen = %s, men de skal alle ligge mellem 0 og 1.",
                 fmt_txt(x[1]), fmt_txt(x[2]), fmt_txt(x[3]), fmt_txt(x[4])), call. = FALSE)
  }
  x <- pmin(pmax(x, 0), 1)

  steps <- c(
    list(step("Kald de fire felter i tabellen \\(a = P(A \\cap B)\\) (begge), \\(b = P(A \\cap B^c)\\) (kun A), \\(c = P(A^c \\cap B)\\) (kun B) og \\(d = P(A^c \\cap B^c)\\) (ingen). Tilsammen er de hele udfaldsrummet:",
              "a + b + c + d = 1")),
    list(step("Skriv hver oplysning som en ligning i felterne:",
              paste0("\\begin{aligned} ", paste(vapply(eqs, function(e) sub(" = ", " &= ", e$tex, fixed = TRUE), ""), collapse = " \\\\ "), " \\end{aligned}"))),
    list(step("Løs ligningerne:",
              tpl("a = `a`, \\quad b = `b`, \\quad c = `c`, \\quad d = `d`", a = x[1], b = x[2], c = x[3], d = x[4]))),
    list(step("Så er \\(P(A)\\) og \\(P(B)\\):",
              tpl("P(A) = a + b = `pa`, \\qquad P(B) = a + c = `pb`", pa = x[1] + x[2], pb = x[1] + x[3])))
  )
  two_events_result(x[1] + x[2], x[1] + x[3], x[1], steps)
}

solve_three_events <- function(pA, pB, pC, pAB, pAC, pBC, pABC) {
  u <- pA + pB + pC - pAB - pAC - pBC + pABC
  if (u > 1 + TOL || u < max(pA, pB, pC) - TOL) {
    stop(sprintf("Tallene hænger ikke sammen: P(A ∪ B ∪ C) bliver %s.", fmt_txt(u)), call. = FALSE)
  }
  one <- pA + pB + pC - 2 * (pAB + pAC + pBC) + 3 * pABC
  pair_ind <- abs(pAB - pA * pB) < 1e-9 && abs(pAC - pA * pC) < 1e-9 && abs(pBC - pB * pC) < 1e-9
  all_ind <- pair_ind && abs(pABC - pA * pB * pC) < 1e-9
  pairs <- pAB + pAC + pBC
  two <- pairs - 3 * pABC
  res <- new_result(
    answers = list(answer("P(\\text{mindst én})", u), answer("P(\\text{ingen})", 1 - u),
                   answer("P(\\text{præcis én})", one),
                   answer("P(\\text{alle tre})", pABC),
                   answer("P(\\text{præcis to})", two),
                   answer("P(\\text{mindst to})", two + pABC)),
    steps = list(
      step(paste("Inklusion–eksklusion for tre hændelser",
                 book_ref("inklusion")) |> paste0(": læg enkelte til, træk parvise fra, læg den tredobbelte til igen."),
           "P(A \\cup B \\cup C) = P(A) + P(B) + P(C) - P(A \\cap B) - P(A \\cap C) - P(B \\cap C) + P(A \\cap B \\cap C)"),
      step(NULL, tpl("= `a` + `b` + `c` - `ab` - `ac` - `bc` + `abc` = `u`",
                     a = pA, b = pB, c = pC, ab = pAB, ac = pAC, bc = pBC, abc = pABC, u = u)),
      step("Mindst én er foreningen, og ingen af dem er komplementet til foreningen:",
           tpl("P(A^c \\cap B^c \\cap C^c) = 1 - P(A \\cup B \\cup C) = `r`", r = 1 - u)),
      step("Præcis én indtræffer: hvert par er talt med i to enkelte, og tripletten i tre.",
           tpl("P(\\text{præcis én}) = \\sum P(\\text{enkelt}) - 2\\sum P(\\text{par}) + 3P(A \\cap B \\cap C) = `s` - 2 \\cdot `p` + 3 \\cdot `abc` = `r`",
               s = pA + pB + pC, p = pairs, abc = pABC, r = one)),
      step("Præcis to indtræffer: hvert par minus tripletten, som er talt med i alle tre par.",
           tpl("P(\\text{præcis to}) = \\sum P(\\text{par}) - 3P(A \\cap B \\cap C) = `p` - 3 \\cdot `abc` = `r`",
               p = pairs, abc = pABC, r = two)),
      step("Mindst to er præcis to plus alle tre:",
           tpl("P(\\text{mindst to}) = `t` + `abc` = `r`", t = two, abc = pABC, r = two + pABC)),
      step(paste(if (all_ind) "A, B og C er (gensidigt) uafhængige: alle par og tripletten opfylder produktreglen." else if (pair_ind)
             "Parvist uafhængige, men ikke gensidigt uafhængige: \\(P(A \\cap B \\cap C) \\neq P(A)P(B)P(C)\\)." else
             "Ikke uafhængige: mindst ét par opfylder ikke produktreglen.", book_ref("uafh")),
           tpl("P(A)P(B)P(C) = `p` \\quad\\text{vs.}\\quad P(A \\cap B \\cap C) = `abc`", p = pA * pB * pC, abc = pABC))
    ),
    code = c(sprintf("pA <- %s; pB <- %s; pC <- %s", rnum(pA), rnum(pB), rnum(pC)),
             sprintf("pAB <- %s; pAC <- %s; pBC <- %s; pABC <- %s", rnum(pAB), rnum(pAC), rnum(pBC), rnum(pABC)),
             "u <- pA + pB + pC - pAB - pAC - pBC + pABC   # P(mindst én)",
             "1 - u                                        # P(ingen)",
             "pA + pB + pC - 2 * (pAB + pAC + pBC) + 3 * pABC  # P(præcis én)",
             "(pAB + pAC + pBC) - 3 * pABC                 # P(præcis to)")
  )
  res$main <- 0
  res
}

solve_bayes <- function(priors, liks, names = NULL) {
  n <- length(priors)
  if (n < 2) stop("Angiv mindst to hændelser B₁, B₂, …", call. = FALSE)
  if (length(liks) != n) stop(sprintf("Der er %d værdier af P(Bᵢ) men %d værdier af P(A | Bᵢ).", n, length(liks)),
                              call. = FALSE)
  if (any(priors < 0) || any(liks < 0) || any(liks > 1)) stop("Sandsynligheder skal ligge mellem 0 og 1.", call. = FALSE)
  if (abs(sum(priors) - 1) > 1e-8) {
    stop(sprintf("P(Bᵢ) skal summere til 1, fordi B'erne er en klassedeling. Summen er %s.", fmt_txt(sum(priors))),
         call. = FALSE)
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
  res <- new_result(
    answers = c(list(answer("P(A)", pA)),
                lapply(seq_len(n), function(i) answer(sprintf("P(%s \\mid A)", names[i]), post[i])),
                list(answer("P(A^c)", 1 - pA)),
                if (pA < 1) lapply(seq_len(n), function(i) answer(sprintf("P(%s \\mid A^c)", names[i]), post_c[i]))),
    steps = c(list(
      step(paste("Loven om total sandsynlighed", book_ref("total")) |> paste0(": \\(B_i\\)'erne deler udfaldsrummet op, så \\(P(A)\\) er summen over alle veje til \\(A\\)."),
           "P(A) = \\sum_i P(A \\mid B_i)\\,P(B_i)"),
      step(NULL, sprintf("P(A) = %s = %s", sum_tex(terms), fmt(pA))),
      step(paste("Bayes' regel", book_ref("bayes"), "vender betingelsen om:"),
           "P(B_i \\mid A) = \\frac{P(A \\mid B_i)\\,P(B_i)}{P(A)}")
    ), bayes_steps,
    if (pA < 1) c(
      list(step("Givet at \\(A\\) ikke skete: brug \\(P(A^c \\mid B_i) = 1 - P(A \\mid B_i)\\) og \\(P(A^c) = 1 - P(A)\\) i Bayes' regel.",
                tpl("P(A^c) = 1 - `pa` = `r`", pa = pA, r = 1 - pA))),
      lapply(seq_len(n), function(i) step(NULL,
        tpl("P(`B` \\mid A^c) = \\frac{(1 - P(A \\mid `B`))P(`B`)}{P(A^c)} = \\frac{`l` \\cdot `p`}{`pa`} = `r`",
            B = names[i], l = 1 - liks[i], p = priors[i], pa = 1 - pA, r = post_c[i]))))),
    table = data.frame(
      check.names = FALSE,
      "Hændelse Bᵢ" = gsub("\\\\text\\{(.*)\\}", "\\1", gsub("_\\{(.*)\\}", "\\1", names)),
      "Prior P(Bᵢ)" = priors, "Likelihood P(A | Bᵢ)" = liks,
      "Gren P(A ∩ Bᵢ)" = joint, "Posterior P(Bᵢ | A)" = post,
      "P(Bᵢ | Aᶜ)" = post_c
    ),
    code = c(
      sprintf("prior <- c(%s)", paste(rnum(priors), collapse = ", ")),
      sprintf("lik   <- c(%s)   # P(A | B_i)", paste(rnum(liks), collapse = ", ")),
      "pA <- sum(lik * prior)            # total sandsynlighed",
      "post <- lik * prior / pA          # Bayes: P(B_i | A)",
      "post_c <- (1 - lik) * prior / (1 - pA)  # P(B_i | A^c)"
    )
  )
  res$main <- 0
  res$table_caption <- paste(
    "Én række pr. gren i sandsynlighedstræet: først Bᵢ (prior), så A givet Bᵢ (likelihood).",
    "Gren-søjlen er produktet af de to, og dens sum er P(A). Posterior er grenen delt med P(A).")
  res
}
