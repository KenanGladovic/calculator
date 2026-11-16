# Endeligt udfaldsrum: terninger, mønter og lignende --------------------------------------
#
# Udfaldsrummet genereres som alle kombinationer af n uafhængige forsøg (expand.grid).
# Hændelser skrives som betingelser i x1, x2, … og s (summen), fx
#   "x1 %% 2 == 0"   (første kast er lige)
#   "s >= 10"         (summen er mindst 10)
#   "x1 == x2"        (ens øjne)
# Med ens sandsynligheder er P(A) = |A| / |Ω|. Ellers bruges produktet af
# sandsynlighederne for hvert forsøg.

solve_sample_space <- function(outcomes, n, probs = NULL, A = "", B = "", C = "") {
  if (n < 1 || n > 6) stop("The number of trials must be between 1 and 6.", call. = FALSE)
  k <- length(outcomes)
  if (k^n > 1e6) stop("The sample space becomes too large (over a million outcomes).", call. = FALSE)
  uniform <- is.null(probs)
  if (!uniform) {
    if (length(probs) != k) stop(sprintf("There are %d outcomes but %d probabilities.", k, length(probs)), call. = FALSE)
    if (any(probs < 0) || abs(sum(probs) - 1) > 1e-8) stop("The probabilities for one trial must be ≥ 0 and sum to 1.", call. = FALSE)
  }
  vars <- paste0("x", seq_len(n))
  om <- expand.grid(setNames(rep(list(outcomes), n), vars))
  vals <- c(as.list(om), list(s = rowSums(om)))
  w <- if (uniform) rep(1 / k^n, nrow(om)) else Reduce(`*`, lapply(vars, function(v) probs[match(om[[v]], outcomes)]))

  hits <- function(expr, what) {
    h <- make_fun_vars(expr, c(vars, "s"))(vals)
    if (!is.logical(h)) stop(sprintf("%s must be a condition, e.g. x1 %%%% 2 == 0 or s >= 10.", what),
                             call. = FALSE)
    h[is.na(h)] <- FALSE
    h
  }
  P <- function(h) sum(w[h])
  cnt <- function(h) sum(h)
  pr_tex <- function(h) if (uniform) sprintf("\\frac{%d}{%d} = %s", cnt(h), nrow(om), val_tex(P(h))) else fmt(P(h))
  show_set <- function(h) {
    idx <- which(h)
    if (!length(idx)) return("\\emptyset")
    tup <- apply(om[idx[seq_len(min(8, length(idx)))], , drop = FALSE], 1,
                 function(r) sprintf("(%s)", paste(r, collapse = ",")))
    paste0("\\{", paste(tup, collapse = ", "), if (length(idx) > 8) ", \\ldots" else "", "\\}")
  }

  steps <- list(step(
    sprintf("The sample space consists of all %s of %d trials with outcomes \\(\\{%s\\}\\)%s:",
            if (n == 1) "udfaldene" else "kombinationer", n,
            paste(outcomes, collapse = ", "),
            if (uniform) paste(", which are all equally likely. Then \\(P(A) = |A| / |\\Omega|\\)",
                               book_ref("lige")) else ", with the given probabilities for each trial"),
    sprintf("|\\Omega| = %d^{%d} = %d", k, n, nrow(om))))
  answers <- list()
  hs <- list()
  for (ev in list(list(nm = "A", e = A), list(nm = "B", e = B), list(nm = "C", e = C))) {
    if (!nzchar(trimws(ev$e))) next
    h <- hits(ev$e, paste("The event", ev$nm))
    hs[[ev$nm]] <- h
    # Hændelsen som formel: x1 %% 2 == 0 vises som x₁ mod 2 = 0
    ev_tex <- gsub("\\b([xs])([0-9]+)\\b", "\\1_{\\2}", tryCatch(to_tex(str2lang(ev$e)), error = function(err) ev$e),
                   perl = TRUE)
    steps <- c(steps, list(step(sprintf("\\(%s = \\{%s\\}\\) has %d outcomes:", ev$nm, ev_tex, cnt(h)),
                                sprintf("%s = %s, \\quad P(%s) = %s", ev$nm, show_set(h), ev$nm, pr_tex(h)))))
    answers <- c(answers, list(answer(sprintf("P(%s)", ev$nm), P(h))))
  }
  if (!is.null(hs$A) && !is.null(hs$B)) {
    hAB <- hs$A & hs$B
    pA <- P(hs$A); pB <- P(hs$B); pAB <- P(hAB)
    steps <- c(steps, list(
      step("The intersection \\(A \\cap B\\) (both occur):",
           sprintf("A \\cap B = %s, \\quad P(A \\cap B) = %s", show_set(hAB), pr_tex(hAB)))))
    answers <- c(answers, list(answer("P(A \\cap B)", pAB)))
    if (pB > 0) {
      steps <- c(steps, list(step(paste("Conditional probability", book_ref("betinget")) |> paste0(":"), tpl("P(A \\mid B) = \\frac{P(A \\cap B)}{P(B)} = \\frac{`n`}{`d`} = `v`", n = val_tex(pAB), d = val_tex(pB), v = val_tex(pAB / pB)))))
      answers <- c(answers, list(answer("P(A \\mid B)", pAB / pB)))
    }
    indep <- abs(pAB - pA * pB) < 1e-12
    steps <- c(steps, list(step(paste(if (indep) "A and B are independent, because the product rule holds" else "A and B are not independent, because the product rule does not hold", book_ref("uafh")) |> paste0(":"),
      sprintf("P(A)P(B) = %s \\cdot %s = %s \\;%s\\; P(A \\cap B) = %s", val_tex(pA), val_tex(pB), val_tex(pA * pB),
              if (indep) "=" else "\\neq", val_tex(pAB)))))
    answers <- c(answers,
                 list(answer("\\text{A and B independent}", if (indep) "\\text{yes}" else "\\text{no}", rel = ":")))

    if (!is.null(hs$C)) {
      pC <- P(hs$C)
      if (pC <= 0) stop("P(C) = 0, so one cannot condition on C.", call. = FALSE)
      pAC <- P(hs$A & hs$C) / pC; pBC <- P(hs$B & hs$C) / pC; pABC <- P(hAB & hs$C) / pC
      cind <- abs(pABC - pAC * pBC) < 1e-12
      steps <- c(steps, list(step(sprintf("Conditional independence given C %s: check the product rule inside C. A and B are %sconditionally independent given C:", book_ref("betinget_uafh"), if (cind) "" else "not "),
        sprintf("P(A \\mid C)P(B \\mid C) = %s \\cdot %s = %s \\;%s\\; P(A \\cap B \\mid C) = %s",
                val_tex(pAC), val_tex(pBC), val_tex(pAC * pBC), if (cind) "=" else "\\neq", val_tex(pABC)))))
      answers <- c(answers, list(answer("P(A \\cap B \\mid C)", pABC),
                                 answer("\\text{A and B conditionally independent given C}",
                                        if (cind) "\\text{yes}" else "\\text{no}", rel = ":")))
    }
  }
  code <- c(sprintf("om <- expand.grid(%s)",
                    paste(sprintf("%s = c(%s)", vars, paste(outcomes, collapse = ", ")), collapse = ", ")),
            sprintf("s <- rowSums(om); %s", paste(sprintf("%s <- om$%s", vars, vars), collapse = "; ")))
  for (nm in names(hs)) code <- c(code,
                                  sprintf("%s <- with(cbind(om, s = s), %s)", nm, list(A = A, B = B, C = C)[[nm]]))
  code <- c(code, if (uniform) "mean(A)   # P(A) = |A| / |Ω|" else "# weighted: sum(w[A]) with w = the product of the probabilities")
  res <- new_result(answers, steps, code = code)
  res$main <- 0
  res
}
