# Kapitel 2: Kombinatorik ---------------------------------------------------------

KOMB_TYPES <- c(
  "Ordered, with replacement" = "ordnet_med",
  "Ordered, without replacement" = "ordnet_uden",
  "Unordered, without replacement" = "uordnet_uden",
  "Unordered, with replacement" = "uordnet_med",
  "Arrangements with repetition (multinomial)" = "multinomial"
)

falling <- function(n, k) if (k == 0) 1 else prod(seq(n - k + 1, n))

solve_komb <- function(type, n = NULL, k = NULL, counts = NULL) {
  if (type != "multinomial") {
    if (type %in% c("ordnet_uden", "uordnet_uden") && k > n) {
      stop("Uden tilbagelægning kan k ikke være større end n.", call. = FALSE)
    }
  }
  switch(type,
    ordnet_med = {
      val <- n^k
      new_result(
        list(answer("\\text{antal}", val)),
        list(
          step(paste("Rækkefølgen betyder noget, og hvert element kan vælges igen. Hver af de k pladser kan udfyldes på n måder (multiplikationsprincippet).", book_ref("komb_ordnet_med"))),
          step(NULL, tpl("n^k = `n`^{`k`} = `v`", n = n, k = k, v = val))
        ),
        code = sprintf("%s^%s", n, k)
      )
    },
    ordnet_uden = {
      val <- falling(n, k)
      factors <- if (k == 0) "1" else if (k <= 7) paste(seq(n, n - k + 1), collapse = " \\cdot ") else
        sprintf("%s \\cdot %s \\cdots %s", n, n - 1, n - k + 1)
      new_result(
        list(answer("P_{n,k}", val)),
        list(
          step(paste("Rækkefølgen betyder noget, og et element kan ikke vælges igen. Første plads har n muligheder, næste n − 1 osv. (k-permutationer).", book_ref("komb_ordnet_uden"))),
          step(NULL, "P_{n,k} = \\frac{n!}{(n-k)!} = n(n-1)\\cdots(n-k+1)"),
          step(NULL, tpl("P_{`n`,`k`} = \\frac{`n`!}{`d`!} = `f` = `v`", n = n, k = k, d = n - k, f = factors, v = val))
        ),
        code = sprintf("factorial(%s) / factorial(%s)", n, n - k)
      )
    },
    uordnet_uden = {
      val <- choose(n, k)
      new_result(
        list(answer(sprintf("\\binom{%s}{%s}", n, k), val)),
        list(
          step(paste("Rækkefølgen betyder ikke noget, og der er ingen tilbagelægning: antal delmængder med k elementer (binomialkoefficient).", book_ref("komb_uordnet_uden"))),
          step(NULL, "\\binom{n}{k} = \\frac{n!}{k!\\,(n-k)!}"),
          step(NULL, tpl("\\binom{`n`}{`k`} = \\frac{`n`!}{`k`! \\cdot `d`!} = `v`", n = n, k = k, d = n - k, v = val))
        ),
        code = sprintf("choose(%s, %s)", n, k)
      )
    },
    uordnet_med = {
      val <- choose(n + k - 1, k)
      new_result(
        list(answer("\\text{antal}", val)),
        list(
          step(paste("Rækkefølgen betyder ikke noget, og elementer kan vælges flere gange (kugler og streger: k kugler og n − 1 skillestreger).", book_ref("komb_uordnet_med"))),
          step(NULL, "\\binom{n+k-1}{k}"),
          step(NULL, tpl("\\binom{`n` + `k` - 1}{`k`} = \\binom{`m`}{`k`} = `v`", n = n, k = k, m = n + k - 1, v = val))
        ),
        code = sprintf("choose(%s + %s - 1, %s)", n, k, k)
      )
    },
    multinomial = {
      if (any(counts < 0) || any(abs(counts - round(counts)) > 1e-9)) {
        stop("Antallene skal være ikke-negative heltal.", call. = FALSE)
      }
      N <- sum(counts)
      val <- factorial(N) / prod(factorial(counts))
      den <- paste(paste0(counts, "!"), collapse = " \\cdot ")
      new_result(
        list(answer("\\text{antal}", val)),
        list(
          step(sprintf("I alt \\(n = %s\\) elementer fordelt på %d grupper med ens elementer inden for hver gruppe. Bytter man om på ens elementer, får man samme ordning, så der divideres med hver gruppes fakultet.", N, length(counts))),
          step(NULL, "\\frac{n!}{n_1!\\, n_2! \\cdots n_r!}"),
          step(NULL, tpl("\\frac{`N`!}{`den`} = `v`", N = N, den = den, v = val))
        ),
        code = sprintf("factorial(%s) / prod(factorial(c(%s)))", N, paste(counts, collapse = ", "))
      )
    }
  )
}
