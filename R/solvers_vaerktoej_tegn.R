# Tegn en mængde i planen -------------------------------------------------------------------
#
# Mængden D skrives som uligheder i x og y, som på eksamen (fx "0 <= y <= x <= 1"), og en
# valgfri mængde A (fx hændelsen "y <= 2*x^2"). Tegningen laves på et fint gitter, så den
# virker for alle uligheder: hvert punkt farves efter, om det ligger i D og i A, og hver
# ulighed tegnes som randkurven l = r (contourLines). Hjørnerne (hvor grænserne mødes)
# markeres med koordinater. Kan grænserne isoleres (region_pieces), beskrives mængden også
# med grænser i begge rækkefølger, og arealet regnes som ∬_D 1 dA.

# Randkurven som kort tekst til plottet, fx "y = 2x²" eller "x² + y² = 1"
curve_label <- function(at) {
  lab <- function(e) {
    s <- paste(deparse(e), collapse = "")
    s <- gsub(" ", "", s, fixed = TRUE)
    s <- gsub("^2", "²", s, fixed = TRUE); s <- gsub("^3", "³", s, fixed = TRUE)
    s <- gsub("([0-9])\\*([a-z(])", "\\1\\2", s, perl = TRUE)
    s <- gsub("*", "·", s, fixed = TRUE)
    s <- gsub("sqrt", "√", s, fixed = TRUE)
    s <- gsub("([+-])", " \\1 ", s, perl = TRUE)
    s <- gsub("^ - ", "−", s, perl = TRUE)
    gsub("-", "−", s, fixed = TRUE)
  }
  # Står y (eller x) alene på den ene side, skrives den først
  for (v in c("y", "x")) {
    if (is.symbol(at$l) && as.character(at$l) == v && !has_var(at$r, v)) return(paste(v, "=", lab(at$r)))
    if (is.symbol(at$r) && as.character(at$r) == v && !has_var(at$l, v)) return(paste(v, "=", lab(at$l)))
  }
  if (!has_var(at$l, "y") && !has_var(at$l, "x")) return(paste(lab(at$r), "=", lab(at$l)))
  paste(lab(at$l), "=", lab(at$r))
}

# Hjørner: endepunkterne af grænserne i hvert stykke (kun endelige)
region_corners <- function(pcs, v, w) {
  pts <- list()
  for (pc in pcs) for (t in c(pc$a, pc$b)) {
    if (!is.finite(t)) next
    for (b in list(pc$lo, pc$hi)) {
      val <- ev_at(b, w, t)
      if (is.na(val) || !is.finite(val)) next
      p <- if (w == "x") c(t, val) else c(val, t)
      pts[[length(pts) + 1]] <- vapply(p, function(u) snap(u, 1e-8), 0)
    }
  }
  if (!length(pts)) return(matrix(numeric(), 0, 2))
  m <- unique(round(do.call(rbind, pts), 9))
  m[order(m[, 1], m[, 2]), , drop = FALSE]
}

point_tex <- function(p) sprintf("(%s, %s)", bound_tex(p[1]), bound_tex(p[2]))
point_txt <- function(p) sprintf("(%s, %s)", ptxt(p[1]), ptxt(p[2]))

# Mængden af heltalspunkter (x, y) i D, fx [IPSR] 5.1.6 Problem 9: x^2 + abs(y) <= 2.
# Punkterne findes ved at prøve alle heltal fra -30 til 30 (find_int_support), og for hver
# værdi af x skrives de y'er op, der hører med. Tegningen viser punkterne som prikker.
solve_draw_lattice <- function(D_txt, A_txt = "") {
  atoms <- region_atoms(D_txt, "Mængden D")
  hasA <- nzchar(trimws(A_txt %||% ""))
  atomsA <- if (hasA) region_atoms(A_txt, "Mængden A")
  inD <- region_test(atoms)
  inA <- if (hasA) region_test(atomsA) else function(x, y) rep(FALSE, length(x))
  sup <- find_int_support(inD, "Mængden D")
  pts <- sup$pts[order(sup$pts$x, sup$pts$y), ]
  n <- nrow(pts)
  inDA <- inA(pts$x, pts$y)
  rows <- vapply(sup$x, function(x0) {
    ys <- pts$y[pts$x == x0]
    sprintf("x = %s: &\\quad y \\in \\{%s\\} &&(%d \\text{ punkt%s})", fmt(x0), paste(fmt(ys), collapse = ", "),
            length(ys), if (length(ys) == 1) "" else "er")
  }, "")
  steps <- list(
    step("Mængden er de punkter \\((x, y)\\) med hele tal, der opfylder alle ulighederne:",
         sprintf("D = \\{(x, y) \\in \\mathbb{Z}^2 : %s\\}", atoms_tex(atoms))),
    step(sprintf("Find først de mulige værdier af \\(x\\): prøv heltallene (her fra \\(-%d\\) til \\(%d\\)), og behold dem, hvor mindst ét \\(y\\) passer. For hver \\(x\\) skrives de \\(y\\), der passer:", sup$R, sup$R),
         sprintf("\\begin{aligned} %s \\end{aligned}", paste(rows, collapse = " \\\\ "))),
    step(sprintf("I alt %d punkter:", n),
         sprintf("D = \\{%s\\}", paste(sprintf("(%s, %s)", fmt(pts$x), fmt(pts$y)), collapse = ",\\ "))),
    step("Værdimængderne er de \\(x\\) og \\(y\\), der forekommer:",
         sprintf("R_X = \\{%s\\}, \\qquad R_Y = \\{%s\\}", paste(fmt(sup$x), collapse = ", "),
                 paste(fmt(sup$y), collapse = ", "))))
  answers <- list(answer("|D|", n), answer("R_X", sprintf("\\{%s\\}", paste(fmt(sup$x), collapse = ", ")), rel = "="),
                  answer("R_Y", sprintf("\\{%s\\}", paste(fmt(sup$y), collapse = ", ")), rel = "="))
  if (hasA) {
    k <- sum(inDA)
    steps <- c(steps, list(step(sprintf("Punkterne i \\(D\\), der også ligger i \\(A = \\{%s\\}\\) (firkanter på tegningen). Vælges et punkt helt tilfældigt, er sandsynligheden antal gunstige over antal mulige:", atoms_tex(atomsA)),
      sprintf("P(A) = \\frac{|D \\cap A|}{|D|} = \\frac{%d}{%d}", k, n))))
    answers <- c(answers, list(answer("|D \\cap A|", k), answer("P(A)", k / n)))
  }
  steps <- c(steps, list(step("Vælges et punkt helt tilfældigt fra \\(D\\), har hvert punkt sandsynlighed \\(1/|D|\\). Den simultane PMF, marginalerne og E fås under 5 To variable \\(\\to\\) Simultan PMF \\(\\to\\) Punkt valgt tilfældigt fra en mængde.")))
  xl <- range(sup$x) + c(-1, 1); yl <- range(sup$y) + c(-1, 1)
  plot_fn <- function() {
    par(mar = c(4, 4, 1, 1))
    plot(NA, xlim = xl, ylim = yl, xlab = "x", ylab = "y", bty = "l", las = 1, xaxt = "n", yaxt = "n", asp = 1)
    axis(1, at = seq(xl[1], xl[2])); axis(2, at = seq(yl[1], yl[2]), las = 1)
    abline(h = seq(yl[1], yl[2]), v = seq(xl[1], xl[2]), col = COL_GRID, lwd = 0.8)
    abline(h = 0, v = 0, col = COL_MUTED, lwd = 0.8)
    # Randkurverne svagt, så man kan se, hvorfor netop disse punkter er med
    n2 <- 241
    xs <- seq(xl[1], xl[2], length.out = n2); ys <- seq(yl[1], yl[2], length.out = n2)
    gx <- rep(xs, n2); gy <- rep(ys, each = n2)
    for (at in c(atoms, atomsA)) {
      d <- tryCatch({
        env <- list2env(list(x = gx, y = gy), parent = baseenv())
        v <- suppressWarnings(eval(at$l, env) - eval(at$r, env)); if (length(v) == 1) rep(v, length(gx)) else v
      }, error = function(e) NULL)
      if (is.null(d)) next
      cl <- tryCatch(contourLines(xs, ys, matrix(d, n2, n2), levels = 0), error = function(e) list())
      for (ln in cl) lines(ln$x, ln$y, col = COL_FILL, lwd = 1.5, lty = 2)
    }
    # Alle heltalspunkter i vinduet: udenfor som små ringe, i D som prikker, i D ∩ A som firkanter
    G <- expand.grid(x = seq(xl[1], xl[2]), y = seq(yl[1], yl[2]))
    out <- !inD(G$x, G$y)
    points(G$x[out], G$y[out], pch = 1, cex = 0.7, col = COL_MUTED)
    points(pts$x[!inDA], pts$y[!inDA], pch = 19, cex = 1.6, col = COL_INK)
    if (any(inDA)) points(pts$x[inDA], pts$y[inDA], pch = 15, cex = 1.8, col = COL_MARK)
    if (n <= 30) text(pts$x, pts$y, sprintf("(%s, %s)", pts$x, pts$y), pos = 3, offset = 0.6, cex = 0.7, col = COL_MARK)
  }
  code <- c(sprintf("g <- expand.grid(x = -%d:%d, y = -%d:%d)", sup$R, sup$R, sup$R, sup$R),
            sprintf("D <- subset(g, %s)   # punkterne i D", atoms_r(atoms)),
            "nrow(D); sort(unique(D$x)); sort(unique(D$y))   # antal, R_X og R_Y",
            "plot(D$x, D$y, pch = 19, asp = 1)")
  res <- new_result(answers, steps, code = code, plot = plot_fn,
    plot_caption = c(sprintf("<b>Punkterne i D</b> er de fyldte prikker%s. De små ringe er heltalspunkter uden for D.",
                             if (hasA) ", og firkanterne er punkterne i D ∩ A" else ""),
                     "Den stiplede kurve er randen (ulighederne med lighedstegn). Den viser, hvorfor netop disse punkter er med."))
  res$plot_height <- 420
  res$main <- 0
  res
}

solve_draw_region <- function(D_txt, A_txt = "", xlim_txt = "", ylim_txt = "", integers = FALSE) {
  if (isTRUE(integers)) return(solve_draw_lattice(D_txt, A_txt))
  atoms <- region_atoms(D_txt, "Mængden D")
  hasA <- nzchar(trimws(A_txt %||% ""))
  atomsA <- if (hasA) region_atoms(A_txt, "Mængden A")
  inD <- region_test(atoms)
  inA <- if (hasA) region_test(atomsA)
  P <- list(dydx = region_pieces(atoms, "y", "x"), dxdy = region_pieces(atoms, "x", "y"))
  any_p <- if (!is.null(P$dydx)) P$dydx else P$dxdy
  if (!is.null(any_p) && !length(any_p)) stop("Mængden er tom: ingen punkter (x, y) opfylder alle ulighederne. Tjek ulighedstegnene.", call. = FALSE)

  # Vinduet: fra brugeren, ellers fra mængdens grænser med lidt luft
  parse_lim <- function(txt, what) {
    if (!nzchar(trimws(txt %||% ""))) return(NULL)
    v <- parse_vec(txt, what)
    if (length(v) != 2 || v[1] >= v[2]) stop(sprintf("%s skrives som fra, til, fx -1, 2.", what), call. = FALSE)
    v
  }
  rng <- function(ord) {
    p <- P[[ord]]
    if (is.null(p)) return(NULL)
    r <- c(min(vapply(p, `[[`, 0, "a")), max(vapply(p, `[[`, 0, "b")))
    r[!is.finite(r)] <- NA
    r
  }
  pad <- function(r, dflt) {
    if (is.null(r) || all(is.na(r))) return(dflt)
    if (is.na(r[1])) r[1] <- r[2] - 3
    if (is.na(r[2])) r[2] <- r[1] + 3
    w <- max(r[2] - r[1], 0.5)
    c(r[1] - 0.15 * w, r[2] + 0.15 * w)
  }
  xl <- parse_lim(xlim_txt, "x-aksen") %||% pad(rng("dydx"), c(-1, 3))
  yl <- parse_lim(ylim_txt, "y-aksen") %||% pad(rng("dxdy"), c(-1, 3))

  steps <- list(step("Mængden er de punkter \\((x, y)\\), der opfylder alle ulighederne (komma betyder og):",
                     sprintf("D = \\{(x, y) : %s\\}", atoms_tex(atoms))))
  if (hasA) steps <- c(steps,
                       list(step("Den anden mængde, fx hændelsen. Det mørke område på tegningen er \\(D \\cap A\\):",
                                        sprintf("A = \\{(x, y) : %s\\}", atoms_tex(atomsA)))))
  steps <- c(steps, list(step("Tegn først randkurverne: erstat hvert ulighedstegn med lighedstegn. Prøv så et punkt for at se, hvilken side af kurven der hører med.",
                              paste(vapply(c(atoms, atomsA), function(a) sprintf("%s = %s", to_tex(a$l), to_tex(a$r)), ""), collapse = ",\\quad "))))
  answers <- list()
  corners <- matrix(numeric(), 0, 2)
  for (ord in c("dydx", "dxdy")) {
    pcs <- P[[ord]]
    v <- JPDF_ORDERS[[ord]][["v"]]; w <- JPDF_ORDERS[[ord]][["w"]]
    if (is.null(pcs)) {
      steps <- c(steps, list(step(sprintf("Med \\(%s\\) yderst kan grænserne ikke isoleres (\\(%s\\) står flere steder i en ulighed). Brug tegningen.", w, v))))
      next
    }
    steps <- c(steps, list(step(sprintf("Beskrevet med \\(%s\\) yderst: for fast \\(%s\\) går \\(%s\\) fra den største nedre grænse til den mindste øvre%s:",
                                        w, w, v,
                                        if (length(pcs) > 1) ". Grænserne skifter, så mængden deles op" else ""),
                                pieces_tex(pcs, v, w))))
    if (!nrow(corners)) corners <- region_corners(pcs, v, w)
  }
  # Også hjørnerne af D ∩ A, fx hvor A's rand skærer D's rand
  if (hasA) {
    pDA <- tryCatch(region_pieces(c(atoms, atomsA), "y", "x"), error = function(e) NULL)
    if (!is.null(pDA) && length(pDA)) {
      cA <- region_corners(pDA, "y", "x")
      corners <- unique(round(rbind(corners, cA), 9))
      corners <- corners[order(corners[, 1], corners[, 2]), , drop = FALSE]
    }
  }
  if (nrow(corners)) {
    steps <- c(steps, list(step("Hjørnerne, hvor grænserne mødes (markeret på tegningen):",
                                paste(apply(corners, 1, point_tex), collapse = ",\\quad "))))
  }
  # Arealet, når mængden er begrænset
  bounded <- !is.null(any_p) && all(vapply(any_p, function(p) is.finite(p$a) && is.finite(p$b) && !(is.numeric(p$lo) && is.infinite(p$lo)) && !(is.numeric(p$hi) && is.infinite(p$hi)), logical(1)))
  if (bounded) {
    ord <- if (!is.null(P$dydx)) "dydx" else "dxdy"
    r <- iter_integral(1, P[[ord]], JPDF_ORDERS[[ord]][["v"]], JPDF_ORDERS[[ord]][["w"]], "\\text{Areal}(D)")
    steps <- c(steps, list(step("Arealet er dobbeltintegralet af 1 over mængden. Er \\((X, Y)\\) uniformt fordelt på \\(D\\), er tætheden 1/arealet:",
                                "\\text{Areal}(D) = \\iint_D 1\\,dA")), r$steps)
    answers <- c(list(answer("\\text{Areal}(D)", r$value,
                             exact_tex = if (is.null(frac_tex(r$value))) r$exact)), answers)
    if (hasA) {
      pA <- tryCatch(region_pieces(c(atoms, atomsA), "y", "x"), error = function(e) NULL)
      if (!is.null(pA)) {
        rA <- iter_integral(1, pA, "y", "x", "\\text{Areal}(D \\cap A)")
        answers <- c(answers[1], list(answer("\\text{Areal}(D \\cap A)", rA$value, exact_tex = if (is.null(frac_tex(rA$value))) rA$exact)), answers[-1])
      }
    }
  } else if (!is.null(any_p)) {
    steps <- c(steps, list(step("Mængden er ubegrænset (den går til \\(\\infty\\)), så tegningen viser kun et udsnit. Ret vinduet under Tegningen.")))
  }

  plot_fn <- function() {
    n <- 361
    xs <- seq(xl[1], xl[2], length.out = n); ys <- seq(yl[1], yl[2], length.out = n)
    gx <- rep(xs, n); gy <- rep(ys, each = n)
    z <- matrix(as.integer(inD(gx, gy)), n, n)
    if (hasA) z <- z + matrix(2L * as.integer(inD(gx, gy) & inA(gx, gy)), n, n)
    par(mar = c(4, 4, 1, 1))
    plot(NA, xlim = xl, ylim = yl, xlab = "x", ylab = "y", bty = "l", las = 1,
         asp = if (diff(xl) / diff(yl) < 4 && diff(yl) / diff(xl) < 4) 1 else NA)
    cols <- c("#FFFFFF00", COL_FILL, COL_FILL, adjustcolor(COL_INK, 0.6))
    image(xs, ys, z, breaks = c(-0.5, 0.5, 1.5, 2.5, 3.5), col = cols, add = TRUE, useRaster = TRUE)
    abline(h = 0, v = 0, col = COL_MUTED, lwd = 0.8)
    abline(h = pretty(yl), v = pretty(xl), col = COL_GRID, lwd = 0.6)
    # Randkurverne l = r, med navn ved kurven
    draw <- function(at, lty, col) {
      f <- function(x, y) {
        env <- list2env(list(x = x, y = y), parent = baseenv())
        l <- suppressWarnings(eval(at$l, env)); r <- suppressWarnings(eval(at$r, env))
        d <- l - r
        if (length(d) == 1) d <- rep(d, length(x))
        d
      }
      zz <- matrix(f(gx, gy), n, n)
      cl <- tryCatch(contourLines(xs, ys, zz, levels = 0), error = function(e) list())
      if (!length(cl)) return()
      for (ln in cl) lines(ln$x, ln$y, col = col, lwd = 2, lty = lty)
      longest <- cl[[which.max(vapply(cl, function(l) length(l$x), 0))]]
      k <- max(1, round(0.62 * length(longest$x)))
      text(longest$x[k], longest$y[k], curve_label(at), pos = 4, offset = 0.4, cex = 0.8, col = col, font = 3)
    }
    for (at in atoms) draw(at, 1, COL_INK)
    if (hasA) for (at in atomsA) draw(at, 2, COL_MARK)
    if (nrow(corners)) {
      ok <- corners[, 1] >= xl[1] & corners[, 1] <= xl[2] & corners[, 2] >= yl[1] & corners[, 2] <= yl[2]
      cc <- corners[ok, , drop = FALSE]
      points(cc[, 1], cc[, 2], pch = 19, cex = 0.9, col = COL_MARK)
      if (nrow(cc) <= 8) text(cc[, 1], cc[, 2], apply(cc, 1, point_txt), pos = 1, cex = 0.75, col = COL_MARK)
    }
    # Navnene på mængderne i et punkt inde i dem
    lab_at <- function(hit, txt, col) {
      i <- which(hit)
      if (!length(i)) return()
      j <- i[which.min((gx[i] - mean(gx[i]))^2 + (gy[i] - mean(gy[i]))^2)]
      text(gx[j], gy[j], txt, font = 4, col = col, cex = 1.1)
    }
    inDv <- inD(gx, gy)
    lab_at(if (hasA) inDv & !inA(gx, gy) else inDv, "D", COL_MARK)
    if (hasA) lab_at(inDv & inA(gx, gy), "D ∩ A", "#FFFFFF")
  }
  code <- c(sprintf("x <- seq(%s, %s, length.out = 400); y <- seq(%s, %s, length.out = 400)", rnum(xl[1]), rnum(xl[2]),
                    rnum(yl[1]), rnum(yl[2])),
            sprintf("inde <- outer(x, y, function(x, y) %s)", atoms_r(atoms)),
            "image(x, y, inde, col = c(\"white\", \"lightblue\"), xlab = \"x\", ylab = \"y\")   # mængden D",
            if (hasA) c(sprintf("A <- outer(x, y, function(x, y) %s)", atoms_r(atomsA)),
                        "image(x, y, inde & A, col = c(NA, \"steelblue\"), add = TRUE)   # D ∩ A"),
            "abline(h = 0, v = 0, col = \"grey\")")
  res <- new_result(answers, steps, code = code, plot = plot_fn,
    plot_caption = c(
      sprintf("<b>Mængden D</b> er det lyse område%s. Kurverne er randen: hver ulighed med lighedstegn, og navnet står ved kurven.",
              if (hasA) ", og <b>D ∩ A</b> er det mørke. A's rand er stiplet" else ""),
      "De sorte prikker er hjørnerne, hvor grænserne mødes. Skal tegningen afleveres, så tegn akserne, randkurverne og hjørnerne af, og skravér området."))
  res$plot_height <- 420
  res$main <- 0
  res
}
