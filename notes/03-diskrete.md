# Kapitel 3: Diskrete stokastiske variable

## Stokastisk variabel og sandsynlighedsfunktion {#pmf}

*[IPSR] 3.1.1 Random variables, 3.1.2 Discrete random variables, 3.1.3 Probability mass function (PMF).*

En stokastisk variabel $X$ er en funktion fra udfaldsrummet til de reelle tal. Den er diskret, hvis værdimængden $R_X$ er endelig eller tællelig.

Sandsynlighedsfunktionen (PMF): $P_X(x) = P(X = x)$.

- $0 \le P_X(x) \le 1$
- $\sum_{x \in R_X} P_X(x) = 1$ (bruges til at finde en ukendt konstant $c$)
- $P(X \in A) = \sum_{x \in A} P_X(x)$

## Uafhængige stokastiske variable {#uafh-sv}

*[IPSR] 3.1.4 Independent random variables.*

$X$ og $Y$ er uafhængige hvis $P(X = x, Y = y) = P(X = x)\,P(Y = y)$ for alle $x, y$.

## Fordelingsfunktion (CDF) {#cdf}

*[IPSR] 3.2.1 Cumulative distribution function (CDF).*

$$F_X(x) = P(X \le x)$$

- Voksende, højrekontinuert, $F_X(-\infty) = 0$ og $F_X(\infty) = 1$
- Diskret: trappefunktion med spring $P(X = x)$ i hvert $x \in R_X$
- $P(a < X \le b) = F_X(b) - F_X(a)$

For heltallig $X$ (vigtigt ved $<$ og $\ge$):

| Hændelse | Omskrevet |
|---|---|
| $P(X < x)$ | $P(X \le x - 1) = F(x-1)$ |
| $P(X \ge x)$ | $1 - F(x - 1)$ |
| $P(X > x)$ | $1 - F(x)$ |
| $P(a \le X \le b)$ | $F(b) - F(a - 1)$ |

## Middelværdi og LOTUS {#middelvaerdi}

*[IPSR] 3.2.2 Expectation og 3.2.3 Functions of random variables (Law of the unconscious statistician, LOTUS).*

$$E[X] = \sum_{x \in R_X} x\,P_X(x)$$

**LOTUS** (law of the unconscious statistician): $E[g(X)] = \sum_x g(x)\,P_X(x)$. Man behøver ikke først finde fordelingen af $g(X)$.

**Linearitet**: $E[aX + b] = aE[X] + b$ og $E[X + Y] = E[X] + E[Y]$, altid, også for afhængige variable.

Faldgrube: $E[g(X)] \ne g(E[X])$ generelt, fx $E[X^2] \ne (E[X])^2$ og $E[1/X] \ne 1/E[X]$.

## Funktioner af stokastiske variable {#funktion-sv}

*[IPSR] 3.2.3 Functions of random variables.*

For $Y = g(X)$ er $R_Y = \{g(x) : x \in R_X\}$ og
$$P_Y(y) = \sum_{x:\, g(x) = y} P_X(x)$$

Saml altså sandsynligheden fra alle $x$, der giver samme $y$.

## Varians og spredning {#varians}

*[IPSR] 3.2.4 Variance.*

$$\operatorname{Var}(X) = E\big[(X - \mu)^2\big] = E[X^2] - (E[X])^2, \qquad \sigma_X = \sqrt{\operatorname{Var}(X)}$$

- $\operatorname{Var}(aX + b) = a^2 \operatorname{Var}(X)$ (konstanten $b$ forsvinder)
- $\operatorname{Var}(X + Y) = \operatorname{Var}(X) + \operatorname{Var}(Y)$ **hvis** $X$ og $Y$ er uafhængige
- $\operatorname{Var}(X) \ge 0$, og $= 0$ kun hvis $X$ er konstant

## Diskrete standardfordelinger {#diskrete-fordelinger}

*[IPSR] 3.1.5 Special distributions.*

| Fordeling | $P(X = x)$ | $R_X$ | $E[X]$ | $\operatorname{Var}(X)$ |
|---|---|---|---|---|
| $\text{Bernoulli}(p)$ | $p^x(1-p)^{1-x}$ | $\{0, 1\}$ | $p$ | $p(1-p)$ |
| $\text{Binomial}(n, p)$ | $\binom{n}{x}p^x(1-p)^{n-x}$ | $0, \ldots, n$ | $np$ | $np(1-p)$ |
| $\text{Geometric}(p)$ | $(1-p)^{x-1}p$ | $1, 2, \ldots$ | $\frac{1}{p}$ | $\frac{1-p}{p^2}$ |
| $\text{Pascal}(m, p)$ | $\binom{x-1}{m-1}p^m(1-p)^{x-m}$ | $m, m+1, \ldots$ | $\frac{m}{p}$ | $\frac{m(1-p)}{p^2}$ |
| $\text{Hypergeom}(b, r, k)$ | $\frac{\binom{b}{x}\binom{r}{k-x}}{\binom{b+r}{k}}$ | $\max(0,k-r), \ldots, \min(k,b)$ | $\frac{kb}{b+r}$ | $\frac{kbr(b+r-k)}{(b+r)^2(b+r-1)}$ |
| $\text{Poisson}(\lambda)$ | $\frac{e^{-\lambda}\lambda^x}{x!}$ | $0, 1, 2, \ldots$ | $\lambda$ | $\lambda$ |

Hvornår hvilken:

- **Bernoulli**: ét forsøg, succes eller ej.
- **Binomial**: antal succeser i $n$ uafhængige forsøg med samme $p$. Summen af $n$ Bernoulli.
- **Geometric**: antal forsøg indtil første succes. Hukommelsesløs.
- **Pascal**: antal forsøg indtil $m$'te succes. Summen af $m$ uafhængige Geometric.
- **Hypergeometric**: antal "blå" ved $k$ udtrækninger **uden** tilbagelægning fra $b$ blå og $r$ røde.
- **Poisson**: antal hændelser i et tidsrum ved konstant rate. Approksimerer Binomial$(n, p)$ med $\lambda = np$, når $n$ er stor og $p$ lille.

Summer: Binomial$(n,p)$ + Binomial$(m,p)$ = Binomial$(n+m,p)$ og Poisson$(\lambda_1)$ + Poisson$(\lambda_2)$ = Poisson$(\lambda_1 + \lambda_2)$, når de er uafhængige.

## R: diskrete fordelinger {#r-diskret}

*[IPSR] 3.1.5 Special distributions.*

Hver fordeling har fire funktioner: `d` (PMF), `p` (CDF), `q` (fraktil), `r` (simulering).

| [IPSR] | $P(X = x)$ i R | $P(X \le x)$ i R |
|---|---|---|
| $\text{Binomial}(n, p)$ | `dbinom(x, n, p)` | `pbinom(x, n, p)` |
| $\text{Geometric}(p)$ | `dgeom(x - 1, p)` | `pgeom(x - 1, p)` |
| $\text{Pascal}(m, p)$ | `dnbinom(x - m, m, p)` | `pnbinom(x - m, m, p)` |
| $\text{Hypergeom}(b, r, k)$ | `dhyper(x, b, r, k)` | `phyper(x, b, r, k)` |
| $\text{Poisson}(\lambda)$ | `dpois(x, lambda)` | `ppois(x, lambda)` |

**Faldgrube**: R's `dgeom` og `dnbinom` tæller fiaskoer, [IPSR] tæller forsøg. Derfor `x - 1` og `x - m`.

Øvre hale: `1 - pbinom(x, n, p)` eller `pbinom(x, n, p, lower.tail = FALSE)` giver $P(X > x)$.

Simulering: `mean(rbinom(1e5, 10, 0.3) >= 3)` estimerer $P(X \ge 3)$.
