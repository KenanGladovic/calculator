# Kapitel 4: Kontinuerte stokastiske variable

## Tæthedsfunktion (PDF) {#pdf}

*[IPSR] 4.1.0 Continuous random variables og 4.1.1 Probability density function (PDF).*

$X$ er kontinuert, hvis der findes en tæthed $f_X \ge 0$ med
$$P(a \le X \le b) = \int_a^b f_X(x)\,dx, \qquad \int_{-\infty}^{\infty} f_X(x)\,dx = 1$$

- $P(X = a) = 0$, så det er ligegyldigt om grænserne er $<$ eller $\le$.
- $f_X(x)$ er **ikke** en sandsynlighed og kan være større end 1.
- $F_X(x) = \int_{-\infty}^x f_X(t)\,dt$ og $f_X(x) = F_X'(x)$.
- Ukendt konstant $c$: løs $\int f_X(x)\,dx = 1$.

## Middelværdi og varians (kontinuert) {#kont-middel}

*[IPSR] 4.1.2 Expected value and variance.*

$$E[X] = \int_{-\infty}^{\infty} x\,f_X(x)\,dx, \qquad E[g(X)] = \int_{-\infty}^{\infty} g(x)\,f_X(x)\,dx \;\text{(LOTUS)}$$

Variansen er defineret som for diskrete variable, med $\mu_X = E[X]$:
$$\operatorname{Var}(X) = E\big[(X - \mu_X)^2\big] = \int_{-\infty}^{\infty} (x - \mu_X)^2 f_X(x)\,dx$$

I praksis regnes den med genvejsformlen $\operatorname{Var}(X) = E[X^2] - (E[X])^2$. Spredningen er $\sigma_X = \sqrt{\operatorname{Var}(X)}$.

Samme regneregler som i det diskrete tilfælde: $E[aX + b] = aE[X] + b$ og $\operatorname{Var}(aX + b) = a^2\operatorname{Var}(X)$.

Median $m$: løs $F_X(m) = \tfrac12$. Fraktil $x_q$: løs $F_X(x_q) = q$.

## Funktioner af kontinuerte variable {#transformation}

*[IPSR] 4.1.3 Functions of continuous random variables (Method of transformations).*

**CDF-metoden** (virker altid):

1. Skriv $F_Y(y) = P(Y \le y) = P(g(X) \le y)$.
2. Løs uligheden $g(X) \le y$ for $X$, og udtryk sandsynligheden ved $F_X$.
3. Differentiér: $f_Y(y) = F_Y'(y)$.

Eksempel: $Y = X^2$ giver $F_Y(y) = P(-\sqrt{y} \le X \le \sqrt{y}) = F_X(\sqrt{y}) - F_X(-\sqrt{y})$ for $y \ge 0$.

**Transformationsformlen** (når $g$ er strengt monoton og differentiabel, med invers $x = h(y)$):
$$f_Y(y) = f_X\big(h(y)\big)\,\left|h'(y)\right| = \frac{f_X(x)}{|g'(x)|}\bigg|_{x = h(y)}$$

Husk at finde værdimængden $R_Y$. Er $g$ ikke monoton, deles op i monotone stykker og bidragene lægges sammen.

## Uniform fordeling {#uniform}

*[IPSR] 4.2.1 Uniform distribution.*

$X \sim \text{Uniform}(a, b)$:

| | |
|---|---|
| Tæthed | $f_X(x) = \frac{1}{b-a}$ for $a < x < b$ |
| CDF | $F_X(x) = \frac{x-a}{b-a}$ for $a \le x \le b$ |
| $E[X]$ | $\frac{a+b}{2}$ |
| $\operatorname{Var}(X)$ | $\frac{(b-a)^2}{12}$ |
| R | `punif(x, a, b)`, `qunif(q, a, b)` |

Sandsynligheden for et delinterval er dets længde divideret med $b - a$.

## Eksponentialfordeling {#eksponential}

*[IPSR] 4.2.2 Exponential distribution.*

$X \sim \text{Exponential}(\lambda)$, $\lambda > 0$ er en rate:

| | |
|---|---|
| Tæthed | $f_X(x) = \lambda e^{-\lambda x}$ for $x > 0$ |
| CDF | $F_X(x) = 1 - e^{-\lambda x}$ for $x \ge 0$, og $0$ for $x < 0$ |
| Hale | $P(X > x) = e^{-\lambda x}$ |
| $E[X]$ | $\frac{1}{\lambda}$ |
| $\operatorname{Var}(X)$ | $\frac{1}{\lambda^2}$ |
| R | `pexp(x, rate = lambda)` |

**Hukommelsesløshed**: $P(X > s + t \mid X > s) = P(X > t)$. Den eneste kontinuerte fordeling med denne egenskab.

Sammenhæng med Poisson: er antal ankomster pr. tidsenhed Poisson$(\lambda)$, er ventetiden mellem ankomster Exponential$(\lambda)$.

Faldgrube: står der "middelventetid 5 minutter", er $\lambda = 1/5$, ikke 5.

## Normalfordeling {#normal}

*[IPSR] 4.2.3 Normal (Gaussian) distribution.*

$X \sim N(\mu, \sigma^2)$. [IPSR] skriver **variansen** $\sigma^2 = \operatorname{Var}(X)$ som parameter. Spredningen er $\sigma = \sqrt{\sigma^2}$, og det er den, der står i nævneren, når man standardiserer.

| | |
|---|---|
| Tæthed | $f_X(x) = \frac{1}{\sigma\sqrt{2\pi}} e^{-\frac{(x-\mu)^2}{2\sigma^2}}$ |
| CDF | $F_X(x) = \Phi\left(\frac{x-\mu}{\sigma}\right)$ |
| $E[X]$ | $\mu$ |
| $\operatorname{Var}(X)$ | $\sigma^2$ |
| R | `pnorm(x, mean = mu, sd = sigma)` (sd, ikke varians) |

**Standardisering**: $Z = \frac{X - \mu}{\sigma} \sim N(0, 1)$.

- $\Phi(-z) = 1 - \Phi(z)$
- $P(a < X < b) = \Phi\left(\frac{b-\mu}{\sigma}\right) - \Phi\left(\frac{a-\mu}{\sigma}\right)$
- Fraktil: $x_q = \mu + \sigma\,\Phi^{-1}(q)$, i R `qnorm(q, mu, sigma)`

Lineær transformation: $aX + b \sim N(a\mu + b, a^2\sigma^2)$. Summen af uafhængige normalfordelte er normalfordelt.

Tommelfingerregel: ca. 68 %, 95 % og 99,7 % ligger inden for 1, 2 og 3 spredninger fra $\mu$. Vigtige fraktiler: $\Phi^{-1}(0.95) = 1.645$ og $\Phi^{-1}(0.975) = 1.96$.

## Gammafordeling {#gamma}

*[IPSR] 4.2.4 Gamma distribution.*

$X \sim \text{Gamma}(\alpha, \lambda)$ med form $\alpha > 0$ og rate $\lambda > 0$:

| | |
|---|---|
| Tæthed | $f_X(x) = \frac{\lambda^\alpha x^{\alpha-1} e^{-\lambda x}}{\Gamma(\alpha)}$ for $x > 0$ |
| $E[X]$ | $\frac{\alpha}{\lambda}$ |
| $\operatorname{Var}(X)$ | $\frac{\alpha}{\lambda^2}$ |
| R | `pgamma(x, shape = alpha, rate = lambda)` |

Gammafunktionen: $\Gamma(\alpha) = \int_0^\infty x^{\alpha-1}e^{-x}\,dx$, med $\Gamma(n) = (n-1)!$, $\Gamma(\alpha + 1) = \alpha\Gamma(\alpha)$ og $\Gamma(\tfrac12) = \sqrt{\pi}$.

- $\text{Gamma}(1, \lambda) = \text{Exponential}(\lambda)$
- Summen af $n$ uafhængige Exponential$(\lambda)$ er Gamma$(n, \lambda)$ (Erlang). Ventetiden til $n$'te ankomst i en Poisson-proces.
- Heltallig $\alpha = n$: $P(X > x) = \sum_{k=0}^{n-1} e^{-\lambda x}\frac{(\lambda x)^k}{k!}$

Faldgrube: R's `dgamma` har også en `scale`-parameter ($= 1/\lambda$). Skriv altid `rate =` eksplicit.

## R: kontinuerte fordelinger {#r-kontinuert}

*[IPSR] 4.2 Special continuous distributions.*

| [IPSR] | $F_X(x) = P(X \le x)$ | Fraktil $x_q$ |
|---|---|---|
| $\text{Uniform}(a, b)$ | `punif(x, a, b)` | `qunif(q, a, b)` |
| $\text{Exponential}(\lambda)$ | `pexp(x, rate = lambda)` | `qexp(q, rate = lambda)` |
| $N(\mu, \sigma^2)$ | `pnorm(x, mu, sqrt(sigma2))` | `qnorm(q, mu, sqrt(sigma2))` |
| $\text{Gamma}(\alpha, \lambda)$ | `pgamma(x, alpha, rate = lambda)` | `qgamma(q, alpha, rate = lambda)` |

Egen tæthed: `f <- function(x) 3 * x^2`, derefter `integrate(f, 0, 1)$value`. Middelværdi: `integrate(function(x) x * f(x), 0, 1)$value`.

Fraktil numerisk: `uniroot(function(x) integrate(f, 0, x)$value - 0.5, c(0, 1))$root`.

## Vigtige stamfunktioner {#stamfunktioner}

Fra Kiderlens overblik over integrationsregler. Husk kun disse fem, og find resten med partiel integration og substitution. $F(x) + k$ er også en stamfunktion for alle konstanter $k$.

| | Funktion $f(x)$ | Stamfunktion $F(x)$ |
|---|---|---|
| 1. ($\alpha \neq -1$) | $x^\alpha$ | $\frac{1}{\alpha+1}x^{\alpha+1}$ |
| 2. ($\alpha = -1$, $x > 0$) | $x^{-1} = \frac1x$ | $\log(x)$ |
| 3. | $e^x$ | $e^x$ |
| 4. | $\cos(x)$ | $\sin(x)$ |
| 5. | $\sin(x)$ | $-\cos(x)$ |

Eksempler: $k \to kx$ (regel 1, $\alpha = 0$), $x^n \to \frac{1}{n+1}x^{n+1}$, $\sqrt{x} = x^{1/2} \to \frac23 x^{3/2}$, $ke^x \to ke^x$.

Afledte regler:

| | Funktion $f(x)$ | Stamfunktion $F(x)$ | Hvordan |
|---|---|---|---|
| (a) $x > 0$ | $\log(x)$ | $x\log(x) - x$ | regel 2 + partiel integration |
| (b) | $e^{kx}$ | $\frac1k e^{kx}$ | regel 3 + substitution |
| (c) $a > 0$ | $a^x$ | $\frac{1}{\log(a)}a^x$ | fra (b), da $a^x = e^{x\log(a)}$ |
| (d) | $\cos(kx)$ | $\frac1k\sin(kx)$ | regel 4 + substitution |

## Partiel integration og substitution {#delvis-integration}

Partiel integration (differentiér $f$, integrér $g'$):
$$\int f(x)\,g'(x)\,dx = \Big[f(x)\,g(x)\Big] - \int f'(x)\,g(x)\,dx$$

Vælg $f$ som den del, der bliver simplere ved differentiation: et polynomium foran $e^{kx}$, $\sin$ eller $\cos$. Ved $\log$ er det omvendt: $f = \log(x)$ og $g'$ = polynomiet, som i (a) hvor $g'(x) = 1$.

Substitution med $u = g(x)$:
$$\int g'(x)\,f(g(x))\,dx = \int f(u)\,du$$
Kig efter en faktor, der er (et tal gange) den afledte af det indre udtryk. Husk at skifte grænserne.

Øvelser fra noterne (facit):

| Integral | Metode | Resultat |
|---|---|---|
| $\int (x+1)e^{x^2+2x+1}\,dx$ | substitution, $u = x^2+2x+1$ | $\frac12 e^{x^2+2x+1}$ |
| $\int_1^2 (x+1)\log(x)\,dx$ | partiel, $f = \log x$ | $4\log(2) - \frac74$ |
| $\int x\sin(x)\,dx$ | partiel, $f = x$ | $\sin(x) - x\cos(x)$ |
| $\int_0^\infty x\,\lambda e^{-\lambda x}\,dx$ | partiel, $f = x$ | $\frac{1}{\lambda}$ |

Nyttige integraler: $\int_0^\infty x^n e^{-\lambda x}\,dx = \frac{n!}{\lambda^{n+1}}$ og $\int_{-\infty}^\infty e^{-x^2/2}\,dx = \sqrt{2\pi}$.

Når du har fundet en stamfunktion: gør prøve ved at differentiere. Hurtige opslag → ∫ g(x) dx gør det samme og viser trinnene.

## Simulering (Monte Carlo) {#simulering}

Store tals lov: gennemsnittet af $N$ uafhængige kopier af $g(X)$ går mod $E[g(X)]$. Usikkerheden (standardfejlen) er $s/\sqrt{N}$.

```
set.seed(1)
N <- 10000
x <- rexp(N, rate = 2)
mean(sin(x))              # E[sin X]
var(sin(x))               # Var(sin X)
sd(sin(x)) / sqrt(N)      # standardfejl
```

Integral over $[a, b]$: $\int_a^b g(x)\,dx = (b - a)\,E[g(U)]$ med $U \sim \text{Uniform}(a, b)$:

```
u <- runif(N, a, b)
(b - a) * mean(g(u))
```

To trin, fx $X \sim \text{Exp}(1)$ og $Y \mid X = x \sim N(x, 1)$: simulér først $X$, derefter $Y$ med $X$'s værdier som middelværdi: `x <- rexp(N); y <- rnorm(N, mean = x, sd = 1)`.

R's simulations-funktioner med parametriseringen fra [IPSR]: `rbinom`, `rpois`, `rgeom(N, p) + 1` ([IPSR] tæller forsøg), `rnbinom(N, m, p) + m`, `rhyper`, `runif`, `rexp`, `rnorm(N, mu, sqrt(sigma2))`, `rgamma(N, alpha, rate = lambda)`.
