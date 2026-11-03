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

*[IPSR] 4.1.3 Functions of continuous random variables (The method of transformations, Theorem 4.1, Example 4.9).*

**CDF-metoden** (virker altid):

1. Skriv $F_Y(y) = P(Y \le y) = P(g(X) \le y)$.
2. Løs uligheden $g(X) \le y$ for $X$, og udtryk sandsynligheden ved $F_X$.
3. Differentiér: $f_Y(y) = F_Y'(y)$.

Eksempel: $Y = X^2$ giver $F_Y(y) = P(-\sqrt{y} \le X \le \sqrt{y}) = F_X(\sqrt{y}) - F_X(-\sqrt{y})$ for $y \ge 0$.

**Transformationsformlen**, Theorem 4.1 (når $g$ er strengt monoton og differentiabel):
$$f_Y(y) = \begin{cases} \dfrac{f_X(x_1)}{|g'(x_1)|}, & \text{hvor } g(x_1) = y \\ 0 & \text{hvis } g(x) = y \text{ ingen løsning har} \end{cases}$$

På Ugeseddel 6 står den som **Theorem 4.1′**: er $g$ strengt monoton med invers $h$, så er

$$f_Y(y) = \begin{cases} |h'(y)|\, f_X(h(y)) & y \in R_Y \\ 0 & \text{ellers.} \end{cases}$$

Det samme som $f_X(x_1)\left|\frac{dx_1}{dy}\right|$, fordi $\frac{dx_1}{dy} = \frac{1}{g'(x_1)}$. Med $f_X(x_1)/|g'(x_1)|$ differentieres den oprindelige $g$, og udregningen bliver ofte kortere.

Fremgangsmåden i seks trin, som i Example 4.9:

1. Find værdimængden $R_Y$.
2. Differentiér $g$, og vis ud fra fortegnet af $g'$ på $R_X$, at $g$ er strengt monoton.
3. Find $x_1 = g^{-1}(y)$ ved at isolere $x_1$ i $y = g(x_1)$. Tjek, at $x_1$ ligger i $R_X$ (range af $X$: de $x$, hvor $f_X(x) > 0$, [IPSR] 4.1.1).
4. Sæt ind i $\frac{f_X(x_1)}{|g'(x_1)|}$, og forenkl, mens alt stadig er i $x_1$.
5. Udtryk i $y$ med potensreglerne $(e^a)^b = e^{ab}$, $e^a e^b = e^{a+b}$ og $e^{a\ln b} = b^a$.
6. Skriv svaret med "0 ellers", og sammenlign med standardfordelingerne i 4.2.

Eksempel (Afleveringsopgave 7): $f_X(x) = 3x^2$ på $(0, 1)$ og $Y = -\frac{1}{2}\ln X$. Så er $R_Y = (0, \infty)$, $g'(x) = -\frac{1}{2x} < 0$, $x_1 = e^{-2y}$, $\frac{3x_1^2}{1/(2x_1)} = 6x_1^3 = 6e^{-6y}$ for $y > 0$, altså $Y \sim \text{Exponential}(6)$.

Er $g$ ikke monoton, deles $R_X$ op i monotone stykker, og leddene $\frac{f_X(x_i)}{|g'(x_i)|}$ lægges sammen.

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

## Γ-funktionen {#gamma-funktion}

*Ugeseddel 7, Γ-funktionen.*

$$\Gamma(\alpha) = \int_0^\infty x^{\alpha - 1} e^{-x}\,dx, \qquad \alpha > 0.$$

- $\Gamma(\alpha + 1) = \alpha\,\Gamma(\alpha)$ (partiel integration)
- $\Gamma(n) = (n - 1)!$ for $n = 1, 2, \ldots$, og $\Gamma(\tfrac12) = \sqrt{\pi}$
- For $X \sim \text{Exponential}(\lambda)$ er $E[X^n] = \dfrac{n!}{\lambda^n}$, fx $E[X^2] = 2/\lambda^2$ og $E[X^4] = 24/\lambda^4$

Trick: et integral af formen $\int_0^\infty x^{\alpha-1} e^{-\lambda x}\,dx = \dfrac{\Gamma(\alpha)}{\lambda^\alpha}$, fordi Gamma-tætheden integrerer til 1.

## Median {#median}

*Ugeseddel 4 og 7, Median.*

$m$ er en median for $X$, hvis

$$P(X \ge m) \ge \tfrac12 \quad \text{og} \quad P(X \le m) \ge \tfrac12.$$

- Kontinuert $X$: løs $F_X(m) = \tfrac12$. Fx $X \sim \text{Exponential}(\lambda)$ giver $m = \ln 2/\lambda$.
- Diskret $X$: medianen kan være **ikke-entydig**. Fx er alle $m \in [1, 2]$ medianer for $X \sim \text{Geometric}(\tfrac12)$, fordi $P(X \le 1) = \tfrac12$ og $P(X \ge 2) = \tfrac12$.

## R: kontinuerte fordelinger {#r-kontinuert}

*[IPSR] 4.2 Special continuous distributions.*

| [IPSR] | $F_X(x) = P(X \le x)$ | Fraktil $x_q$ |
|---|---|---|
| $\text{Uniform}(a, b)$ | `punif(x, a, b)` | `qunif(q, a, b)` |
| $\text{Exponential}(\lambda)$ | `pexp(x, rate = lambda)` | `qexp(q, rate = lambda)` |
| $N(\mu, \sigma^2)$ | `pnorm(x, mu, sqrt(sigma2))` | `qnorm(q, mu, sqrt(sigma2))` |
| $\text{Gamma}(\alpha, \lambda)$ | `pgamma(x, alpha, rate = lambda)` | `qgamma(q, alpha, rate = lambda)` |

Variabel med given PDF: `f <- function(x) 3 * x^2`, derefter `integrate(f, 0, 1)$value`. Middelværdi: `integrate(function(x) x * f(x), 0, 1)$value`.

Fraktil numerisk: `uniroot(function(x) integrate(f, 0, x)$value - 0.5, c(0, 1))$root`.
