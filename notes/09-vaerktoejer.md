# Værktøjer: integration og simulering

Ikke fra [IPSR]. Matematik og R, som bruges på tværs af kapitlerne: Kiderlens overblik over integrationsregler og Monte Carlo-simulering.

## Analyse: rækker og grænser {#analyse}

*Ugeseddel 1, Analyse.*

| Hvad | Formel |
|---|---|
| Endelig geometrisk række | $\sum_{i=0}^{n} q^i = \dfrac{1 - q^{n+1}}{1 - q}$ for $q \ne 1$ |
| Uendelig geometrisk række | $\sum_{i=0}^{\infty} q^i = \dfrac{1}{1 - q}$ for $\lvert q \rvert < 1$ |
| Eksponentialrækken | $e^x = \sum_{i=0}^{\infty} \dfrac{x^i}{i!}$ |
| Grænse for $e^a$ | $\left(1 + \dfrac{a}{n}\right)^n \to e^a$ for $n \to \infty$ |
| Sum af de første $n$ tal | $\sum_{i=1}^{n} i = \dfrac{n(n+1)}{2}$ |
| Eksponentialfunktionen vinder | $x^k e^{-x} \to 0$ for $x \to \infty$, for alle $k$ |

$\log$ betyder altid den naturlige logaritme $\ln$ (også i R: `log(x)`).

Bruges fx til at vise, at en PMF summerer til 1: $\sum_{k=0}^\infty e^{-\lambda}\frac{\lambda^k}{k!} = e^{-\lambda}e^{\lambda} = 1$ (Poisson), og $\sum_{k=1}^\infty p(1-p)^{k-1} = \frac{p}{1 - (1 - p)} = 1$ (Geometric).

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

Når du har fundet en stamfunktion: gør prøve ved at differentiere. Værktøjer → Integraler gør det samme og viser trinnene.

## Dobbeltintegraler {#dobbeltintegral}

*Fra Kiderlens slides "Rumfangberegning ved brug af integraler".*

Enkeltintegralet $A = \int_a^b f(x)\,dx$ er arealet under grafen. Dobbeltintegralet $V = \iint_D f(x, y)\,dA$ er rumfanget under grafen af $f$ over området $D$.

Sådan regnes det (indefra og ud):

1. Tegn $D$. Skriv det som $D = \{(x, y) : a \le x \le b,\ \varphi(x) \le y \le \psi(x)\}$.
2. Beregn $A(x) = \int_{\varphi(x)}^{\psi(x)} f(x, y)\,dy$. Tænk på $x$ som fast.
3. Beregn $V = \int_a^b A(x)\,dx$.

**Fubinis sætning**: når $f \ge 0$ (eller $f$ er kontinuert), er rækkefølgen lige meget, også med grænser $\pm\infty$:
$$\int_a^b \int_c^d f(x, y)\,dy\,dx = \int_c^d \int_a^b f(x, y)\,dx\,dy.$$

Over et generelt område $D$ integreres $\tilde f$, som er $f$ på $D$ og 0 udenfor. I praksis betyder det, at grænserne i det indre integral afhænger af den ydre variabel.

| Område | dy dx | dx dy |
|---|---|---|
| $0 < y < x < 1$ | $\int_0^1 \int_0^x \cdots\,dy\,dx$ | $\int_0^1 \int_y^1 \cdots\,dx\,dy$ |
| $x^2 \le y \le 1$ | $\int_{-1}^1 \int_{x^2}^1 \cdots\,dy\,dx$ | $\int_0^1 \int_{-\sqrt y}^{\sqrt y} \cdots\,dx\,dy$ |

Eksempel: $\iint_D x^2y^2\,dA$ med $D = \{-1 \le x \le 1,\ x^2 \le y \le 1\}$ giver $A(x) = \frac13 x^2 - \frac13 x^8$ og $V = \frac{4}{27}$. Værktøjer → Integraler regner det og tegner $D$ og grafen.

## Simulering (Monte Carlo) {#simulering}

Store tals lov: gennemsnittet af $N$ uafhængige kopier af $g(X)$ går mod $E[g(X)]$. Usikkerheden (standardfejlen) er $s/\sqrt{N}$.

**Til besvarelsen, når der spørges om store tals lov:** Ifølge store tals lov går gennemsnittet $\frac1N\sum_{i=1}^N g(X_i)$ af $N$ uafhængige kopier af $g(X)$ mod $E[g(X)]$, når $N \to \infty$. Derfor er gennemsnittet af de simulerede værdier et estimat af $E[g(X)]$, og usikkerheden er ca. $s/\sqrt{N}$. Siden Simulering skriver sætningen med dine egne tal.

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
