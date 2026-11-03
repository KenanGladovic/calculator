# Kapitel 6–7: Summer og grænser (delvist pensum)

## Min og maks af uafhængige variable {#minmax-noter}

*[IPSR] 6.1.1 Joint distributions and independence.*

For uafhængige $X_1, \ldots, X_n$:

$$\{\min_i X_i > y\} = \bigcap_i \{X_i > y\}, \qquad \{\max_i X_i \le y\} = \bigcap_i \{X_i \le y\},$$

så (Sætning A′ giver, at hændelserne er uafhængige)

$$P(\min > y) = \prod_i P(X_i > y), \qquad F_{\max}(y) = \prod_i F_{X_i}(y).$$

| $X_i$ | Resultat |
|---|---|
| $\text{Exponential}(\lambda_i)$ | $\min \sim \text{Exponential}(\lambda_1 + \dots + \lambda_n)$, fordi $\prod e^{-\lambda_i y} = e^{-(\sum \lambda_i) y}$ |
| $n$ ens $\text{Exponential}(\lambda)$ | $\min \sim \text{Exponential}(n\lambda)$, $E[\min] = \frac{1}{n\lambda}$ |
| $\text{Geometric}(p)$ og $\text{Geometric}(q)$ | $\min \sim \text{Geometric}(1 - (1 - p)(1 - q))$, fordi $P(X > k) = (1-p)^k$ |
| $n$ ens $\text{Uniform}(0, 1)$ | $F_{\max}(y) = y^n$ og $F_{\min}(y) = 1 - (1 - y)^n$ for $0 \le y \le 1$ |

Maksimum af eksponentielle er **ikke** eksponentialfordelt: $F_{\max}(y) = \prod_i (1 - e^{-\lambda_i y})$.

## Tilfældige summer {#tilfaeldig-sum}

*[IPSR] 5.1.5 Conditional expectation (revisited) and conditional variance (Law of iterated expectations, Law of total variance).*

Er $V = \sum_{i=1}^{N} Y_i$ med $N, Y_1, Y_2, \ldots$ uafhængige og $Y_i$ ens fordelte, så er

$$E[V] = E[N]\,E[Y], \qquad \operatorname{Var}(V) = E[N]\operatorname{Var}(Y) + \operatorname{Var}(N)\,(E[Y])^2.$$

Faldgrube: starter summen i $i = 0$ (som $\sum_{i=0}^{X} Y_i$ i Vinter 2020/21 Opg 10), er der $X + 1$ led, så $E[V] = (E[X] + 1)E[Y]$.

## Summer af Gamma-variable (Sætning B) {#saetning-b}

*Ugeseddel 8, Sætning B.*

Er $X \sim \text{Gamma}(\alpha_1, \lambda)$ og $Y \sim \text{Gamma}(\alpha_2, \lambda)$ uafhængige (samme rate $\lambda$), så er

$$X + Y \sim \text{Gamma}(\alpha_1 + \alpha_2, \lambda).$$

Og for en konstant $b > 0$ er $bX \sim \text{Gamma}(\alpha, \lambda/b)$.

- Specielt er summen af to uafhængige $\text{Exponential}(\lambda)$ lig $\text{Gamma}(2, \lambda)$, fordi $\text{Exponential}(\lambda) = \text{Gamma}(1, \lambda)$.
- Summen af $n$ uafhængige $\text{Exponential}(\lambda)$ er $\text{Gamma}(n, \lambda)$.
- Faldgrube: med forskellige rater $\lambda_1 \ne \lambda_2$ er summen **ikke** Gamma.

Tilsvarende for andre fordelinger, når de er uafhængige: Poisson$(\lambda_1)$ + Poisson$(\lambda_2)$ = Poisson$(\lambda_1 + \lambda_2)$, og Binomial$(n_1, p)$ + Binomial$(n_2, p)$ = Binomial$(n_1 + n_2, p)$.

## Den centrale grænseværdisætning {#clt}

*[IPSR] 7.1.2 Central limit theorem.*

Er $X_1, \ldots, X_n$ uafhængige og ens fordelte med $E[X_i] = \mu$ og $\operatorname{Var}(X_i) = \sigma^2$, så er for stort $n$

$$S = X_1 + \dots + X_n \approx N(n\mu,\ n\sigma^2), \qquad \bar X \approx N\!\left(\mu,\ \frac{\sigma^2}{n}\right).$$

Fremgangsmåde: find $E[S]$ og $\operatorname{Var}(S)$, standardisér grænserne, og slå op i $\Phi$:

$$P(a \le S \le b) \approx \Phi\!\left(\frac{b - n\mu}{\sigma\sqrt{n}}\right) - \Phi\!\left(\frac{a - n\mu}{\sigma\sqrt{n}}\right).$$

- **Kontinuitetskorrektion** for heltallige $S$ (Poisson, Binomial): brug $a - \tfrac12$ og $b + \tfrac12$. Skriv først $<$ om til $\le$, fx $S < 10$ til $S \le 9$.
- $\text{Poisson}(\lambda)$ med stort $\lambda$ er en sum af $\lambda$ uafhængige $\text{Poisson}(1)$, så den er tilnærmelsesvis $N(\lambda, \lambda)$.
- Eksamen beder ofte bare om sandsynligheden. Så er den eksakte (fx `ppois`) det sikreste svar, og approksimationen en kontrol.

Mindste $n$, så $\bar X$ ligger højst $\varepsilon$ fra $\mu$ med sandsynlighed $1 - \alpha$:

$$n \ge \left(\frac{z_{\alpha/2}\,\sigma}{\varepsilon}\right)^2, \qquad \text{fx } \sigma = 1,\ \varepsilon = 0.4,\ 95\,\% \text{ giver } n \ge 24.01, \text{ altså } n = 25.$$

## Konvergens i sandsynlighed og i fordeling (Sætning C) {#saetning-c}

*Ugeseddel 10, Sætning C.*

Definitionerne står i [IPSR] 7.2.4 Convergence in distribution og 7.2.5 Convergence in probability.

- $X_n \to X$ **i sandsynlighed**, hvis $P(|X_n - X| > \varepsilon) \to 0$ for alle $\varepsilon > 0$.
- $X_n \to X$ **i fordeling**, hvis $F_{X_n}(x) \to F_X(x)$ i alle $x$, hvor $F_X$ er kontinuert.

Sætning C: konvergens i sandsynlighed medfører konvergens i fordeling. Det omvendte gælder ikke generelt.

En estimator $\hat\theta_n$ er **konsistent**, hvis $\hat\theta_n \to \theta$ i sandsynlighed. Store tals lov siger, at $\bar X_n \to E[X]$ i sandsynlighed, så stikprøvegennemsnittet er en konsistent estimator af middelværdien.
