# Kapitel 6–7: Summer og grænser (delvist pensum)

## Summer af Gamma-variable (Sætning B) {#saetning-b}

*Ugeseddel 8, Sætning B.*

Er $X \sim \text{Gamma}(\alpha_1, \lambda)$ og $Y \sim \text{Gamma}(\alpha_2, \lambda)$ uafhængige (samme rate $\lambda$), så er

$$X + Y \sim \text{Gamma}(\alpha_1 + \alpha_2, \lambda).$$

Og for en konstant $b > 0$ er $bX \sim \text{Gamma}(\alpha, \lambda/b)$.

- Specielt er summen af to uafhængige $\text{Exponential}(\lambda)$ lig $\text{Gamma}(2, \lambda)$, fordi $\text{Exponential}(\lambda) = \text{Gamma}(1, \lambda)$.
- Summen af $n$ uafhængige $\text{Exponential}(\lambda)$ er $\text{Gamma}(n, \lambda)$.
- Faldgrube: med forskellige rater $\lambda_1 \ne \lambda_2$ er summen **ikke** Gamma.

Tilsvarende for andre fordelinger, når de er uafhængige: Poisson$(\lambda_1)$ + Poisson$(\lambda_2)$ = Poisson$(\lambda_1 + \lambda_2)$, og Binomial$(n_1, p)$ + Binomial$(n_2, p)$ = Binomial$(n_1 + n_2, p)$.

## Konvergens i sandsynlighed og i fordeling (Sætning C) {#saetning-c}

*Ugeseddel 10, Sætning C.*

Definitionerne står i [IPSR] 7.2.4 Convergence in distribution og 7.2.5 Convergence in probability.

- $X_n \to X$ **i sandsynlighed**, hvis $P(|X_n - X| > \varepsilon) \to 0$ for alle $\varepsilon > 0$.
- $X_n \to X$ **i fordeling**, hvis $F_{X_n}(x) \to F_X(x)$ i alle $x$, hvor $F_X$ er kontinuert.

Sætning C: konvergens i sandsynlighed medfører konvergens i fordeling. Det omvendte gælder ikke generelt.

En estimator $\hat\theta_n$ er **konsistent**, hvis $\hat\theta_n \to \theta$ i sandsynlighed. Store tals lov siger, at $\bar X_n \to E[X]$ i sandsynlighed, så stikprøvegennemsnittet er en konsistent estimator af middelværdien.
