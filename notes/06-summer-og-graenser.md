# Chapters 6–7: Sums and limits (partly in the syllabus)

## Min and max of independent variables {#minmax-noter}

*[IPSR] 6.1.1 Joint distributions and independence.*

For independent $X_1, \ldots, X_n$:

$$\{\min_i X_i > y\} = \bigcap_i \{X_i > y\}, \qquad \{\max_i X_i \le y\} = \bigcap_i \{X_i \le y\},$$

so (Sætning A′ gives that the events are independent)

$$P(\min > y) = \prod_i P(X_i > y), \qquad F_{\max}(y) = \prod_i F_{X_i}(y).$$

| $X_i$ | Result |
|---|---|
| $\text{Exponential}(\lambda_i)$ | $\min \sim \text{Exponential}(\lambda_1 + \dots + \lambda_n)$, because $\prod e^{-\lambda_i y} = e^{-(\sum \lambda_i) y}$ |
| $n$ identical $\text{Exponential}(\lambda)$ | $\min \sim \text{Exponential}(n\lambda)$, $E[\min] = \frac{1}{n\lambda}$ |
| $\text{Geometric}(p)$ and $\text{Geometric}(q)$ | $\min \sim \text{Geometric}(1 - (1 - p)(1 - q))$, because $P(X > k) = (1-p)^k$ |
| $n$ identical $\text{Uniform}(0, 1)$ | $F_{\max}(y) = y^n$ and $F_{\min}(y) = 1 - (1 - y)^n$ for $0 \le y \le 1$ |

The maximum of exponential variables is **not** exponential: $F_{\max}(y) = \prod_i (1 - e^{-\lambda_i y})$.

## Random sums {#tilfaeldig-sum}

*[IPSR] 5.1.5 Conditional expectation (revisited) and conditional variance (Law of iterated expectations, Law of total variance).*

If $V = \sum_{i=1}^{N} Y_i$ with $N, Y_1, Y_2, \ldots$ independent and the $Y_i$ identically distributed, then

$$E[V] = E[N]\,E[Y], \qquad \operatorname{Var}(V) = E[N]\operatorname{Var}(Y) + \operatorname{Var}(N)\,(E[Y])^2.$$

Pitfall: if the sum starts at $i = 0$ (as $\sum_{i=0}^{X} Y_i$ in Vinter 2020/21 Opg 10), there are $X + 1$ terms, so $E[V] = (E[X] + 1)E[Y]$.

## Sums of Gamma variables (Sætning B) {#saetning-b}

*Ugeseddel 8, Sætning B.*

If $X \sim \text{Gamma}(\alpha_1, \lambda)$ and $Y \sim \text{Gamma}(\alpha_2, \lambda)$ are independent (same rate $\lambda$), then

$$X + Y \sim \text{Gamma}(\alpha_1 + \alpha_2, \lambda).$$

And for a constant $b > 0$, $bX \sim \text{Gamma}(\alpha, \lambda/b)$.

- In particular the sum of two independent $\text{Exponential}(\lambda)$ is $\text{Gamma}(2, \lambda)$, because $\text{Exponential}(\lambda) = \text{Gamma}(1, \lambda)$.
- The sum of $n$ independent $\text{Exponential}(\lambda)$ is $\text{Gamma}(n, \lambda)$.
- Pitfall: with different rates $\lambda_1 \ne \lambda_2$ the sum is **not** Gamma.

Similarly for other distributions, when they are independent: Poisson$(\lambda_1)$ + Poisson$(\lambda_2)$ = Poisson$(\lambda_1 + \lambda_2)$, and Binomial$(n_1, p)$ + Binomial$(n_2, p)$ = Binomial$(n_1 + n_2, p)$.

## The central limit theorem {#clt}

*[IPSR] 7.1.2 Central limit theorem.*

If $X_1, \ldots, X_n$ are independent and identically distributed with $E[X_i] = \mu$ and $\operatorname{Var}(X_i) = \sigma^2$, then for large $n$

$$S = X_1 + \dots + X_n \approx N(n\mu,\ n\sigma^2), \qquad \bar X \approx N\!\left(\mu,\ \frac{\sigma^2}{n}\right).$$

Method: find $E[S]$ and $\operatorname{Var}(S)$, standardize the limits, and look up $\Phi$:

$$P(a \le S \le b) \approx \Phi\!\left(\frac{b - n\mu}{\sigma\sqrt{n}}\right) - \Phi\!\left(\frac{a - n\mu}{\sigma\sqrt{n}}\right).$$

- **Continuity correction** for integer-valued $S$ (Poisson, Binomial): use $a - \tfrac12$ and $b + \tfrac12$. First rewrite $<$ as $\le$, e.g. $S < 10$ as $S \le 9$.
- $\text{Poisson}(\lambda)$ with large $\lambda$ is a sum of $\lambda$ independent $\text{Poisson}(1)$, so it is approximately $N(\lambda, \lambda)$.
- The exam often just asks for the probability. Then the exact one (e.g. `ppois`) is the safest answer, and the approximation a check.

Smallest $n$ such that $\bar X$ is at most $\varepsilon$ from $\mu$ with probability $1 - \alpha$:

$$n \ge \left(\frac{z_{\alpha/2}\,\sigma}{\varepsilon}\right)^2, \qquad \text{e.g. } \sigma = 1,\ \varepsilon = 0.4,\ 95\,\% \text{ gives } n \ge 24.01, \text{ so } n = 25.$$

## Convergence in probability and in distribution (Sætning C) {#saetning-c}

*Ugeseddel 10, Sætning C.*

The definitions are in [IPSR] 7.2.4 Convergence in distribution and 7.2.5 Convergence in probability.

- $X_n \to X$ **in probability** if $P(|X_n - X| > \varepsilon) \to 0$ for all $\varepsilon > 0$.
- $X_n \to X$ **in distribution** if $F_{X_n}(x) \to F_X(x)$ at all $x$ where $F_X$ is continuous.

Sætning C: convergence in probability implies convergence in distribution. The converse does not hold in general.

An estimator $\hat\theta_n$ is **consistent** if $\hat\theta_n \to \theta$ in probability. The law of large numbers says that $\bar X_n \to E[X]$ in probability, so the sample mean is a consistent estimator of the mean.
