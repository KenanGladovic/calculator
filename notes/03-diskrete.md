# Chapter 3: Discrete random variables

## Random variable and probability mass function {#pmf}

*[IPSR] 3.1.1 Random variables, 3.1.2 Discrete random variables, 3.1.3 Probability mass function (PMF).*

A random variable $X$ is a function from the sample space to the real numbers. It is discrete if the range $R_X$ is finite or countable.

The probability mass function (PMF): $P_X(x) = P(X = x)$.

- $0 \le P_X(x) \le 1$
- $\sum_{x \in R_X} P_X(x) = 1$ (used to find an unknown constant $c$)
- $P(X \in A) = \sum_{x \in A} P_X(x)$

## Independent random variables {#uafh-sv}

*[IPSR] 3.1.4 Independent random variables.*

$X$ and $Y$ are independent if $P(X = x, Y = y) = P(X = x)\,P(Y = y)$ for all $x, y$.

## Cumulative distribution function (CDF) {#cdf}

*[IPSR] 3.2.1 Cumulative distribution function (CDF).*

$$F_X(x) = P(X \le x)$$

- Non-decreasing, right-continuous, $F_X(-\infty) = 0$ and $F_X(\infty) = 1$
- Discrete: a step function with jumps $P(X = x)$ at each $x \in R_X$
- $P(a < X \le b) = F_X(b) - F_X(a)$

For integer-valued $X$ (important with $<$ and $\ge$):

| Event | Rewritten |
|---|---|
| $P(X < x)$ | $P(X \le x - 1) = F(x-1)$ |
| $P(X \ge x)$ | $1 - F(x - 1)$ |
| $P(X > x)$ | $1 - F(x)$ |
| $P(a \le X \le b)$ | $F(b) - F(a - 1)$ |

## Expected value and LOTUS {#middelvaerdi}

*[IPSR] 3.2.2 Expectation and 3.2.3 Functions of random variables (Law of the unconscious statistician, LOTUS).*

$$E[X] = \sum_{x \in R_X} x\,P_X(x)$$

**LOTUS** (law of the unconscious statistician): $E[g(X)] = \sum_x g(x)\,P_X(x)$. You do not need to find the distribution of $g(X)$ first.

**Linearity**: $E[aX + b] = aE[X] + b$ and $E[X + Y] = E[X] + E[Y]$, always, also for dependent variables.

Pitfall: $E[g(X)] \ne g(E[X])$ in general, e.g. $E[X^2] \ne (E[X])^2$ and $E[1/X] \ne 1/E[X]$.

## Functions of random variables {#funktion-sv}

*[IPSR] 3.2.3 Functions of random variables.*

For $Y = g(X)$, $R_Y = \{g(x) : x \in R_X\}$ and
$$P_Y(y) = \sum_{x:\, g(x) = y} P_X(x)$$

So collect the probability from all $x$ that give the same $y$.

## Variance and standard deviation {#varians}

*[IPSR] 3.2.4 Variance.*

$$\operatorname{Var}(X) = E\big[(X - \mu)^2\big] = E[X^2] - (E[X])^2, \qquad \sigma_X = \sqrt{\operatorname{Var}(X)}$$

- $\operatorname{Var}(aX + b) = a^2 \operatorname{Var}(X)$ (the constant $b$ disappears)
- $\operatorname{Var}(X + Y) = \operatorname{Var}(X) + \operatorname{Var}(Y)$ **if** $X$ and $Y$ are independent
- $\operatorname{Var}(X) \ge 0$, and $= 0$ only if $X$ is constant

## Discrete special distributions {#diskrete-fordelinger}

*[IPSR] 3.1.5 Special distributions.*

| Distribution | $P(X = x)$ | $R_X$ | $E[X]$ | $\operatorname{Var}(X)$ |
|---|---|---|---|---|
| $\text{Bernoulli}(p)$ | $p^x(1-p)^{1-x}$ | $\{0, 1\}$ | $p$ | $p(1-p)$ |
| $\text{Binomial}(n, p)$ | $\binom{n}{x}p^x(1-p)^{n-x}$ | $0, \ldots, n$ | $np$ | $np(1-p)$ |
| $\text{Geometric}(p)$ | $(1-p)^{x-1}p$ | $1, 2, \ldots$ | $\frac{1}{p}$ | $\frac{1-p}{p^2}$ |
| $\text{Pascal}(m, p)$ | $\binom{x-1}{m-1}p^m(1-p)^{x-m}$ | $m, m+1, \ldots$ | $\frac{m}{p}$ | $\frac{m(1-p)}{p^2}$ |
| $\text{Poisson}(\lambda)$ | $\frac{e^{-\lambda}\lambda^x}{x!}$ | $0, 1, 2, \ldots$ | $\lambda$ | $\lambda$ |

When to use which:

- **Bernoulli**: one trial, success or not.
- **Binomial**: number of successes in $n$ independent trials with the same $p$. The sum of $n$ Bernoulli.
- **Geometric**: number of trials until the first success. Memoryless.
- **Pascal**: number of trials until the $m$th success. The sum of $m$ independent Geometric.
- **Poisson**: number of events in a time period at a constant rate. Approximates Binomial$(n, p)$ with $\lambda = np$ when $n$ is large and $p$ small.

Sums: Binomial$(n,p)$ + Binomial$(m,p)$ = Binomial$(n+m,p)$ and Poisson$(\lambda_1)$ + Poisson$(\lambda_2)$ = Poisson$(\lambda_1 + \lambda_2)$, when they are independent.

**Find the parameter from the problem text.** Set the formula for $E[X]$ equal to the average in the problem:

| The problem says | Distribution | Parameter |
|---|---|---|
| $A$ events on average in a period $S$, $X$ counts in a period $T$ | Poisson | $\lambda = \frac{A}{S} \cdot T$ |
| Average time $w$ between events, $X$ counts in a period $T$ | Poisson | $\lambda = \frac{T}{w}$ |
| Average number of trials until the first success | Geometric | $p = \frac{1}{E[X]}$ |
| Average number of trials until success number $m$ | Pascal | $p = \frac{m}{E[X]}$ |
| Average number of successes in $n$ trials | Binomial | $p = \frac{E[X]}{n}$ |
| One out of $k$, or $a$ percent | all with $p$ | $p = \frac{1}{k}$, $p = \frac{a}{100}$ |
| $P(X > k) = q$ | Geometric | $p = 1 - q^{1/k}$ |
| $P(X \ge 1) = q$ | Binomial | $p = 1 - (1 - q)^{1/n}$ |

Pitfall: Geometric and Pascal count trials. If the average counts failures before the success, add 1 (Geometric) or $m$ (Pascal) first.

## R: discrete distributions {#r-diskret}

*[IPSR] 3.1.5 Special distributions.*

Each distribution has four functions: `d` (PMF), `p` (CDF), `q` (quantile), `r` (simulation).

| [IPSR] | $P(X = x)$ in R | $P(X \le x)$ in R |
|---|---|---|
| $\text{Binomial}(n, p)$ | `dbinom(x, n, p)` | `pbinom(x, n, p)` |
| $\text{Geometric}(p)$ | `dgeom(x - 1, p)` | `pgeom(x - 1, p)` |
| $\text{Pascal}(m, p)$ | `dnbinom(x - m, m, p)` | `pnbinom(x - m, m, p)` |
| $\text{Poisson}(\lambda)$ | `dpois(x, lambda)` | `ppois(x, lambda)` |

**Pitfall**: R's `dgeom` and `dnbinom` count failures, [IPSR] counts trials. Hence `x - 1` and `x - m`.

Upper tail: `1 - pbinom(x, n, p)` or `pbinom(x, n, p, lower.tail = FALSE)` gives $P(X > x)$.

Simulation: `mean(rbinom(1e6, 10, 0.3) >= 3)` estimates $P(X \ge 3)$.
