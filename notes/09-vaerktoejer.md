# Tools: integration and simulation

Not from [IPSR]. Mathematics and R used across the chapters: Kiderlen's overview of integration rules and Monte Carlo simulation.

## Analysis: series and limits {#analyse}

*Ugeseddel 1, Analysis.*

| What | Formula |
|---|---|
| Finite geometric series | $\sum_{i=0}^{n} q^i = \dfrac{1 - q^{n+1}}{1 - q}$ for $q \ne 1$ |
| Infinite geometric series | $\sum_{i=0}^{\infty} q^i = \dfrac{1}{1 - q}$ for $\lvert q \rvert < 1$ |
| The exponential series | $e^x = \sum_{i=0}^{\infty} \dfrac{x^i}{i!}$ |
| Limit for $e^a$ | $\left(1 + \dfrac{a}{n}\right)^n \to e^a$ for $n \to \infty$ |
| Sum of the first $n$ numbers | $\sum_{i=1}^{n} i = \dfrac{n(n+1)}{2}$ |
| The exponential function wins | $x^k e^{-x} \to 0$ for $x \to \infty$, for all $k$ |

$\log$ always means the natural logarithm $\ln$ (also in R: `log(x)`).

Used e.g. to show that a PMF sums to 1: $\sum_{k=0}^\infty e^{-\lambda}\frac{\lambda^k}{k!} = e^{-\lambda}e^{\lambda} = 1$ (Poisson), and $\sum_{k=1}^\infty p(1-p)^{k-1} = \frac{p}{1 - (1 - p)} = 1$ (Geometric).

## Important antiderivatives {#stamfunktioner}

From Kiderlen's overview of integration rules. Remember only these five, and find the rest with integration by parts and substitution. $F(x) + k$ is also an antiderivative for all constants $k$.

| | Function $f(x)$ | Antiderivative $F(x)$ |
|---|---|---|
| 1. ($\alpha \neq -1$) | $x^\alpha$ | $\frac{1}{\alpha+1}x^{\alpha+1}$ |
| 2. ($\alpha = -1$, $x > 0$) | $x^{-1} = \frac1x$ | $\log(x)$ |
| 3. | $e^x$ | $e^x$ |
| 4. | $\cos(x)$ | $\sin(x)$ |
| 5. | $\sin(x)$ | $-\cos(x)$ |

Examples: $k \to kx$ (rule 1, $\alpha = 0$), $x^n \to \frac{1}{n+1}x^{n+1}$, $\sqrt{x} = x^{1/2} \to \frac23 x^{3/2}$, $ke^x \to ke^x$.

Derived rules:

| | Function $f(x)$ | Antiderivative $F(x)$ | How |
|---|---|---|---|
| (a) $x > 0$ | $\log(x)$ | $x\log(x) - x$ | rule 2 + integration by parts |
| (b) | $e^{kx}$ | $\frac1k e^{kx}$ | rule 3 + substitution |
| (c) $a > 0$ | $a^x$ | $\frac{1}{\log(a)}a^x$ | from (b), since $a^x = e^{x\log(a)}$ |
| (d) | $\cos(kx)$ | $\frac1k\sin(kx)$ | rule 4 + substitution |

## Integration by parts and substitution {#delvis-integration}

Integration by parts (differentiate $f$, integrate $g'$):
$$\int f(x)\,g'(x)\,dx = \Big[f(x)\,g(x)\Big] - \int f'(x)\,g(x)\,dx$$

Choose $f$ as the part that becomes simpler when differentiated: a polynomial in front of $e^{kx}$, $\sin$ or $\cos$. With $\log$ it is the other way round: $f = \log(x)$ and $g'$ = the polynomial, as in (a) where $g'(x) = 1$.

Substitution with $u = g(x)$:
$$\int g'(x)\,f(g(x))\,dx = \int f(u)\,du$$
Look for a factor that is (a number times) the derivative of the inner expression. Remember to change the limits.

Exercises from the notes (answers):

| Integral | Method | Result |
|---|---|---|
| $\int (x+1)e^{x^2+2x+1}\,dx$ | substitution, $u = x^2+2x+1$ | $\frac12 e^{x^2+2x+1}$ |
| $\int_1^2 (x+1)\log(x)\,dx$ | by parts, $f = \log x$ | $4\log(2) - \frac74$ |
| $\int x\sin(x)\,dx$ | by parts, $f = x$ | $\sin(x) - x\cos(x)$ |
| $\int_0^\infty x\,\lambda e^{-\lambda x}\,dx$ | by parts, $f = x$ | $\frac{1}{\lambda}$ |

Useful integrals: $\int_0^\infty x^n e^{-\lambda x}\,dx = \frac{n!}{\lambda^{n+1}}$ and $\int_{-\infty}^\infty e^{-x^2/2}\,dx = \sqrt{2\pi}$.

When you have found an antiderivative: check it by differentiating. Tools → Integrals does the same and shows the steps.

## Double integrals {#dobbeltintegral}

*From Kiderlen's slides "Rumfangberegning ved brug af integraler".*

The single integral $A = \int_a^b f(x)\,dx$ is the area under the graph. The double integral $V = \iint_D f(x, y)\,dA$ is the volume under the graph of $f$ over the region $D$.

How to compute it (from the inside out):

1. Draw $D$. Write it as $D = \{(x, y) : a \le x \le b,\ \varphi(x) \le y \le \psi(x)\}$.
2. Compute $A(x) = \int_{\varphi(x)}^{\psi(x)} f(x, y)\,dy$. Think of $x$ as fixed.
3. Compute $V = \int_a^b A(x)\,dx$.

**Fubini's theorem**: when $f \ge 0$ (or $f$ is continuous), the order does not matter, also with limits $\pm\infty$:
$$\int_a^b \int_c^d f(x, y)\,dy\,dx = \int_c^d \int_a^b f(x, y)\,dx\,dy.$$

Over a general region $D$ you integrate $\tilde f$, which is $f$ on $D$ and 0 outside. In practice this means that the limits of the inner integral depend on the outer variable.

| Region | dy dx | dx dy |
|---|---|---|
| $0 < y < x < 1$ | $\int_0^1 \int_0^x \cdots\,dy\,dx$ | $\int_0^1 \int_y^1 \cdots\,dx\,dy$ |
| $x^2 \le y \le 1$ | $\int_{-1}^1 \int_{x^2}^1 \cdots\,dy\,dx$ | $\int_0^1 \int_{-\sqrt y}^{\sqrt y} \cdots\,dx\,dy$ |

Example: $\iint_D x^2y^2\,dA$ with $D = \{-1 \le x \le 1,\ x^2 \le y \le 1\}$ gives $A(x) = \frac13 x^2 - \frac13 x^8$ and $V = \frac{4}{27}$. Tools → Integrals computes it and draws $D$ and the graph.

## Simulation (Monte Carlo) {#simulering}

The law of large numbers: the mean of $N$ independent copies of $g(X)$ tends to $E[g(X)]$. The uncertainty (the standard error) is $s/\sqrt{N}$.

**For the answer, when asked about the law of large numbers:** By the law of large numbers, the mean $\frac1N\sum_{i=1}^N g(X_i)$ of $N$ independent copies of $g(X)$ tends to $E[g(X)]$ as $N \to \infty$. Therefore the mean of the simulated values is an estimate of $E[g(X)]$, and the uncertainty is about $s/\sqrt{N}$. The page Simulation writes the sentence with your own numbers.

As in the lecture: simulate $X$, compute $Y = g(X)$, and take the mean of $Y$.

```
N = 1000000
X = rexp(N, rate = 2)
Y = sin(X)
mean(Y)                   # E[sin X]
var(Y)                    # Var(sin X)
sd(Y) / sqrt(N)           # standard error
```

**Monte Carlo integration** (R script "4_01 Monte Carlo"): $\int_0^1 e^{x^2}\,dx = E[e^{U^2}]$ with $U \sim \text{Uniform}(0, 1)$:

```
N = 1000000
X = runif(N, 0, 1)
Y = exp(X^2)
mean(Y)
```

Over $[a, b]$: $\int_a^b g(x)\,dx = (b - a)\,E[g(U)]$ with $U \sim \text{Uniform}(a, b)$, so use `X = runif(N, a, b)` and `(b - a) * mean(Y)`.

**A probability** is the mean of a TRUE/FALSE vector, because TRUE counts as 1 and FALSE as 0. E.g. $P(X > 30)$ for $X \sim \text{Binomial}(50, 0.5)$:

```
N = 1000000
X = rbinom(N, 50, 0.5)
Y = X > 30
mean(Y)
```

**The law of large numbers as a plot** (Intro R, the running mean of Geometric(1/2), which tends to $E[X] = 2$):

```
N = 10^3
X = rgeom(N, 1/2) + 1         # + 1: R counts failures
Z = cumsum(X) / (1:N)         # the mean of the first k values
plot(Z)
lines(c(0, N), c(2, 2), col = 'red')
```

**The reverse problem: which integral does the code approximate?** (Sommer 2025, Opg 3.) Read the code as $X \sim$ a distribution and $Y = g(X)$. Then:

1. Write the PDF of $X$ with its range, e.g. `rexp(N, 3)` gives $f_X(x) = 3e^{-3x}$ for $x > 0$.
2. LOTUS: $E[g(X)] = \int_{R_X} g(x) f_X(x)\,dx$, with the limits from $R_X$. If $X$ is discrete, it is a **sum** $\sum_k g(k) P(X = k)$, not an integral.
3. Insert and simplify, and multiply a factor outside `mean()` in: $\int_0^\infty \frac{\sin x}{3} \cdot 3e^{-3x}\,dx = \int_0^\infty \sin(x) e^{-3x}\,dx$.
4. The law of large numbers: $Y_1, \ldots, Y_N$ i.i.d. with finite mean $E[Y]$ gives $P(|\bar{Y}_N - E[Y]| \ge \varepsilon) \to 0$ for every $\varepsilon > 0$. Here $Y_i = g(X_i)$ are i.i.d., so `mean(Y)` is close to the integral for large $N$.

Check that $E[|g(X)|] < \infty$ first: for `X = runif(N); Y = 1/X` the integral $\int_0^1 \frac{1}{x}\,dx$ diverges, and the law of large numbers cannot be used. Pitfalls: `rnorm(N, 2, 3)` has standard deviation 3, so it is $N(2, 9)$. `rgeom(N, p)` counts failures and starts at 0; `rgeom(N, p) + 1` is [IPSR]'s Geometric(p). `mean(X > 1)` is $P(X > 1) = \int_1^\infty f_X(x)\,dx$. The page Simulation reads the code (mode "R code: which integral?") without running it.

Two stages, e.g. $X \sim \text{Exp}(1)$ and $Y \mid X = x \sim N(x, 1)$: first simulate $X$, then $Y$ with the values of $X$ as the mean: `X = rexp(N); Y = rnorm(N, mean = X, sd = 1)`.

**Simulation and the exact value side by side** (Sommer 2024, Opg 10: $X \sim \text{Exponential}(3)$, $Y \mid X = x \sim N(x, 1)$). The exam often asks for both: 10.1 the simulation, 10.2 $E[Y]$ exactly. The page Simulation shows three things apart:

1. The simulation with its R code (set.seed, N, X, Y, mean).
2. The exact value by hand: (a) the model, (b) the conditional mean ("the mean of $N(\mu, \sigma^2)$ is $\mu$, so $E[Y \mid X] = X$"; the variance 1 is not used), (c) the law of total expectation $E[Y] = E\big[E[Y \mid X]\big]$, (d) insert $E[Y] = E[X] = 1/\lambda = 1/3$, (e) the same as an integral $\int_0^\infty x \cdot 3e^{-3x}\,dx$. $\operatorname{Var}(Y)$ with the law of total variance is folded, because it is only needed when asked.
3. R code that checks the exact value without simulation:

```
integrate(function(x) x * dexp(x, rate = 3), 0, Inf)$value   # 0.333333
k <- 0:200; sum(k * dpois(k, 2))                            # discrete X: a sum
```

`integrate()` is a numerical check, not an exact calculation: write the steps in the exam. If simulated and exact differ by more than about 4 standard errors, something is wrong. $E[Y] \ne 1/E[X]$ in general: for $Y \mid X = x \sim \text{Exponential}(x)$ with $X \sim \text{Uniform}(1, 2)$, $E[Y] = E[1/X] = \int_1^2 \frac1x\,dx = \ln 2$, not $1/E[X] = 2/3$.

R's simulation functions with the parametrization from [IPSR]: `rbinom`, `rpois`, `rgeom(N, p) + 1` ([IPSR] counts trials), `rnbinom(N, m, p) + m`, `runif`, `rexp`, `rnorm(N, mu, sqrt(sigma2))`, `rgamma(N, alpha, rate = lambda)`.
