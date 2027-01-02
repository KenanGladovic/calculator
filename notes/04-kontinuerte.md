# Chapter 4: Continuous random variables

## Probability density function (PDF) {#pdf}

*[IPSR] 4.1.0 Continuous random variables and 4.1.1 Probability density function (PDF).*

$X$ is continuous if there is a PDF $f_X \ge 0$ with
$$P(a \le X \le b) = \int_a^b f_X(x)\,dx, \qquad \int_{-\infty}^{\infty} f_X(x)\,dx = 1$$

- $P(X = a) = 0$, so it does not matter whether the limits are $<$ or $\le$.
- $f_X(x)$ is **not** a probability and can be larger than 1.
- $F_X(x) = \int_{-\infty}^x f_X(t)\,dt$ and $f_X(x) = F_X'(x)$.
- Unknown constant $c$: solve $\int f_X(x)\,dx = 1$.

## Expected value and variance (continuous) {#kont-middel}

*[IPSR] 4.1.2 Expected value and variance.*

$$E[X] = \int_{-\infty}^{\infty} x\,f_X(x)\,dx, \qquad E[g(X)] = \int_{-\infty}^{\infty} g(x)\,f_X(x)\,dx \;\text{(LOTUS)}$$

The variance is defined as for discrete variables, with $\mu_X = E[X]$:
$$\operatorname{Var}(X) = E\big[(X - \mu_X)^2\big] = \int_{-\infty}^{\infty} (x - \mu_X)^2 f_X(x)\,dx$$

In practice it is computed with the shortcut formula $\operatorname{Var}(X) = E[X^2] - (E[X])^2$. The standard deviation is $\sigma_X = \sqrt{\operatorname{Var}(X)}$.

The same rules as in the discrete case: $E[aX + b] = aE[X] + b$ and $\operatorname{Var}(aX + b) = a^2\operatorname{Var}(X)$.

Median $m$: solve $F_X(m) = \tfrac12$. Quantile $x_q$: solve $F_X(x_q) = q$.

## Functions of continuous random variables {#transformation}

*[IPSR] 4.1.3 Functions of continuous random variables (The method of transformations, Theorem 4.1, Example 4.9).*

**The CDF method** (always works):

1. Write $F_Y(y) = P(Y \le y) = P(g(X) \le y)$.
2. Solve the inequality $g(X) \le y$ for $X$, and express the probability with $F_X$.
3. Differentiate: $f_Y(y) = F_Y'(y)$.

Example: $Y = X^2$ gives $F_Y(y) = P(-\sqrt{y} \le X \le \sqrt{y}) = F_X(\sqrt{y}) - F_X(-\sqrt{y})$ for $y \ge 0$.

**The method of transformations**, Theorem 4.1 (when $g$ is strictly monotonic and differentiable):
$$f_Y(y) = \begin{cases} \dfrac{f_X(x_1)}{|g'(x_1)|}, & \text{where } g(x_1) = y \\ 0 & \text{if } g(x) = y \text{ has no solution} \end{cases}$$

On Ugeseddel 6 it is stated as **Theorem 4.1′**: if $g$ is strictly monotonic with inverse $h$, then

$$f_Y(y) = \begin{cases} |h'(y)|\, f_X(h(y)) & y \in R_Y \\ 0 & \text{otherwise.} \end{cases}$$

This is the same as $f_X(x_1)\left|\frac{dx_1}{dy}\right|$, because $\frac{dx_1}{dy} = \frac{1}{g'(x_1)}$. With $f_X(x_1)/|g'(x_1)|$ you differentiate the original $g$, and the computation is often shorter.

**The method in seven steps** (Kiderlen's review slides, "Transformationssætning"). The page Transformation Y = g(X) uses the same numbers:

1. Find $R_X$.
2. Check that $g$ is differentiable and strictly increasing or strictly decreasing on $R_X$ (the sign of $g'$).
3. Find $R_Y = \{g(x) : x \in R_X\}$. When $g$ is monotone, the ends of $R_X$ give the ends of $R_Y$.
4. Find the inverse function $h$: set $y = g(x)$, and isolate $x$.
5. Compute $h'(y)$.
6. Insert in $f_Y(y) = |h'(y)|\, f_X(h(y))$ for $y \in R_Y$, and write "0 otherwise". Useful rules: $(e^a)^b = e^{ab}$, $e^a e^b = e^{a+b}$ and $e^{a\ln b} = b^a$.
7. Check: $f_Y(y) \ge 0$ and $\int_{R_Y} f_Y(y)\,dy = 1$.

If step 2 fails, do it by hand with the CDF method: $F_Y(y) = P(g(X) \le y)$ and $f_Y(y) = F_Y'(y)$. Remember the chain rule.

Example (Afleveringsopgave 7): $f_X(x) = 3x^2$ on $(0, 1)$ and $Y = -\frac{1}{2}\ln X$. Then $g'(x) = -\frac{1}{2x} < 0$, $R_Y = (0, \infty)$, $h(y) = e^{-2y}$ and $|h'(y)| = 2e^{-2y}$. So $f_Y(y) = 2e^{-2y} \cdot 3(e^{-2y})^2 = 6e^{-6y}$ for $y > 0$, and $Y \sim \text{Exponential}(6)$.

If $g$ is not monotonic (e.g. $Y = X^2$ or $Y = |X|$ on an interval around 0), use **the CDF method** above. Theorem 4.2 (adding $\frac{f_X(x_i)}{|g'(x_i)|}$ over monotonic pieces) is not in the syllabus. If $R_X$ is not symmetric, e.g. $X$ on $(-1, 2)$ and $Y = X^2$, the event changes with $y$: $F_Y(y) = F_X(\sqrt{y}) - F_X(-\sqrt{y})$ for $0 < y < 1$, but $F_Y(y) = F_X(\sqrt{y})$ for $1 < y < 4$, because all of $(-1, 0]$ is included.

## Uniform distribution {#uniform}

*[IPSR] 4.2.1 Uniform distribution.*

$X \sim \text{Uniform}(a, b)$:

| | |
|---|---|
| PDF | $f_X(x) = \frac{1}{b-a}$ for $a < x < b$ |
| CDF | $F_X(x) = \frac{x-a}{b-a}$ for $a \le x \le b$ |
| $E[X]$ | $\frac{a+b}{2}$ |
| $\operatorname{Var}(X)$ | $\frac{(b-a)^2}{12}$ |
| R | `punif(x, a, b)`, `qunif(q, a, b)` |

The probability of a subinterval is its length divided by $b - a$.

## Exponential distribution {#eksponential}

*[IPSR] 4.2.2 Exponential distribution.*

$X \sim \text{Exponential}(\lambda)$, $\lambda > 0$ is a rate:

| | |
|---|---|
| PDF | $f_X(x) = \lambda e^{-\lambda x}$ for $x > 0$ |
| CDF | $F_X(x) = 1 - e^{-\lambda x}$ for $x \ge 0$, and $0$ for $x < 0$ |
| Tail | $P(X > x) = e^{-\lambda x}$ |
| $E[X]$ | $\frac{1}{\lambda}$ |
| $\operatorname{Var}(X)$ | $\frac{1}{\lambda^2}$ |
| R | `pexp(x, rate = lambda)` |

**Memoryless property**: $P(X > s + t \mid X > s) = P(X > t)$. The only continuous distribution with this property.

Relation to Poisson: if the number of arrivals per time unit is Poisson$(\lambda)$, the waiting time between arrivals is Exponential$(\lambda)$.

**Find $\lambda$ from the problem text:**

| The problem says | $\lambda$ |
|---|---|
| Average waiting time $w$ | $\frac{1}{w}$ |
| $A$ events on average in a period $S$ | $\frac{A}{S}$ |
| $P(X > t) = q$ | $-\frac{\ln(q)}{t}$, from $e^{-\lambda t} = q$ |
| The median is $m$ | $\frac{\ln(2)}{m}$ |

Pitfall: if it says "mean waiting time 5 minutes", then $\lambda = 1/5$, not 5.

## Normal distribution {#normal}

*[IPSR] 4.2.3 Normal (Gaussian) distribution.*

$X \sim N(\mu, \sigma^2)$. [IPSR] writes the **variance** $\sigma^2 = \operatorname{Var}(X)$ as the parameter. The standard deviation is $\sigma = \sqrt{\sigma^2}$, and it is the one in the denominator when you standardize.

| | |
|---|---|
| PDF | $f_X(x) = \frac{1}{\sigma\sqrt{2\pi}} e^{-\frac{(x-\mu)^2}{2\sigma^2}}$ |
| CDF | $F_X(x) = \Phi\left(\frac{x-\mu}{\sigma}\right)$ |
| $E[X]$ | $\mu$ |
| $\operatorname{Var}(X)$ | $\sigma^2$ |
| R | `pnorm(x, mean = mu, sd = sigma)` (sd, not variance) |

**Standardization**: $Z = \frac{X - \mu}{\sigma} \sim N(0, 1)$.

- $\Phi(-z) = 1 - \Phi(z)$
- $P(a < X < b) = \Phi\left(\frac{b-\mu}{\sigma}\right) - \Phi\left(\frac{a-\mu}{\sigma}\right)$
- Quantile: $x_q = \mu + \sigma\,\Phi^{-1}(q)$, in R `qnorm(q, mu, sigma)`

Linear transformation: $aX + b \sim N(a\mu + b, a^2\sigma^2)$. The sum of independent normal variables is normal.

Rule of thumb: about 68 %, 95 % and 99.7 % lie within 1, 2 and 3 standard deviations of $\mu$. Important quantiles: $\Phi^{-1}(0.95) = 1.645$ and $\Phi^{-1}(0.975) = 1.96$.

## Gamma distribution {#gamma}

*[IPSR] 4.2.4 Gamma distribution.*

$X \sim \text{Gamma}(\alpha, \lambda)$ with shape $\alpha > 0$ and rate $\lambda > 0$:

| | |
|---|---|
| PDF | $f_X(x) = \frac{\lambda^\alpha x^{\alpha-1} e^{-\lambda x}}{\Gamma(\alpha)}$ for $x > 0$ |
| $E[X]$ | $\frac{\alpha}{\lambda}$ |
| $\operatorname{Var}(X)$ | $\frac{\alpha}{\lambda^2}$ |
| R | `pgamma(x, shape = alpha, rate = lambda)` |

The gamma function: $\Gamma(\alpha) = \int_0^\infty x^{\alpha-1}e^{-x}\,dx$, with $\Gamma(n) = (n-1)!$, $\Gamma(\alpha + 1) = \alpha\Gamma(\alpha)$ and $\Gamma(\tfrac12) = \sqrt{\pi}$.

- $\text{Gamma}(1, \lambda) = \text{Exponential}(\lambda)$
- Find $\lambda$: the average waiting time $w$ for event number $\alpha$ gives $\lambda = \frac{\alpha}{w}$. The average time $w$ between events gives $\lambda = \frac{1}{w}$.
- The sum of $n$ independent Exponential$(\lambda)$ is Gamma$(n, \lambda)$ (Erlang). The waiting time until the $n$th arrival in a Poisson process.
- Integer $\alpha = n$: $P(X > x) = \sum_{k=0}^{n-1} e^{-\lambda x}\frac{(\lambda x)^k}{k!}$

Pitfall: R's `dgamma` also has a `scale` parameter ($= 1/\lambda$). Always write `rate =` explicitly.

## The Γ function {#gamma-funktion}

*Ugeseddel 7, The Γ function.*

$$\Gamma(\alpha) = \int_0^\infty x^{\alpha - 1} e^{-x}\,dx, \qquad \alpha > 0.$$

- $\Gamma(\alpha + 1) = \alpha\,\Gamma(\alpha)$ (integration by parts)
- $\Gamma(n) = (n - 1)!$ for $n = 1, 2, \ldots$, and $\Gamma(\tfrac12) = \sqrt{\pi}$
- For $X \sim \text{Exponential}(\lambda)$, $E[X^n] = \dfrac{n!}{\lambda^n}$, e.g. $E[X^2] = 2/\lambda^2$ and $E[X^4] = 24/\lambda^4$

Trick: an integral of the form $\int_0^\infty x^{\alpha-1} e^{-\lambda x}\,dx = \dfrac{\Gamma(\alpha)}{\lambda^\alpha}$, because the Gamma PDF integrates to 1.

## Median {#median}

*Ugeseddel 4 and 7, Median.*

$m$ is a median of $X$ if

$$P(X \ge m) \ge \tfrac12 \quad \text{and} \quad P(X \le m) \ge \tfrac12.$$

- Continuous $X$: solve $F_X(m) = \tfrac12$. E.g. $X \sim \text{Exponential}(\lambda)$ gives $m = \ln 2/\lambda$.
- Discrete $X$: the median can be **non-unique**. E.g. all $m \in [1, 2]$ are medians of $X \sim \text{Geometric}(\tfrac12)$, because $P(X \le 1) = \tfrac12$ and $P(X \ge 2) = \tfrac12$.

## R: continuous distributions {#r-kontinuert}

*[IPSR] 4.2 Special continuous distributions.*

| [IPSR] | $F_X(x) = P(X \le x)$ | Quantile $x_q$ |
|---|---|---|
| $\text{Uniform}(a, b)$ | `punif(x, a, b)` | `qunif(q, a, b)` |
| $\text{Exponential}(\lambda)$ | `pexp(x, rate = lambda)` | `qexp(q, rate = lambda)` |
| $N(\mu, \sigma^2)$ | `pnorm(x, mu, sqrt(sigma2))` | `qnorm(q, mu, sqrt(sigma2))` |
| $\text{Gamma}(\alpha, \lambda)$ | `pgamma(x, alpha, rate = lambda)` | `qgamma(q, alpha, rate = lambda)` |

Variable with a given PDF: `f <- function(x) 3 * x^2`, then `integrate(f, 0, 1)$value`. Expected value: `integrate(function(x) x * f(x), 0, 1)$value`.

Quantile numerically: `uniroot(function(x) integrate(f, 0, x)$value - 0.5, c(0, 1))$root`.
