# Chapter 8: Statistical inference

## Estimators: bias, variance and MSE {#estimator}

*[IPSR] 8.2.1 Evaluating estimators, 8.2.2 Point estimators for mean and variance.*

An estimator $\hat\Theta$ of $\theta$ is a function of the sample $X_1, \ldots, X_n$.

| Concept | Formula |
|---|---|
| Bias | $B(\hat\Theta) = E[\hat\Theta] - \theta$. Unbiased if $B = 0$ for all $\theta$ |
| Mean squared error | $\operatorname{MSE}(\hat\Theta) = E[(\hat\Theta - \theta)^2] = \operatorname{Var}(\hat\Theta) + B(\hat\Theta)^2$ |
| Consistent | $\hat\Theta_n \to \theta$ in probability (Ugeseddel 10). Sufficient: $\operatorname{MSE} \to 0$ |

For a linear estimator $\hat\Theta = \sum a_i X_i$ with independent, identically distributed $X_i$:

$$E[\hat\Theta] = \Big(\sum a_i\Big) E[X_1], \qquad \operatorname{Var}(\hat\Theta) = \Big(\sum a_i^2\Big) \operatorname{Var}(X_1).$$

- $\bar X$ is unbiased for $\mu$ with $\operatorname{Var}(\bar X) = \sigma^2/n$.
- $S^2 = \frac{1}{n-1}\sum (X_i - \bar X)^2$ is unbiased for $\sigma^2$. With $\frac1n$ instead it is biased.
- Comparing two estimators: the smallest MSE is best. If both are unbiased, it is the one with the smallest variance.

## Maximum likelihood (MLE) {#mle}

*[IPSR] 8.2.3 Maximum likelihood estimation.*

1. Likelihood: $L(\theta) = \prod_{i=1}^n f(x_i; \theta)$ (PMF or PDF).
2. Log-likelihood: $\ell(\theta) = \sum_{i=1}^n \ln f(x_i; \theta)$.
3. Solve $\ell'(\theta) = 0$, and check that it is a maximum.

| Model | MLE |
|---|---|
| $\text{Bernoulli}(p)$ | $\hat p = \bar x$ |
| $\text{Binomial}(m, p)$, $m$ known | $\hat p = \bar x / m$ |
| $\text{Poisson}(\lambda)$ | $\hat\lambda = \bar x$ |
| $\text{Geometric}(p)$ | $\hat p = 1/\bar x$ |
| $\text{Exponential}(\lambda)$ | $\hat\lambda = 1/\bar x$ |
| $N(\mu, \sigma^2)$ | $\hat\mu = \bar x$, $\hat\sigma^2 = \frac1n\sum (x_i - \bar x)^2$ (biased) |
| $\text{Uniform}(0, \theta)$ | $\hat\theta = \max x_i$ (not by differentiation) |

Example (Sommer 2024): $f(x; \theta) = (\theta + 1)x^\theta$ on $[0, 1]$ and one observation $x = 0.91$ give $\ell'(\theta) = \frac{1}{\theta + 1} + \ln x = 0$, so $\hat\theta = -\frac{1}{\ln 0.91} - 1 \approx 9.603$.

## Confidence intervals {#konfidensinterval}

*[IPSR] 8.3.2 Finding interval estimators, 8.3.3 Confidence intervals for normal samples.*

| Model | $(1 - \alpha)$ confidence interval for $\mu$ |
|---|---|
| $N(\mu, \sigma^2)$, known $\sigma^2$ | $\bar X \pm z_{\alpha/2}\,\frac{\sigma}{\sqrt n}$ |
| $N(\mu, \sigma^2)$, unknown $\sigma^2$ | $\bar X \pm t_{\alpha/2,\,n-1}\,\frac{S}{\sqrt n}$ |
| Large sample, any distribution | $\bar X \pm z_{\alpha/2}\,\frac{S}{\sqrt n}$ (CLT) |
| Proportion $p$ | $\hat p \pm z_{\alpha/2}\sqrt{\frac{\hat p(1 - \hat p)}{n}}$ |

$z_{\alpha/2} = \Phi^{-1}(1 - \alpha/2)$, e.g. $z_{0.025} = 1.96$, and $t_{\alpha/2, n-1}$ is the quantile of the $t$ distribution with $n - 1$ degrees of freedom. In R: `qnorm(1 - alpha/2)` and `qt(1 - alpha/2, df = n - 1)`.

**Interval for the variance $\sigma^2$** (normal data, $\mu$ unknown). The pivotal quantity is $Q = \frac{(n-1)S^2}{\sigma^2} \sim \chi^2(n - 1)$ ([IPSR] Theorem 8.3), and

$$\left[\frac{(n-1)S^2}{\chi^2_{\alpha/2,\,n-1}},\ \frac{(n-1)S^2}{\chi^2_{1-\alpha/2,\,n-1}}\right].$$

$\chi^2_{p,\,n-1}$ has area $p$ to the **right**, so the large quantile is in the left limit. In R: `(n - 1) * s2 / qchisq(c(1 - alpha/2, alpha/2), df = n - 1)`. The interval for $\sigma$ is found by taking the square root of both limits. It is not symmetric about $s^2$, because the $\chi^2$ distribution is skewed.

**What a confidence interval means**: the interval is random, the parameter is fixed. If the interval is made in the same way in many repeated experiments, about $(1 - \alpha) \cdot 100\,\%$ of the intervals contain the true parameter. It does not mean that $\mu$ lies in this particular interval with probability 95 %.

## Pivot and the pivotal method {#pivot}

*[IPSR] 8.3.2 Finding interval estimators.*

A **pivot** $Q = Q(X_1, \dots, X_n, \theta)$ is a random variable that

1. is a function of the data $X_1, \dots, X_n$ and the unknown parameter $\theta$, but not of other unknown parameters, and
2. has a distribution that does not depend on $\theta$ (or other unknown parameters).

**The pivotal method** in three steps: find a pivot $Q$; find $q_l, q_h$ with $P(q_l \le Q \le q_h) = 1 - \alpha$; rewrite the inequality as $P(\hat\Theta_l \le \theta \le \hat\Theta_h) = 1 - \alpha$.

| Model | Pivot | Confidence interval for $\theta$ |
|---|---|---|
| $N(a\theta, b\theta^2)$ | $Q = \frac{\bar X - a\theta}{\theta\sqrt{b/n}} = \frac{c\bar X}{\theta} - k \sim N(0, 1)$, $c = \sqrt{n/b}$, $k = ac$ | $\left[\frac{c}{k + z_{\alpha/2}}\bar X,\ \frac{c}{k - z_{\alpha/2}}\bar X\right]$, when $k > z_{\alpha/2}$ |
| $N(a\theta, \sigma^2)$, known $\sigma^2$ | $Q = \frac{\bar X - a\theta}{\sigma/\sqrt n} \sim N(0, 1)$ | $\frac{1}{a}\left[\bar X - z_{\alpha/2}\frac{\sigma}{\sqrt n},\ \bar X + z_{\alpha/2}\frac{\sigma}{\sqrt n}\right]$ for $a > 0$ |
| Exponential$(\theta)$ | $Q = \theta(X_1 + \dots + X_n) \sim \text{Gamma}(n, 1)$ | $\left[\frac{\gamma_{1-\alpha/2,\,n}}{X_1 + \dots + X_n},\ \frac{\gamma_{\alpha/2,\,n}}{X_1 + \dots + X_n}\right]$ |

Example (Vinter 2024/25 Opg 5): $X_i \sim N(4\theta, \theta^2)$, $n = 9$ gives $\bar X \sim N(4\theta, \theta^2/9)$ and $Q = \frac{3\bar X}{\theta} - 12 \sim N(0, 1)$. From $12 - z_{0.025} \le \frac{3\bar X}{\theta} \le 12 + z_{0.025}$ the interval is $\left[\frac{3}{12 + z_{0.025}}\bar X,\ \frac{3}{12 - z_{0.025}}\bar X\right]$. Careful: when you take the reciprocal of positive numbers, the inequalities turn around.

**Test with the interval**: $H_0: \theta = \theta_0$ against $H_1: \theta \ne \theta_0$ is rejected at level $\alpha$ exactly when $\theta_0$ lies outside the $(1 - \alpha)$ interval.

## Hypothesis test for the mean {#hypotesetest}

*[IPSR] 8.4.2 General setting and definitions, 8.4.3 Hypothesis testing for the mean.*

1. Statistical model, e.g. $X_1, \ldots, X_n$ independent $N(\mu, \sigma^2)$ with unknown $\sigma^2$.
2. Hypotheses $H_0: \mu = \mu_0$ and $H_1: \mu \ne \mu_0$ (or $>$, $<$).
3. Test statistic $W = \frac{\bar X - \mu_0}{S/\sqrt n}$, which under $H_0$ is $t(n - 1)$ (normal, unknown variance) or $N(0, 1)$ (known variance or large $n$).
4. Acceptance region at level $\alpha$:

| $H_1$ | Accept $H_0$ if |
|---|---|
| $\mu \ne \mu_0$ | $\lvert W \rvert \le z_{\alpha/2}$ (or $t_{\alpha/2,\,n-1}$) |
| $\mu > \mu_0$ | $W \le z_\alpha$ |
| $\mu < \mu_0$ | $W \ge -z_\alpha$ |

5. Conclusion in words, e.g. "$H_0$ cannot be rejected at level 5 %".

How the acceptance region is found (from the board, one-sided test with $H_0: \mu \le \mu_0$ and known variance): choose $A = (-\infty, c]$ so that $P(W > c) \le \alpha$ under $H_0$:

$$1 - \Phi(c) \le \alpha \iff \Phi(c) \ge 1 - \alpha \iff c \ge \Phi^{-1}(1 - \alpha) = z_\alpha, \qquad A = (-\infty, z_\alpha], \qquad \text{accept } H_0 \iff W \le z_\alpha.$$

Rules of thumb (from the board):

| Situation | Use |
|---|---|
| Normal, **known** $\sigma^2$ | quantiles in $N(0, 1)$, i.e. $z$ |
| Asymptotic ($n > 50$) | quantiles in $N(0, 1)$, i.e. $z$ |
| Normal, **unknown** $\sigma^2$ | quantiles in $t(n - 1)$, i.e. $t$ |
| **Two-sided** test | $z_{\alpha/2}$ or $t_{\alpha/2,\,n-1}$ |
| **One-sided** test | $z_\alpha$ or $t_{\alpha,\,n-1}$ |

**The significance level** $\alpha$ is the probability of rejecting $H_0$ when $H_0$ is true (type I error). A two-sided test at level $\alpha$ accepts $H_0$ exactly when $\mu_0$ lies in the $(1 - \alpha)$ confidence interval.

Proportion: $W = \frac{\hat p - p_0}{\sqrt{p_0(1 - p_0)/n}} \approx N(0, 1)$ under $H_0: p = p_0$.

## P-value {#p-vaerdi}

*[IPSR] 8.4.4 P-values.*

The P-value is the probability under $H_0$ of getting a test statistic at least as extreme as the observed one:

$$\text{two-sided: } p = 2P(|W| \ge |w|), \qquad H_1: \mu > \mu_0: \ p = P(W \ge w).$$

Reject $H_0$ at level $\alpha$ exactly when $p < \alpha$.

Pitfall (multiple choice): the P-value is **not** the probability that $H_0$ is true.

## Test with a critical value: type I and II errors and power {#kritisk-vaerdi}

*[IPSR] 8.4.2 General setting and definitions (Example 8.23).*

A test is a rule: accept $H_0$ if the test statistic $T$ lies in the acceptance region, e.g. $T \le c$. The number $c$ is the critical value.

| | $H_0$ is true | $H_1$ is true |
|---|---|---|
| The test accepts $H_0$ | Correct | **Type II error**, probability $\beta$ |
| The test rejects $H_0$ | **Type I error**, probability $\alpha$ | Correct, probability $1 - \beta$ (the power) |

For the test "accept $H_0$ if $T \le c$":

$$\alpha = P(\text{type I error}) = P(T > c \mid H_0), \qquad \beta = P(\text{type II error}) = P(T \le c \mid H_1), \qquad \text{power} = 1 - \beta = P(T > c \mid H_1).$$

Method:

1. Find the distribution of $T$ under $H_0$ and under $H_1$.
2. Write $\alpha = P(T > c \mid H_0)$ as a formula in $c$, set it equal to the desired level, and solve for $c$.
3. Compare the observed value with $c$: if it lies in the rejection region, $H_0$ is rejected.
4. The power is computed with the distribution under $H_1$ and the $c$ found.

| Test statistic | $P(T > c)$ | $c$ at level $\alpha$ | R |
|---|---|---|---|
| $X \sim \text{Exponential}(\lambda)$ | $e^{-\lambda c}$ | $-\dfrac{\ln \alpha}{\lambda}$ | `qexp(1 - alpha, lambda)` |
| $\bar X \sim N(\mu, \sigma^2/n)$ | $1 - \Phi\!\left(\dfrac{c - \mu}{\sigma/\sqrt n}\right)$ | $\mu_0 + z_\alpha \dfrac{\sigma}{\sqrt n}$ | `qnorm(1 - alpha, mu0, sigma/sqrt(n))` |
| $X \sim \chi^2(k)$ | $1 - F_{\chi^2(k)}(c)$ | $\chi^2_{\alpha,\,k}$ | `qchisq(1 - alpha, k)` |
| $X$ with PDF $f$ on $(a, b)$ | $\int_c^b f(x)\,dx$ | Solve the equation | `uniroot` |

There is a trade-off between $\alpha$ and $\beta$: if $c$ is made larger, $\alpha$ becomes smaller, but $\beta$ larger. If $H_1$ is composite (e.g. $\lambda < 2$), $\beta$ depends on the true value of the parameter, and the power can only be computed for one value at a time.

## Simple linear regression {#regression}

*[IPSR] 8.5.1 Simple linear regression model, 8.5.2 The first method for finding β₀ and β₁, 8.5.3 The method of least squares.*

Model for the data pairs $(x_1, y_1), \ldots, (x_n, y_n)$:

$$Y_i = \beta_0 + \beta_1 x_i + \varepsilon_i, \qquad \varepsilon_1, \ldots, \varepsilon_n \text{ independent } N(0, \sigma^2).$$

$\beta_0$ is the intercept and $\beta_1$ the slope. The $x_i$ are fixed numbers, and $Y_i \sim N(\beta_0 + \beta_1 x_i, \sigma^2)$ are independent.

The estimates (least squares, and the same as the maximum likelihood estimates):

$$\hat\beta_1 = \frac{s_{xy}}{s_{xx}}, \qquad \hat\beta_0 = \bar y - \hat\beta_1 \bar x,$$

$$s_{xx} = \sum_{i=1}^{n} (x_i - \bar x)^2, \qquad s_{xy} = \sum_{i=1}^{n} (x_i - \bar x)(y_i - \bar y), \qquad s_{yy} = \sum_{i=1}^{n} (y_i - \bar y)^2.$$

| Concept | Formula |
|---|---|
| The regression line | $\hat y = \hat\beta_0 + \hat\beta_1 x$ |
| Prediction for a given $x$ | Insert $x$ into the line |
| Fitted value | $\hat y_i = \hat\beta_0 + \hat\beta_1 x_i$ |
| Residual | $e_i = y_i - \hat y_i$, and $\sum e_i = 0$ |
| The slope in words | When $x$ increases by 1, $\hat y$ increases by $\hat\beta_1$ |

Why least squares = maximum likelihood: the log-likelihood is

$$\ell(\beta_0, \beta_1) = -\frac{n}{2}\ln(2\pi\sigma^2) - \frac{1}{2\sigma^2}\sum_{i=1}^{n} (y_i - \beta_0 - \beta_1 x_i)^2,$$

which is largest when the sum of squares $\sum (y_i - \beta_0 - \beta_1 x_i)^2$ is smallest.

**In R, as on the board.** Divide both $s_{xy}$ and $s_{xx}$ by $n - 1$: then $\hat\beta_1$ is the sample covariance over the sample variance.

| Quantity | Mathematics | R |
|---|---|---|
| Sample variance of $x$ | $\frac{1}{n-1}\sum (x_i - \bar x)^2 = \frac{s_{xx}}{n - 1}$ | `var(x)` |
| Sample covariance | $\frac{1}{n-1}\sum (x_i - \bar x)(y_i - \bar y) = \frac{s_{xy}}{n - 1}$ | `cov(x, y)` |
| Sample correlation | $r = \frac{s_{xy}}{\sqrt{s_{xx}\, s_{yy}}}$ | `cor(x, y)` |

```
h_beta1 = cov(x, y) / var(x)
h_beta0 = mean(y) - h_beta1 * mean(x)
```

Note: `var(x)` in R is the **sample variance** of the data, not the theoretical variance $\text{Var}(X)$ of the random variable. `lm(y ~ x)` gives the same $\hat\beta_0$ (Intercept) and $\hat\beta_1$ (x).

## The slope and the intercept as estimators {#regression-estimator}

*[IPSR] chapter 8, Problems 23 and 24 (end of chapter problems).*

Because $\sum (x_i - \bar x) = 0$, $\hat\beta_1 = \frac{1}{s_{xx}} \sum (x_i - \bar x) Y_i$ is a linear combination of independent normal variables. Therefore:

| Estimator | Expected value | Variance = MSE | Distribution |
|---|---|---|---|
| $\hat\beta_1$ | $\beta_1$ (unbiased) | $\dfrac{\sigma^2}{s_{xx}}$ | $N\!\left(\beta_1, \dfrac{\sigma^2}{s_{xx}}\right)$ |
| $\hat\beta_0$ | $\beta_0$ (unbiased) | $\sigma^2\left(\dfrac{1}{n} + \dfrac{\bar x^2}{s_{xx}}\right) = \dfrac{\sigma^2 \sum x_i^2}{n\, s_{xx}}$ | Normal |

The derivation for the slope:

$$E[\hat\beta_1] = \frac{1}{s_{xx}} \sum (x_i - \bar x)(\beta_0 + \beta_1 x_i) = \beta_1, \qquad \text{Var}(\hat\beta_1) = \frac{1}{s_{xx}^2} \sum (x_i - \bar x)^2 \sigma^2 = \frac{\sigma^2}{s_{xx}}.$$

The bias is 0, so $\operatorname{MSE}(\hat\beta_1) = \text{Var}(\hat\beta_1) + B(\hat\beta_1)^2 = \sigma^2 / s_{xx}$. The more spread out the $x$ values are (large $s_{xx}$), the more precise the slope is.

## Properties of the regression estimators (Sætning D) {#saetning-d}

*Ugeseddel 12, Sætning D.*

In the simple linear regression model, the maximum likelihood estimators $\hat\beta_1$ and $\hat\beta_0$ have these properties:

- $\hat\beta_1$ is normal, unbiased for $\beta_1$, and has variance $\displaystyle \text{Var}(\hat\beta_1) = \frac{\sigma^2}{\sum_{i=1}^n (x_i - \bar x)^2}$.
- $\hat\beta_0$ is normal, unbiased for $\beta_0$, and has variance $\displaystyle \text{Var}(\hat\beta_0) = \frac{\sum_{i=1}^n x_i^2}{n \sum_{i=1}^n (x_i - \bar x)^2}\,\sigma^2$.

It sums up [IPSR] chapter 8, Problems 23 and 24, and may be used to solve problems. Since both are unbiased, the MSE equals the variance.

## Coefficient of determination {#r2}

*[IPSR] 8.5.2 Coefficient of determination (R-squared).*

$$r^2 = \frac{s_{xy}^2}{s_{xx}\, s_{yy}}, \qquad 0 \le r^2 \le 1.$$

$r^2$ is the proportion of the variation in $y$ that the linear relationship with $x$ explains. Close to 1: the points lie close to the line, and the model fits well. Close to 0: $x$ explains almost none of the variation in $y$.

$r^2$ is the square of the sample correlation coefficient between $x$ and $y$. In R: `cor(x, y)^2` (or `summary(lm(y ~ x))$r.squared`).

Four examples from the lecture (R script "8_32 coeff of var"), all with `x = -20:20`:

| Data | $r^2$ | Conclusion |
|---|---|---|
| `Y = 3 - 2*x` | 1 | Perfect fit |
| `Y = rnorm(41, x, 5)` | about 0.8 | The linear model is OK |
| `Y = runif(41, -40, 40)` | about 0 | No relationship: do not use the linear model |
| `Y = 20 - x^2` | about 0 | Bad: the data have structure, but it is not linear |

So $r^2 \approx 0$ does not mean that $y$ is unrelated to $x$, only that the relationship is not linear. Plot the data with `plot(x, Y)`.
