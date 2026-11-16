# Multiple choice

Not from [IPSR]. Help for the problems "List without arguments all correct statements among the 10 below".

## How to read the multiple choice check {#mc-tjek}

Each statement gets one of these verdicts:

| Verdict | Means |
|---|---|
| Certainly true | Computed exactly, or simulated so precisely that the whole uncertainty interval lies within the tolerance |
| Certainly false | Exactly wrong, or the whole uncertainty interval lies outside the tolerance |
| Uncertain | The simulation cannot decide it. Compute it exactly by hand |
| True for all values tried | Holds for the parameter values tried. It is **not** a proof |
| Cannot be checked | E.g. the joint distribution of two variables is not given |

- **Exact first.** Discrete variables are enumerated (the joint PMF is set up), polynomials are computed with moments, products of functions of independent variables are factorized ($E[f(X)g(Y)] = E[f(X)]E[g(Y)]$, Ugeseddel 8), linear combinations of normal variables are normal, and one or two continuous variables are integrated numerically.
- **Simulation only as a last resort.** The uncertainty is found by splitting the simulation into 100 batches. The verdict uses $\pm 4$ standard errors, because there are 10 statements: with $\pm 2$ one of them would often be wrong by chance.
- **The tolerance** depends on how the number is written. $0.57$ is rounded to two decimals, so differences below $0.005$ count as equality. $2/3$ and $e^{-3}$ are exact.
- Simulation can never show that two numbers are exactly equal, or tell $<$ from $\le$. Therefore such statements are "uncertain" if there is no exact method.
- **Independence must be written** in the scenario. If X and Z are not declared independent, nothing that requires their joint distribution is checked.

## Multiple choice: typical traps {#mc-faelder}

| Statement | Right or wrong |
|---|---|
| $X_1, \ldots, X_k$ independent $N(0, 1)$ ⇒ $X_1^2 + \dots + X_k^2 \sim \chi^2(k)$ | Right. Only **standard** normal: $\left(\frac{X - \mu}{\sigma}\right)^2 \sim \chi^2(1)$, not $X^2$ |
| $\frac{\bar X - \mu}{S/\sqrt n} \sim t(n - 1)$ for normal data | Right. With known $\sigma$ instead of $S$ it is $N(0, 1)$ |
| $aX + bY + c$ for independent normal variables | $N(a\mu_X + b\mu_Y + c,\ a^2\sigma_X^2 + b^2\sigma_Y^2)$. The sign of $b$ disappears in the variance: $\operatorname{Var}(X - Y) = \operatorname{Var}(X) + \operatorname{Var}(Y)$ |
| Poisson$(\lambda_1)$ + Poisson$(\lambda_2)$ independent | Poisson$(\lambda_1 + \lambda_2)$. But $Y - X$ is **not** Poisson (it can be negative), and $2X$ is not Poisson |
| $P(A \cup B) = P(A)P(B)$ | Wrong. For independent events $P(A \cup B) = P(A) + P(B) - P(A)P(B)$ |
| $\operatorname{Cov}(X + 2, Y + 3)$ | $= \operatorname{Cov}(X, Y)$. Constants give no extra terms, and $\operatorname{Cov}(X, 3) = 0$ |
| $\operatorname{Var}(aX + b)$ | $= a^2 \operatorname{Var}(X)$. The constant $b$ disappears, and $a$ is squared |
| $\operatorname{Cov}(X, Y) = 0$ ⇒ independent | Wrong. The converse holds: independent ⇒ $\operatorname{Cov} = 0$ |
| $E[f(X)g(Y)] = E[f(X)]E[g(Y)]$ | Right when $X$ and $Y$ are independent (Ugeseddel 8). But $E\left[\frac{f(X)}{g(Y)}\right] \ne \frac{E[f(X)]}{E[g(Y)]}$ |
| The 95 % confidence interval contains $\mu$ with probability 95 % | Wrongly phrased. The interval is random, $\mu$ is fixed: 95 % of the intervals made this way contain $\mu$ |
| The P-value is the probability that $H_0$ is true | Wrong. It is the probability under $H_0$ of a result at least as extreme as the observed one |
| Significance level $\alpha$ | The probability of a type I error: rejecting $H_0$ when $H_0$ is true. Type II error: accepting $H_0$ when $H_1$ is true |
| $S^2 = \frac{1}{n-1}\sum (X_i - \bar X)^2$ | Unbiased for $\sigma^2$, but **not** the MLE. The MLE for the normal distribution uses $\frac1n$ and is biased |
| Memoryless property | Holds for Exponential ($P(X > s + t \mid X > s) = P(X > t)$) and Geometric, not for Poisson |
| The median of a discrete variable | Can be non-unique (Ugeseddel 4 and 7) |
