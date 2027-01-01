# Multiple choice

Not from [IPSR]. Help for the problems "List without arguments all correct statements among the 10 below".

## From the text to a claim {#mc-oversaet}

How the words in a statement are written on the page Multiple choice check. Write the scenario first (the variables, their distributions and `independent: X, Y`), then one claim per statement.

**Correlation and independence**

| Text in the problem | Write | Rule |
|---|---|---|
| X og Y er negativt korrelerede (negatively correlated) | `Cov(X, Y) < 0` | Same sign as the correlation, because $\rho = \frac{\operatorname{Cov}(X, Y)}{\sigma_X \sigma_Y}$ and $\sigma_X \sigma_Y > 0$ |
| X og Y er positivt korrelerede (positively correlated) | `Cov(X, Y) > 0` | Same sign as the correlation |
| X og Y er ukorrelerede (uncorrelated) | `Cov(X, Y) == 0` | Not the same as independent |
| korrelationen er 1 (the correlation is 1) | `cor(X, Y) == 1` | Use cor only when the statement names a number. $\lvert\rho\rvert = 1$ means $Y = aX + b$ |
| X og Y er uafhængige (independent) | `independent(X, Y)` | Independent ⇒ $\operatorname{Cov} = 0$, but not the other way |

**Distributions**

| Text in the problem | Write | Rule |
|---|---|---|
| X og Y har samme fordeling (same distribution) | `same(X, Y)` | Not the same as $X = Y$ |
| $P(X = Y) = 1$ | `P(X == Y) == 1` | The variables are equal, not only their distributions |
| X er kontinuert / diskret (continuous / discrete) | `continuous(X)` / `discrete(X)` | |
| værdimængden er {0, 1, 2} / (0, ∞) (the range) | `R(X) == {0, 1, 2}` / `R(X) == (0, Inf)` | Geometric starts at 1, Poisson at 0 |
| X + Y er Poisson(4) | `X + Y ~ Poisson(4)` | Requires independence |
| X er glemsom (memoryless) | `P(X > 3 \| X > 1) == P(X > 2)` | Tries only one pair of numbers. False rejects the property, but true does not prove it. Only Geometric and Exponential are memoryless |

**Probabilities and numbers**

| Text in the problem | Write | Rule |
|---|---|---|
| højst / mindst / mere end / mindre end 3 (at most / at least / more than / less than) | `P(X <= 3)` / `P(X >= 3)` / `P(X > 3)` / `P(X < 3)` | |
| mellem 1 og 2 (between 1 and 2) | `P(1 <= X and X <= 2)` | The double inequality `1 <= X <= 2` cannot be read |
| X = 0 eller Y = 0 (or) | `P(X == 0 or Y == 0)` | |
| P(X > 1 givet Y = 0) (given) | `P(X > 1 \| Y == 0)` | `\|` means "given" |
| X er lige (X is even) | `P(X %% 2 == 0)` | |
| standardafvigelsen er 2 (the standard deviation) | `sd(X) == 2` | $N(\mu, \sigma^2)$ uses the variance |
| medianen / 0.9-fraktilen (the median / the 0.9 quantile) | `median(X)` / `quantile(X, 0.9)` | |
| gennemsnittet er med stor sandsynlighed > 2, når n er stor (the mean, for large n) | scenario: `parameter n large`, claim: `P(mean_n(Y, n) > 2) > 0.9` | The law of large numbers |
| for alle s > 0 (for all s) | scenario: `parameter s > 0` | "True for all values tried" is not a proof |

- **Spelling:** Cov, cor, Var, sd, E( ) and P( ). Write E(X), not E[X] (E[X], cov, corr, SD and var are also read).
- **Independence must be in the scenario** (`independent: X, Y`). Otherwise statements about both X and Y cannot be checked.

## Rules for calculating {#mc-regler}

The rules most statements about E, Var, Cov and correlation need. The traps are in [Multiple choice: typical traps](#mc-faelder).

- $E(aX + bY + c) = aE(X) + bE(Y) + c$ always holds, also without independence.
- $\operatorname{Var}(X) = E(X^2) - E(X)^2$, so $E(X^2) = \operatorname{Var}(X) + E(X)^2$.
- $\operatorname{Var}(aX + bY) = a^2\operatorname{Var}(X) + b^2\operatorname{Var}(Y) + 2ab\operatorname{Cov}(X, Y)$. The last term is 0 when X and Y are uncorrelated.
- $\operatorname{Cov}(X, Y) = E(XY) - E(X)E(Y)$, $\operatorname{Cov}(X, X) = \operatorname{Var}(X)$, and Cov is linear in each place.
- $\operatorname{Cov}(X + Y, X - Y) = \operatorname{Var}(X) - \operatorname{Var}(Y)$.
- $\rho(aX + b, cY + d) = \rho(X, Y)$ if $ac > 0$, and it changes sign if $ac < 0$. Always $-1 \le \rho \le 1$.
- $E(g(X))$ is usually not $g(E(X))$, e.g. $E(X^2) \ne E(X)^2$ and $E(1/X) \ne 1/E(X)$.
- **Example.** $X \sim \text{Poisson}(1)$ and $Y \sim \text{Poisson}(3)$ independent, $U = sX - Y$, $V = X + sY$ with $s > 0$. Then $\operatorname{Cov}(U, V) = s\operatorname{Var}(X) - s\operatorname{Var}(Y) = s - 3s = -2s < 0$, so U and V are negatively correlated.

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

## Multiple choice with events {#mc-haendelser}

*[IPSR] 1.2 Review of set theory, 1.3.3 Finding probabilities.*

When only some probabilities are given (e.g. $P(A) = 0.6$, $P(B) = 0.2$, $P(A \cap B) = 0.05$, $P(C) = 0.25$), a statement is **correct only if it necessarily holds**: for every probability measure that fits the numbers. Start the scenario with `events: A, B, C`.

- **Atoms.** Three events split $S$ into $2^3 = 8$ atoms, e.g. $A \cap B^c \cap C$. Every event is a union of atoms, and its probability is the sum of theirs. The given numbers are linear equations in the atoms' probabilities, with all atoms $\ge 0$ and sum $1$.
- **Smallest and largest value.** The page finds the exact range of each probability in the corners of the region the equations allow. $P(A \cup B \cup C)$ from $0.75$ to $1$ means that $\ge 0.75$ is certain, but $> 0.75$ is not.
- **An empty set is not the same as a set with probability 0.** $P(C - A) = 0$ does not give $C \subset A$: $C - A$ may contain outcomes with probability 0. Subset, disjoint, $= \emptyset$ and partition require the atoms to be **empty**. Only when all outcomes have positive probability ($P(\{x\}) > 0$ for all $x$) does probability 0 mean empty.
- **Not empty** follows from a positive probability: $P(C - B) \ge P(C) - P(B) = 0.05 > 0$, so $C \not\subset B$.
- **if … then.** The condition is added to the assumptions. If the condition can never hold, the statement is vacuously true.
- **Independence** $P(A \cap B) = P(A)P(B)$ is linear when $P(A)$ or $P(B)$ is known. Otherwise the page looks for a counterexample and says "uncertain" if it finds none.

| Verdict | Means |
|---|---|
| Necessarily true | Holds in every case the numbers allow |
| Not necessarily true | Holds in some cases, but not all (a counterexample is shown) |
| Certainly false | Holds in no case |

## Multiple choice with Markov chains {#mc-markov}

*[IPSR] 11.2 Discrete-time Markov chains. Ugeseddel 13, Sætning E and F.*

Start the scenario with `markov:`. There are two kinds of problems.

**A given chain.** The matrix $P$ is given (one row per state, or arrows `1 -> 2: 0.4`), maybe with `start: X0 = 3` and `states: 0, 1`. Everything is computed exactly: classes, periods, stationary distributions, $P^n$ and path probabilities (Sætning E). A statement that depends on the start, e.g. $P(X_2 = 1)$ without a condition, cannot be checked without `start:`.

**Any finite chain** (`markov: any finite chain`). A statement must hold for **all** finite chains, and $i$, $j$ mean all states. The page looks for a counterexample. Lines after `markov:` are assumptions, e.g. `irreducible` or `r <= 2`.

| Verdict | Means |
|---|---|
| Certainly false | A counterexample is shown with its matrix and diagram |
| Certainly true (theorem) | No counterexample, and one of the theorems below proves it |
| No counterexample found | No counterexample among the chains tried, but no theorem either. **This is not a proof**: decide it by hand |

The chains tried are K1–K8 below and all graph structures with at most 3 states (353 chains, each row with equal probabilities). The start is each single state and the uniform distribution.

| Chain | Arrows | Shows |
|---|---|---|
| K1 | 1 → 2, 2 → 1 | periodic (period 2), irreducible, a stationary distribution but no limiting distribution |
| K2 | 1 → 1, 1 → 2, 2 → 1, 2 → 2 | irreducible and aperiodic |
| K3 | 1 → 1, 2 → 2 | two absorbing states: all recurrent, not irreducible, many stationary distributions |
| K4 | 1 → 1, 2 → 1, 2 → 2 | state 2 is transient, state 1 absorbing |
| K5 | 1 → 1, 2 → 3, 3 → 2 | an absorbing state and a periodic class: not always absorbed |
| K6 | 1 → 1, 1 → 2, 2 → 3, 3 → 2 | a self-loop in a transient state, the chain is still periodic |
| K7 | 1 → 2, 1 → 4, 2 → 3, 4 → 3, 3 → 1 | irreducible with period 3, but $P(X_3 = 2 \mid X_0 = 2) = 1/2$: period 3 does not mean "back after 3 steps" |
| K8 | all arrows between 3 states, no loops | irreducible and aperiodic without self-loops |

The theorems ("Certainly true" only when the statement's condition contains the theorem's condition):

| Condition | Conclusion | Why |
|---|---|---|
| given $X_u$, with $s < u < t$ | $X_s$ and $X_t$ are independent | the Markov property |
| irreducible | all states recurrent | Ugeseddel 13, Sætning F |
| irreducible | exactly one stationary distribution | [IPSR] 11.2.6 |
| irreducible and a self-loop | aperiodic | a loop gives period 1, and a class has one period |
| irreducible and aperiodic | a limiting distribution | [IPSR] 11.2.6 |
| a limiting distribution | exactly one stationary distribution | the limit is stationary and unique |
| $i \leftrightarrow j$ | $d(i) = d(j)$ | states in a class have the same period |
| $i$ recurrent | the chain stays in the class of $i$ | a recurrent class is closed |
| $i$ absorbing | mean return time 1 | the chain returns after one step |
| $i \to j$ | fewest steps $< r$ | a shortest path visits no state twice |
| (none) | a stationary distribution and a recurrent state | every finite chain has both |

- **Definitions used.** The chain is *aperiodic* when **all** states have period 1, and *periodic* when at least one state has a finite period $> 1$. $d(i) = \infty$ when the chain never returns to $i$. *Always absorbed* means absorbed with probability 1 from every start. *A limiting distribution* means exactly one recurrent class, and it is aperiodic. The mean return time is $1/\pi_i$ in a recurrent class and $\infty$ for a transient state ([IPSR] 11.2.6).
- **Typical traps.** "if has_limiting then irreducible" is false (Sommer 2024 Opg 8: a limiting distribution, but transient states). "if has_selfloop then aperiodic" is false without irreducible (K6). "at most one stationary distribution" is written `n_stationary <= 1` and is false (K3).

## Multiple choice: typical traps {#mc-faelder}

| Statement | Right or wrong |
|---|---|
| $X_1, \ldots, X_k$ independent $N(0, 1)$ ⇒ $X_1^2 + \dots + X_k^2 \sim \chi^2(k)$ | Right. Only **standard** normal: $\left(\frac{X - \mu}{\sigma}\right)^2 \sim \chi^2(1)$, not $X^2$ |
| $\frac{\bar X - \mu}{S/\sqrt n} \sim t(n - 1)$ for normal data | Right. With known $\sigma$ instead of $S$ it is $N(0, 1)$ |
| $aX + bY + c$ for independent normal variables | $N(a\mu_X + b\mu_Y + c,\ a^2\sigma_X^2 + b^2\sigma_Y^2)$. The sign of $b$ disappears in the variance: $\operatorname{Var}(X - Y) = \operatorname{Var}(X) + \operatorname{Var}(Y)$ |
| Poisson$(\lambda_1)$ + Poisson$(\lambda_2)$ independent | Poisson$(\lambda_1 + \lambda_2)$. But $Y - X$ is **not** Poisson (it can be negative), and $2X$ is not Poisson |
| $P(C - A) = 0$ ⇒ $C \subset A$ | Wrong. $C - A$ may contain outcomes with probability 0. It is right only if all outcomes have positive probability |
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
