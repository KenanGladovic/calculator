# Chapter 5: Two random variables

## Joint PMF and marginals {#simultan-pmf}

*[IPSR] 5.1.1 Joint probability mass function (PMF), Marginal PMFs.*

For two discrete variables the joint PMF is

$$p_{X,Y}(x, y) = P(X = x, Y = y).$$

It is written as a table with $x$ in the rows and $y$ in the columns. All cells are $\ge 0$, and the sum of all cells is 1.

- $P((X, Y) \in A) = \sum_{(x, y) \in A} p_{X,Y}(x, y)$: add the cells that satisfy the event.
- The marginals are row and column sums (the law of total probability):

$$P_X(x) = \sum_y p_{X,Y}(x, y), \qquad P_Y(y) = \sum_x p_{X,Y}(x, y).$$

If cells are missing and the marginals are known, find a row or column with only one unknown cell: the cell is the marginal minus the known cells. The last cell can also be found from the sum being 1.

If the problem gives a marginal (e.g. $P_X(x) = (2x^2 + 1)/7$), check it against the row sums once, and then use it.

## Which special distribution does Y have? {#marginal-genkend}

*[IPSR] 3.1.5 Special distributions.*

"Find the distribution of $Y$" means: the name of the standard distribution with all parameters. Give the reason in four steps:

1. **The range** $R_Y = \{y \mid P_Y(y) > 0\}$.
2. **Why.** $R_Y = \{0, 1\}$: $Y$ is a Bernoulli variable. $R_Y = \{0, 1, \dots, n\}$: try $\text{Binomial}(n, p)$. All values equally likely: discrete uniform.
3. **The parameter.** Bernoulli: $p = P(Y = 1)$. Binomial: $E[Y] = np$, so $p = E[Y]/n$.
4. **Check every value** against the formula, e.g. $\binom{n}{k}p^k(1 - p)^{n - k}$.

| $R_Y$ | Candidate | Parameter |
|---|---|---|
| $\{0, 1\}$ | Bernoulli$(p)$ (also Binomial$(1, p)$, but write Bernoulli) | $p = P(Y = 1)$ |
| $\{0, 1, \dots, n\}$ | Binomial$(n, p)$ | $p = E[Y]/n$ |
| any, all $P_Y(y)$ equal | discrete uniform | the set $R_Y$ |

- Pitfall: the range alone is not enough for Binomial. $P_Y = (0.3, 0.4, 0.3)$ on $\{0, 1, 2\}$ has $p = E[Y]/2 = 0.5$, but $\binom{2}{0}0.5^2 = 0.25 \ne 0.3$, so $Y$ is not Binomial.
- If the numbers in the table are rounded, write "consistent with Binomial$(n, p)$".

## Conditional PMF {#betinget-pmf}

*[IPSR] 5.1.3 Conditioning and independence, Conditional PMF.*

$$P_{X|Y}(x \mid y) = \frac{p_{X,Y}(x, y)}{P_Y(y)}, \qquad E[X \mid Y = y] = \sum_x x\,P_{X|Y}(x \mid y).$$

In the table: take the column for $Y = y$ and divide each cell by the column sum. In general $P(A \mid B) = P(A \cap B)/P(B)$, also when $A$ and $B$ are events in both $x$ and $y$.

"Find $P_{Y|X}$" means for **all** $x$: one table with a row for each $x$, where the cell is $p_{X,Y}(x, y)/P_X(x)$. Each row sums to 1. If $P_X(x) = 0$, the conditional PMF is not defined for that $x$. Example (Vinter 2023/24): with $p_{X,Y}(x, y) = (2x^2 + y^2 + 2x^2y + 1)/21$ and $P_X(x) = (2x^2 + 1)/7$ every row is $(1/3, 2/3)$.

## Independence of two variables {#uafh-to}

*[IPSR] 5.1.3 Independent random variables, 5.2.3 Independent random variables.*

$X$ and $Y$ are independent if

$$p_{X,Y}(x, y) = P_X(x)\,P_Y(y) \quad \text{for all } x, y \qquad (\text{continuous: } f_{X,Y}(x, y) = f_X(x)\,f_Y(y)).$$

- One counterexample is enough to show that they are **not** independent: one cell where $p_{X,Y}(x, y) \ne P_X(x)P_Y(y)$.
- To show that they **are** independent, it must hold in all cells. Equivalently: $P_{Y|X}(y \mid x) = P_Y(y)$ for **all** $x$ and $y$.
- Pitfall: one value is not enough. In Vinter 2022/23, $P(Y = y \mid |X| = 1) = P(Y = y)$ for every $y$, but $|X|$ and $Y$ are not independent, because it fails for $|X| = 0$.
- A cell with $p_{X,Y}(x, y) = 0$ where $P_X(x)P_Y(y) > 0$ is the quickest counterexample.
- Pitfall: $\operatorname{Cov}(X, Y) = 0$ is not enough for independence.
- Continuous: if $R_{XY}$ is not a rectangle (e.g. $0 < y < x < 1$), $X$ and $Y$ are not independent. Find a point outside the region where both marginals are positive.
- Two events $A$ and $B$ are independent if $P(A \cap B) = P(A)P(B)$. This can hold for $\{X = 1\}$ and $\{Y = 2\}$ even though $X$ and $Y$ are not independent.

## Independence in general {#uafh-generelt}

*Ugeseddel 8, Independence in general.*

For two variables the following are equivalent (all mean that $X$ and $Y$ are independent):

$$F_{X,Y}(x, y) = F_X(x)F_Y(y) \iff P(X \in A, Y \in B) = P(X \in A)P(Y \in B) \iff E[f(X)g(Y)] = E[f(X)]\,E[g(Y)]$$

for all $x, y$, all sets $A, B$ and all (nice) functions $f, g$.

Quick test for continuous variables: if the joint PDF can be written as a product

$$f_{X,Y}(x, y) = g(x)\,h(y) \quad \text{for all } (x, y),$$

then $X$ and $Y$ are independent. Remember that "0 otherwise" is part of the PDF: if $R_{XY}$ is not a rectangle (e.g. $0 < y < x < 1$), it cannot be written like this.

## Functions of independent variables (Sætning A′) {#saetning-a2}

*Ugeseddel 9, Sætning A′.*

If $X_1, \ldots, X_n$ are independent, then functions of **different** groups of them are also independent. E.g. $X_1^2$ and $\sin(X_2)$ are independent, and $X_1 + X_2$ and $X_3 X_4$ are independent.

It is the variable version of Sætning A from Ugeseddel 2. It is used e.g. for

- $E[X Y^2] = E[X]\,E[Y^2]$ when $X$ and $Y$ are independent (because $X$ and $Y^2$ are independent)
- $\min\{X_1, X_2\} > y$ exactly when $X_1 > y$ and $X_2 > y$, so $P(\min > y) = P(X_1 > y)\,P(X_2 > y)$

## LOTUS and functions of two variables {#lotus-to}

*[IPSR] 5.1.4 Functions of two random variables, 5.2.4 Functions of two continuous random variables.*

$$E[g(X, Y)] = \sum_x \sum_y g(x, y)\,p_{X,Y}(x, y), \qquad E[g(X, Y)] = \iint g(x, y)\,f_{X,Y}(x, y)\,dx\,dy.$$

- Linearity: $E[aX + bY + c] = aE[X] + bE[Y] + c$, also when $X$ and $Y$ are dependent.
- Independent: $E[XY] = E[X]E[Y]$, and in general $E[g(X)h(Y)] = E[g(X)]\,E[h(Y)]$.
- The distribution of $Z = g(X, Y)$ (discrete): for each value $z$, add the cells where $g(x, y) = z$. The joint PMF of $(Z, Y)$ is found in the same way, with one cell for each pair $(z, y)$. E.g. $|X| = 1$ comes from both $x = -1$ and $x = 1$.

## Joint PDF and marginals {#simultan-pdf}

*[IPSR] 5.2.1 Joint probability density function (PDF), Marginal PDFs.*

$X$ and $Y$ have joint PDF $f_{X,Y}$ if

$$P((X, Y) \in A) = \iint_A f_{X,Y}(x, y)\,dx\,dy, \qquad \iint_{\mathbb{R}^2} f_{X,Y}(x, y)\,dx\,dy = 1.$$

If the joint PDF contains a constant $c$, it is found from the integral over the region being 1.

The marginals are found by integrating out the other variable:

$$f_X(x) = \int_{-\infty}^{\infty} f_{X,Y}(x, y)\,dy, \qquad f_Y(y) = \int_{-\infty}^{\infty} f_{X,Y}(x, y)\,dx.$$

Remember "0 otherwise" and the range $R_X$ in the answer.

## Limits and sketch of the region of integration {#omraade}

*[IPSR] 5.2.1 Joint probability density function (PDF).*

Problems such as "Compute $P(Y \le 2X^2)$. Make a sketch showing the region of integration" are solved like this:

1. Draw the joint range $R_{XY}$, the region where $f > 0$ ([IPSR] 5.2.1), and the event $A = \{(x, y) : \text{the event holds}\}$. The region of integration is $D = R_{XY} \cap A$, and $P(A) = \iint_D f(x, y)\,dA$.
2. Choose the outer variable. Its limits are numbers. The limits of the inner variable are functions of the outer one: for fixed $x$, $y$ goes from the **largest** lower limit to the **smallest** upper limit.
3. Find the corners of $D$: set two boundary curves equal and solve, e.g. $2x^2 = x \Rightarrow x = 0$ or $x = 1/2$, which gives $(0, 0)$ and $(1/2, 1/2)$. If it changes which limit is the largest at such a point, split the integral in two.
4. Compute the inner integral with the outer variable as a constant, then the outer one.

Example, $R_{XY} = \{0 \le y \le x \le 1\}$ and $A = \{y \le 2x^2\}$:

$$P(Y \le 2X^2) = \int_0^{1/2} \int_0^{2x^2} f\,dy\,dx + \int_{1/2}^1 \int_0^{x} f\,dy\,dx.$$

For $f_Y(y)$ the region must be described "the other way": solve the inequalities for $x$. E.g. $0 \le y \le x^2$ with $0 \le x \le 1$ gives the limits $\sqrt{y} \le x \le 1$ for $0 \le y \le 1$.

## The CDF method for Z = g(X, Y) {#cdf-metode}

*[IPSR] 5.2.4 Functions of two random variables.*

"Find the distribution of $Z = X/(X + Y)$" or "Show that $Z$ has a Uniform(0, 1)-distribution" for independent $X$ and $Y$:

1. Find the range $R_Z$. $F_Z(z) = 0$ before it and $1$ after it.
2. For $z$ in $R_Z$, rewrite $\{Z \le z\}$ as an inequality in $X$ and $Y$, one line at a time. Multiplying or dividing by something positive (here $X + Y > 0$ and $z > 0$) does not turn the inequality:
   $$\Big\{\frac{X}{X + Y} \le z\Big\} = \{X \le z(X + Y)\} = \{(1 - z)X \le zY\} = \Big\{Y \ge \frac{1 - z}{z}X\Big\}.$$
3. Write $c = (1 - z)/z$ for the constant, so $F_Z(z) = P(Y \ge cX)$.
4. By independence $f(x, y) = f_X(x) f_Y(y)$ ([IPSR] 5.2.3, Ugeseddel 8).
5. Sketch the region and compute the double integral with primitives, e.g. for two Exponential(1):
   $$F_Z(z) = \int_0^\infty \int_{cx}^\infty e^{-x} e^{-y}\,dy\,dx = \int_0^\infty e^{-(1 + c)x}\,dx = \frac{1}{1 + c} = z.$$
6. Insert $c$, write $F_Z$ for all $z$, and find $f_Z = F_Z'$. Compare with the CDF of a special distribution: $F_Z(z) = z$ on $(0, 1)$ is Uniform(0, 1). The CDF determines the distribution.

With two Uniform variables the line $y = cx$ can leave the rectangle through the top or the side, so the integral has two cases.

## Conditional PDF {#betinget-pdf}

*[IPSR] 5.2.3 Conditioning and independence, Conditional PDF.*

$$f_{X|Y}(x \mid y) = \frac{f_{X,Y}(x, y)}{f_Y(y)}, \qquad E[X \mid Y = y] = \int x\,f_{X|Y}(x \mid y)\,dx.$$

Insert $y$ into the joint PDF, and divide by the number $f_Y(y)$. The conditional PDF is a PDF in $x$ alone, and it is only positive for the $x$ where $(x, y) \in R_{XY}$.

## Covariance and correlation {#kovarians}

*[IPSR] 5.3.1 Covariance and correlation.*

$$\operatorname{Cov}(X, Y) = E[(X - EX)(Y - EY)] = E[XY] - E[X]\,E[Y].$$

Rules ([IPSR] Lemma 5.3):

- $\operatorname{Cov}(X, X) = \operatorname{Var}(X)$ and $\operatorname{Cov}(X, Y) = \operatorname{Cov}(Y, X)$
- Independent: $\operatorname{Cov}(X, Y) = 0$ (but not the other way round)
- Constants disappear: $\operatorname{Cov}(X + c, Y) = \operatorname{Cov}(X, Y)$, and $\operatorname{Cov}(X, c) = 0$
- Linear in each argument: $\operatorname{Cov}(aX + bY, Z) = a\operatorname{Cov}(X, Z) + b\operatorname{Cov}(Y, Z)$

Therefore

$$\operatorname{Cov}(aX + bY + c,\ dX + eY + f) = ad\operatorname{Var}(X) + be\operatorname{Var}(Y) + (ae + bd)\operatorname{Cov}(X, Y).$$

The variance of a sum ([IPSR] (5.21)):

$$\operatorname{Var}(aX + bY) = a^2\operatorname{Var}(X) + b^2\operatorname{Var}(Y) + 2ab\operatorname{Cov}(X, Y).$$

The correlation is the covariance of the standardized variables, and it always lies between $-1$ and $1$:

$$\rho(X, Y) = \frac{\operatorname{Cov}(X, Y)}{\sqrt{\operatorname{Var}(X)\operatorname{Var}(Y)}}.$$

Pitfall: $\operatorname{Cov}(X + 2, Y + 3) = \operatorname{Cov}(X, Y)$. The constants give no extra terms.

With squares, e.g. $\operatorname{Cov}(X - Y^2, X + Y^2)$ for independent $X, Y \sim N(0, 1)$: multiply out, and use the moments $E[Y^2] = 1$ and $E[Y^4] = 3$.

With a letter as the parameter, e.g. independent $X, Y \sim \text{Exponential}(\lambda)$ and $W = (X - Y)^2 = X^2 - 2XY + Y^2$:

1. Split with linearity: $\operatorname{Cov}(2X - Y, W) = 2\operatorname{Cov}(X, W) - \operatorname{Cov}(Y, W)$.
2. Independence removes terms: $\operatorname{Cov}(X, Y^2) = 0$.
3. Write the moments: $E[X^k] = k!/\lambda^k$, so $E[X] = 1/\lambda$, $E[X^2] = 2/\lambda^2$ and $E[X^3] = 6/\lambda^3$.
4. Each term: $\operatorname{Cov}(X, X^2) = E[X^3] - E[X]E[X^2] = 4/\lambda^3$ and $\operatorname{Cov}(X, XY) = E[X^2]E[Y] - (E[X])^2E[Y] = 1/\lambda^3$.
5. Add: $\operatorname{Cov}(X, W) = 4/\lambda^3 - 2/\lambda^3 = 2/\lambda^3$.

$W$ does not change when $X$ and $Y$ are swapped, and they have the same distribution, so $\operatorname{Cov}(Y, W) = \operatorname{Cov}(X, W)$. The answer is $(2 - 1) \cdot 2/\lambda^3 = 2/\lambda^3$.

## Conditional expectation and total variance {#total-varians}

*[IPSR] 5.1.5 Conditional expectation (revisited) and conditional variance: Law of iterated expectations, Law of total variance.*

When $Y$ depends on $X$ in two stages (e.g. $Y \mid X = x \sim N(x, 1)$):

$$E[Y] = E\big[E[Y \mid X]\big], \qquad \operatorname{Var}(Y) = E\big[\operatorname{Var}(Y \mid X)\big] + \operatorname{Var}\big(E[Y \mid X]\big).$$

1. Find $E[Y \mid X = x]$ and $\operatorname{Var}(Y \mid X = x)$ from the formulas for the distribution of $Y$ given $X = x$.
2. Replace $x$ by $X$, and take the expected value over $X$.

Example: $X \sim \text{Exponential}(3)$ and $Y \mid X = x \sim N(x, 1)$ give $E[Y] = E[X] = 1/3$ and $\operatorname{Var}(Y) = E[1] + \operatorname{Var}(X) = 1 + 1/9 = 10/9$.
