# Chapter 2: Combinatorics

## Which formula? {#komb-oversigt}

*[IPSR] 2.1 Counting: 2.1.1 Ordered sampling with replacement, 2.1.2 Ordered sampling without replacement: permutations, 2.1.3 Unordered sampling without replacement: combinations, 2.1.4 Unordered sampling with replacement.*

Draw $k$ elements from a set with $n$ elements. Ask two questions: does the order matter, and may the same element be chosen again?

| | With replacement | Without replacement |
|---|---|---|
| **Ordered** (order matters) | $n^k$ | $\dfrac{n!}{(n-k)!}$ |
| **Unordered** (only which ones) | $\dbinom{n+k-1}{k}$ | $\dbinom{n}{k}$ |

R: `n^k`, `factorial(n)/factorial(n-k)`, `choose(n+k-1, k)`, `choose(n, k)`.

Examples:

- PIN code with 4 digits: ordered with replacement, $10^4$.
- Gold, silver and bronze among 8 runners: ordered without, $8 \cdot 7 \cdot 6 = 336$.
- Lottery coupon, 7 numbers out of 36: unordered without, $\binom{36}{7}$.
- 5 ice creams from 3 flavours: unordered with, $\binom{3+5-1}{5} = 21$.

## The multiplication principle {#multiplikation}

*[IPSR] 2.1 Counting (Multiplication principle).*

If a choice consists of $r$ steps with $n_1, n_2, \ldots, n_r$ possibilities each, there are $n_1 \cdot n_2 \cdots n_r$ possibilities in total. It is the basis for all the formulas above.

## Binomial coefficients {#binomial-koef}

*[IPSR] 2.1.3 Unordered sampling without replacement: combinations (Binomial coefficients).*

$$\binom{n}{k} = \frac{n!}{k!\,(n-k)!}$$

- $\binom{n}{k} = \binom{n}{n-k}$
- $\binom{n}{0} = \binom{n}{n} = 1$
- Pascal's rule: $\binom{n}{k} = \binom{n-1}{k-1} + \binom{n-1}{k}$
- The binomial theorem: $(a + b)^n = \sum_{k=0}^n \binom{n}{k} a^k b^{n-k}$, so $\sum_k \binom{n}{k} = 2^n$

## Arrangements with repetition (multinomial coefficient) {#multinomial}

*[IPSR] 2.1.3 Unordered sampling without replacement: combinations (Multinomial coefficients).*

Number of ways to arrange $n$ elements, where $n_1$ are identical of type 1, $n_2$ identical of type 2 and so on:
$$\frac{n!}{n_1!\, n_2! \cdots n_r!}$$

Example: the letters in MISSISSIPPI can be arranged in $\frac{11!}{1!\,4!\,4!\,2!} = 34650$ ways.

The same number is the number of ways to divide $n$ people into groups of size $n_1, \ldots, n_r$.

## Probability by counting {#komb-sandsynlighed}

*[IPSR] 1.3.4 Discrete probability models (Finite sample spaces with equally likely outcomes) and 2.1 Counting.*

When all outcomes are equally likely: $P(A) = \frac{|A|}{|S|}$. Count the numerator and the denominator **in the same way** (both ordered or both unordered).

Example: 5 cards from a deck of 52. $P(\text{exactly 2 aces}) = \dfrac{\binom{4}{2}\binom{48}{3}}{\binom{52}{5}}$. It is a hypergeometric probability.
