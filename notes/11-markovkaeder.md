# Chapter 11.2: Discrete-time Markov chains

## Markov chain and transition matrix {#mk-matrix}

*[IPSR] 11.2.1 Introduction and 11.2.2 State transition matrix and diagram.*

A Markov chain $X_0, X_1, X_2, \ldots$ with state space $S$ satisfies the Markov property: the future depends only on the current state,

$$P(X_{n+1} = j \mid X_n = i, X_{n-1} = i_{n-1}, \ldots, X_0 = i_0) = P(X_{n+1} = j \mid X_n = i) = p_{ij}.$$

The transition matrix $P$ has $p_{ij}$ in row $i$ (from) and column $j$ (to). Each row is a distribution:

$$p_{ij} \ge 0, \qquad \sum_{j \in S} p_{ij} = 1 \text{ for all } i.$$

In the state transition diagram there is an arrow from $i$ to $j$ with the number $p_{ij}$ when $p_{ij} > 0$. The numbers on the arrows **out** of a state sum to 1. If a loop $i \to i$ is missing in the diagram, $p_{ii} = 1 - \sum_{j \ne i} p_{ij}$.

The probability of a particular path is the product of the arrows:

$$P(X_1 = j, X_2 = k \mid X_0 = i) = p_{ij}\, p_{jk}.$$

## Probability of a path (Sætning E) {#saetning-e}

*Ugeseddel 13, Sætning E.*

For a Markov chain with state space $S$ and transition matrix $P = [p_{ij}]$, for all $n \ge 1$ and $i_0, \ldots, i_n \in S$:

$$P(X_0 = i_0, X_1 = i_1, \ldots, X_n = i_n) = P(X_0 = i_0)\, p_{i_0 i_1}\, p_{i_1 i_2} \cdots p_{i_{n-1} i_n}.$$

The chain is time-homogeneous, so the same holds from any starting time: e.g. $P(X_1 = 3, X_2 = 2, X_3 = 1) = P(X_1 = 3)\, p_{32}\, p_{21}$. If an intermediate time is missing, use $P^m$ for that stretch: $P(X_1 = 3, X_3 = 1) = P(X_1 = 3)\, (P^2)_{31}$.

## n-step transition probabilities and the distribution of Xₙ {#mk-nstep}

*[IPSR] 11.2.3 Probability distributions (n-step transition probabilities, Chapman–Kolmogorov equation).*

The $n$-step transition probabilities are in the matrix power $P^n$:

$$p_{ij}^{(n)} = P(X_{m+n} = j \mid X_m = i) = (P^n)_{ij}, \qquad P^{m+n} = P^m P^n.$$

For $n = 2$ it is the law of total probability over the intermediate state:

$$p_{ij}^{(2)} = \sum_{k \in S} p_{ik}\, p_{kj}.$$

Only the time difference matters: $P(X_5 = j \mid X_2 = i) = (P^3)_{ij}$.

With the initial distribution $\pi^{(0)} = (P(X_0 = i))_{i \in S}$ written as a row vector,

$$\pi^{(n)} = \pi^{(0)} P^n, \qquad P(X_n = j) = \sum_{i \in S} P(X_0 = i)\, p_{ij}^{(n)}, \qquad E[X_n] = \sum_{j \in S} j\, P(X_n = j).$$

Backwards in time, use Bayes' rule:

$$P(X_0 = i \mid X_n = j) = \frac{p_{ij}^{(n)}\, P(X_0 = i)}{P(X_n = j)}.$$

The chain $Y_n = X_{kn}$ (every $k$th step) is a Markov chain with transition matrix $P^k$.

In R, as in the lecture (R scripts "11_01 Matrixprodukt" and "11_05"):

```
library(expm)            # once per session; the package expm gives %^%
P %*% P                  # the matrix product P^2
P %^% 10                 # P^10
pi0 %*% (P %^% 10)       # the distribution of X10 (the parentheses matter)
```

Pitfalls: `P^2` and `P * P` multiply **element by element** and are wrong. The matrix product is not commutative, so `pi0 %*% P` and `P %*% pi0` are different. Without the parentheses, `pi0 %*% P %^% 2` is computed in the wrong order.

## Classes, recurrence and period {#mk-klasser}

*[IPSR] 11.2.4 Classification of states.*

| Concept | Meaning |
|---|---|
| $j$ is accessible from $i$ ($i \to j$) | $p_{ij}^{(n)} > 0$ for some $n \ge 0$: there is a path of arrows from $i$ to $j$ |
| $i$ and $j$ communicate ($i \leftrightarrow j$) | $i \to j$ and $j \to i$ |
| Class | States that communicate with each other. The classes partition $S$ |
| Irreducible | Only one class: all states communicate |
| Recurrent state | If the chain starts in $i$, it returns to $i$ with probability 1 |
| Transient state | There is a positive probability of never returning |
| Absorbing state | $p_{ii} = 1$ |
| Period $d(i)$ | The greatest common divisor of $\{n \ge 1 : p_{ii}^{(n)} > 0\}$ |
| Aperiodic | $d(i) = 1$ |

Rules for a **finite** chain:

- Recurrence, transience and period are class properties: all states in a class have the same type and the same period.
- A class is recurrent exactly when it is **closed** (no arrow leads out of the class). A class with an arrow out is transient.
- A finite chain has at least one recurrent class, and a finite irreducible chain has only recurrent states.
- If a state has a loop ($p_{ii} > 0$), its class is aperiodic.
- If you can return to $i$ in both $n$ and $n + 1$ steps, the period is 1.

## Recurrent or transient: the algorithm (Sætning F) {#saetning-f}

*Ugeseddel 13, Sætning F.*

For a Markov chain with a **finite** state space $S$ and a state $i \in S$:

1. $i$ is transient $\iff$ there is a $j \in S$ with $i \to j$ but not $j \to i$.
2. $i$ is recurrent $\iff$ for all $j \in S$: $i \to j$ implies $j \to i$.
3. If the chain is irreducible, all states are recurrent.

In the diagram: $i$ is transient if you can walk from $i$ to a state from which there is no way back to $i$.

## Stationary distribution and limiting distribution {#mk-stationaer}

*[IPSR] 11.2.6 Stationary and limiting distributions.*

A distribution $\pi = (\pi_j)_{j \in S}$ is **stationary** when

$$\pi = \pi P, \qquad \sum_{j \in S} \pi_j = 1, \qquad \text{i.e. } \pi_j = \sum_{k \in S} \pi_k\, p_{kj} \text{ for all } j.$$

If the chain starts in $\pi$, all $X_n$ have the distribution $\pi$. The equations are read **column by column** in $P$. One of them is redundant and is replaced by $\sum_j \pi_j = 1$.

As a system of equations (Ugeseddel 14): let $A$ be the $r \times r$ matrix whose first $r - 1$ rows are the first $r - 1$ columns of $P$ with 1 subtracted on the diagonal, and whose last row is all 1s, and let $b = (0, \ldots, 0, 1)$. Then $\pi$ solves $A\pi = b$, in R `solve(A, b)`:

$$A = \begin{pmatrix} p_{11} - 1 & p_{21} & \cdots & p_{r1} \\ \vdots & & \ddots & \vdots \\ p_{1(r-1)} & p_{2(r-1)} & \cdots & p_{r(r-1)} \\ 1 & 1 & \cdots & 1 \end{pmatrix}, \qquad b = \begin{pmatrix} 0 \\ \vdots \\ 0 \\ 1 \end{pmatrix}.$$

**Step by step** (as on the page Markov chains):

1. Write $\pi$ as a row vector: $(\pi_1, \ldots, \pi_r)\,P = (\pi_1, \ldots, \pi_r)$ and $\sum_j \pi_j = 1$.
2. Multiply out column by column: $\pi_j = \sum_k \pi_k p_{kj}$, one equation per state.
3. One equation is redundant (adding them all gives $\sum_j \pi_j = \sum_j \pi_j$). Replace the last one by $\sum_j \pi_j = 1$.
4. Move everything to the left side. The coefficients are $A$ and $b$ above.
5. Solve: by hand with substitution (express $\pi_1$ by the others, insert, and use the sum at the end), or in R with `solve(A, b)`, which is allowed once the system is set up (Ugeseddel 7). Transient states get $\pi_i = 0$.
6. Check: $\pi P = \pi$ and $\sum_j \pi_j = 1$ (`pi %*% P` in R).

Example 11.15 from the lecture, with rows $(\frac14, \frac12, \frac14)$, $(\frac13, 0, \frac23)$ and $(\frac12, 0, \frac12)$:

```
A = matrix(c(1/4-1, 1/3, 1/2,  1/2, -1, 0,  1, 1, 1), nrow = 3, byrow = TRUE)
b = c(0, 0, 1)
pi = solve(A, b)        # (3/8, 3/16, 7/16)
pi %*% P                # check: gives pi again
1/pi                    # mean return times
```

**The limiting distribution** is $\pi_j = \lim_{n \to \infty} P(X_n = j \mid X_0 = i)$, when the limit exists and is the same for all $i$.

Theorem for a finite chain that is irreducible and aperiodic:

1. $\pi = \pi P$, $\sum_j \pi_j = 1$ has exactly one solution.
2. The solution is the limiting distribution: $\pi_j = \lim_{n \to \infty} P(X_n = j \mid X_0 = i)$ for all $i, j$.
3. The mean return time to $j$ is $r_j = \dfrac{1}{\pi_j}$.

| The chain has | Stationary distribution | Limiting distribution |
|---|---|---|
| One class, aperiodic | Unique | Yes, equal to $\pi$ |
| One class, period $d > 1$ | Unique | No: $P^n$ alternates between $d$ matrices |
| One recurrent class and transient states | Unique, with $\pi_i = 0$ for the transient ones | Yes, if the recurrent class is aperiodic |
| Two or more recurrent classes | Not unique: $\pi = a\,\pi^{(1)} + (1 - a)\,\pi^{(2)}$ for $0 \le a \le 1$ | No: the limit depends on the start |

The fraction of time the chain spends in state $j$ in the long run is $\pi_j$.

## Limiting distribution: does it exist? {#mk-graense-findes}

*[IPSR] 11.2.6 Stationary and limiting distributions.*

**Rule.** Finite state space + irreducible + aperiodic $\Rightarrow$ there is a unique limiting distribution, and it equals the stationary distribution $\pi$.

**How to check**

1. **Finite:** $S$ has finitely many states.
2. **Irreducible:** find a round trip through all the states in the diagram.
3. **Aperiodic:** if the chain is irreducible, one self-loop ($p_{ii} > 0$) is enough. No self-loop does **not** mean that the chain is periodic: then find two round trips from the same state whose lengths have greatest common divisor 1.

**Template for the paper**

"The chain has a finite state space. It is irreducible, since $\ldots \to \ldots \to \ldots$. It is aperiodic, since $p_{ii} > 0$ for $i = \ldots$ and the chain is irreducible. Hence there is a unique limiting distribution."

**Traps**

- The rule only works one way: a chain can have a limiting distribution without being irreducible ($1 \to 2$, and 2 is absorbing).
- A unique stationary distribution does not always give a limiting distribution ($0 \to 1 \to 0 \to 1 \ldots$).
- A self-loop without irreducibility does not make the whole chain aperiodic.
- Two or more absorbing states: no limiting distribution, because the result depends on the starting state.

## Absorption and waiting times (first-step analysis) {#mk-absorption}

*[IPSR] 11.2.5 Using the law of total probability with recursion (absorption probabilities, mean hitting times). Mean return times from 11.2.5 are not in the syllabus; use $1/\pi_l$ from 11.2.6.*

The idea is to condition on the first step (the law of total probability).

**Absorption probability.** Let $a_i = P(\text{the chain reaches } l \text{ before the other closed classes} \mid X_0 = i)$. Then

$$a_l = 1, \qquad a_j = 0 \text{ for states from which } l \text{ cannot be reached}, \qquad a_i = \sum_{k \in S} p_{ik}\, a_k \text{ otherwise}.$$

**Mean hitting time.** Let $t_i = E[\text{number of steps until the chain hits } l \mid X_0 = i]$. Then

$$t_l = 0, \qquad t_i = 1 + \sum_{k \in S} p_{ik}\, t_k \text{ for } i \ne l.$$

The number 1 is the step just taken. If the chain can avoid $l$ forever, $t_i = \infty$.

**Expected time to absorption** is the same with $t_i = 0$ for all absorbing (recurrent) states.

**Is the chain absorbed with certainty?** A finite chain leaves the transient states with probability 1. If every closed class it can reach is a single absorbing state, it ends in one of them with probability 1, and the absorption probabilities sum to 1.

**Expected value where the chain ends.** When absorption is certain and ending in state $l$ has the value $v_l$:

$$E[\text{value}] = \sum_{l} v_l \, a_{i \to l}.$$

Example (Vinter 2023/24, Opgave 9): $a_{2 \to 1} = \frac{10}{19}$ and $a_{2 \to 4} = \frac{9}{19}$ give $1 \cdot \frac{10}{19} + 4 \cdot \frac{9}{19} = \frac{46}{19} \approx 2.42$.

Three expected values that are easy to mix up:

| The problem asks for | Formula |
|---|---|
| The value at time $n$ | $E[v(X_n)] = \sum_j v_j P(X_n = j)$ |
| The value where the chain ends | $\sum_l v_l \, a_{i \to l}$ |
| The average value in the long run | $\sum_j \pi_j v_j$ (the stationary distribution must be unique) |

Expected time to absorption is a number of steps, not a value.

**Mean return time** to $l$ ([IPSR] 11.2.6): in a finite irreducible chain

$$r_l = \frac{1}{\pi_l}.$$

The first-step formula $r_l = 1 + \sum_{k} p_{lk}\, t_k$ (11.2.5) is not in the syllabus. It is only needed when the chain is not irreducible.

In the answer: write down the system of equations, and solve it in R with `solve(A, b)`.
