# Chapter 1: Basic probability

## Set theory and rules for sets {#maengder}

*[IPSR] 1.2 Review of set theory: 1.2.1 Venn diagrams, 1.2.2 Set operations (De Morgan's law, distributive law).*

| Concept | Written | Means |
|---|---|---|
| Sample space | $S$ | All possible outcomes of the experiment |
| Event | $A \subseteq S$ | A set of outcomes |
| Intersection | $A \cap B$ | Both $A$ and $B$ |
| Union | $A \cup B$ | $A$ or $B$ (or both) |
| Complement | $A^c$ | Not $A$ |
| Difference | $A - B = A \cap B^c$ | $A$ but not $B$ |
| Disjoint | $A \cap B = \emptyset$ | Cannot happen at the same time |
| Partition | $B_1, \ldots, B_n$ | Pairwise disjoint, and $\bigcup_i B_i = S$ |

De Morgan's laws: $(A \cup B)^c = A^c \cap B^c$ and $(A \cap B)^c = A^c \cup B^c$.

Distributive laws: $A \cap (B \cup C) = (A \cap B) \cup (A \cap C)$ and $A \cup (B \cap C) = (A \cup B) \cap (A \cup C)$.

## Distributive law for infinitely many sets (Sætning 1.2′) {#distributiv}

*Ugeseddel 2, Sætning 1.2′.*

The distributive laws also hold for infinitely many sets $B_1, B_2, \ldots$:

$$A \cap \bigcup_{i=1}^{\infty} B_i = \bigcup_{i=1}^{\infty} (A \cap B_i), \qquad A \cup \bigcap_{i=1}^{\infty} B_i = \bigcap_{i=1}^{\infty} (A \cup B_i).$$

Used e.g. to write $P(A) = P\big(\bigcup_i (A \cap B_i)\big) = \sum_i P(A \cap B_i)$ when $B_1, B_2, \ldots$ is a partition (the law of total probability).

## The axioms of probability {#aksiomer}

*[IPSR] 1.3.2 Probability (Axioms of probability).*

1. $P(A) \ge 0$ for all events $A$.
2. $P(S) = 1$.
3. For pairwise disjoint $A_1, A_2, \ldots$: $P\left(\bigcup_i A_i\right) = \sum_i P(A_i)$.

Consequences from [IPSR] Example 1.10:

- $P(A^c) = 1 - P(A)$ and $P(\emptyset) = 0$
- $P(A) \le P(B)$ if $A \subseteq B$
- $P(A - B) = P(A) - P(A \cap B)$
- $P(A \cup B) = P(A) + P(B) - P(A \cap B)$

## Inclusion–exclusion {#inklusion}

*[IPSR] 1.3.3 Finding probabilities (Inclusion-exclusion principle).*

Two events: $P(A \cup B) = P(A) + P(B) - P(A \cap B)$

Three events:
$$P(A \cup B \cup C) = P(A) + P(B) + P(C) - P(A \cap B) - P(A \cap C) - P(B \cap C) + P(A \cap B \cap C)$$

In general the sign alternates: add the single events, subtract the pairs, add the triples, subtract the quadruples and so on.

Derived for three events:

- $P(\text{exactly one}) = \sum P(\text{single}) - 2\sum P(\text{pairs}) + 3P(A \cap B \cap C)$
- $P(\text{exactly two}) = \sum P(\text{pairs}) - 3P(A \cap B \cap C)$

## Finite and continuous models {#modeller}

*[IPSR] 1.3.4 Discrete probability models and 1.3.5 Continuous probability models.*

**Equally likely outcomes** (finite $S$): $P(A) = \dfrac{|A|}{|S|} = \dfrac{\text{favourable}}{\text{possible}}$. Count with combinatorics (chapter 2).

**Continuous model** (e.g. a point chosen at random in an interval): probability = length, area or volume of $A$ divided by the same for $S$. A single point has probability 0.

## Conditional probability {#betinget}

*[IPSR] 1.4.0 Conditional probability (Chain rule for conditional probability).*

$$P(A \mid B) = \frac{P(A \cap B)}{P(B)}, \qquad P(B) > 0$$

Intuition: $B$ is the new sample space. $P(\cdot \mid B)$ satisfies the axioms itself, so all the rules hold, e.g. $P(A^c \mid B) = 1 - P(A \mid B)$.

**The multiplication rule** (the chain rule for two events): $P(A \cap B) = P(A \mid B)\,P(B) = P(B \mid A)\,P(A)$.

**The chain rule** (chain rule for conditional probability): $P(A_1 \cap A_2 \cap A_3) = P(A_1)\,P(A_2 \mid A_1)\,P(A_3 \mid A_1 \cap A_2)$.

Pitfall: $P(A \mid B) \ne P(B \mid A)$ in general. Use Bayes' rule to turn it around.

## Independence {#uafhaengighed}

*[IPSR] 1.4.1 Independence.*

$A$ and $B$ are independent if $P(A \cap B) = P(A)\,P(B)$. Equivalently (when $P(B) > 0$): $P(A \mid B) = P(A)$.

- If $A$ and $B$ are independent, then so are $A$ and $B^c$, $A^c$ and $B$, and $A^c$ and $B^c$.
- **Disjoint is not the same as independent.** Disjoint events with positive probability are always dependent, because $P(A \cap B) = 0 \ne P(A)P(B)$.

Three events are (mutually) independent if all pairs satisfy the product rule **and** $P(A \cap B \cap C) = P(A)P(B)P(C)$. Pairwise independence alone is not enough.

Useful: for independent events, $P(\text{at least one}) = 1 - \prod_i (1 - P(A_i))$.

## Events from different groups (Sætning A) {#saetning-a}

*Ugeseddel 2, Sætning A.*

If $A_1, \ldots, A_n$ are independent and are split into **different** groups (no event in two groups), then events formed from each their own group are also independent.

Example: $A$, $B$ and $C$ independent gives that $A \cup B$ and $C$ are independent, and that $A \cap B^c$ and $C^c$ are independent. But $A \cup B$ and $B \cap C$ are not necessarily independent, because $B$ is in both.

Use: justify independence in an answer with "Sætning A, because the events are formed from different groups of independent events".

## The law of total probability {#total}

*[IPSR] 1.4.2 Law of total probability.*

If $B_1, \ldots, B_n$ is a partition of $S$:
$$P(A) = \sum_{i=1}^n P(A \mid B_i)\,P(B_i)$$

Draw a probability tree: the first branching is $B_i$, the second is $A$ or $A^c$. Multiply along the branches, and add the branches with $A$.

## Bayes' rule {#bayes}

*[IPSR] 1.4.3 Bayes' rule.*

$$P(B_j \mid A) = \frac{P(A \mid B_j)\,P(B_j)}{\sum_i P(A \mid B_i)\,P(B_i)}$$

| Name | Symbol |
|---|---|
| Prior (before data) | $P(B_j)$ |
| Likelihood | $P(A \mid B_j)$ |
| Posterior (after data) | $P(B_j \mid A)$ |

Typical exam type: a disease test. $B$ = ill, $A$ = positive test. Even a good test gives a low $P(B \mid A)$ when the disease is rare.

## Conditional independence {#betinget-uafh}

*[IPSR] 1.4.4 Conditional independence.*

$A$ and $B$ are conditionally independent given $C$ if $P(A \cap B \mid C) = P(A \mid C)\,P(B \mid C)$.

Conditional independence and independence do not imply each other. Example: two tosses of a coin chosen at random from a fair one and a biased one are independent given the coin, but not without the condition.
