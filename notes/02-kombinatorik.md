# Kapitel 2: Kombinatorik

## Hvilken formel? {#komb-oversigt}

*[IPSR] 2.1 Counting: 2.1.1 Ordered sampling with replacement, 2.1.2 Ordered sampling without replacement: permutations, 2.1.3 Unordered sampling without replacement: combinations, 2.1.4 Unordered sampling with replacement.*

Udtag $k$ elementer fra en mængde med $n$ elementer. Stil to spørgsmål: betyder rækkefølgen noget, og må samme element vælges igen?

| | Med tilbagelægning | Uden tilbagelægning |
|---|---|---|
| **Ordnet** (rækkefølge betyder noget) | $n^k$ | $\dfrac{n!}{(n-k)!}$ |
| **Uordnet** (kun hvilke) | $\dbinom{n+k-1}{k}$ | $\dbinom{n}{k}$ |

R: `n^k`, `factorial(n)/factorial(n-k)`, `choose(n+k-1, k)`, `choose(n, k)`.

Eksempler:

- Pinkode med 4 cifre: ordnet med tilbagelægning, $10^4$.
- Guld, sølv og bronze blandt 8 løbere: ordnet uden, $8 \cdot 7 \cdot 6 = 336$.
- Lottokupon, 7 tal ud af 36: uordnet uden, $\binom{36}{7}$.
- 5 is fra 3 smagsvarianter: uordnet med, $\binom{3+5-1}{5} = 21$.

## Multiplikationsprincippet {#multiplikation}

*[IPSR] 2.1 Counting (Multiplication principle).*

Består et valg af $r$ trin med $n_1, n_2, \ldots, n_r$ muligheder hver, er der $n_1 \cdot n_2 \cdots n_r$ muligheder i alt. Det er grundlaget for alle formlerne ovenfor.

## Binomialkoefficienter {#binomial-koef}

*[IPSR] 2.1.3 Unordered sampling without replacement: combinations (Binomial coefficients).*

$$\binom{n}{k} = \frac{n!}{k!\,(n-k)!}$$

- $\binom{n}{k} = \binom{n}{n-k}$
- $\binom{n}{0} = \binom{n}{n} = 1$
- Pascals regel: $\binom{n}{k} = \binom{n-1}{k-1} + \binom{n-1}{k}$
- Binomialformlen: $(a + b)^n = \sum_{k=0}^n \binom{n}{k} a^k b^{n-k}$, så $\sum_k \binom{n}{k} = 2^n$

## Ordninger med gentagelser (multinomialkoefficient) {#multinomial}

*[IPSR] 2.1.3 Unordered sampling without replacement: combinations (Multinomial coefficients).*

Antal måder at ordne $n$ elementer, hvor $n_1$ er ens af type 1, $n_2$ ens af type 2 osv.:
$$\frac{n!}{n_1!\, n_2! \cdots n_r!}$$

Eksempel: bogstaverne i MISSISSIPPI kan ordnes på $\frac{11!}{1!\,4!\,4!\,2!} = 34650$ måder.

Samme tal er antallet af måder at dele $n$ personer i grupper af størrelse $n_1, \ldots, n_r$.

## Sandsynlighed ved optælling {#komb-sandsynlighed}

*[IPSR] 1.3.4 Discrete probability models (Finite sample spaces with equally likely outcomes) og 2.1 Counting.*

Når alle udfald er lige sandsynlige: $P(A) = \frac{|A|}{|S|}$. Tæl tæller og nævner **på samme måde** (begge ordnet eller begge uordnet).

Eksempel: 5 kort fra et spil med 52. $P(\text{præcis 2 esser}) = \dfrac{\binom{4}{2}\binom{48}{3}}{\binom{52}{5}}$. Det er en hypergeometrisk sandsynlighed.
