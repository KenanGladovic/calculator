# Kapitel 1: Grundlæggende sandsynlighed

## Mængdelære og regneregler for mængder {#maengder}

*[IPSR] 1.2 Review of set theory: 1.2.1 Venn diagrams, 1.2.2 Set operations (De Morgan's law, distributive law).*

| Begreb | Skrives | Betyder |
|---|---|---|
| Udfaldsrum | $S$ | Alle mulige udfald af eksperimentet |
| Hændelse | $A \subseteq S$ | En mængde af udfald |
| Fællesmængde | $A \cap B$ | Både $A$ og $B$ |
| Foreningsmængde | $A \cup B$ | $A$ eller $B$ (eller begge) |
| Komplement | $A^c$ | Ikke $A$ |
| Differens | $A - B = A \cap B^c$ | $A$ men ikke $B$ |
| Disjunkte | $A \cap B = \emptyset$ | Kan ikke ske samtidig |
| Klassedeling | $B_1, \ldots, B_n$ | Parvist disjunkte, og $\bigcup_i B_i = S$ |

De Morgans love: $(A \cup B)^c = A^c \cap B^c$ og $(A \cap B)^c = A^c \cup B^c$.

Distributive love: $A \cap (B \cup C) = (A \cap B) \cup (A \cap C)$ og $A \cup (B \cap C) = (A \cup B) \cap (A \cup C)$.

## Distributiv lov for uendeligt mange mængder (Sætning 1.2′) {#distributiv}

*Ugeseddel 2, Sætning 1.2′.*

De distributive love gælder også for uendeligt mange mængder $B_1, B_2, \ldots$:

$$A \cap \bigcup_{i=1}^{\infty} B_i = \bigcup_{i=1}^{\infty} (A \cap B_i), \qquad A \cup \bigcap_{i=1}^{\infty} B_i = \bigcap_{i=1}^{\infty} (A \cup B_i).$$

Bruges fx til at skrive $P(A) = P\big(\bigcup_i (A \cap B_i)\big) = \sum_i P(A \cap B_i)$, når $B_1, B_2, \ldots$ er en klassedeling (loven om total sandsynlighed).

## Sandsynlighedsaksiomerne {#aksiomer}

*[IPSR] 1.3.2 Probability (Axioms of probability).*

1. $P(A) \ge 0$ for alle hændelser $A$.
2. $P(S) = 1$.
3. For parvist disjunkte $A_1, A_2, \ldots$ gælder $P\left(\bigcup_i A_i\right) = \sum_i P(A_i)$.

Konsekvenser fra [IPSR] eksempel 1.10:

- $P(A^c) = 1 - P(A)$ og $P(\emptyset) = 0$
- $P(A) \le P(B)$ hvis $A \subseteq B$
- $P(A - B) = P(A) - P(A \cap B)$
- $P(A \cup B) = P(A) + P(B) - P(A \cap B)$

## Inklusion–eksklusion {#inklusion}

*[IPSR] 1.3.3 Finding probabilities (Inclusion-exclusion principle).*

To hændelser: $P(A \cup B) = P(A) + P(B) - P(A \cap B)$

Tre hændelser:
$$P(A \cup B \cup C) = P(A) + P(B) + P(C) - P(A \cap B) - P(A \cap C) - P(B \cap C) + P(A \cap B \cap C)$$

Generelt skifter fortegnet: læg enkelte til, træk par fra, læg tripletter til, træk firere fra osv.

Afledt for tre hændelser:

- $P(\text{præcis én}) = \sum P(\text{enkelt}) - 2\sum P(\text{par}) + 3P(A \cap B \cap C)$
- $P(\text{præcis to}) = \sum P(\text{par}) - 3P(A \cap B \cap C)$

## Endelige og kontinuerte modeller {#modeller}

*[IPSR] 1.3.4 Discrete probability models og 1.3.5 Continuous probability models.*

**Lige sandsynlige udfald** (endeligt $S$): $P(A) = \dfrac{|A|}{|S|} = \dfrac{\text{gunstige}}{\text{mulige}}$. Tæl med kombinatorik (kapitel 2).

**Kontinuert model** (fx et punkt valgt tilfældigt i et interval): sandsynlighed = længde, areal eller volumen af $A$ divideret med tilsvarende for $S$. Et enkelt punkt har sandsynlighed 0.

## Betinget sandsynlighed {#betinget}

*[IPSR] 1.4.0 Conditional probability (Chain rule for conditional probability).*

$$P(A \mid B) = \frac{P(A \cap B)}{P(B)}, \qquad P(B) > 0$$

Intuition: $B$ er det nye udfaldsrum. $P(\cdot \mid B)$ opfylder selv aksiomerne, så alle regneregler gælder, fx $P(A^c \mid B) = 1 - P(A \mid B)$.

**Multiplikationsreglen** (kædereglen for to hændelser): $P(A \cap B) = P(A \mid B)\,P(B) = P(B \mid A)\,P(A)$.

**Kædereglen** (chain rule for conditional probability): $P(A_1 \cap A_2 \cap A_3) = P(A_1)\,P(A_2 \mid A_1)\,P(A_3 \mid A_1 \cap A_2)$.

Faldgrube: $P(A \mid B) \ne P(B \mid A)$ i almindelighed. Brug Bayes til at vende om.

## Uafhængighed {#uafhaengighed}

*[IPSR] 1.4.1 Independence.*

$A$ og $B$ er uafhængige hvis $P(A \cap B) = P(A)\,P(B)$. Ækvivalent (når $P(B) > 0$): $P(A \mid B) = P(A)$.

- Er $A$ og $B$ uafhængige, er $A$ og $B^c$, $A^c$ og $B$, samt $A^c$ og $B^c$ det også.
- **Disjunkt er ikke det samme som uafhængig.** Disjunkte hændelser med positiv sandsynlighed er altid afhængige, fordi $P(A \cap B) = 0 \ne P(A)P(B)$.

Tre hændelser er (gensidigt) uafhængige hvis alle par opfylder produktreglen **og** $P(A \cap B \cap C) = P(A)P(B)P(C)$. Parvis uafhængighed alene er ikke nok.

Nyttigt: for uafhængige hændelser er $P(\text{mindst én}) = 1 - \prod_i (1 - P(A_i))$.

## Hændelser fra forskellige grupper (Sætning A) {#saetning-a}

*Ugeseddel 2, Sætning A.*

Er $A_1, \ldots, A_n$ uafhængige, og deles de op i **forskellige** grupper (ingen hændelse i to grupper), så er hændelser, der dannes ud fra hver sin gruppe, også uafhængige.

Eksempel: $A$, $B$ og $C$ uafhængige giver, at $A \cup B$ og $C$ er uafhængige, og at $A \cap B^c$ og $C^c$ er uafhængige. Men $A \cup B$ og $B \cap C$ er det ikke nødvendigvis, fordi $B$ indgår i begge.

Brug: begrund uafhængighed i en besvarelse med "Sætning A, fordi hændelserne er dannet af forskellige grupper af uafhængige hændelser".

## Loven om total sandsynlighed {#total}

*[IPSR] 1.4.2 Law of total probability.*

Hvis $B_1, \ldots, B_n$ er en klassedeling af $S$:
$$P(A) = \sum_{i=1}^n P(A \mid B_i)\,P(B_i)$$

Tegn et sandsynlighedstræ: første forgrening er $B_i$, anden er $A$ eller $A^c$. Gang langs grenene, læg grenene med $A$ sammen.

## Bayes' regel {#bayes}

*[IPSR] 1.4.3 Bayes' rule.*

$$P(B_j \mid A) = \frac{P(A \mid B_j)\,P(B_j)}{\sum_i P(A \mid B_i)\,P(B_i)}$$

| Navn | Symbol |
|---|---|
| Prior (før data) | $P(B_j)$ |
| Likelihood | $P(A \mid B_j)$ |
| Posterior (efter data) | $P(B_j \mid A)$ |

Typisk eksamenstype: sygdomstest. $B$ = syg, $A$ = positiv test. Selv en god test giver lav $P(B \mid A)$, når sygdommen er sjælden.

## Betinget uafhængighed {#betinget-uafh}

*[IPSR] 1.4.4 Conditional independence.*

$A$ og $B$ er betinget uafhængige givet $C$, hvis $P(A \cap B \mid C) = P(A \mid C)\,P(B \mid C)$.

Betinget uafhængighed og uafhængighed medfører ikke hinanden. Eksempel: to kast med en mønt, der er valgt tilfældigt blandt en fair og en skæv, er uafhængige givet mønten, men ikke uden betingelsen.
