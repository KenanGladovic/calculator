# Kapitel 11.2: Diskret-tids Markovkæder

## Markovkæde og overgangsmatrix {#mk-matrix}

*[IPSR] 11.2.1 Introduction og 11.2.2 State transition matrix and diagram.*

En Markovkæde $X_0, X_1, X_2, \ldots$ med tilstandsrum $S$ opfylder Markov-egenskaben: fremtiden afhænger kun af den nuværende tilstand,

$$P(X_{n+1} = j \mid X_n = i, X_{n-1} = i_{n-1}, \ldots, X_0 = i_0) = P(X_{n+1} = j \mid X_n = i) = p_{ij}.$$

Overgangsmatricen $P$ har $p_{ij}$ i række $i$ (fra) og søjle $j$ (til). Hver række er en fordeling:

$$p_{ij} \ge 0, \qquad \sum_{j \in S} p_{ij} = 1 \text{ for alle } i.$$

I overgangsdiagrammet er der en pil fra $i$ til $j$ med tallet $p_{ij}$, når $p_{ij} > 0$. Tallene på pilene **ud** af en tilstand summerer til 1. Mangler en løkke $i \to i$ i diagrammet, er $p_{ii} = 1 - \sum_{j \ne i} p_{ij}$.

Sandsynligheden for en bestemt vej er produktet af pilene:

$$P(X_1 = j, X_2 = k \mid X_0 = i) = p_{ij}\, p_{jk}.$$

## n-trins-sandsynligheder og fordelingen af Xₙ {#mk-nstep}

*[IPSR] 11.2.3 Probability distributions (n-step transition probabilities, Chapman–Kolmogorov equation).*

$n$-trins-sandsynlighederne står i matrixpotensen $P^n$:

$$p_{ij}^{(n)} = P(X_{m+n} = j \mid X_m = i) = (P^n)_{ij}, \qquad P^{m+n} = P^m P^n.$$

For $n = 2$ er det loven om total sandsynlighed over mellemtilstanden:

$$p_{ij}^{(2)} = \sum_{k \in S} p_{ik}\, p_{kj}.$$

Kun tidsforskellen betyder noget: $P(X_5 = j \mid X_2 = i) = (P^3)_{ij}$.

Med startfordelingen $\pi^{(0)} = (P(X_0 = i))_{i \in S}$ skrevet som rækkevektor er

$$\pi^{(n)} = \pi^{(0)} P^n, \qquad P(X_n = j) = \sum_{i \in S} P(X_0 = i)\, p_{ij}^{(n)}, \qquad E[X_n] = \sum_{j \in S} j\, P(X_n = j).$$

Baglæns i tid bruges Bayes' formel:

$$P(X_0 = i \mid X_n = j) = \frac{p_{ij}^{(n)}\, P(X_0 = i)}{P(X_n = j)}.$$

Kæden $Y_n = X_{kn}$ (hvert $k$'te trin) er en Markovkæde med overgangsmatrix $P^k$.

I R: `P %*% P` er $P^2$ (ikke `P * P`, som ganger element for element), og `pi0 %*% P %*% P` er $\pi^{(2)}$.

## Klasser, rekurrens og periode {#mk-klasser}

*[IPSR] 11.2.4 Classification of states.*

| Begreb | Betydning |
|---|---|
| $j$ er tilgængelig fra $i$ ($i \to j$) | $p_{ij}^{(n)} > 0$ for et $n \ge 0$: der er en vej af pile fra $i$ til $j$ |
| $i$ og $j$ kommunikerer ($i \leftrightarrow j$) | $i \to j$ og $j \to i$ |
| Klasse | Tilstande, der kommunikerer indbyrdes. Klasserne deler $S$ op |
| Irreducibel | Kun én klasse: alle tilstande kommunikerer |
| Rekurrent tilstand | Starter kæden i $i$, vender den tilbage til $i$ med sandsynlighed 1 |
| Transient tilstand | Der er positiv sandsynlighed for aldrig at vende tilbage |
| Absorberende tilstand | $p_{ii} = 1$ |
| Periode $d(i)$ | Største fælles divisor af $\{n \ge 1 : p_{ii}^{(n)} > 0\}$ |
| Aperiodisk | $d(i) = 1$ |

Regler for en **endelig** kæde:

- Rekurrens, transiens og periode er egenskaber ved klassen: alle tilstande i en klasse har samme type og samme periode.
- En klasse er rekurrent, netop når den er **lukket** (ingen pil fører ud af klassen). En klasse med en pil ud er transient.
- En endelig kæde har mindst én rekurrent klasse, og en endelig irreducibel kæde har kun rekurrente tilstande.
- Har en tilstand en løkke ($p_{ii} > 0$), er dens klasse aperiodisk.
- Kan man vende tilbage til $i$ i både $n$ og $n + 1$ trin, er perioden 1.

## Stationær fordeling og grænsefordeling {#mk-stationaer}

*[IPSR] 11.2.6 Stationary and limiting distributions.*

En fordeling $\pi = (\pi_j)_{j \in S}$ er **stationær**, når

$$\pi = \pi P, \qquad \sum_{j \in S} \pi_j = 1, \qquad \text{dvs. } \pi_j = \sum_{k \in S} \pi_k\, p_{kj} \text{ for alle } j.$$

Starter kæden i $\pi$, har alle $X_n$ fordelingen $\pi$. Ligningerne læses **søjlevis** i $P$. Én af dem er overflødig og erstattes af $\sum_j \pi_j = 1$.

**Grænsefordelingen** er $\pi_j = \lim_{n \to \infty} P(X_n = j \mid X_0 = i)$, når grænsen findes og er den samme for alle $i$.

Sætning for en endelig kæde, der er irreducibel og aperiodisk:

1. $\pi = \pi P$, $\sum_j \pi_j = 1$ har præcis én løsning.
2. Løsningen er grænsefordelingen: $\pi_j = \lim_{n \to \infty} P(X_n = j \mid X_0 = i)$ for alle $i, j$.
3. Middelventetiden tilbage til $j$ er $r_j = \dfrac{1}{\pi_j}$.

| Kæden har | Stationær fordeling | Grænsefordeling |
|---|---|---|
| Én klasse, aperiodisk | Entydig | Ja, lig $\pi$ |
| Én klasse, periode $d > 1$ | Entydig | Nej: $P^n$ skifter mellem $d$ matricer |
| Én rekurrent klasse og transiente tilstande | Entydig, med $\pi_i = 0$ for de transiente | Ja, hvis den rekurrente klasse er aperiodisk |
| To eller flere rekurrente klasser | Ikke entydig: $\pi = a\,\pi^{(1)} + (1 - a)\,\pi^{(2)}$ for $0 \le a \le 1$ | Nej: grænsen afhænger af starten |

Andelen af tiden, kæden i det lange løb er i tilstand $j$, er $\pi_j$.

## Absorption og ventetider (første skridt-analyse) {#mk-absorption}

*[IPSR] 11.2.5 Using the law of total probability with recursion (absorption probabilities, mean hitting times, mean return times).*

Idéen er at betinge med det første skridt (loven om total sandsynlighed).

**Absorptionssandsynlighed.** Lad $a_i = P(\text{kæden når } l \text{ før de andre lukkede klasser} \mid X_0 = i)$. Så er

$$a_l = 1, \qquad a_j = 0 \text{ for tilstande, hvorfra } l \text{ ikke kan nås}, \qquad a_i = \sum_{k \in S} p_{ik}\, a_k \text{ ellers}.$$

**Middelventetid.** Lad $t_i = E[\text{antal skridt, til kæden rammer } l \mid X_0 = i]$. Så er

$$t_l = 0, \qquad t_i = 1 + \sum_{k \in S} p_{ik}\, t_k \text{ for } i \ne l.$$

Tallet 1 er det skridt, der lige er taget. Kan kæden undgå $l$ for altid, er $t_i = \infty$.

**Forventet tid til absorption** er det samme med $t_i = 0$ for alle absorberende (rekurrente) tilstande.

**Middelventetid tilbage** (mean return time) til $l$:

$$r_l = 1 + \sum_{k \in S} p_{lk}\, t_k, \qquad r_l = \frac{1}{\pi_l} \text{ for en endelig irreducibel kæde}.$$

På besvarelsen: skriv ligningssystemet op, og løs det i R med `solve(A, b)`.
