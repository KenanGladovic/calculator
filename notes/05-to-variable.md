# Kapitel 5: To stokastiske variable

## Simultan PMF og marginaler {#simultan-pmf}

*[IPSR] 5.1.1 Joint probability mass function (PMF), Marginal PMFs.*

For to diskrete variable er den simultane PMF

$$p_{X,Y}(x, y) = P(X = x, Y = y).$$

Den skrives som en tabel med $x$ i rækkerne og $y$ i søjlerne. Alle celler er $\ge 0$, og summen af alle celler er 1.

- $P((X, Y) \in A) = \sum_{(x, y) \in A} p_{X,Y}(x, y)$: læg cellerne sammen, der opfylder hændelsen.
- Marginalerne er række- og søjlesummer (loven om total sandsynlighed):

$$P_X(x) = \sum_y p_{X,Y}(x, y), \qquad P_Y(y) = \sum_x p_{X,Y}(x, y).$$

Mangler celler, og kender man marginalerne, så find en række eller søjle med kun én ukendt celle: cellen er marginalen minus de kendte celler. Den sidste celle kan også findes ud fra, at summen er 1.

## Betinget PMF {#betinget-pmf}

*[IPSR] 5.1.3 Conditioning and independence, Conditional PMF.*

$$P_{X|Y}(x \mid y) = \frac{p_{X,Y}(x, y)}{P_Y(y)}, \qquad E[X \mid Y = y] = \sum_x x\,P_{X|Y}(x \mid y).$$

I tabellen: tag søjlen for $Y = y$ og del hver celle med søjlens sum. Generelt er $P(A \mid B) = P(A \cap B)/P(B)$, også når $A$ og $B$ er hændelser i både $x$ og $y$.

## Uafhængighed af to variable {#uafh-to}

*[IPSR] 5.1.3 Independent random variables, 5.2.3 Independent random variables.*

$X$ og $Y$ er uafhængige, hvis

$$p_{X,Y}(x, y) = P_X(x)\,P_Y(y) \quad \text{for alle } x, y \qquad (\text{kontinuert: } f_{X,Y}(x, y) = f_X(x)\,f_Y(y)).$$

- Ét modeksempel er nok til at vise, at de **ikke** er uafhængige: én celle, hvor $p_{X,Y}(x, y) \ne P_X(x)P_Y(y)$.
- For at vise, at de **er** uafhængige, skal det gælde i alle celler.
- Faldgrube: $\operatorname{Cov}(X, Y) = 0$ er ikke nok til uafhængighed.
- Kontinuert: er $R_{XY}$ ikke et rektangel (fx $0 < y < x < 1$), er $X$ og $Y$ ikke uafhængige. Find et punkt uden for området, hvor begge marginaler er positive.
- To hændelser $A$ og $B$ er uafhængige, hvis $P(A \cap B) = P(A)P(B)$. Det kan gælde for $\{X = 1\}$ og $\{Y = 2\}$, selvom $X$ og $Y$ ikke er uafhængige.

## Uafhængighed generelt {#uafh-generelt}

*Ugeseddel 8, Uafhængighed generelt.*

For to variable er følgende ens (alle betyder, at $X$ og $Y$ er uafhængige):

$$F_{X,Y}(x, y) = F_X(x)F_Y(y) \iff P(X \in A, Y \in B) = P(X \in A)P(Y \in B) \iff E[f(X)g(Y)] = E[f(X)]\,E[g(Y)]$$

for alle $x, y$, alle mængder $A, B$ og alle (pæne) funktioner $f, g$.

Hurtig test for kontinuerte variable: kan tætheden skrives som et produkt

$$f_{X,Y}(x, y) = g(x)\,h(y) \quad \text{for alle } (x, y),$$

så er $X$ og $Y$ uafhængige. Husk, at "0 ellers" er en del af tætheden: er $R_{XY}$ ikke et rektangel (fx $0 < y < x < 1$), kan den ikke skrives sådan.

## Funktioner af uafhængige variable (Sætning A′) {#saetning-a2}

*Ugeseddel 9, Sætning A′.*

Er $X_1, \ldots, X_n$ uafhængige, så er funktioner af **forskellige** grupper af dem også uafhængige. Fx er $X_1^2$ og $\sin(X_2)$ uafhængige, og $X_1 + X_2$ og $X_3 X_4$ er uafhængige.

Det er variabel-udgaven af Sætning A fra Ugeseddel 2. Den bruges fx til

- $E[X Y^2] = E[X]\,E[Y^2]$, når $X$ og $Y$ er uafhængige (fordi $X$ og $Y^2$ er uafhængige)
- $\min\{X_1, X_2\} > y$ præcis når $X_1 > y$ og $X_2 > y$, så $P(\min > y) = P(X_1 > y)\,P(X_2 > y)$

## LOTUS og funktioner af to variable {#lotus-to}

*[IPSR] 5.1.4 Functions of two random variables, 5.2.4 Functions of two continuous random variables.*

$$E[g(X, Y)] = \sum_x \sum_y g(x, y)\,p_{X,Y}(x, y), \qquad E[g(X, Y)] = \iint g(x, y)\,f_{X,Y}(x, y)\,dx\,dy.$$

- Linearitet: $E[aX + bY + c] = aE[X] + bE[Y] + c$, også når $X$ og $Y$ er afhængige.
- Uafhængige: $E[XY] = E[X]E[Y]$, og generelt $E[g(X)h(Y)] = E[g(X)]\,E[h(Y)]$.
- Fordelingen af $Z = g(X, Y)$ (diskret): for hver værdi $z$ lægges cellerne sammen, hvor $g(x, y) = z$. Den simultane PMF for $(Z, Y)$ findes på samme måde, med én celle for hvert par $(z, y)$. Fx kommer $|X| = 1$ fra både $x = -1$ og $x = 1$.

## Simultan tæthed og marginaler {#simultan-pdf}

*[IPSR] 5.2.1 Joint probability density function (PDF), Marginal PDFs.*

$X$ og $Y$ har simultan tæthed $f_{X,Y}$, hvis

$$P((X, Y) \in A) = \iint_A f_{X,Y}(x, y)\,dx\,dy, \qquad \iint_{\mathbb{R}^2} f_{X,Y}(x, y)\,dx\,dy = 1.$$

Står der en konstant $c$ i tætheden, findes den ud fra, at integralet over området er 1.

Marginalerne fås ved at integrere den anden variabel ud:

$$f_X(x) = \int_{-\infty}^{\infty} f_{X,Y}(x, y)\,dy, \qquad f_Y(y) = \int_{-\infty}^{\infty} f_{X,Y}(x, y)\,dx.$$

Husk "0 ellers" og værdimængden $R_X$ i svaret.

## Grænser og skitse af integrationsområdet {#omraade}

*[IPSR] 5.2.1 Joint probability density function (PDF).*

Opgaver som "Beregn $P(Y \le 2X^2)$. Lav en skitse, der viser integrationsområdet" løses sådan:

1. Tegn området $D$, hvor $f > 0$, og hændelsen $A$. Integrationsområdet er $D \cap A$.
2. Vælg den ydre variabel. Dens grænser er tal. Den indre variabels grænser er funktioner af den ydre: for fast $x$ går $y$ fra den **største** nedre grænse til den **mindste** øvre grænse.
3. Skifter det, hvilken grænse der er størst (fx $2x^2$ og $x$ skærer i $x = 1/2$), deles integralet op i to.
4. Regn det indre integral med den ydre variabel som konstant, og derefter det ydre.

Eksempel, $D = \{0 \le y \le x \le 1\}$ og $A = \{y \le 2x^2\}$:

$$P(Y \le 2X^2) = \int_0^{1/2} \int_0^{2x^2} f\,dy\,dx + \int_{1/2}^1 \int_0^{x} f\,dy\,dx.$$

Til $f_Y(y)$ skal området beskrives "den anden vej": løs ulighederne for $x$. Fx giver $0 \le y \le x^2$ med $0 \le x \le 1$ grænserne $\sqrt{y} \le x \le 1$ for $0 \le y \le 1$.

## Betinget tæthed {#betinget-pdf}

*[IPSR] 5.2.3 Conditioning and independence, Conditional PDF.*

$$f_{X|Y}(x \mid y) = \frac{f_{X,Y}(x, y)}{f_Y(y)}, \qquad E[X \mid Y = y] = \int x\,f_{X|Y}(x \mid y)\,dx.$$

Sæt $y$ ind i den simultane tæthed, og del med tallet $f_Y(y)$. Den betingede tæthed er en tæthed i $x$ alene, og den er kun positiv for de $x$, hvor $(x, y) \in D$.

## Kovarians og korrelation {#kovarians}

*[IPSR] 5.3.1 Covariance and correlation.*

$$\operatorname{Cov}(X, Y) = E[(X - EX)(Y - EY)] = E[XY] - E[X]\,E[Y].$$

Regneregler ([IPSR] Lemma 5.3):

- $\operatorname{Cov}(X, X) = \operatorname{Var}(X)$ og $\operatorname{Cov}(X, Y) = \operatorname{Cov}(Y, X)$
- Uafhængige: $\operatorname{Cov}(X, Y) = 0$ (men ikke omvendt)
- Konstanter forsvinder: $\operatorname{Cov}(X + c, Y) = \operatorname{Cov}(X, Y)$, og $\operatorname{Cov}(X, c) = 0$
- Lineær i hver plads: $\operatorname{Cov}(aX + bY, Z) = a\operatorname{Cov}(X, Z) + b\operatorname{Cov}(Y, Z)$

Derfor

$$\operatorname{Cov}(aX + bY + c,\ dX + eY + f) = ad\operatorname{Var}(X) + be\operatorname{Var}(Y) + (ae + bd)\operatorname{Cov}(X, Y).$$

Variansen af en sum ([IPSR] (5.21)):

$$\operatorname{Var}(aX + bY) = a^2\operatorname{Var}(X) + b^2\operatorname{Var}(Y) + 2ab\operatorname{Cov}(X, Y).$$

Korrelationen er kovariansen af de standardiserede variable, og den ligger altid mellem $-1$ og $1$:

$$\rho(X, Y) = \frac{\operatorname{Cov}(X, Y)}{\sqrt{\operatorname{Var}(X)\operatorname{Var}(Y)}}.$$

Faldgrube: $\operatorname{Cov}(X + 2, Y + 3) = \operatorname{Cov}(X, Y)$. Konstanterne giver ikke ekstra led.

Med kvadrater, fx $\operatorname{Cov}(X - Y^2, X + Y^2)$ for uafhængige $X, Y \sim N(0, 1)$: gang ud, og brug momenterne $E[Y^2] = 1$ og $E[Y^4] = 3$.

## Betinget forventning og total varians {#total-varians}

*[IPSR] 5.1.5 Conditional expectation (revisited) and conditional variance: Law of iterated expectations, Law of total variance.*

Når $Y$ afhænger af $X$ i to trin (fx $Y \mid X = x \sim N(x, 1)$):

$$E[Y] = E\big[E[Y \mid X]\big], \qquad \operatorname{Var}(Y) = E\big[\operatorname{Var}(Y \mid X)\big] + \operatorname{Var}\big(E[Y \mid X]\big).$$

1. Find $E[Y \mid X = x]$ og $\operatorname{Var}(Y \mid X = x)$ fra formlerne for fordelingen af $Y$ givet $X = x$.
2. Erstat $x$ med $X$, og tag middelværdien over $X$.

Eksempel: $X \sim \text{Exponential}(3)$ og $Y \mid X = x \sim N(x, 1)$ giver $E[Y] = E[X] = 1/3$ og $\operatorname{Var}(Y) = E[1] + \operatorname{Var}(X) = 1 + 1/9 = 10/9$.
