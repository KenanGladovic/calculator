# Multiple choice

Ikke fra [IPSR]. Hjælp til opgaverne "List uden argumenter alle korrekte udsagn blandt de 10 nedenstående".

## Sådan læses multiple choice-tjekket {#mc-tjek}

Hvert udsagn får en af disse domme:

| Dom | Betyder |
|---|---|
| Sikkert sand | Eksakt regnet, eller simuleret så præcist, at hele usikkerhedsintervallet ligger inden for tolerancen |
| Sikkert falsk | Eksakt forkert, eller hele usikkerhedsintervallet ligger uden for tolerancen |
| I tvivl | Simuleringen kan ikke afgøre det. Regn det eksakt i hånden |
| Sand for alle afprøvede værdier | Gælder for de parameterværdier, der er prøvet. Det er **ikke** et bevis |
| Kan ikke tjekkes | Fx er den fælles fordeling af to variable ikke givet |

- **Eksakt først.** Diskrete variable opremses (den simultane PMF opstilles), polynomier regnes med momenter, produkter af funktioner af uafhængige variable faktoriseres ($E[f(X)g(Y)] = E[f(X)]E[g(Y)]$, Ugeseddel 8), lineære kombinationer af normalfordelte er normalfordelte, og én eller to kontinuerte variable integreres numerisk.
- **Simulering kun til sidst.** Usikkerheden findes ved at dele simuleringen i 100 portioner. Dommen bruger $\pm 4$ standardfejl, fordi der er 10 udsagn: med $\pm 2$ ville et af dem ofte blive forkert ved et tilfælde.
- **Tolerancen** afhænger af, hvordan tallet er skrevet. $0.57$ er afrundet til to decimaler, så forskelle under $0.005$ tæller som lighed. $2/3$ og $e^{-3}$ er eksakte.
- Simulering kan aldrig vise, at to tal er præcis ens, eller skelne $<$ fra $\le$. Derfor står sådanne udsagn som "i tvivl", hvis der ikke findes en eksakt metode.
- **Uafhængighed skal skrives** i scenariet. Er X og Z ikke erklæret uafhængige, tjekkes intet, der kræver deres fælles fordeling.

## Multiple choice: typiske fælder {#mc-faelder}

| Udsagn | Rigtigt eller forkert |
|---|---|
| $X_1, \ldots, X_k$ uafhængige $N(0, 1)$ ⇒ $X_1^2 + \dots + X_k^2 \sim \chi^2(k)$ | Rigtigt. Kun **standard**normale: $\left(\frac{X - \mu}{\sigma}\right)^2 \sim \chi^2(1)$, ikke $X^2$ |
| $\frac{\bar X - \mu}{S/\sqrt n} \sim t(n - 1)$ for normalfordelte | Rigtigt. Med kendt $\sigma$ i stedet for $S$ er den $N(0, 1)$ |
| $aX + bY + c$ for uafhængige normalfordelte | $N(a\mu_X + b\mu_Y + c,\ a^2\sigma_X^2 + b^2\sigma_Y^2)$. Fortegnet på $b$ forsvinder i variansen: $\operatorname{Var}(X - Y) = \operatorname{Var}(X) + \operatorname{Var}(Y)$ |
| Poisson$(\lambda_1)$ + Poisson$(\lambda_2)$ uafhængige | Poisson$(\lambda_1 + \lambda_2)$. Men $Y - X$ er **ikke** Poisson (kan være negativ), og $2X$ er ikke Poisson |
| $P(A \cup B) = P(A)P(B)$ | Forkert. For uafhængige er $P(A \cup B) = P(A) + P(B) - P(A)P(B)$ |
| $\operatorname{Cov}(X + 2, Y + 3)$ | $= \operatorname{Cov}(X, Y)$. Konstanter giver ingen ekstra led, og $\operatorname{Cov}(X, 3) = 0$ |
| $\operatorname{Var}(aX + b)$ | $= a^2 \operatorname{Var}(X)$. Konstanten $b$ forsvinder, og $a$ kommer i anden |
| $\operatorname{Cov}(X, Y) = 0$ ⇒ uafhængige | Forkert. Det omvendte gælder: uafhængige ⇒ $\operatorname{Cov} = 0$ |
| $E[f(X)g(Y)] = E[f(X)]E[g(Y)]$ | Rigtigt, når $X$ og $Y$ er uafhængige (Ugeseddel 8). Men $E\left[\frac{f(X)}{g(Y)}\right] \ne \frac{E[f(X)]}{E[g(Y)]}$ |
| 95 %-konfidensintervallet indeholder $\mu$ med sandsynlighed 95 % | Forkert formuleret. Intervallet er tilfældigt, $\mu$ er fast: 95 % af intervallerne, lavet på denne måde, indeholder $\mu$ |
| p-værdien er sandsynligheden for, at $H_0$ er sand | Forkert. Den er sandsynligheden under $H_0$ for et resultat mindst lige så ekstremt som det observerede |
| Signifikansniveau $\alpha$ | Sandsynligheden for type I-fejl: at forkaste $H_0$, når $H_0$ er sand. Type II-fejl: at acceptere $H_0$, når $H_1$ er sand |
| $S^2 = \frac{1}{n-1}\sum (X_i - \bar X)^2$ | Unbiased for $\sigma^2$, men **ikke** MLE. MLE for normalfordelingen bruger $\frac1n$ og er biased |
| Hukommelsesløshed | Gælder for Exponential ($P(X > s + t \mid X > s) = P(X > t)$) og Geometric, ikke for Poisson |
| Medianen af en diskret variabel | Kan være ikke-entydig (Ugeseddel 4 og 7) |
