# Kapitel 8: Statistisk inferens

## Estimatorer: bias, varians og MSE {#estimator}

*[IPSR] 8.2.1 Evaluating estimators, 8.2.2 Point estimators for mean and variance.*

En estimator $\hat\Theta$ for $\theta$ er en funktion af stikprøven $X_1, \ldots, X_n$.

| Begreb | Formel |
|---|---|
| Bias | $B(\hat\Theta) = E[\hat\Theta] - \theta$. Unbiased (central), hvis $B = 0$ for alle $\theta$ |
| Mean squared error | $\operatorname{MSE}(\hat\Theta) = E[(\hat\Theta - \theta)^2] = \operatorname{Var}(\hat\Theta) + B(\hat\Theta)^2$ |
| Konsistent | $\hat\Theta_n \to \theta$ i sandsynlighed (Ugeseddel 10). Nok: $\operatorname{MSE} \to 0$ |

For en lineær estimator $\hat\Theta = \sum a_i X_i$ med uafhængige, ens fordelte $X_i$:

$$E[\hat\Theta] = \Big(\sum a_i\Big) E[X_1], \qquad \operatorname{Var}(\hat\Theta) = \Big(\sum a_i^2\Big) \operatorname{Var}(X_1).$$

- $\bar X$ er unbiased for $\mu$ med $\operatorname{Var}(\bar X) = \sigma^2/n$.
- $S^2 = \frac{1}{n-1}\sum (X_i - \bar X)^2$ er unbiased for $\sigma^2$. Med $\frac1n$ i stedet er den biased.
- Sammenligning af to estimatorer: mindst MSE er bedst. Er begge unbiased, er det den med mindst varians.

## Maksimum likelihood (MLE) {#mle}

*[IPSR] 8.2.3 Maximum likelihood estimation.*

1. Likelihood: $L(\theta) = \prod_{i=1}^n f(x_i; \theta)$ (PMF eller tæthed).
2. Log-likelihood: $\ell(\theta) = \sum_{i=1}^n \ln f(x_i; \theta)$.
3. Løs $\ell'(\theta) = 0$, og tjek, at det er et maksimum.

| Model | MLE |
|---|---|
| $\text{Bernoulli}(p)$ | $\hat p = \bar x$ |
| $\text{Binomial}(m, p)$, $m$ kendt | $\hat p = \bar x / m$ |
| $\text{Poisson}(\lambda)$ | $\hat\lambda = \bar x$ |
| $\text{Geometric}(p)$ | $\hat p = 1/\bar x$ |
| $\text{Exponential}(\lambda)$ | $\hat\lambda = 1/\bar x$ |
| $N(\mu, \sigma^2)$ | $\hat\mu = \bar x$, $\hat\sigma^2 = \frac1n\sum (x_i - \bar x)^2$ (biased) |
| $\text{Uniform}(0, \theta)$ | $\hat\theta = \max x_i$ (ikke ved differentiation) |

Eksempel (Sommer 2024): $f(x; \theta) = (\theta + 1)x^\theta$ på $[0, 1]$ og én observation $x = 0.91$ giver $\ell'(\theta) = \frac{1}{\theta + 1} + \ln x = 0$, altså $\hat\theta = -\frac{1}{\ln 0.91} - 1 \approx 9.603$.

## Konfidensintervaller {#konfidensinterval}

*[IPSR] 8.3.2 Finding interval estimators, 8.3.3 Confidence intervals for normal samples.*

| Model | $(1 - \alpha)$-konfidensinterval for $\mu$ |
|---|---|
| $N(\mu, \sigma^2)$, kendt $\sigma^2$ | $\bar X \pm z_{\alpha/2}\,\frac{\sigma}{\sqrt n}$ |
| $N(\mu, \sigma^2)$, ukendt $\sigma^2$ | $\bar X \pm t_{\alpha/2,\,n-1}\,\frac{S}{\sqrt n}$ |
| Stor stikprøve, vilkårlig fordeling | $\bar X \pm z_{\alpha/2}\,\frac{S}{\sqrt n}$ (CLT) |
| Andel $p$ | $\hat p \pm z_{\alpha/2}\sqrt{\frac{\hat p(1 - \hat p)}{n}}$ |

$z_{\alpha/2} = \Phi^{-1}(1 - \alpha/2)$, fx $z_{0.025} = 1.96$, og $t_{\alpha/2, n-1}$ er fraktilen i $t$-fordelingen med $n - 1$ frihedsgrader. I R: `qnorm(1 - alpha/2)` og `qt(1 - alpha/2, df = n - 1)`.

**Interval for variansen $\sigma^2$** (normalfordelte data, $\mu$ ukendt). Den pivotale størrelse er $Q = \frac{(n-1)S^2}{\sigma^2} \sim \chi^2(n - 1)$ ([IPSR] Theorem 8.3), og

$$\left[\frac{(n-1)S^2}{\chi^2_{\alpha/2,\,n-1}},\ \frac{(n-1)S^2}{\chi^2_{1-\alpha/2,\,n-1}}\right].$$

$\chi^2_{p,\,n-1}$ har arealet $p$ til **højre**, så den store fraktil står i venstre grænse. I R: `(n - 1) * s2 / qchisq(c(1 - alpha/2, alpha/2), df = n - 1)`. Intervallet for $\sigma$ fås ved at tage kvadratroden af begge grænser. Det er ikke symmetrisk om $s^2$, fordi $\chi^2$-fordelingen er skæv.

**Hvad et konfidensinterval betyder**: intervallet er tilfældigt, parameteren er fast. Laves intervallet på samme måde i mange gentagne forsøg, indeholder ca. $(1 - \alpha) \cdot 100\,\%$ af intervallerne den sande parameter. Det betyder ikke, at $\mu$ ligger i netop dette interval med sandsynlighed 95 %.

## Pivot og pivotmetoden {#pivot}

*[IPSR] 8.3.2 Finding interval estimators.*

En **pivot** $Q = Q(X_1, \dots, X_n, \theta)$ er en stokastisk variabel, der

1. er en funktion af data $X_1, \dots, X_n$ og den ukendte parameter $\theta$, men ikke af andre ukendte parametre, og
2. har en fordeling, der ikke afhænger af $\theta$ (eller andre ukendte parametre).

**Pivotmetoden** i tre trin: find en pivot $Q$; find $q_l, q_h$ med $P(q_l \le Q \le q_h) = 1 - \alpha$; omskriv uligheden til $P(\hat\Theta_l \le \theta \le \hat\Theta_h) = 1 - \alpha$.

| Model | Pivot | Konfidensinterval for $\theta$ |
|---|---|---|
| $N(a\theta, b\theta^2)$ | $Q = \frac{\bar X - a\theta}{\theta\sqrt{b/n}} = \frac{c\bar X}{\theta} - k \sim N(0, 1)$, $c = \sqrt{n/b}$, $k = ac$ | $\left[\frac{c}{k + z_{\alpha/2}}\bar X,\ \frac{c}{k - z_{\alpha/2}}\bar X\right]$, når $k > z_{\alpha/2}$ |
| $N(a\theta, \sigma^2)$, kendt $\sigma^2$ | $Q = \frac{\bar X - a\theta}{\sigma/\sqrt n} \sim N(0, 1)$ | $\frac{1}{a}\left[\bar X - z_{\alpha/2}\frac{\sigma}{\sqrt n},\ \bar X + z_{\alpha/2}\frac{\sigma}{\sqrt n}\right]$ for $a > 0$ |
| Exponential$(\theta)$ | $Q = \theta(X_1 + \dots + X_n) \sim \text{Gamma}(n, 1)$ | $\left[\frac{\gamma_{1-\alpha/2,\,n}}{X_1 + \dots + X_n},\ \frac{\gamma_{\alpha/2,\,n}}{X_1 + \dots + X_n}\right]$ |

Eksempel (Vinter 2024/25 Opg 5): $X_i \sim N(4\theta, \theta^2)$, $n = 9$ giver $\bar X \sim N(4\theta, \theta^2/9)$ og $Q = \frac{3\bar X}{\theta} - 12 \sim N(0, 1)$. Fra $12 - z_{0.025} \le \frac{3\bar X}{\theta} \le 12 + z_{0.025}$ fås intervallet $\left[\frac{3}{12 + z_{0.025}}\bar X,\ \frac{3}{12 - z_{0.025}}\bar X\right]$. Pas på: når man tager det reciprokke af positive tal, vender ulighederne.

**Test med intervallet**: $H_0: \theta = \theta_0$ mod $H_1: \theta \ne \theta_0$ forkastes på niveau $\alpha$ præcis når $\theta_0$ ligger uden for $(1 - \alpha)$-intervallet.

## Hypotesetest for middelværdien {#hypotesetest}

*[IPSR] 8.4.2 General setting and definitions, 8.4.3 Hypothesis testing for the mean.*

1. Statistisk model, fx $X_1, \ldots, X_n$ uafhængige $N(\mu, \sigma^2)$ med ukendt $\sigma^2$.
2. Hypoteser $H_0: \mu = \mu_0$ og $H_1: \mu \ne \mu_0$ (eller $>$, $<$).
3. Teststørrelse $W = \frac{\bar X - \mu_0}{S/\sqrt n}$, som under $H_0$ er $t(n - 1)$ (normal, ukendt varians) eller $N(0, 1)$ (kendt varians eller stort $n$).
4. Acceptområde ved niveau $\alpha$:

| $H_1$ | Accepter $H_0$, hvis |
|---|---|
| $\mu \ne \mu_0$ | $\lvert W \rvert \le z_{\alpha/2}$ (eller $t_{\alpha/2,\,n-1}$) |
| $\mu > \mu_0$ | $W \le z_\alpha$ |
| $\mu < \mu_0$ | $W \ge -z_\alpha$ |

5. Konklusion i ord, fx "$H_0$ kan ikke forkastes på niveau 5 %".

**Signifikansniveauet** $\alpha$ er sandsynligheden for at forkaste $H_0$, når $H_0$ er sand (type I-fejl). Tosidet test på niveau $\alpha$ accepterer $H_0$ præcis når $\mu_0$ ligger i $(1 - \alpha)$-konfidensintervallet.

Andel: $W = \frac{\hat p - p_0}{\sqrt{p_0(1 - p_0)/n}} \approx N(0, 1)$ under $H_0: p = p_0$.

## p-værdi {#p-vaerdi}

*[IPSR] 8.4.4 P-values.*

p-værdien er sandsynligheden under $H_0$ for at få en teststørrelse, der er mindst lige så ekstrem som den observerede:

$$\text{tosidet: } p = 2P(|W| \ge |w|), \qquad H_1: \mu > \mu_0: \ p = P(W \ge w).$$

Forkast $H_0$ på niveau $\alpha$ præcis når $p < \alpha$.

Faldgrube (multiple choice): p-værdien er **ikke** sandsynligheden for, at $H_0$ er sand.

## Test med kritisk værdi: type I- og II-fejl og styrke {#kritisk-vaerdi}

*[IPSR] 8.4.2 General setting and definitions (Example 8.23).*

Et test er en regel: accepter $H_0$, hvis teststørrelsen $T$ ligger i acceptområdet, fx $T \le c$. Tallet $c$ er den kritiske værdi.

| | $H_0$ er sand | $H_1$ er sand |
|---|---|---|
| Testet accepterer $H_0$ | Rigtigt | **Type II-fejl**, sandsynlighed $\beta$ |
| Testet forkaster $H_0$ | **Type I-fejl**, sandsynlighed $\alpha$ | Rigtigt, sandsynlighed $1 - \beta$ (styrken) |

For testet "accepter $H_0$, hvis $T \le c$":

$$\alpha = P(\text{type I-fejl}) = P(T > c \mid H_0), \qquad \beta = P(\text{type II-fejl}) = P(T \le c \mid H_1), \qquad \text{styrke} = 1 - \beta = P(T > c \mid H_1).$$

Fremgangsmåde:

1. Find fordelingen af $T$ under $H_0$ og under $H_1$.
2. Skriv $\alpha = P(T > c \mid H_0)$ som en formel i $c$, sæt den lig med det ønskede niveau, og løs for $c$.
3. Sammenlign den observerede værdi med $c$: ligger den i forkastelsesområdet, forkastes $H_0$.
4. Styrken regnes med fordelingen under $H_1$ og det fundne $c$.

| Teststørrelse | $P(T > c)$ | $c$ ved niveau $\alpha$ | R |
|---|---|---|---|
| $X \sim \text{Exponential}(\lambda)$ | $e^{-\lambda c}$ | $-\dfrac{\ln \alpha}{\lambda}$ | `qexp(1 - alpha, lambda)` |
| $\bar X \sim N(\mu, \sigma^2/n)$ | $1 - \Phi\!\left(\dfrac{c - \mu}{\sigma/\sqrt n}\right)$ | $\mu_0 + z_\alpha \dfrac{\sigma}{\sqrt n}$ | `qnorm(1 - alpha, mu0, sigma/sqrt(n))` |
| $X \sim \chi^2(k)$ | $1 - F_{\chi^2(k)}(c)$ | $\chi^2_{\alpha,\,k}$ | `qchisq(1 - alpha, k)` |
| $X$ med tæthed $f$ på $(a, b)$ | $\int_c^b f(x)\,dx$ | Løs ligningen | `uniroot` |

Der er en afvejning mellem $\alpha$ og $\beta$: gøres $c$ større, bliver $\alpha$ mindre, men $\beta$ større. Er $H_1$ sammensat (fx $\lambda < 2$), afhænger $\beta$ af den sande værdi af parameteren, og styrken kan kun regnes for én værdi ad gangen.

## Simpel lineær regression {#regression}

*[IPSR] 8.5.1 Simple linear regression model, 8.5.2 The first method for finding β₀ and β₁, 8.5.3 The method of least squares.*

Model for dataparrene $(x_1, y_1), \ldots, (x_n, y_n)$:

$$Y_i = \beta_0 + \beta_1 x_i + \varepsilon_i, \qquad \varepsilon_1, \ldots, \varepsilon_n \text{ uafhængige } N(0, \sigma^2).$$

$\beta_0$ er afskæringen og $\beta_1$ hældningen. $x_i$ er faste tal, og $Y_i \sim N(\beta_0 + \beta_1 x_i, \sigma^2)$ er uafhængige.

Estimaterne (mindste kvadrater, og de samme som maksimum likelihood-estimaterne):

$$\hat\beta_1 = \frac{s_{xy}}{s_{xx}}, \qquad \hat\beta_0 = \bar y - \hat\beta_1 \bar x,$$

$$s_{xx} = \sum_{i=1}^{n} (x_i - \bar x)^2, \qquad s_{xy} = \sum_{i=1}^{n} (x_i - \bar x)(y_i - \bar y), \qquad s_{yy} = \sum_{i=1}^{n} (y_i - \bar y)^2.$$

| Begreb | Formel |
|---|---|
| Regressionslinjen | $\hat y = \hat\beta_0 + \hat\beta_1 x$ |
| Forudsigelse for et givet $x$ | Indsæt $x$ i linjen |
| Fittet værdi | $\hat y_i = \hat\beta_0 + \hat\beta_1 x_i$ |
| Residual | $e_i = y_i - \hat y_i$, og $\sum e_i = 0$ |
| Hældningen i ord | Når $x$ vokser med 1, vokser $\hat y$ med $\hat\beta_1$ |

Hvorfor mindste kvadrater = maksimum likelihood: log-likelihooden er

$$\ell(\beta_0, \beta_1) = -\frac{n}{2}\ln(2\pi\sigma^2) - \frac{1}{2\sigma^2}\sum_{i=1}^{n} (y_i - \beta_0 - \beta_1 x_i)^2,$$

som er størst, når kvadratsummen $\sum (y_i - \beta_0 - \beta_1 x_i)^2$ er mindst.

I R: `lm(y ~ x)` giver $\hat\beta_0$ (Intercept) og $\hat\beta_1$ (x).

## Hældningen og afskæringen som estimatorer {#regression-estimator}

*[IPSR] kapitel 8, Problem 23 og 24 (end of chapter problems).*

Fordi $\sum (x_i - \bar x) = 0$, er $\hat\beta_1 = \frac{1}{s_{xx}} \sum (x_i - \bar x) Y_i$ en linearkombination af uafhængige normalfordelte variable. Derfor:

| Estimator | Middelværdi | Varians = MSE | Fordeling |
|---|---|---|---|
| $\hat\beta_1$ | $\beta_1$ (unbiased) | $\dfrac{\sigma^2}{s_{xx}}$ | $N\!\left(\beta_1, \dfrac{\sigma^2}{s_{xx}}\right)$ |
| $\hat\beta_0$ | $\beta_0$ (unbiased) | $\sigma^2\left(\dfrac{1}{n} + \dfrac{\bar x^2}{s_{xx}}\right) = \dfrac{\sigma^2 \sum x_i^2}{n\, s_{xx}}$ | Normal |

Udledningen for hældningen:

$$E[\hat\beta_1] = \frac{1}{s_{xx}} \sum (x_i - \bar x)(\beta_0 + \beta_1 x_i) = \beta_1, \qquad \text{Var}(\hat\beta_1) = \frac{1}{s_{xx}^2} \sum (x_i - \bar x)^2 \sigma^2 = \frac{\sigma^2}{s_{xx}}.$$

Bias er 0, så $\operatorname{MSE}(\hat\beta_1) = \text{Var}(\hat\beta_1) + B(\hat\beta_1)^2 = \sigma^2 / s_{xx}$. Jo mere spredte $x$-værdierne er (stort $s_{xx}$), jo mere præcis er hældningen.

## Coefficient of determination {#r2}

*[IPSR] 8.5.2 Coefficient of determination (R-squared).*

$$r^2 = \frac{s_{xy}^2}{s_{xx}\, s_{yy}}, \qquad 0 \le r^2 \le 1.$$

$r^2$ er den andel af variationen i $y$, som den lineære sammenhæng med $x$ forklarer. Tæt på 1: punkterne ligger tæt på linjen, og modellen passer godt. Tæt på 0: $x$ forklarer næsten intet af variationen i $y$.

$r^2$ er kvadratet på den empiriske korrelationskoefficient mellem $x$ og $y$. I R: `summary(lm(y ~ x))$r.squared` eller `cor(x, y)^2`.
