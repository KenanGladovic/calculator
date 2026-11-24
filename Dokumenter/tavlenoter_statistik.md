# Tavlenoter – Sandsynlighedsteori og Statistik (Aarhus Universitet, Markus Kiderlen)

Transskriberet fra billeder af tavlen. Steder der var svære at læse, er markeret med `[?]`.
Notation: `Σ` = sum over i = 1..n, `x̄` = gennemsnit af x, `Φ` = fordelingsfunktionen for N(0,1).

---

## 1. Brug af R – stikprøvestørrelser og lineær regression

| Størrelse | Matematik | R |
|---|---|---|
| Stikprøvevariansen for x | `1/(n-1) · Σ (x_i - x̄)^2` | `var(x)`  (≠ Var(X)) |
| Stikprøvecovarians | `1/(n-1) · Σ (y_i - ȳ)(x_i - x̄)` | `cov(x, y)` |
| Stikprøvecorrelation | `r = [1/(n-1) · Σ (y_i - ȳ)(x_i - x̄)] / ( sqrt(1/(n-1) · Σ (x_i - x̄)^2) · sqrt(1/(n-1) · Σ (y_i - ȳ)^2) )` | `cor(x, y)` |

Bemærk: `var(x)` i R er **stikprøvevariansen** af data – ikke den teoretiske varians Var(X) for den stokastiske variabel.

Estimater for regressionslinjen y = β0 + β1·x:

```r
x = c(...)
y = c(...)
h_beta1 = cov(x, y) / var(x)
h_beta0 = mean(y) - h_beta1 * mean(x)
```

---

## 2. Diskrete fordelinger

(Tavlen havde også en skitse af en takket kurve, der lignede en random walk / aktiekurs.)

| Fordeling | Beskrivelse |
|---|---|
| X ~ Bernoulli(p) | "binær" |
| X ~ Geometric(p) | "antal uafh. forsøg indtil 1. succes" |
| X ~ Binomial(n, p) | "antal succeser i n uafh. Bernoulli(p)" |

Binomial PMF:

```
P_X(k) = (n choose k) · p^k · (1-p)^(n-k)   for k = 0, 1, ..., n
P_X(k) = 0                                   ellers
```

---

## 3. ADVARSEL: Bogens definition vs. R's definition

Bogen tæller **forsøg**, R tæller **fiaskoer**.

### Geometrisk fordeling

| | Bogen | R |
|---|---|---|
| Definition | X ~ Geometric(p): "antal forsøg til 1. succes" | Y: "antal fiaskoer til 1. succes", Y = X - 1 |
| PMF | P(X = k) = P(X - 1 = k - 1) | = P(Y = k - 1) → `dgeom(k-1, p)` |

### Pascal-fordeling (negativ binomial)

| | Bogen | R |
|---|---|---|
| Definition | X ~ Pascal(m, p): "antal forsøg til m succeser" | Y: "antal fiaskoer til m succeser", Y = X - m |
| PMF | P_X(k) = P(X - m = k - m) | = P(Y = k - m) → `dnbinom(k-m, m, p)` |

(Slide i baggrunden: "Poissonfordeling – Siméon D. Poisson, 1781–1840".)

---

## 4. Kontinuerte fordelinger – middelværdi og varians

| Fordeling | E[X] | Var(X) |
|---|---|---|
| X ~ Uniform(a, b) | (a + b) / 2 | (b - a)^2 / 12 |
| X ~ Exponential(λ) | 1 / λ | 1 / λ^2 |
| Z ~ N(0, 1) | 0 | 1 |
| X ~ N(μ, σ^2) | μ | σ^2 |

---

## 5. Poisson via loven om total sandsynlighed + LOTUS for 2 variable

"Brug af loven om total ss. giver":
- **Mulighed 2:** X ~ Poisson(p·λ)  ('NERDs')
- **Mulighed 3:** giver direkte X ~ Poisson(?)

**Pensum, afsnit 5.1.4 og 5.1.5:** kun 3 ting er pensum:
- (5.5)
- boks s. 242, punkt (3) og (4)

**(5.5) LOTUS for 2 variable:**

```
R_{X,Y} = {(x_1, y_1), (x_2, y_2), ...}

E[g(X, Y)] = Σ_{(x_i, y_i) ∈ R_{X,Y}}  g(x_i, y_i) · P_{X,Y}(x_i, y_i)
```

---

## 6. Afsnit 5.2.3 – Betingede sandsynligheder og uafhængighed

Kontekst: (X, Y) simultant kontinuert.

**Pensum – kun:**
- boks s. 269, punkt 1 + 2
- boks s. 271, punkt 1 + 2
- boks s. 272, (5.16) og (5.17)

**Def:** betinget PDF givet Y = y.

---

## 7. Hypotesetest – kritisk værdi og tommelfingerregler

Udledning af acceptområde (ensidet test, H0: μ ≤ 0):

```
⟺  Φ(c) ≥ 1 - α   ⟺   c ≥ Φ^(-1)(1 - α) = z_α
A = (-∞, z_α]
3. Accepter H0  ⟺  W ≤ z_α
```

### Tommelfingerregler

| Situation | Brug |
|---|---|
| Normalfordeling, **kendt** σ² | fraktiler i N(0,1), dvs. z |
| Asymptotisk (n > 50) | fraktiler i N(0,1), dvs. z |
| Normalfordelt, **ukendt** σ² | fraktiler i T(n-1), dvs. t |
| **Tosidet** test | z_{α/2} eller t_{α/2, n-1} |
| **Ensidet** test | z_α eller t_{α, n-1} |
