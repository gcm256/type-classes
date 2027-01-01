# Factorization and Primality Across Number Systems, Algebraic Structures, Rings, and Fields

| Structure / System | Classification | Factorization & Primality Behavior |
| :--- | :--- | :--- |
| **Positional Bases** (e.g., Binary, Decimal) | Notation / Representation | **Invariant:** Changes digit representation, but leaves the underlying arithmetic and primes untouched. |
| **Standard Integers ($ℤ$)** | Unique Factorization Domain (UFD) | Standard unique prime factorization (Fundamental Theorem of Arithmetic). |
| **Polynomial Rings over Fields ($F[x]$)** | Euclidean Domain (UFD) | Division algorithm works smoothly (PID); unique factorization (into irreducibles) holds (analogously to $ℤ$); primality translates to **irreducible polynomials**.|
| **Polynomial Rings over Integers ($ℤ[x]$)** | Non-PID UFD | Division fails (not a PID), but **Gauss's Lemma** ensures unique factorization (into irreducibles) holds (again analogously to $ℤ$); so primality still translates to **irreducible polynomials**. |
| **Multivariate Polynomials ($F[x_1, \dots, x_n]$)** | Noetherian Ring | Not a PID; unique ideal factorization fails, but governed by **primary decomposition** and algebraic geometry. |
| **Formal Power Series Rings ($F[[x]]$)** | Local Ring / UFD | Infinite series expansion; elements are invertible (units) if and only if their constant term is non-zero. |
| **Principal Ideal Domains(PIDs) & Euclidean Domains** | Abstract Algebraic Class | Systems where every ideal is principal (e.g., $ℤ$, $F[x]$), guaranteeing a division algorithm and unique factorization. |
| **$p$-Adic Systems ($ℤ_p, ℚ_p$)** | Complete Valuation Ring / Field | **Inverted:** Only $p$ remains prime; all other standard primes become invertible units. |
| **Modular Rings (ℤ/nℤ)** | Finite Ring | Governed by zero divisors and ideals; primality maps to prime ideals linked to the prime factors of $n$. |
| **Finite Fields ($𝔽_q$)** | Finite Field | **Element factorization vanishes** (all non-zero elements are units); **polynomial factorization** over $`𝔽_q[x]`$ takes center stage. |
| **Number Fields** (e.g., ℚ, ℚ(√d) ) | Algebraic Number Field | **Field structure:** Element factorization is trivial (all non-zero elements are units). Its associated **Ring of Integers ($𝓞_K$)** governs ideal factorization. |
| **Function Fields** (e.g., $`K(t)`$, $`K(C)`$) | 1D Algebraic Function Field | Geometric twin to number fields; element factorization is trivial, while "primes" (places) correspond to irreducible polynomials plus $`\infty`$ for $`K(t)`$ (genus $`0`$), or points/places on an irreducible curve $`C`$ for finite extensions $`K(C)`$. _($`K(t)`$ is Purely Transcendental Field Extension of $`K`$. It is the field of fractions of $`K[t]`$. And $`K(C)`$ is Finite Extension of $`K(t)`$)._ |
| **Formal Laurent Series Fields ($`F((x))`$)** | Complete Discretely Valued Field _(Non-Archimedean Local Field if $`F = 𝔽_q`$)_ | Field of fractions of $`F[[x]]`$; element factorization is trivial (all non-zero elements are units), while valuation is determined by the lowest power of $`x`$. |
| **Multivariate Rational Function Fields ($`K(t_1, \dots, t_n)`$)** | Higher-Dimensional Function Field _(Transcendence Degree $`n`$)_ | Field of fractions of $`K[t_1, \dots, t_n]`$; "primes" correspond to codimension-$`1`$ subvarieties (hypersurfaces) rather than individual points. |
| **Quotient Polynomial Rings ($`K[x]/(f(x))`$)** | Finite-Dimensional Algebra _(Finite Field $`𝔽_{p^m}`$ if $`K=𝔽_p`$ and $`f`$ irreducible)_ | Arithmetic is taken modulo $`f(x)`$; behaves as a field if and only if $`f(x)`$ is irreducible, otherwise splits into zero divisors governed by the prime factors of $`f(x)`$. |
| **Archimedean Local Fields ($`ℝ, ℂ`$)** | Complete Archimedean Field | Metric completions of $`ℚ`$ at the infinite place; element factorization is completely trivial (all non-zero elements are units) with no discrete valuation or prime ideals. |
| **Quadratic Integer Rings** (ℤ[√d]) | Ring of Quadratic Integers | Split into **UFDs** (e.g., Gaussian integers $ℤ[i]$) and **Non-UFDs** (e.g., $ℤ[\sqrt{-5}]$ where unique factorization fails). |
| **Rings of Integers ($𝓞_K$)** | Dedekind Domain | Generalization of quadratic rings; element unique factorization fails, but **ideal factorization** always succeeds. |
| **Localizations ($ℤ_{(p)}$)** | Local Ring | Zooms in on a single prime $p$ by making all denominators coprime to $p$ invertible, stripping away other prime factors. |
| **Adele Rings ($𝔸_K$)** | Topological Ring | Glues all local fields ($ℚ_p$ and ℝ/ℂ) together to study global-local arithmetic simultaneously. |
| **Non-Commutative Rings** (e.g., Hurwitz Quaternions) | Non-Commutative Domain | Multiplication order matters ($AB \neq BA$); requires specialized frameworks for left- and right-factorization and primality. |

### 🔆 Finite/Infinite vs. Algebraic/Transcendental Field Extensions:

- Order $`\left|K\right|`$: Total number of elements in $K$
- Degree $`[L:K]`$ (of an extension $`L/K`$): Vector space dimension of $L$ over $K$
- Characteristic $`\text{char}(K)`$: Smallest positive integer $p$ such that $`\underbrace{1 + 1 + \dots + 1}_{p} = 0`$ (or $0$⁠ if never)

#### Example

For Finite Field $`𝔽_{p^m}`$:
- Order = $p^m$
- Degree = $m$
- Characteristic = $p$

A Field Extension can be:
1. Finite-degree & Algebraic
2. Infinite-degree & Transcendental
3. Infinite-degree & Algebraic
4. ❌ Finite-degree & Transcendental ❌ Impossible (A transcendental element forces infinite dimension/degree)

```math
🔆 K \subset K(t) \subset K(C) 🔆
```

----

### Multivariate Function Fields: $`K(t_1, \dots, t_n)`$ vs. $`K[x_1, \dots, x_n]`$

$`K(t_1, \dots, t_n)`$ is the **multivariate rational function field**, which is the exact field-of-fractions counterpart to the multivariate polynomial ring $`K[x_1, \dots, x_n]`$.

#### 1. Algebraic Relationship
- **Multivariate Polynomial Ring ($`K[x_1, \dots, x_n]`$):** All polynomials in $`n`$ independent variables with coefficients in $`K`$ (e.g., $`x_1^2 + 3x_1x_2 - x_3`$).
  It is a ring, not a field, because you cannot divide by non-constant polynomials.
- **Multivariate Rational Function Field ($`K(t_1, \dots, t_n)`$):** All ratios of multivariate polynomials, where $`t_1, \dots, t_n`$ are $`n`$ algebraically independent
  (transcendental) variables:

```math
\frac{P(t_1, \dots, t_n)}{Q(t_1, \dots, t_n)}, \quad \text{where } P, Q \in K[t_1, \dots, t_n] \text{ and } Q \neq 0
```

#### 2. Geometric Dimension
Increasing the number of independent variables increases the dimension of the underlying geometric space:
- **$`n = 1`$ ($`K(t_1)`$):** Function field of the projective line $`ℙ^1_K`$ (dimension $`1`$ — a **curve**).
- **$`n = 2`$ ($`K(t_1, t_2)`$):** Function field of the projective plane $`ℙ^2_K`$ (dimension $`2`$ — a **surface**).
- **General $n$ ($`K(t_1, \dots, t_n)`$):** Function field of $`n`$-dimensional projective space $`ℙ^n_K`$ (or affine space $`𝔸^n_K`$).

#### 3. General Multivariate Function Fields ($`K(V)`$)
Just like in the $`1`$-variable case, $`K(t_1, \dots, t_n)`$ is the **rational** (simplest) multivariate function field. 
Taking a **finite algebraic extension** of $`K(t_1, \dots, t_n)`$—by adjoining a variable $`y`$ satisfying an irreducible polynomial equation $`F(t_1, \dots, t_n, y) = 0`$—gives
**$`K(V)`$**, the general function field of an $`n`$-dimensional algebraic variety $`V`$.

#### Summary Comparison

| Variables | Polynomial Ring | Rational Function Field | General Variety Function Field | Geometric Dimension |
| :--- | :--- | :--- | :--- | :--- |
| **$1$ variable** | $`K[t]`$ | $`K(t)`$ | $`K(C)`$ _(curve)_ | $`1`$D |
| **$2$ variables** | $`K[t_1, t_2]`$ | $`K(t_1, t_2)`$ | $`K(S)`$ _(surface)_ | $`2`$D |
| **$n$ variables** | $`K[t_1, \dots, t_n]`$ | $`K(t_1, \dots, t_n)`$ | $`K(V)`$ _($`n`$-dim variety)_ | $`n`$D |

### Rational Function Field vs. General Function Field

A **rational function field** is the simplest type of function field (corresponding to a genus-$`0`$ line or space), whereas a **general function field** can come from any curve or
geometric variety (such as an elliptic curve). Every rational function field is a function field, but not every function field is rational.

#### 1. Key Differences
- **Rational Function Field ($`K(t)`$ or $`K(t_1, \dots, t_n)`$):**
  - **Algebraic structure:** A purely transcendental extension of $`K`$—its elements are literally ratios of polynomials $`\frac{P(t)}{Q(t)}`$.
  - **Geometric object:** The projective line $`ℙ^1_K`$ (genus $`0`$), or projective space $`ℙ^n_K`$.
  - **No extra equations:** There are no algebraic relations connecting the variables.

- **General Function Field ($`K(C)`$ or $`K(V)`$):**
  - **Algebraic structure:** A **finite algebraic extension** of a rational function field—for example, $`K(t)[y] / (f(t, y))`$, where $`y`$ satisfies an irreducible polynomial equation.
  - **Geometric object:** Any irreducible curve $`C`$ (of any genus $`g \ge 0`$, like an elliptic curve of genus $`1`$) or higher-dimensional variety $`V`$.
  - **Extra equations:** Elements must obey the defining polynomial equation of the curve or variety (such as $`y^2 = t^3 + at + b`$).

#### 2. Side-by-Side Comparison

| Feature | Rational Function Field | General Function Field |
| :--- | :--- | :--- |
| **Notation** | $`K(t)`$ _(or $`K(t_1, \dots, t_n)`$)_ | $`K(C)`$ _(or $`K(V)`$)_ |
| **Algebraic Definition** | Purely transcendental extension of $`K`$ | Finitely generated extension of $`K`$ (finite extension of $`K(t)`$ in $`1`$D) |
| **Geometric Space** | Projective line $`ℙ^1_K`$ (**genus $`0`$**) | Any irreducible curve $`C`$ (**any genus $`g \ge 0`$**) |
| **Example** | $`𝔽_q(t)`$ or $`ℂ(t)`$ | $`𝔽_q(t)[y]/(y^2 - t^3 - at - b)`$ |

----

## Generalization of [Reciprocity Laws](https://en.wikipedia.org/wiki/Reciprocity_law)

<div align="center">
  
###### [Langlands Reciprocity](https://mathworld.wolfram.com/LanglandsReciprocity.html) ⊃ [Artin's Reciprocity Theorem](https://mathworld.wolfram.com/ArtinsReciprocityTheorem.html) ⊃ [Hasse Eisenstein-Kummer Reciprocity](https://en.wikipedia.org/wiki/Eisenstein_reciprocity) ⊃ [Rational Reciprocity Law](https://en.wikipedia.org/wiki/Rational_reciprocity_law) ⊃ [Quadratic Reciprocity Theorem](https://mathworld.wolfram.com/QuadraticReciprocity.html)

</div>

----

- **[Quadratic Reciprocity Theorem](https://mathworld.wolfram.com/QuadraticReciprocityTheorem.html)**: States solvability conditions of $x^2 \equiv p \pmod{q}$
  and $x^2 \equiv q \pmod{p}$ _only_ when $p$ and $q$ are **_distinct odd primes_**.
  - They are both solvable or both unsolvable unless both $p$ and $q$ leave remainder $3$ when divided by $4$ (in which case one of the congruences is solvable and the other is not).
- **Rational Reciprocity Law**: States solvability conditions of $x^n \equiv p \pmod{q}$ and pre-conditions involving $p$ and $q$ for an $n$ such that $n$ is a power of $2$. Eg:
  - **$(n = 2)$** (This is Quadratic Reciprocity): Gives $P_1$ as the required precondition proposition involving $p$ and $q$. Gives $C_1$ such that
    if $P_1=$`True` then $C_1$ is the condition for solvability.
  - **$(n = 4)$**: Gives $P_2$ as the required precondition proposition involving $p$ and $q$. Gives $C_2$ such that if $P_2=$`True` then $C_2$ is the condition for solvability.
  - **$(n = 8)$**: Gives $P_3$ as the required precondition proposition involving $p$ and $q$. Gives $C_3$ such that if $P_3=$`True` then $C_3$ is the condition for solvability.
  - **$(n = 2^k)$**: Gives $P_k$ as the required precondition proposition involving $p$ and $q$. Gives $C_k$ such that if $P_k=$`True` then $C_k$ is the condition for solvability.
  - and so on.
- **Hasse Eisenstein-Kummer Reciprocity**: States solvability conditions of $x^n \equiv p \pmod{q}$ when $p$ and $q$ are restricted to cyclotomic fields and $n=𝓵$ is a prime power.
- **Artin's Reciprocity Theorem**: Extends reciprocity laws to _all_ **abelian** extensions of _any_ number field (which covers all power residue laws for any $n$)
  eg Galois groups of abelian extensions.
- **[Langlands Reciprocity (LR) conjecture](https://en.wikipedia.org/wiki/Langlands_program#Reciprocity)**: Generalization of Artin reciprocity to **non-Abelian** Galois extensions
  of number fields.
  - Expresses the idea that any **motivic object** has a corresponding **automorphic object** with the same L-function. See [The LMFDB universe](https://www.lmfdb.org/universe).
  - Put more formally, over a global field $F$, it aims to establish a correspondence (_matched_ via **L-Functions**, _using_ **Representation Theory**, **Harmonic Analysis**
    & **Abstract Algebra**) between:
    - **Analytic Number Theory, Harmonic Analysis & Reductive Group Symmetries**: _All_
     [**automorphic representations**](https://en.wikipedia.org/wiki/Automorphic_form#Automorphic_representations)
      **$π$** of **$G(𝔸_F)$** (for a [reductive group](https://en.wikipedia.org/wiki/Reductive_group) **$G$** over $F$), and
    - **Algebraic Number Theory, Arithmetic Geometry & Galois Symmetries**: _Generalized ᴸG-valued_ **Galois representations**, encoded as **Langlands parameters**—homomorphisms **$φ$**
      from the (conjectural) [Langlands group](https://en.wikipedia.org/wiki/Langlands_group) **$𝓛_F$** to the [L-group](https://en.wikipedia.org/wiki/Langlands_dual_group) **$ᴸG$**.
  - The **algebraic/cohomological** automorphic representations correspond to the **motivic/geometric [Galois representations](https://en.wikipedia.org/wiki/Galois_representations)**.
  - Both (_analytic_ and _geometric_) sides of the correspondence share the same base number field $F$ and are linked by L-Functions serving as the shared bridge.

----

$$
\Huge \qquad π \qquad \longleftrightarrow \qquad φ \\; : \\; 𝓛_F \to ᴸG
$$

----

> [!NOTE]
> - **$π$ is an (infinite-dimensional) automorphic representation of $G(𝔸_F)$**: It is a homomorphism $π \\; : \\; G(𝔸_F) \to \text{GL}(V)$ acting on a space of functions $V$.
> - **$φ$ is a (generalized Galois) representation of $𝓛_F$ into $ᴸG$**: A Langlands Parameter. It is a homomorphism $φ \\; : \\; 𝓛_F \to ᴸG$ mapping the Langlands Group to the L-group.
> - **$r$ is a (finite-dimensional) representation of $ᴸG$**: It is a homomorphism $r \\; : \\; ᴸG \to \text{GL}_N(ℂ)$ mapping the L-group into $N \times N$ complex matrices.
>
> Because $𝓛_F \xlongrightarrow{\varphi}{}^{L}G\xlongrightarrow{r}\text{GL}_{N}(ℂ)$, (ie $\varphi$⁠ lands in ${}^{L}G\$ and $r$ starts at ${}^{L}G$⁠), composing them ($r \circ \varphi$)
> gives a plain $N$⁠-dimensional complex representation of $𝓛_F$⁠—whose Artin-style L-function $L(s, r \circ \varphi)$ matches the automorphic Langlands L-function $L(s, \pi, r)$! 
> 
> Thus, for a given $G$, correspondence between a single $π$ and single $φ$ is same as: $\forall \\, r : ᴸG \to \text{GL}_N(ℂ), \quad L(s, π, r) = L(s, r \circ \varphi)$
> - where $r$ ranges over finite-dimensional (continuous/admissible) representations of ${}^L G$
> 
> A single $π$ and single $φ$ do not generate just one matching L-function. Instead, they generate an **entire infinite family** of matching L-functions—one for every possible $r$.
>
> 1. Before fixing $r$ (on $`G`$): For a single $π$ on a general group $G$⁠, varying $`r: {}^L G \to \text{GL}_{N}(ℂ)`$ gives you infinitely many different Langlands L-functions $L(s,π,r)$.
> 2. Once you fix a specific $r$ (moving to $`\text{GL}_{N}`$): That specific $r$ (with $`N = \dim(r)`$) transfers $π$ to a representation $`\Pi _{r}`$⁠ on $`\text{GL}_{N}`$⁠,
>    where that L-function becomes the **single standard** (Godement–Jacquet) L-function $L(s, \Pi_r)$ of $`\text{GL}_{N}`$⁠.
> 
> (And since every $N$-dimensional Artin, Hecke, or Motivic L-function already starts with a fixed dimension $N$⁠, it maps directly to the standard L-function $L(s, \Pi)$
> of $\text{GL}_{N}$⁠! 🔆 For an L-Function, $N$ = dimension = degree 🔆)
>
> Quick Rule of Thumb: Keep $L(s, \Pi_r)$ in your notes whenever $r$⁠ is still in play so you don't lose track of where $\Pi _{r}$⁠ came from!
> - $`\Pi _{r}`$ = An automorphic representation on $`\text{GL}_{N}`$⁠ obtained by transferring $π$ from another group $G$⁠ via $r$. (With that $r$, compute $`N = \dim(r)`$)⁠.
> - $`\Pi`$⁠ = An automorphic representation living directly on $`\text{GL}_{N}`$⁠ from the start. ($N$ is _already_ given and known).


----

Langlands Reciprocity (LR) is the special case of the [Langlands Functoriality (LF) conjecture](https://en.wikipedia.org/wiki/Langlands_program#Functoriality) when $G_1$ is 
the trivial group ie $G_1 = \\{1\\}$.

**Langlands Functoriality (LF) conjecture** states that a suitable homomorphism $u$ of L-groups (an _L-homomorphism_) is expected to induce a transfer between 
[automorphic representations](https://en.wikipedia.org/wiki/Automorphic_form) (in the global case) or admissible representations (in the local case):

$$
\Huge u \\; : \\; ᴸG_1 \to ᴸG_2 \quad \implies \quad π_1 \leadsto π_2
$$

----

## Langlands Program (Main Branch)

[Langlands Program](https://youtu.be/_bJeKUosqoY) has many branches today. But the original _main branch_ (which is directly relevant for L-functions) can be called 
**Global Langlands over Number Fields**.
This main branch consists of **two major themes**:
- Langlands Functoriality[^1]
- Langlands Reciprocity[^2]

> [!IMPORTANT]
> ### Langlands Proofs
> 
> On 📅 28-Dec-2016 formal [Lean|L∃∀N](https://lean-lang.org/) proofs were published at https://github.com/constantterm/gln
> 
> ⏯️ [![YouTube](https://img.shields.io/badge/YouTube-FF0000?style=flat&logo=youtube&logoColor=white)](https://youtu.be/35ao9cFJ9zA)
> [From Fermat to the Langlands Breakthrough | What the New GL(n) Proof Claims](https://youtu.be/35ao9cFJ9zA)

----
<img width="1005" height="558" alt="Langlands Program" src="https://github.com/user-attachments/assets/d1769b3b-6de6-4b7d-ac3e-9077d9580f6f" />

See [![YouTube](https://img.shields.io/badge/YouTube-FF0000?style=flat&logo=youtube&logoColor=white)](https://youtu.be/4bzSFNCiKrk?list=PL300nJOfVNKZH3H-2J_g1bZRYOx-dQUp3&t=2800)
https://youtu.be/4bzSFNCiKrk?list=PL300nJOfVNKZH3H-2J_g1bZRYOx-dQUp3&t=2800

----

Langlands Main Branch attempts to Meta-Generalize the General-Algebraic, General-Analytic, General-Geometric structures of L-Functions to 
[Automorphic L-function](https://en.wikipedia.org/wiki/Automorphic_L-function) **[L(s,π)](https://www.cimpa.info/en/ecoles/automorphic-l-functions)**

- **Artin L-Function L(s,ρ)**: Generalizes the algebraic / non-abelian structure (can be higher dimensional representation, only 0-D geometry, only finite order)
- **Hecke L-Function Lᴋ(s,𝜓)**: Generalizes the analytic / archimedean structure (only 1-dimensional representation, only 1-D geometry, can be infinite order)
  - In Hecke L-function Lᴋ(s,𝜓):
    - Set K = ℚ and 𝜓 = trivial (essentially 1 with caveats): Riemann zeta function 𝜁(s)
    - Set K = ℚ and 𝜓 = 𝜒: Dirichlet L-function L(s, 𝜒)
    - Set K = any number field and  𝜓 = trivial (essentially 1 with caveats): Dedekind zeta function 𝜁ᴋ(s)
- **Hasse-Weil L-Function L(E,s) & Motivic L-Function L(M,s)**: Generalize the geometric structure (any representation dimension, any geometric dimension, any (usually infinite) order)

<div align="center">
  
## 🔆✨ {Lᴋ(s,𝜓), L(s,ρ), L(E,s)} ⊂ L(M,s) ⊂ L(s,π) ✨🔆

</div>

> [!NOTE]
> [Langlands Program](https://mathworld.wolfram.com/LanglandsProgram.html) includes a set of conjectures (many are [proven](#langlands-proofs), some are active research areas)
> about deep connections between:
>
> - Algebraic Number Theory & Galois Theory (using Abstract Algebra: Algebraic Fields & Group Theory) — eg [Artin L-Function L(s,ρ)](https://mathworld.wolfram.com/ArtinL-Function.html)
>   (https://en.wikipedia.org/wiki/Artin_L-function),
> - Representation Theory, Harmonic Analysis & Automorphic Forms — eg  [Hecke L-Function Lᴋ(s,𝜓)](https://mathworld.wolfram.com/HeckeL-Function.html) or L-functions of modular forms, and
> - [Arithmetic & Algebraic Geometry](https://en.wikipedia.org/wiki/Langlands_program#Geometric_conjectures) — eg
>   [Motivic L-Functions L(M,s)](https://en.wikipedia.org/wiki/Motivic_L-function), such as the
>   [The Hasse-Weil L-Function L(E,s) of an Elliptic Curve](https://mathworld.wolfram.com/Hasse-WeilL-Function.html) 
>
> Conjecturally, **Automorphic L-functions L(s,π)** generalize all of the above—every Artin, Hecke, and Motivic L-function matches an Automorphic L-function.
> This is Classical Langlands Program. It relates **Number Theory** and **Representation Theory**.
>
> ----
> 
> See also: [Geometric Langlands Program](https://handwiki.org/wiki/Geometric_Langlands_correspondence) aka
> [Geometric Langlands Correspondence](https://mathworld.wolfram.com/GeometricLanglandsCorrespondence.html), a categorical analogue over function fields/curves.
> 
> - There are no L-Functions so the correspondence upgrades from matching _functions_ to matching **_categories_**.
>   - To build an L-function L(s, π), you need to multiply local factors over every prime number $p$⁠ (or every point on a curve over a _finite_ field).
>     When you move to a curve over the **complex numbers ℂ⁠** (a Riemann surface), there are infinitely many points and no "prime counting" arithmetic—so classical L-functions
>     L(s, π) cannot even be defined!
>   - Instead of matching two objects with the same L-function, Geometric Langlands proves an **equivalence between two entire categories**.
> - At this higher abstraction of categories, **Algebraic Geometry** takes the place of Number Theory.
>   So Geometric Langlands Program relates **Algebraic Geometry** and **Representation Theory**.

----

## Riemann Hypothesis (RH) Hierarchy

<img width="1183" height="736" alt="RH-Hierarchy-stack-image" src="https://github.com/user-attachments/assets/5741c4f4-5073-48ab-8bf0-3634afec233b" />

<!-- 

   NUMBER FIELD WORLD (Char 0)                     FUNCTION FIELD WORLD (Char p)
       [Open Conjectures]                                [Proven Theorems]

2D │  Curve E (or C₂) / K                         Curve E (or C₂) / 𝔽_q(C)
   │  (Arithmetic Surface over 𝒪_K)        <===>  ≡ 2D Surface X / 𝔽_q
   │  ↳ Grand RH (Open)                           ↳ FunctionField-Curve-RH (Deligne, 1974)
   │         ▲                                                 ▲
   │         │ (+1D Fiber: Curve over Base)                    │ (+1D Fiber: Curve over Base)
   │         │                                                 │
1D │  Arithmetic Base: Spec(ℤ) & Spec(𝒪_K) <===>  Base Curve C / 𝔽_q  ≡  Function Field 𝔽_q(C)
   │  • Classic RH: ζ(s)                          • ℙ¹/𝔽_q Zeta (Trivial)
   │  • Generalized RH: Dirichlet L(s, χ)         • Dirichlet L(s, χ) over 𝔽_q(t) / Abelian covers of ℙ¹
   │  • Extended RH: Dedekind ζ_K(s), Hecke       • 𝔽_q-Curve-RH: ζ_C(s), Hecke L_C(s, χ) (Weil, 1948)
   │         ▲                                                 ▲
   │         │ (No base field below ℤ)                         │ (+1D Curve over Point)
   │         │                                                 │
0D │  [No Geometric Base Object]           <===>  Finite Field 𝔽_q (Spec 𝔽_q — Single Point)
   │  (Spec(ℤ) is already 1-dimensional)          ↳ Trivial Zeta (No non-trivial zeros)

-->

<!--
flowchart BT
    subgraph FF ["FUNCTION FIELD WORLD (Char p — Proven Theorems)"]
        direction BT
        FF0["<b>0D: Finite Field 𝔽_q</b><br/>Spec(𝔽_q) — Single Point<br/><i>Trivial Zeta (No non-trivial zeros)</i>"]
        FF1["<b>1D: Base Curve C / 𝔽_q ≡ Function Field 𝔽_q(C)</b><br/>• ℙ¹/𝔽_q Zeta (Trivial)<br/>• Dirichlet L(s, χ) over 𝔽_q(t) / Abelian covers of ℙ¹<br/>• <b>𝔽_q-Curve-RH:</b> ζ_C(s), Hecke L_C(s, χ) <i>(Weil, 1948)</i>"]
        FF2["<b>2D: Curve E (or C₂) / 𝔽_q(C) ≡ 2D Surface X / 𝔽_q</b><br/>• <b>FunctionField-Curve-RH</b> <i>(Deligne, 1974)</i>"]

        FF0 -z->|"+1D Curve over Point"| FF1
        FF1 -z->|"+1D Fiber: Curve over Base"| FF2
    end

    subgraph NF ["NUMBER FIELD WORLD (Char 0 — Open Conjectures)"]
        direction BT
        NF0["<b>0D: [No Geometric Base Object]</b><br/><i>No base field below ℤ (Spec(ℤ) is already 1D)</i>"]
        NF1["<b>1D: Arithmetic Base: Spec(ℤ) & Spec(𝒪_K)</b><br/>• <b>Classic RH:</b> ζ(s)<br/>• <b>Generalized RH:</b> Dirichlet L(s, χ)<br/>• <b>Extended RH:</b> Dedekind ζ_K(s), Hecke L(s, ψ)"]
        NF2["<b>2D: Curve E (or C₂) / K (Arithmetic Surface)</b><br/>• <b>Grand RH:</b> L(E, s), Automorphic L(s, π)"]

        NF0 -.->|"No base field"| NF1
        NF1 -z->|"+1D Fiber: Curve over Base"| NF2
    end

    NF0 <==>|"0D Ground"| FF0
    NF1 <==>|"1D Twin"| FF1
    NF2 <==>|"2D Twin"| FF2 
    
-->

<!--
```
    NUMBER FIELD WORLD (Char 0)                     FUNCTION FIELD WORLD (Char p)
        [Open Conjectures]                                [Proven Theorems]

3D+ │  General Variety X / K (dim d ≥ 2)             General Variety X / 𝔽_q (dim d ≥ 2)
    │  & n-deg Automorphic/Galois L(s, π), L(s, ρ)  & n-deg Automorphic/Galois L(s, π), L(s, ρ)
    │  ↳ Full Grand RH (Open)                <===>   ↳ FunctionField-Grand-RH / Weil-Deligne-RH
    │         ▲                                        (Deligne, 1974 / 1980)
    │         │ (+Higher Dim / Arbitrary GL_n)                ▲
    │         │                                               │ (+Higher Dim / Arbitrary GL_n)
2D  │  Curve E (or C₂) / K                           Curve E (or C₂) / 𝔽_q(C)
    │  (Arithmetic Surface over 𝒪_K)         <===>   ≡ 2D Surface X / 𝔽_q
    │  ↳ Grand RH for Curves (Open)                  ↳ FunctionField-Curve-RH (Deligne, 1974)
    │         ▲                                               ▲
    │         │ (+1D Fiber: Curve over Base)                  │ (+1D Fiber: Curve over Base)
    │         │                                               │
1D  │  Arithmetic Base: Spec(ℤ) & Spec(𝒪_K)  <===>   Base Curve C / 𝔽_q  ≡  Function Field 𝔽_q(C)
    │  • Classic RH: ζ(s)                            • ℙ¹/𝔽_q Zeta (Trivial)
    │  • Generalized RH: Dirichlet L(s, χ)           • Dirichlet L(s, χ) over 𝔽_q(t) / Abelian covers of ℙ¹
    │  • Extended RH: Dedekind ζ_K(s), Hecke         • 𝔽_q-Curve-RH: ζ_C(s), Hecke L_C(s, χ) (Weil, 1948)
    │         ▲                                               ▲
    │         │ (No base field below ℤ)                       │ (+1D Curve over Point)
    │         │                                               │
0D  │  [No Geometric Base Object]            <===>   Finite Field 𝔽_q (Spec 𝔽_q — Single Point)
    │  (Spec(ℤ) is already 1-dimensional)            ↳ Trivial Zeta (No non-trivial zeros)
```

-->

```mermaid
flowchart LR
    subgraph NF ["NUMBER FIELD WORLD (Char 0 — Open Conjectures)"]
        NF3["<b>3D+: General Variety X / K (dim d ≥ 2) & GLₙ</b><br/>• <b>Full Grand RH:</b> Zeta ζ<sub>X</sub>(s) & n-deg Automorphic/Artin L(s, π), L(s, ρ)<br/><i>↑ Built from 2D by increasing dim d or degree n</i>"]
        NF2["<b>2D: Curve E (or C₂) / K (Arithmetic Surface)</b><br/>• <b>Grand RH for Curves:</b> L(E, s), L(C₂, s)<br/><i>↑ Built from 1D by adding a 1D curve fiber over K</i>"]
        NF1["<b>1D: Arithmetic Base: Spec(ℤ) & Spec(𝒪<sub>K</sub>)</b><br/>• <b>Classic RH:</b> ζ(s)<br/>• <b>Generalized RH:</b> Dirichlet L(s, χ)<br/>• <b>Extended RH:</b> Dedekind ζ<sub>K</sub>(s), Hecke L(s, ψ)"]
        NF0["<b>0D: No Geometric Base Object</b><br/><i>No base field below ℤ (Spec(ℤ) is already 1D)</i>"]
    end

    subgraph FF ["FUNCTION FIELD WORLD (Char p — Proven Theorems)"]
        FF3["<b>3D+: General Variety X / 𝔽<sub>q</sub> (dim d ≥ 2) & GLₙ</b><br/>• <b>FunctionField-Grand-RH / Weil-Deligne-RH:</b> Zeta ζ<sub>X</sub>(s) & n-deg L(s, π), L(s, ρ) over 𝔽<sub>q</sub>(C) <i>(Deligne, 1974 / 1980)</i><br/><i>↑ Built from 2D by increasing dim d or degree n</i>"]
        FF2["<b>2D: Curve E (or C₂) / 𝔽<sub>q</sub>(C) ≡ 2D Surface X / 𝔽<sub>q</sub></b><br/>• <b>FunctionField-Curve-RH:</b> L(E, s), L(C₂, s) <i>(Deligne, 1974)</i><br/><i>↑ Built from 1D by adding a 1D curve fiber over 𝔽<sub>q</sub>(C)</i>"]
        FF1["<b>1D: Base Curve C / 𝔽<sub>q</sub> ≡ Function Field 𝔽<sub>q</sub>(C)</b><br/>• ℙ¹/𝔽<sub>q</sub> Zeta (Trivial)<br/>• Dirichlet L(s, χ) over 𝔽<sub>q</sub>(t) / Abelian covers of ℙ¹<br/>• <b>𝔽<sub>q</sub>-Curve-RH:</b> ζ<sub>C</sub>(s), Hecke L<sub>C</sub>(s, χ) <i>(Weil, 1948)</i><br/><i>↑ Built from 0D by taking a 1D curve over 𝔽<sub>q</sub></i>"]
        FF0["<b>0D: Finite Field 𝔽<sub>q</sub></b><br/>Spec(𝔽<sub>q</sub>) — Single Point<br/><i>Trivial Zeta (No non-trivial zeros)</i>"]
    end

    NF3 <==>|3D+ Twin| FF3
    NF2 <==>|2D Twin| FF2
    NF1 <==>|1D Twin| FF1
    NF0 <==>|0D Ground| FF0
```

----

| Representation Dimension $n$ (aka Degree $n$) | (Algebraic Number Theory world) <br> Number Field ($ℚ$ or arbitrary $`K/ℚ`$) world | (Algebraic Geometry world) <br> Function Field ($𝔽_q(t)$ or $`𝔽_q(C)`$) world |
|---- |---- |---- |
| 1 | `Classic-RH`: $\zeta(s)$ over $ℚ$ | (`Trivial`): Zeta function $Z(ℙ^1/𝔽_q, t)$ of $ℙ^1$ over $𝔽_q$ |
| 1 | `Generalized-RH`: Dirichlet L-functions $L(s, \chi)$ over $ℚ$ | `Dirichlet-FunctionField-RH`: Dirichlet L-functions $L(s, \chi)$ over $𝔽_q(t)$ [§](#geo-form) (Proven by Weil, 1948 — special case of `𝔽q-Curve-RH`) |
| 1 | `Extended-RH`: Dedekind zeta $\zeta_K(s)$ & Hecke L-functions $L(s, \psi)$, both over $`K/ℚ`$ | `𝔽q-Curve-RH`: Weil Conjectures for Curves (Zeta function $\zeta_C(s)$ of a curve $C$ over $𝔽_q$, and L-functions $L_C(s, \chi)$ of finite-order 1D characters over $𝔽_q(C)$ [§](#geo-form)  — Proven by Weil, 1948) |
| $n \ge 1$ | `Grand-RH`: Automorphic L-functions $L(s,\pi)$ (Elliptic curves $L(E,s)$, Modular forms $L(s,f)$, Artin L-functions $`L(s,\rho)`$) over $`K/ℚ`$ | `FunctionField-Grand-RH` aka `Weil-Deligne-RH`: Weil Conjectures for all higher-dimensional Varieties & general Function Field L-functions (Zeta function $\zeta_X(s)$ of a $d$-dimensional smooth projective variety $X$ over $𝔽_q$, and $n$-degree L-functions $L(s, \rho)$ or $L(s, \pi)$ over $`𝔽_q(C)`$ — Proven by Deligne, 1974/1980). <br> Includes `FunctionField-Curve-RH`: Specifically refers to elliptic curves $E$ (or genus-$`g`$ curves $`C_2`$) over $`𝔽_q(C)`$ (which geometrically form **2-dimensional surfaces** over $`𝔽_q`$), and their $2$-degree (or $`2g`$-degree) Hasse–Weil L-functions $L(E,s)$ (or $`L(C_2,s)`$) over $`𝔽_q(C)`$. |


> [!NOTE]
> - Calling $L/K$ a finite extension of $K$ means we only need a finite number of basis elements (a finite degree $`[L:K] = d`$) to express everything in $L$ using coefficients from $K$.⁠
>   - **Finite extension $L$ of a finite field $K=𝔽_q$**: Same or larger size ($`\left|L\right| = q^d \ge q = \left|K\right|`$), and always stays a finite field.
>   - **Finite extension $L$ of an infinite field $K$**: Same or larger size ($`\left|L\right| \ge \left|K\right|`$), and always stays an infinite field.
>   - The only way to cross the boundary from finite to infinite is via an **infinite extension** (such as $`𝔽_q(t)`$ or $`\overline{𝔽_q}`$⁠). 
> - **Number Field** $ℚ$: Infinite elements.
>   - $`K/ℚ`$: Finite extension of $ℚ$. Has infinite elements.
> - **Function Field** $𝔽_q(t)$: Infinite elements.
>   - $`𝔽_q(C)`$: Finite extension of $𝔽_q(t)$. $`𝔽_q(C)`$ is the field of functions on a curve $C$ over $𝔽_q$. Has infinite elements.
>
> ----
>
> - There are 4 combinations for function fields:
>   - $𝔽_q$, $𝔽_q$-Curve
>   - FunctionField, FunctionField-Curve
> - `𝔽q-Curve-RH` is equivalent to `FunctionField-RH`
> - `FunctionField` is sometimes more explicitly written as `FunctionField/𝔽q` ie `FunctionField` over `𝔽q`
> - **There is no `𝔽q-RH` because $𝔽_q$  is a single point (0-dimensional), so its zeta function is completely trivial and has no zeros at all.**
>   - Geometrically, $𝔽_q$⁠ corresponds to a single point ($`\text{Spec}(𝔽_q)`$).
>   - Its Hasse-Weil zeta function is simply $`Z(\text{Spec}(𝔽_q), s) = \frac{1}{1 - q^{-s}}`$. Because the numerator is just $1$⁠, there are no non-trivial zeros to formulate
>     a Riemann Hypothesis about. You must go up to at least 1 geometric dimension (a curve over $𝔽_q$, which is `𝔽q-Curve-RH` ie `FunctionField-RH`) before any
>     non-trivial zeros appear. 
>
> ----
> 
> - <a id="geo-form"></a> $\S$ The Algebraic Form Dirichlet L-functions $L(s, \chi)$ over $𝔽_q(t)$ is equivalent to the
>   Geometric Form: Abelian coverings $`\tilde{C} \to ℙ^1`$ of $ℙ^1$⁠ over $𝔽_q$
>   - ✨ Note: We get this above item from the next item below, by simply plugging $C = ℙ^1$, whose function field is $𝔽_q(ℙ^1) = 𝔽_q(t)$
> - The Algebraic Form Hecke L-functions $L_C(s, \chi)$ of finite-order 1D characters over $𝔽_q(C)$ is equivalent to the
>   Geometric Form: Abelian coverings $`\tilde{C} \to C`$ of the curve $C$ over $𝔽_q$
>
> 

----

<img width="1413" height="737" alt="image" src="https://github.com/user-attachments/assets/203a5934-2f64-4c8e-895a-60825ef61e6f" />


See ⏯️ [![YouTube](https://img.shields.io/badge/YouTube-FF0000?style=flat&logo=youtube&logoColor=white)](https://youtu.be/C_rESK81tUU?list=PL300nJOfVNKZH3H-2J_g1bZRYOx-dQUp3&t=100)
[The Rosetta Stone (RH Saga S1E12) @ t=1m40s](https://youtu.be/C_rESK81tUU?list=PL300nJOfVNKZH3H-2J_g1bZRYOx-dQUp3&t=100)


----

## Weak BSD Conjecture ([Algebraic Rank](https://en.wikipedia.org/wiki/Rank_of_an_abelian_group) aka [Elliptic Curve Rank](https://mathworld.wolfram.com/EllipticCurveRank.html) = [Analytic Rank](https://www.lmfdb.org/knowledge/show/ec.q.analytic_rank))

<img width="939" height="520" alt="image" src="https://github.com/user-attachments/assets/fbd36457-c30c-4f1d-a7f4-6650000bb2f5" />

See https://youtu.be/zd8xa5hs_yc?t=1243


- **Algebraic Rank $r$ of $E(ℚ)$**: Also called as Elliptic Curve Rank or just **_rank_**. It is the number of **independent** infinite-order generators of rational points
  of the Elliptic Curve $E(ℚ)$.
- **Analytic Rank $r_{\text{an}}$ of $E(ℚ)$**: The order of the zero (aka the order of vanishing) of $E(ℚ)$'s L-function $L(E,s)$ at $s = 1$.
  - Essentially, $r_{\text{an}}$ is the multiplicity of the root $s=1$ in equation $L(E,s) = 0$.
  - So, $L(E,1) \ne 0$ means $r_{\text{an}} = 0$.

- **[Mordell–Weil theorem](https://en.wikipedia.org/wiki/Mordell%E2%80%93Weil_theorem)**: All rational points of any EC are always finitely-generated.
  - This is equivalent to saying that the algebraic rank $r$ of any EC is always a finite non-negative integer ie ($r$ ∈ ℤ && $`0 ≤ r < ∞`$)
  - The minimum number of torsion (finite-order) generators (which generate all the [torsion-points](https://mathworld.wolfram.com/TorsionPoint.html) (ie finite-order points))
    is always 0, 1, or 2. In general, it is at most $2g$ for any finite torsion subgroup of the Jacobian of a curve of genus $g$. (ECs have genus $g=1$).
  - The minimum number of infinite-order generators is $r$.
  - The number of torsion-points (points of finite-order, including the point at infinity 𝓞 which is always a torsion-point of order 1) is always strictly one of these 12 numbers:
    {1-10, 12, 16}, ie, {1-16} except {11, 13, 14, 15}.
  - When Rank $r = 0$ (|E(ℚ)| Finite): The torsion-points are the _only_ rational points. No infinite-order points exist.
  - When Rank $r ≥ 1$ (|E(ℚ)| = ∞): The curve has infinitely many rational points, while its finite-order points still form a finite torsion subgroup $E(ℚ)_{\text{tors}}$ inside $E(ℚ)$
    having one of those same **12 possible sizes** (1–10, 12, or 16).
  - **Mordell–Weil decomposition**: The group of rational points always splits as $`E(ℚ) \cong E(ℚ)_{\text{tors}} \oplus ℤ^r`$.

### How Torsion Sits Inside $E(ℚ)$ When $r \ge 1$
- **Independent of rank**⁠: Mazur's theorem holds regardless of whether $r = 0$ or $r \ge 1$. Even when $`E(ℚ) \cong E(ℚ)_{\text{tors}} \oplus ℤ^r`$ is infinite,
  all the finite-order points are still trapped inside the finite subgroup $`E(ℚ)_{\text{tors}}`$ of size at most 16.
- **Generating infinite-order points from torsion**: Adding any torsion point $`T \in E(ℚ)_{\text{tors}}`$ to an infinite-order generator $P$⁠ produces a new point
  $P + T$ that also has **infinite order** (so each coset $T + ℤ^r$ consists entirely of infinite-order points, except for the single torsion coset $`E(ℚ)_{\text{tors}} + 𝓞`$).

#### Example:

- Let $`\left|E(ℚ)_{\text{tors}}\right| = d`$ be the number of torsion-points (points of finite-order) in curve $E$. We know $d ≤ 16$ .
  - Let these points be $`\{T_0 = 𝓞, T_1, T_2, \cdots , T_{d-1}\} = E(ℚ)_{\text{tors}}`$

- Let $F$ be the set of the $r$ linearly independent infinite-order generators:
```math
F = \{G_1, G_2, \cdots , G_r \}
```

- **Free Part $`\langle F \rangle`$**: The subgroup with points generated from **$F$ alone**. Each of these points $P_F \in \langle F \rangle$ is a linear combination:
```math
P_F = [n_{1}]G_{1} + [n_{2}]G_{2} + \cdots + [n_{r}]G_{r} \quad (n_{1},\dots ,n_{r} \in ℤ)
```
  > - **When $n_1 = n_2 = \cdots = n_r = 0$ (all coefficients are zero)**: We get 𝓞, which has finite order 1 (a torsion point).
  > - **Otherwise**: $P_F$ **always** has **infinite** order. So all **non-𝓞** points in the **Free-part $`\langle F \rangle`$** have **infinite order**.
  > The **only** finite-order point in $`\langle F \rangle`$ is $𝓞$.
  >  - ❇️ Note: When exactly one $n_i$ is 1 and the rest 0, we get $F$, the infinite-order generators $`F = \{G_1, G_2, \cdots , G_r \}`$ themselves.
  >  - ❇️ Note: $`𝓞 \in \langle F \rangle`$ but $`𝓞 \notin F`$
  >    - Because each of the $r$ generators in $`F = \{G_1, \dots, G_r\}`$ has **infinite order** (whereas $`𝓞`$ has order $`1`$).
  >    - But the subgroup $`\langle F \rangle`$ includes 𝓞 (The zero linear combination $`[0]G_1 + \cdots + [0]G_r = 𝓞`$).

- Let $`F_∞ = \langle F \rangle \setminus \{ 𝓞 \}`$ be the set of non-𝓞 free points.

- **For each non-𝓞 torsion point $T_i$ ($`i = 1, 2, \cdots , (d-1)`$)**: The point $T_i + P_F$ (where $`P_F \in \langle F \rangle`$) is a _new_ **infinite-order** point
  (unless it is $T_i$⁠ itself, when $`P_F = 𝓞`$) which is not in the Free Part $`\langle F \rangle`$. This is the **coset** $`T_i + \langle F \rangle`$ of all such points
  ($T_i$ and the new infinite-order points).

- 🔆🔆 So the total set of points of the Curve $`E`$ with Base-Field ℚ is the union of the (disjoint) torsion-cosets:
```math
  E(ℚ) =  \langle F \rangle \cup (T_1 + \langle F \rangle) \cup (T_2 + \langle F \rangle) \cup \cdots \cup (T_{d-1} + \langle F \rangle)
= \bigcup _{T\in E(ℚ)_{\text{tors}}}(T + \langle F \rangle)
```

  > - $`E(ℚ)_{\text{tors}}`$: **Torsion-part** aka **Finite-part**. Finite-order points (torsion-points). Includes 𝓞.
  > - $`\langle F \rangle`$: **Free-part**. Infinite-order points generated _only_ from the infinite-order generators $F$. Free-part of EC. Includes the generators $F$ themselves.
  > - $`T + \langle F \rangle`$ ($`{T≠𝓞}`$): **Mixed-part**. A parallel non-overlapping copy of $`\langle F \rangle`$. Infinite-order points with torsion-shift
  >   (plus $T$⁠ itself when $`P_F = 𝓞`$).
  >  - Each point has two components: a **torsion part $`T \in E(ℚ)_{\text{tors}}`$** and a **free part $`P_F \in \langle F \rangle`$**.

> [!IMPORTANT]
> **Whenever $T \neq 𝓞$: The point $P + T$ can never be generated by the $r$⁠ infinite-order generators alone**. Meaning, **$`P+T \notin \langle F \rangle`$**.
> Every non-trivial torsion point shifts the infinite-order lattice into a brand-new set of rational points that are completely unreachable without torsion.

### How Much of $E(ℚ)$ You Miss Without Torsion
- **Only one coset is reachable**: Using the $r$ infinite-order generators by themselves only produces the single coset $`𝓞 + \langle F \rangle`$,
  - where $`\langle F \rangle`$ is the subgroup generated by the $r$⁠ infinite-order generators.
- **Parallel copies**: Each non-trivial torsion point $T_{i}$⁠ creates a parallel, non-overlapping copy $`T_i + \langle F \rangle`$ of that infinite lattice.
  Without the torsion generators, we miss $`\left|E(ℚ)_{\text{tors}}\right| - 1`$ out of every $`\left|E(ℚ)_{\text{tors}}\right|`$ rational points on the curve. 

### What This Means Geometrically and Structurally

- **No partial overlap:** Two cosets of any subgroup are always either **completely identical** or **completely disjoint**.
- **Exact partition:** Because each distinct $`T \in E(ℚ)_{\text{tors}}`$ generates a distinct coset, for $`d`$ torsion points, $`E(ℚ)`$ splits cleanly into $`d`$ parallel,
  non-overlapping copies of $`\langle F \rangle`$.
- **Unique coordinates:** This disjointness is the exact reason why every rational point $`Q \in E(ℚ)`$
  has a **unique** representation as $`Q = T + P`$ (one torsion component and one free component).

----

### Q and A:

> #### Q: [How to Compute rank of an EC](https://math.stackexchange.com/questions/1085735/)

> #### Q: [How to Determine if 𝐸(ℚ) is finite or infinite](https://math.stackexchange.com/questions/1131121/)
This is equivalent to checking if $r = 0$ or $r ≥ 1$.

> #### Q: Are all the points generated by the infinite-order generators, also of infinite-order themselves?
Not always. BOTH $P$⁠ and $Q$ have infinite order $\implies$ $P + Q$ ${\color{crimson}\text{CAN}}$ have finite order!

<!--
- **One finite + one infinite**: The sum of a finite-order point and an infinite-order point is **always** of infinite order.
- **Two finite-order points**: The sum of two finite-order points is **always** of finite order.
- **Two infinite-order points**: The sum of two infinite-order points **usually** has infinite order,
  - **except** when their infinite-order parts cancel out (leaving a finite-order torsion point or $`𝓞⁠`$):
    - Example: If $P_1 = P \in \langle F \rangle$ ie $P_1$ is purely free, and $P_2$ is ${-P} + T$ (where $`T≠𝓞`$), their sum, $P_1 + P_2 = P + ({-P} + T) = T$, is **finite-order**.

More precisely:
- $`P_1, P_2 \in E(ℚ)_{\text{tors}} \implies P_1 + P_2 \in E(ℚ)_{\text{tors}}`$
- $`P_1 \in E(ℚ)_{\text{tors}}, \; P_2 \notin E(ℚ)_{\text{tors}} \implies P_1 + P_2 \notin E(ℚ)_{\text{tors}}`$
- $`P_1, P_2 \in \langle F \rangle \implies P_1 + P_2 \in \langle F \rangle`$ _(where $`\langle F \rangle \cap E(ℚ)_{\text{tors}} = \{𝓞\}`$)_
- $`P_1 \in \langle F \rangle, \; P_2 \in E(ℚ)_{\text{tors}} \implies P_1 + P_2 \in E(ℚ) = E(ℚ)_{\text{tors}} \oplus \langle F \rangle`$
  _(with $`P_1 + P_2 \notin E(ℚ)_{\text{tors}} \cup \langle F \rangle`$ whenever both $`P_1, P_2 \neq 𝓞`$)_
- $`P_1, P_2 \notin E(ℚ)_{\text{tors}} \implies P_1 + P_2 \in E(ℚ)`$
  _(can land anywhere, including inside $`E(ℚ)_{\text{tors}}`$ when their infinite-order parts cancel out, e.g., $`P + ({-P} + T) = T`$)_
  - So two general infinite-order points in $`E(ℚ)`$ outside $`\langle F \rangle`$, such as $`P`$ and $`{-P} + T`$,
    can sum to a non-𝓞 torsion point $`T`$.
-->

> #### Q: What are the point-addition and coset-addition rules?
- **Finite + Finite:** $`P_1, P_2 \in E(ℚ)_{\text{tors}} \implies P_1 + P_2 \in E(ℚ)_{\text{tors}}`$ *(always finite-order)*.
- **Finite + Infinite:** $`P_1 \in E(ℚ)_{\text{tors}}, \; P_2 \notin E(ℚ)_{\text{tors}} \implies P_1 + P_2 \notin E(ℚ)_{\text{tors}}`$ *(always infinite-order)*.
- **Pure Free + Pure Free:** $`P_1, P_2 \in \langle F \rangle \implies P_1 + P_2 \in \langle F \rangle`$ *(only hits $`𝓞`$ if $`P_2 = -P_1`$; never hits a non-$`𝓞`$ torsion point)*.
- **Pure Free + Finite:** $`P_1 \in \langle F \rangle, \; P_2 \in E(ℚ)_{\text{tors}} \implies P_1 + P_2 \in E(ℚ)`$ *(lands outside $`E(ℚ)_{\text{tors}} \cup \langle F \rangle`$ whenever both $`P_1, P_2 ≠ 𝓞`$)*.
- **General Infinite + Infinite:** $`P_1, P_2 \notin E(ℚ)_{\text{tors}} \implies P_1 + P_2 \in E(ℚ)`$ *(can land inside $`E(ℚ)_{\text{tors}}`$ if their infinite-order parts cancel out, e.g., $`P + (-P + T) = T`$)*.
- **Coset Addition Law:** If $`P_1 \in T_1 + \langle F \rangle`$ and $`P_2 \in T_2 + \langle F \rangle`$, then their sum lands exclusively in a single coset:
  $$P_1 + P_2 \in (T_1 + T_2) + \langle F \rangle$$

> #### Q: How many torsion generators can an elliptic curve have, and why?
- **At most 2 generators (`0`, `1`, or `2`):** Any finite subgroup of torsion points on an elliptic curve over **any** field $`K`$ has the invariant factor form:
  $$E(K)_{\text{tors}} \cong ℤ/d_1ℤ ⊕ ℤ/d_2ℤ \quad (d_1 \mid d_2)$$
  - **`0` generators:** Trivial torsion $`E(K)_{\text{tors}} = \{𝓞\}`$ (generated by the empty set $`\emptyset`$).
  - **`1` generator:** Cyclic torsion $`ℤ/d_2ℤ`$ ($`d_1 = 1, d_2 > 1`$).
  - **`2` generators:** Bicyclic torsion $`ℤ/d_1ℤ ⊕ ℤ/d_2ℤ`$ ($`d_1 > 1`$).
- **Why `2` is the ceiling (Geometry, not pure group theory):** An arbitrary abelian group can have any number of generators, but an elliptic curve has **genus $`g = 1`$** (over $`ℂ`$, a torus $`ℂ/Λ`$ formed by a $`2`$-dimensional lattice $`Λ \cong ℤ^2`$). Because $`\#E[n] ≤ n^{2g} = n^2`$, $`E[n]`$ has rank at most $`2`$. In general, any finite torsion subgroup of the Jacobian of a curve of genus $`g`$ requires at most $`2g`$ generators.

> #### Q: What is the difference between Algebraic Rank and Analytic Rank?
- **Algebraic Rank ($`r`$):** The exact number of independent infinite-order generators in $`F`$ (the rank of $`ℤ^r`$).
  - **When $`r = 0`$ ($`|E(ℚ)|`$ Finite):** The torsion points are the **only** rational points ($`E(ℚ) = E(ℚ)_{\text{tors}}`$, at most $`16`$ points).
  - **When $`r ≥ 1`$ ($`|E(ℚ)|`$ Infinite):** There are infinitely many rational points, while $`E(ℚ)_{\text{tors}}`$ still has one of the same $`12`$ sizes ($`1\text{–}10, 12, \text{ or } 16`$).
  - **Computation:** Bounded above via **$n$-descent / Selmer groups** and bounded below via **point search + canonical height regulator** (no unconditional general halting algorithm is known).
- **Analytic Rank ($`r_{\text{an}}`$):** The multiplicity (order of vanishing) of the root $`s = 1`$ in the Hasse–Weil $`L`$-function equation $`L(E, s) = 0`$.
- **Birch and Swinnerton-Dyer (BSD) Conjecture:** Predicts $`r = r_{\text{an}}`$ for every elliptic curve over $`ℚ`$ (proven for $`r_{\text{an}} \in \{0, 1\}`$ by Gross–Zagier and Kolyvagin).

> #### Q: How does the Mordell–Weil decomposition split $`E(ℚ)`$ into torsion and free parts?
By the **Mordell–Weil Theorem**, $`E(ℚ)`$ splits as an internal direct sum:
```math
E(ℚ) \cong E(ℚ)_{\text{tors}} \oplus ℤ^r \quad \text{or on the curve,} \quad E(ℚ) = E(ℚ)_{\text{tors}} \oplus \langle F \rangle
```

- **Total Partition into Cosets:** Letting $`d = |E(ℚ)_{\text{tors}}|`$ with torsion points $`\{𝓞, T_1, T_2, \dots, T_{d-1}\}`$, the curve partitions into $`d`$ disjoint, parallel copies (cosets) of $`\langle F \rangle`$:
  $$E(ℚ) = \langle F \rangle \sqcup (T_1 + \langle F \rangle) \sqcup (T_2 + \langle F \rangle) \sqcup \cdots \sqcup (T_{d-1} + \langle F \rangle)$$
- **Why Torsion Generators Are Essential:** Using only the $`r`$ infinite-order generators $`F`$ reaches just the single coset $`\langle F \rangle`$, missing $`d - 1`$ out of every $`d`$ rational points.
- **Membership of $`𝓞`$:** $`𝓞 \notin F`$ (none of the $`r`$ infinite-order generators is $`𝓞`$), whereas $`𝓞 \in \langle F \rangle`$ (via the zero linear combination $`[0]G_1 + \cdots + [0]G_r = 𝓞`$, which is the **only** finite-order point in $`\langle F \rangle`$).

## Elliptic Curves over $`ℚ`$ vs. $`𝔽_q`$: Q&A Summary

### Q0: How do these results behave over finite fields $`𝔽_q`$ vs. infinite fields?
**A:** **Over Finite Fields $`𝔽_q`$:**

- Every point is a torsion point ($`E(𝔽_q) = E(𝔽_q)_{\text{tors}}`$, rank $`r = 0`$), with size bounded by **Hasse's Theorem**: $`q + 1 - 2√q ≤ \#E(𝔽_q) ≤ q + 1 + 2√q`$.

- Even when $`\#E(𝔽_q) ≈ 10^{77}`$ (as in cryptography), the entire group is **still generated by at most `2` generators** ($`ℤ/d_1ℤ ⊕ ℤ/d_2ℤ`$ with $`d_1 \mid d_2`$, where the Weil pairing forces $`d_1 \mid (q - 1)`$), and usually just **`1` generator** when $`\#E(𝔽_q)`$ is prime).

- **Cryptographic Examples (Cyclic Curves & Generators):** Both **secp256k1** and **Curve25519** have cyclic total group structures ($`d_1 = 1`$), though their standard base points
  $`G`$ behave slightly differently:
  - **secp256k1 ($`h = 1`$):** The total order $`n \approx 2^{256}`$ ($`\approx 1.16 \times 10^{77}`$) is prime. Every non-identity point is a generator, so the single base point
    $`G`$ generates **all** points on the curve.
  - **Curve25519 ($`h = 8`$):** The total order is $`8\ell \approx 2^{255}`$ ($`\approx 5.79 \times 10^{76}`$). Because $`\gcd(8, \ell) = 1`$, the full group is cyclic
    ($`ℤ/8ℤ \oplus ℤ/\ellℤ \cong ℤ/8\ellℤ`$), meaning a single point of order $`8\ell`$ exists. However, for security against small-subgroup attacks, the standard cryptographic base
    point $`G`$ (at $`x = 9`$) is chosen to have **prime order $`\ell \approx 2^{252}`$** ($`\approx 7.24 \times 10^{75}`$)—generating only the prime-order subgroup (1/8th of the curve)
    rather than all $`8\ell`$ points.

> [!IMPORTANT]
> - 🔆 $`\#E(𝔽_q) = h \cdot \ell`$
>   - $`\#E(𝔽_q)`$: Order of entire group. Total number of points in the EC group.
>   - $`h`$: Cofactor.
>   - $`\ell`$: Ord(`G`), the prime order of the base point `G` (ie the large prime order of the cryptographic subgroup generated by `G`). The $`\ell`$ is the EC domain parameter `n`.
>  
> - 🔆 When $`\gcd(h, \ell) = 1`$, the Chinese Remainder Theorem ensures $`ℤ/hℤ \oplus ℤ/\ellℤ \cong ℤ/(h\ell)ℤ`$

> [!NOTE]
> **Why $`ℓ`$ (`\ell`) is used instead of $`n`$ or $`p`$:**
> - In elliptic curve cryptography and number theory, $`p`$ is already reserved for the characteristic (**Field Modulus**) of the base field $`𝔽_p`$, and $`n`$ is often used
>   for a general composite integer, although Official Cryptographic Specs (SEC 2 / Bitcoin / NIST) define the EC domain parameters as the tuple `(p, a, b, G, n, h)`.
>   So both $n$ and $\ell$ are used interchangeably for the EC subgroup order Ord(`G`) (See https://std.neuromancer.sk/other/Curve25519)
> - Mathematicians use the script letter $`ℓ`$ (`\ell`) specifically when referring to a **prime order** (such as the large prime subgroup order $`ℓ ≈ 2^{252}`$ in Curve25519, or
>   an $`ℓ`$-torsion subgroup $`E[ℓ]`$).
>   - For Curve25519:
>     - Base-field prime $`p = 2^{255} - 19`$, so by Hasse's Theorem, the number of points $`\#E(𝔽_p) \approx p \approx 2^{255}`$
>     - Cofactor $h = 8$
>     - Since $`\#E(𝔽_p) = h \cdot \ell`$, we have $`\ell = \#E(𝔽_p) \div 8 \approx 2^{255} \div 2^3 = 2^{252} \approx 7.24 \times 10^{75}`$

> [!NOTE]
> **Notation ($`n`$ vs. $`ℓ`$) & Why $`n`$ Cannot Be Replaced by $`p`$:**
> - In standard curve databases (`(p, a, b, G, n, h)`), the prime subgroup order is written $`n`$, whereas math papers and RFCs (like RFC 7748 for Curve25519) often write
>   $`ℓ`$ (`\ell`) to emphasize that the order is prime (reserving $`p`$ for the base field $`𝔽_p`$).
> - Coordinate arithmetic happens $`\pmod p`$, while scalar/private-key arithmetic happens $`\pmod n`$.
>   Because Hasse's theorem leaves a window of size $`4√p`$ around $`p + 1`$, $`n`$ cannot be derived from $`p`$ alone and must be stored explicitly.

----
> [!WARNING]
>
> ----
> <div align="center"> <h2><b> 
>   ☠️🚨 Anomalous Curves (#E(𝔽p) = n = p) 🚨☠️ </b></h2> 
> </div>
>
> - An elliptic curve over $`𝔽_p`$ is called **anomalous** if its total number of points equals the field prime $`p`$ itself (meaning the trace of Frobenius is
>   $`t = p + 1 - \#E(𝔽_p) = 1`$).
> - **Cryptographically Broken (Smart's Attack):** Even though $`n = p`$ is prime, anomalous curves are completely insecure—Smart, Semaev, and Satoh–Araki showed that
>   the discrete logarithm problem on $`E(𝔽_p)`$ can be solved in **polynomial time** by lifting points to the $`p`$-adic numbers $`ℚ_p`$.
>   Therefore, secure curves must always have **$n ≠ p$**.
----

  - **When `2` generators appear:** Even if $`d_1 > 1`$, the Weil pairing forces $`d_1 \mid (q - 1)`$ and $`d_1^2 \mid \#E(𝔽_q)`$, so the second direction $`ℤ/d_1ℤ`$ simply pairs with $`ℤ/d_2ℤ`$ to generate all $`d_1 \cdot d_2 ≈ 10^{77}`$ points using **`2` generators**.
- **Infinite-Order Points Require Infinite Fields:** Infinite-order points ($`r ≥ 1`$) only arise over *some* infinite fields (such as $`ℚ`$, number fields $`K`$, or function fields $`𝔽_q(t)`$, $`𝔽_q(C)`$), and never over $`𝔽_q`$ or $`\overline{𝔽_q}`$.
- **Mazur's Theorem ($`\#E(K)_{\text{tors}} ≤ 16`$):** Holds **only** for $`K = ℚ`$ (where the $`15`$ possible torsion groups yield $`12`$ distinct sizes). Over other fields:
  - **Number fields $`K`$:** The bound grows with degree $`d = [K : ℚ]`$ (**Merel's Theorem**):
    - For **quadratic fields** ($`d = 2`$, Kamienny–Kenku–Momose), $`\#E(K)_{\text{tors}}`$ can reach up to **`24`** (`26` isomorphism types).
    - For **cubic fields** ($`d = 3`$, Derickx–Etropolski–van Hoeij–Morrow–Zureick-Brown), $`\#E(K)_{\text{tors}}`$ can reach up to **`28`**.
  - **Algebraically closed fields ($`ℂ`$ or $`\overline{ℚ}`$):** $`E(ℂ)_{\text{tors}} \cong (ℚ/ℤ)^2`$ is **infinite**.
  - **Finite fields ($`𝔽_q`$):** $`\#E(𝔽_q)_{\text{tors}}`$ grows with $`q`$.
- **`0`, `1`, or `2` Generators Theorem:** Holds universally over **every field** (finite or infinite) for any finite torsion subgroup of an elliptic curve.


### Q1: Can elliptic curves over $`ℚ`$ also be used for Elliptic Curve Cryptography (ECC), or are only curves over $`𝔽_q`$ used?
**A:** In real-world ECC, **only elliptic curves over finite fields $`𝔽_q`$** (such as a prime field $`𝔽_p`$ or a binary extension field $`𝔽_{2^m}`$) are used. Elliptic curves over the rational numbers $`ℚ`$ are not practical for standard ECC.

### Q2: Why aren't elliptic curves over $`ℚ`$ used for ECC?
**A:** Several practical and structural issues make $`ℚ`$ unsuitable for standard public-key ECC:
- **Coordinate growth:** Repeatedly adding or doubling a rational point $`P \in E(ℚ)`$ produces fractions whose numerators and denominators grow exponentially in bit-length, breaking fixed-width arithmetic and constant-time implementations.
- **Unbounded group and unknown rank:** Over $`𝔽_q`$, coordinates have a fixed bit-length and the group order is finite and computable. Over $`ℚ`$, $`E(ℚ)`$ is infinite ($`E(ℚ) \cong T \times ℤ^r`$ by the Mordell–Weil theorem), and computing the rank $`r`$ is generally unresolved.
- **Awkward representation and subgroup structure:** Standard ECC relies on a large prime-order subgroup with clean point serialization and hard ECDLP. Rational points can be scarce, purely torsion, or cumbersome to sample and encode.
- **Different roles in math and crypto:** Curves over $`ℚ`$ (and over rings $`ℤ/nℤ`$) are used in number theory, arithmetic geometry, and integer factorization (such as **Lenstra elliptic-curve factorization**), rather than ECDH, ECDSA, or EdDSA.

### Q3: Does using $`𝔽_q`$ mean there is no concept of L-functions, analytic rank, or algebraic rank?
**A:** **No.** Those concepts still exist, though they apply differently depending on whether you look at a single curve over a finite field $`𝔽_q`$ or a curve over a global function field $`𝔽_q(C)`$:
- **L-functions:** Curves over $`𝔽_q`$ have a local Hasse–Weil L-function defined from point counts over extensions $`𝔽_{q^n}`$, and curves over a function field $`𝔽_q(C)`$ have a global L-function formed as an Euler product over places.
- **Analytic rank:** Defined as the order of vanishing of a global L-function at its central point/value (such as $s = 1$ over a global function field $`𝔽_q(C)`$). Notably, over global function fields, the Birch and Swinnerton-Dyer (BSD) conjecture—including the equality of algebraic and analytic rank—is proven.
- **Algebraic rank:** A single curve over a finite field $𝔽_q$ has a finite group $`E(𝔽_q)`$ with no infinite $ℤ^r$ part, whereas a curve over a function field $𝔽_q(C)$ has a finitely generated Mordell–Weil group $`E(𝔽_q(C)) \cong E(𝔽_q(C))_{\text{tors}} \times ℤ^r`$ with a genuine rank $`r`$.

### Q4: Do standard ECC algorithms like ECDH and ECDSA use rank or L-functions?
**A:** **No.** Standard ECC only needs a finite group $E(𝔽_q)$ containing a large prime-order subgroup where the Elliptic Curve Discrete Logarithm Problem (ECDLP) is hard. However, point counting (finding $`\#E(𝔽_q)`$ and the trace of Frobenius $`a_q`$) is used when selecting or validating curve parameters so the group order has a large prime factor and avoids weak curve classes.

### Q5: Is the Mordell–Weil rank $`r = 0`$ for any elliptic curve over $`𝔽_q`$ because there are only finitely many points?
**A:** **Not quite in phrasing.** For a single curve over a finite field $`𝔽_q`$, the group $`E(𝔽_q)`$ is **finite**, so it does not have a Mordell–Weil rank $`r`$ (Mordell–Weil applies to global fields like $ℚ$ or a function field $`𝔽_q(C)`$, not finite fields). Over a function field $𝔽_q(C)$, the Mordell–Weil rank 
$`r \ge 0`$ *is* defined and can be $`0`$ or positive.

### Q6: Is the local L-function of $`E`$ over $`𝔽_q`$ non-zero at $`s = 1`$?
**A:** **Yes.** For the local Hasse–Weil L-function:

$$L(E / 𝔽_q, s) = \frac{1}{1 - a_q q^{-s} + q^{1 - 2s}}$$

where $`a_q = q + 1 - \#E(𝔽_q)`$, evaluating at $`s = 1`$ gives:

```math
L(E / 𝔽_q, 1) = \frac{1}{1 - \frac{a_q}{q} + \frac{1}{q}} = \frac{q}{q + 1 - a_q} = \frac{q}{\#E(𝔽_q)}
```

Since $`\#E(𝔽_q)`$ is always a positive integer (at least $1$ for the point at infinity), $`L(E / 𝔽_q, 1)`$ is strictly positive and non-zero. 
(By contrast, a **global** L-function over $`ℚ`$ or a function field $`𝔽_q(C)`$ can vanish at $`s = 1`$ when its analytic rank is greater than $`0`$.)

----

### Examples of Elliptic/Hyperelliptic Curves over $`𝔽_q`$, $`ℚ`$, $`ℂ`$ & $`𝔽_q[x]`$

-  **$`𝔽_q`$**: Finite Field (Residue Field)
-  **$`ℚ`$**: Number Field (Global Field)
-  **$`ℂ`$**: Archimedean Field (Local Field)
-  **$`𝔽_q[x]`$**: Polynomial Ring over Finite Field

```sage
#####
# Sage Code for Counting Points on Curves: HEC (genus = 2) & EC (genus = 1)
#####
# Define a polynomial ring over GF(5)
R.<x> = PolynomialRing(GF(5))

# Define our specific curve of genus 2 (coefficients/code from the LMFDB page)
C = HyperellipticCurve(R([1, 2, 1, 2, 6, 4, 1]))

# Count solutions in GF(5), in GF(5^2), in GF(5^3), in GF(5^4)
C.count_points(4)

# https://www.lmfdb.org/EllipticCurve/Q/15/a/1 (Elliptic curve with LMFDB label 15.a1 (Cremona label 15a5))

E = EllipticCurve('15a5')
E.integral_points()

E.torsion_order()
E.torsion_points()
```

[![Open in SageMathCell](https://img.shields.io/badge/Open%20in-SageMathCell-3333FF?style=flat&logo=sagemath&logoColor=white)](https://sagecell.sagemath.org/?z=eJxVUEFOwzAQvFfqH1bqoa4U2UppOSDgQNrCASToFUHlupvUkuONbKehv8ehCUp9sEYz69kZTybxjEfj0QRWmGuLIKEic7ZUamnAaVsAndDB84YtZ-PRlt__PMIDvP_PbOMI-1NnVz5UO_AVKp1rBap2p0jlUKCtPcyBKcI8Khpt8ELRASF3VEI4Iry-bVZPUMkCo2MWl72cK3RojK6CVllrxbbsM01gnsDlvk1gEfFXnyGj2gbwZOqgyXrQ9lIg6dH3fIBvBnjR7uSqfb-rSMd0bNGZHkOo_J0QTdNwU-aHPSdXiPUwl_gQ6VJIkQLr-a57o8Oxa2bkHg2kSy7jWOawJCv_Sdn94zr2vrJm01acRnHNYywsnDR9wssLHsj5WHdH7oCOzYZUP_gL_OyVMw==&lang=sage&interacts=eJyLjgUAARUAuQ==) [Sage Code for Counting Points on Curves: HEC(g=2) & EC(g=1)](https://sagecell.sagemath.org/?z=eJxVUEFOwzAQvFfqH1bqoa4U2UppOSDgQNrCASToFUHlupvUkuONbKehv8ehCUp9sEYz69kZTybxjEfj0QRWmGuLIKEic7ZUamnAaVsAndDB84YtZ-PRlt__PMIDvP_PbOMI-1NnVz5UO_AVKp1rBap2p0jlUKCtPcyBKcI8Khpt8ELRASF3VEI4Iry-bVZPUMkCo2MWl72cK3RojK6CVllrxbbsM01gnsDlvk1gEfFXnyGj2gbwZOqgyXrQ9lIg6dH3fIBvBnjR7uSqfb-rSMd0bNGZHkOo_J0QTdNwU-aHPSdXiPUwl_gQ6VJIkQLr-a57o8Oxa2bkHg2kSy7jWOawJCv_Sdn94zr2vrJm01acRnHNYywsnDR9wssLHsj5WHdH7oCOzYZUP_gL_OyVMw==&lang=sage&interacts=eJyLjgUAARUAuQ==)


#### Sage Docs for Elliptic Curves:

- https://doc.sagemath.org/html/en/reference/arithmetic_curves/sage/schemes/elliptic_curves/ell_point.html
- https://doc.sagemath.org/html/en/reference/arithmetic_curves/sage/schemes/elliptic_curves/ell_finite_field.html

----

### Refs:

#### Classification of Fields in Number Theory

| **Category** | **Sub-Type** | **Examples** | **Metric / Topology** | **Role & Analogy** |
|---|---|---|---|---|
| **Global Fields** | **Number Fields** *(Characteristic 0)* | $`ℚ`$, $`ℚ(i)`$, $`ℚ(√5)`$ | **Incomplete** (has many different metrics—one for each prime $p$ and $`\infty`$) | **The Whole Earth:** Holds all arithmetic at once, but hard to do calculus on directly. |
| **Global Fields** | **Function Fields** *(Characteristic $`p`$)* | $`𝔽_q(t)`$ (rational functions over $`𝔽_q`$) | **Incomplete** (one metric for each irreducible polynomial and $`1/t`$) | **The Geometric Twin:** Acts just like number fields, but for curves over finite fields. |
| **Local Fields** | **Archimedean** *(Characteristic 0)* | $`ℝ`$, $`ℂ`$ | **Complete & Continuous**; satisfies $`\|n\| \to \infty`$ (can add $`1+1+\dots`$ to exceed any bound) | **Continuous Local Map:** Completion of a global field at the "infinite place" ($`\infty`$). |
| **Local Fields** | **Non-Archimedean** *(Characteristic 0)* | $p$-adic numbers $`ℚ_p`$ and finite extensions | **Complete & Ultrametric**; satisfies $`\|x+y\| \leq \max(\|x\|, \|y\|)`$ (totally disconnected) | **$p$-adic Local Map:** Completion of $`ℚ`$ zoomed in at a single prime $`p`$. |
| **Local Fields** | **Non-Archimedean** *(Characteristic $`p`$)* | Laurent series $`𝔽_q((t))`$ | **Complete & Ultrametric**; distance measured by lowest power of $`t`$ | **Function Field Local Map:** Completion of $`𝔽_q(t)`$ zoomed in at $`t = 0`$. |
| **Residue Fields** | **Finite Fields** *(Characteristic $`p`$)* | $`𝔽_p`$, $`𝔽_q`$ | **Discrete & Finite** (trivial metric only; neither local nor global) | **Single Intersection:** What you get when you reduce a non-Archimedean local field mod $p$ (or $`t=0`$). |

> [!NOTE]
> - 🔆 An Archimedean field of characteristic $p$ is mathematically impossible.
> - 🔆 Any **_finite_** extension $L$ of field $K$, maintains the exact same classification as $K$.

> [!IMPORTANT]
> Ostrowski's Theorem proves that $ℝ$, $ℂ$⁠, $`ℚ_p`$⁠, and $`𝔽_q((t))`$ (and their finite extensions) are the only local fields that can ever exist.

----

### Concrete Examples Across Different Base Fields $`K`$

| Base Field ($`K`$) | Simplest Curve ($`ℙ^1_K`$) | Its Function Field ($`K(t)`$) | Function Field of a General Curve $`C`$ |
| :--- | :--- | :--- | :--- |
| **$`K`$** | Projective line $`ℙ^1_K`$ | $`K(t)`$ | $`K(C)`$ (finite extension of $`K(t)`$) |
| **$`ℂ`$** | Riemann sphere $`ℙ^1_ℂ`$ | $`ℂ(t)`$ | $`ℂ(C)`$ (finite extension of $`ℂ(t)`$) |
| **$`ℝ`$** | Real projective line $`ℙ^1_ℝ`$ | $`ℝ(t)`$ | $`ℝ(C)`$ (finite extension of $`ℝ(t)`$) |
| **$`ℚ`$** | Rational projective line $`ℙ^1_ℚ`$ | $`ℚ(t)`$ | $`ℚ(C)`$ (finite extension of $`ℚ(t)`$) |
| **$`𝔽_q`$** | Finite projective line $`ℙ^1_{𝔽_q}`$ | $`𝔽_q(t)`$ | $`𝔽_q(C)`$ (finite extension of $`𝔽_q(t)`$) |

> [!IMPORTANT]
> - 🔆 $`K(t)`$: Function field of a line (genus-0 curve) over $K$. Purely Transcendental Field Extension of $`K`$.
>   - Field of fractions of $`K[t]`$:
>     - $`\frac{P(t)}{Q(t)}`$ where $`P(t)`$ & $`Q(t)`$ are polynomials in $`t`$ with coefficients in $`K`$ .
>
> - 🔆 $`K(C)`$: Function field of a general curve $`C`$ over $`K`$. Finite extension of $`K(t)`$.
>   - Field of polynomials in $`y`$ with coefficients in $`K(t)`$ such that $`C(t,y)=0`$ . These polynomials will be of degree $`d-1`$ in $`y`$
>     where $`d`$ is the degree of $`y`$ in $`C`$'s equation $`C(t,y)=0`$ .
>   - When $`C`$ is a line, its equation is linear, so $`d=1`$ & field $`K(C)`$ will be polynomials of degree $`0`$ in $`y`$ ie of the form $`g(t)`$ (with no $`y`$ in it).
>     But since these polynomials in $`y`$ have coefficients & "constants" in $`K(t)`$ ie $`g(t) \in K(t)`$:
>     - So $`K(C) \equiv K(t)`$ when $`C`$ is a line.
>   
> ```math
> 🔆 K \subset K(t) \subset K(C) 🔆
> ```

> [!NOTE]
> 
> - 🔆 Rational function field over $`K`$ $\equiv$ Function field of a line (genus-0 curve) over $`K`$
>   - LHS is **Algebraic Structure**: What the elements look like algebraically (ratios of polynomials in one variable $`t`$).
>   - RHS is **Geometric Origin**: What geometric space those functions live on (the projective line $`ℙ^1_K`$).
>     - Note: "Rational" word is not used on RHS.
> 
> - 🔆 1D algebraic function field over $`K`$ $\equiv$ Function field of curve $`C`$ over $`K`$
>   - **Algebraic view** ("1D algebraic function field over $`K`$" or "algebraic function field of one variable over $`K`$"): Defines $`K(C)`$ purely
>     by its field structure—a finitely generated field extension of $`K`$ of transcendence degree $`1`$ (meaning a finite algebraic extension of $`K(t)`$).
>   - **Geometric view** ("Function field of a curve $`C`$ over $`K`$"): Defines $`K(C)`$ as the field of rational functions living on a 1-dimensional algebraic variety
>     (a curve $`C`$) defined over $`K`$.
>
> 
> 🔆🔆 Both equivalences above hold for any field $`K`$ like $`C`$, $`ℝ`$, $`ℚ`$, $`𝔽_q`$ etc or their finite extension fields. 🔆🔆

> [!IMPORTANT]
> **Extensions of $`ℝ`$ and $`ℂ`$**
>
> Because $`ℂ`$ is **algebraically closed** (by the Fundamental Theorem of Algebra), every polynomial with complex coefficients already splits into linear factors over $`ℂ`$.
>
> - **Finite (or any algebraic) extensions of $`ℂ`$:** None exist besides $`ℂ`$ itself.
> - **Finite (or any algebraic) extensions of $`ℝ`$:** The only options are $`ℝ`$ (degree $`1`$) and $`ℂ`$ (degree $`2`$).
>   _(Note: The quaternions $`ℍ`$ have dimension $`4`$ over $`ℝ`$, but they are not commutative, so they are a division ring rather than a field.)_
> * **Infinite (transcendental) extensions:** You can still adjoin variables to get function fields like $`ℝ(t)`$ and $`ℂ(t)`$, which are **neither** local nor global fields.

----

### Consolidated Reference: Function Fields Across Base Fields $`K`$

| Base Field ($`K`$) | Rational Function Field ($`K(t)`$) | General Function Field ($`K(C)`$) | Global / Local Status | Algebraic Dim (over $`K`$) | Topological / Arithmetic Dim & "Surface" Explanation |
| :--- | :--- | :--- | :--- | :--- | :--- |
| **$`K`$** | **Rational function field over $`K`$** <br>*(Function field of projective line $`ℙ^1_K`$, genus $`0`$)* | **1D algebraic function field over $`K`$** <br>*(Function field of curve $`C`$ over $`K`$)* | Depends on $`K`$ | $`1`$ *(Curve)* | Always a **1D curve** over $`K`$ (transcendence degree $`1`$). |
| **$`ℂ`$** | **Rational function field over $`ℂ`$** <br>*(Function field of complex projective line / Riemann sphere $`ℙ^1_ℂ`$, genus $`0`$)* | **Function field of complex curve $`C`$** <br>*(Field of meromorphic functions on a compact Riemann surface)* | **Neither** | $`1`$ *(Curve)* | **2D real manifold (Riemann surface):** $`1`$ complex coordinate $`z = x + iy`$ splits into $`2`$ real coordinates $`(x, y)`$. |
| **$`ℝ`$** | **Rational function field over $`ℝ`$** <br>*(Function field of real projective line / circle $`ℙ^1_ℝ`$, genus $`0`$)* | **Function field of real curve $`C`$** <br>*(Function field of a Klein surface)* | **Neither** | $`1`$ *(Curve)* | **1D real curve / 2D Klein surface:** Real points form a $`1`$D curve; complex points $`C(ℂ)`$ form a $`2`$D Riemann surface with conjugation symmetry. |
| **$`ℚ`$** | **Rational function field over $`ℚ`$** <br>*(Function field of rational projective line $`ℙ^1_ℚ`$, genus $`0`$)* | **Function field of curve $`C`$ over $`ℚ`$** <br>*(Function field of an arithmetic surface)* | **Neither** | $`1`$ *(Curve)* | **Kronecker dim $`2`$ (Arithmetic surface):** $`1`$ geometric curve dimension $`+`$ $`1`$ arithmetic dimension from primes of $`ℤ`$. |
| **$`𝔽_q`$** | **Rational global function field** <br>*(Function field of finite projective line $`ℙ^1_{𝔽_q}`$, genus $`0`$)* | **Global function field of curve $`C`$ over $`𝔽_q`$** | **Global Field** | $`1`$ *(Curve)* | **Kronecker dim $`1`$ (Never a surface):** Finite base $`𝔽_q`$ has dim $`0`$, so $`0 + 1 = 1`$. |

----

> [!IMPORTANT]
> **Quick Rule of Thumb: Counting Dimensions ($`1`$D Curve vs. $`2`$D Surface)**
>
> In geometry, dimension directly determines the name: **Dimension $`1`$ = Curve**, and **Dimension $`2`$ = Surface**.
>
> - **Count over $`K`$:** $`K(C)`$ always has dimension $`1`$, so it is **always a curve** ($`1`$D).
> - **Count real coordinates:** $`ℂ(C)`$ doubles its dimension ($`1 \times 2 = 2`$), becoming a **Riemann surface** ($`2`$D).
> - **Count arithmetic primes:** $`ℚ(C)`$ adds $`+1`$ dimension for the primes of $`ℤ`$ ($`1 + 1 = 2`$), becoming an **arithmetic surface** ($`2`$D).


----

### How $`k(C)`$ is Built from $`k(t)`$

Instead of substituting $`t = C`$, you get $`k(C)`$ by taking a **finite algebraic extension** of $`k(t)`$.

Geometrically, every smooth curve $`C`$ can be projected onto the projective line $`ℙ^1`$ (whose function field is $`k(t)`$). Algebraically, this means you start with $`k(t)`$ and adjoin a **second** variable $`y`$ that satisfies the polynomial equation defining the curve $`C`$:

```math
k(C) \cong k(t)[y] / (f(t, y))
```

#### Concrete Examples
* **The Projective Line ($`C = ℙ^1`$):** Here, the curve is just a straight line with one coordinate $`t`$. So $`𝔽_q(ℙ^1) = 𝔽_q(t)`$ and $`ℂ(ℙ^1) = ℂ(t)`$.
* **An Elliptic Curve ($`C`$ defined by $`y^2 = t^3 + at + b`$):** You do not replace $`t`$ with $`C`$. Instead, you start with $`k(t)`$ and adjoin $`y = \sqrt{t^3 + at + b}`$.
  * Over $`𝔽_q`$: $`𝔽_q(C) = 𝔽_q(t, y)`$ where $`y^2 = t^3 + at + b`$.
  * Over $`ℂ`$: $`ℂ(C) = ℂ(t, y)`$ where $`y^2 = t^3 + at + b`$.

| Notation | Meaning | What is inside the parentheses? |
| :--- | :--- | :--- |
| **$`k(t)`$** | Field of rational functions in one variable | A transcendental variable ($`t`$) |
| **$`k(√2)`$** | Simple algebraic field extension | A specific algebraic element ($`√2`$) |
| **$`k(C)`$** | Function field of a curve | A geometric space ($`C`$) |

----

### Existence of $`K(t)`$ and $`K(C)`$ for Any Field $`K`$

1. **$K(t)$ always exists:** For **any** field $`K`$ whatsoever, you can form the polynomial ring $`K[t]`$ in one variable $`t`$, and then take its field of fractions to get $`K(t)`$, the field of rational functions over $`K`$. Its elements are ratios of polynomials:
```math
   \frac{a_n t^n + \dots + a_0}{b_m t^m + \dots + b_0}, \quad \text{where } a_i, b_j \in K \text{ and } b_m \neq 0
```
2. **$K(C)$ exists for any irreducible curve $C$ over $K$:** To form $`K(C)`$, you need an irreducible algebraic curve $`C`$ defined by polynomial equations with coefficients in $`K`$.
   - **Algebraically:** $`K(C)`$ is any **finitely generated field extension of $`K`$ of transcendence degree $`1`$**.
   - **In practice:** You start with $`K(t)`$ and adjoin an algebraic element $`y`$ satisfying an irreducible polynomial $`f(t, y) = 0`$ over $`K`$:
```math
K(C) \cong K(t)[y] / (f(t, y))
```

----

### Galois Field $`\text{GF}(p^m)`$ Arithmetic

You must use **BOTH simultaneously**: polynomial arithmetic modulo an irreducible polynomial $`f(x)`$ of degree $`m`$, where the coefficients are reduced modulo $`p`$. 
_(Simply doing integer arithmetic modulo $`p^m`$ does not work when $`m > 1`$ because it produces zero divisors.)_

Formally, $`\text{GF}(p^m)`$ is constructed as the quotient ring $`𝔽_p[x] / (f(x))`$, where $`f(x)`$ is an irreducible polynomial of degree $`m`$ over $`𝔽_p`$.

#### Two-Layer Mental Model
- **Inner layer (Coefficients):** These are numbers in $`\{0, 1, \dots, p-1\}`$, so they are reduced **modulo the prime number $`p`$**.
- **Outer layer (Field elements):** These are polynomials of degree $`< m`$, so they are reduced **modulo the irreducible polynomial $`f(x)`$**.

#### Concrete Example: $`\text{GF}(2^2) = \text{GF}(4)`$
Here $`p = 2`$ and $`m = 2`$. Choose the irreducible polynomial $`f(x) = x^2 + x + 1`$ over $`𝔽_2`$.
- **Elements:** $`\{0, 1, x, x+1\}`$
- **Addition:** $`(x + 1) + (x + 1) = 2x + 2 \equiv 0 \pmod{2}`$
- **Multiplication:** 
```math
   x \cdot (x + 1) = x^2 + x
   ```
  Since the degree is $`2 \ge m`$, reduce modulo $`f(x) = x^2 + x + 1`$ (using $`-1 \equiv +1 \pmod{2}`$):
```math
  x^2 + x \equiv (x^2 + x + 1) + 1 \equiv 1 \pmod{x^2 + x + 1}
  ```

----

| Operation | What is reduced? | Modulus used | Purpose |
| :--- | :--- | :--- | :--- |
| **Coefficient math** | Individual numbers ($`a_i`$) | **$`\pmod{p}`$** | Keeps scalars inside $`𝔽_p`$ |
| **Polynomial math** | Powers of $`x`$ ($`x^k`$) | **$`\pmod{f(x)}`$** | Keeps degree $`< m`$ and ensures inverses exist |

----

### Equations and Curves $`E`$ Defined Over $`\text{GF}(p^m)`$

When an equation or curve $`E`$ is defined over $`\text{GF}(p^m)`$, every single constant, coordinate, and calculation lives inside that field—meaning all arithmetic follows 
the $`\text{GF}(p^m)`$ rules (coefficients reduced $`\pmod{p}`$, and field elements reduced $`\pmod{f(z)}`$ using a distinct variable $`z`$ for the field's irreducible polynomial).

For an elliptic curve $`E`$ given by $`y^2 = x^3 + ax + b`$ over $`\text{GF}(p^m) = 𝔽_p[z]/(f(z))`$:
1. **Curve coefficients ($`a, b`$):** Elements of $`\text{GF}(p^m)`$ (polynomials in $`z`$ of degree $`< m`$).
2. **Point coordinates ($`x, y`$):** Also polynomials in $`z`$ of degree $`< m`$.
3. **Curve arithmetic:** Point checks and point additions reduce coefficients **$`\pmod{p}`$** and powers of $`z`$ **$`\pmod{f(z)}`$** at every step.

#### Concrete Example: A Curve Over $`\text{GF}(3^2)`$
Let $`p = 3`$ and $`m = 2`$, using $`f(z) = z^2 + 1`$ over $`𝔽_3`$ (so $`z^2 \equiv -1 \equiv 2 \pmod{f(z), 3}`$). Consider the elliptic curve $`E`$ given by:
```math
y^2 = x^3 + zx + 1
```
Checking if the point $`(x, y) = (z, z + 1)`$ lies on $`E`$:
- **Left-hand side ($`y^2`$):**
```math
  (z + 1)^2 = z^2 + 2z + 1 \equiv 2 + 2z + 1 \equiv 2z \pmod{z^2 + 1, \, 3}
  ```
- **Right-hand side ($`x^3 + zx + 1`$):**
```math
  z^3 + z(z) + 1 = z(z^2) + z^2 + 1 \equiv z(2) + 2 + 1 \equiv 2z \pmod{z^2 + 1, \, 3}
  ```
Since both sides equal $`2z`$, the point $`(z, z+1)`$ lies on $`E`$.


----

### Concrete Calculation Inside $`𝔽_5(C)`$

#### Setup: The Curve and Its Function Field
Let $`q = 5`$, and consider the elliptic curve $`C`$ over $`𝔽_5`$ defined by:
```math
y^2 = t^3 + 2t + 1
```

Its function field is:
```math
𝔽_5(C) \cong 𝔽_5(t)[y] / (y^2 - t^3 - 2t - 1)
```

Every element in $`𝔽_5(C)`$ is written in the standard form $`g(t) + h(t)y`$, where $`g(t), h(t) \in 𝔽_5(t)`$ are rational functions of $`t`$ with coefficients modulo $`5`$. 
The golden rule of this field is:
```math
y^2 = t^3 + 2t + 1
```

---

#### 1. Multiplication Example
Multiply two elements of $`𝔽_5(C)`$:
```math
A = t + 3y \quad \text{and} \quad B = 2t + y
```

1. **Expand normally like polynomials:**
```math
   A \cdot B = (t + 3y)(2t + y) = 2t^2 + ty + 6ty + 3y^2
   ```
2. **Reduce coefficients modulo $`5`$** (since $`6 \equiv 1 \pmod{5}`$):
```math
   A \cdot B = 2t^2 + 2ty + 3y^2
   ```
3. **Substitute $`y^2 = t^3 + 2t + 1`$** (modding out by the curve):
```math
   A \cdot B = 2t^2 + 2ty + 3(t^3 + 2t + 1) = 2t^2 + 2ty + 3t^3 + 6t + 3
   ```
4. **Reduce coefficients modulo $`5`$ and group in standard form $`g(t) + h(t)y`$** (since $`6 \equiv 1 \pmod{5}`$):
```math
   A \cdot B = (3t^3 + 2t^2 + t + 3) + (2t)y
   ```

---

#### 2. Division (Finding a Multiplicative Inverse)
Find the multiplicative inverse of $`B = 2t + y`$ by multiplying top and bottom by its conjugate $`2t - y`$:

```math
\frac{1}{2t + y} = \frac{2t - y}{(2t + y)(2t - y)} = \frac{2t - y}{4t^2 - y^2}
```

1. **Replace $`y^2`$ in the denominator with $`t^3 + 2t + 1`$:**

```math
4t^2 - y^2 = 4t^2 - (t^3 + 2t + 1) = -t^3 + 4t^2 - 2t - 1
```
   
2. **Reduce coefficients modulo $`5`$** (in $`𝔽_5`$, $`-1 \equiv 4`$ and $`-2 \equiv 3`$):

```math
\text{Denominator} = 4t^3 + 4t^2 + 3t + 4
```
   
```math
\text{Numerator} = 2t - y = 2t + 4y
```
   
3. **Write in standard form $`g(t) + h(t)y`$:**

```math
\frac{1}{2t + y} = \left(\frac{2t}{4t^3 + 4t^2 + 3t + 4}\right) + \left(\frac{4}{4t^3 + 4t^2 + 3t + 4}\right)y
```

----

### Three-Layer Hierarchy: $`𝔽_q`$, $`𝔽_q(t)`$, and $`𝔽_q(C)`$

The underlying scalar arithmetic (in $`𝔽_q`$) is the exact same across all three, while each step adds one new layer of polynomial or 
rational variable arithmetic on top (where $`q = p^m`$):

#### 1. Base Layer: $`𝔽_q = \text{GF}(p^m)`$ (The Scalars)
- **What it is:** Polynomials in a generator $`z`$ of degree $`< m`$, with number coefficients reduced **$`\pmod{p}`$** and powers of $`z`$ reduced **$`\pmod{f(z)}`$.**
- **Role:** These are the **constant scalars** used in the next two fields. Every time you add or multiply constants in $`𝔽_q(t)`$ or $`𝔽_q(C)`$, you use this exact $`𝔽_q`$ arithmetic.

#### 2. Middle Layer: $`𝔽_q(t)`$ (Rational Functions in $`t`$)
- **What it is:** Ratios of polynomials $`\frac{P(t)}{Q(t)}`$ in a new, independent variable $`t`$, where the **coefficients** of $`P(t)`$ and $`Q(t)`$ live in $`𝔽_q`$.
- **What changes:** Unlike $`z`$ (which wraps around $`\pmod{f(z)}`$), $`t`$ is **transcendental**—meaning it does not satisfy any polynomial equation over $`𝔽_q`$.
  So powers of $`t`$ ($`t, t^2, t^3, \dots , t^{1000}, \dots`$) never wrap around, and are all completely distinct elements. You never divide (ie reduce)
  by a modulus polynomial in $t$ making the field infinite (even though the coefficients come from a finite pool of $q$ scalars, you can build polynomials in $t$
  of arbitrarily high degree, giving infinitely many elements). Its coefficients still follow the exact $`𝔽_q`$ arithmetic from Layer 1.

  ❇️ You only cancel common polynomial factors between the numerator and denominator of a rational function $`\frac{P(t)}{Q(t)}`$ (just like regular polynomials), and
  reduce the coefficients using $`𝔽_{q}`$⁠ rules. 

#### 3. Top Layer: $`𝔽_q(C)`$ (Functions on Curve $`C`$)
- **What it is:** Elements of the form $`g_0(t) + g_1(t)y + \dots +g_{d-1}(t)y^{d-1}`$, where $`g_i(t) \in 𝔽_q(t)`$ & $`y`$ satisfies the curve's equation $`F(t, y) = 0`$.
  - $d$ is degree of $y$ in Curve's Equation $`F(t, y) = 0`$ .
  - For Elliptic Curves, equation $`F(t, y) = 0`$ is of degree $2$ in $y$, so field-elements reduce to the form $`g(t) + h(t)y`$ ie linear in $`y`$ .
- **What changes:** You add a third variable $`y`$ that wraps around **$`\pmod{F(t, y)}`$,** while everything inside $`g_i(t)`$, $`g(t)`$, $`h(t)`$ etc still uses Layer 2 ($`𝔽_q(t)`$)
  and Layer 1 ($`𝔽_q`$) arithmetic.

#### Summary Comparison

| Field | Variables Involved | Reduction Rules Applied | Size | Elements |
| :--- | :--- | :--- | :--- | :--- |
| **$`𝔽_q`$** | $`z`$ (field generator) | Numbers $`\pmod{p}`$ ; $`z \pmod{f(z)}`$ | $`q`$; Finite ($`q = p^m`$) | $`𝔽_{p^m} = 𝔽_p[z] / (f(z))`$ ; $`f(z)`$ is an irreducible polynomial of degree $`m`$ in $`𝔽_p`$ . <br><br> • So field-elements form the finite set of unique polynomials of the form $`\left\{ a_{m-1}z^{m-1}+a_{m-2}z^{m-2}+\dots +a_{1}z+a_{0} \right\}`$ ; **coefficients** $`a_i \in 𝔽_p = \{0, 1, \dots, p-1\}`$ . <br><br> • _For prime fields ($`m=1`$), elements become just $`\left\{a_{0} \right\}`$ ie $`\{0, 1, \dots, p-1\}`$ ._ |
| **$`𝔽_q(t)`$** | $`z, \, t`$ | Same $`𝔽_q`$ rules for coefficients; $`t`$ has **no** modulus | Infinite | $`\large \frac{P(t)}{Q(t)}`$ ; **coefficients** of $P(t)$ & $Q(t) \in 𝔽_q$ . |
| **$`𝔽_q(C)`$** | $`z, \, t, \, y`$ | Same $`𝔽_q(t)`$ rules for coefficients; $`y \pmod{F(t, y)}`$ | Infinite | $`𝔽_q(C) = 𝔽_q(t)[y] / (F(t,y))`$ ; Curve $`C \equiv F(t,y)=0`$ . <br><br> • So field-elements form the infinite set of unique polynomials of the form $`\left\{ g_0(t)+g_1(t)y+\dots + g_{d-1}(t)y^{d-1} \right\}`$ ; where **coefficients** $`g_i(t) \in 𝔽_q(t)`$ & $d$ is degree of $y$ in $`C \equiv F(t,y)=0`$ . <br><br> • _For Elliptic Curves ($`C \equiv E`$), $`d=2`$ . So $`𝔽_q(E)`$ elements become $`g(t) + h(t)y`$ ie linear in $`y`$ ._ <br><br> • For _Lines_, $`d=1`$ . So $`𝔽_q(C)`$ elements become just $`g(t)`$ with $`g(t) \in 𝔽_q(t)`$, meaning $`𝔽_q(C)`$ reduces to $`𝔽_q(t)`$ . |

_(Note: When $`m = 1`$, $`q = p`$ is prime, so there is no $`z`$ variable—Layer 1 is purely integer arithmetic $`\pmod{p}`$ . Elements of $`𝔽_p`$ are just  $`\left\{a_{0} \right\}`$; 
$`a_i \in 𝔽_p = \{0, 1, \dots, p-1\}`$, so elements of $`𝔽_p`$ are just $`\{0, 1, \dots, p-1\}`$ .)_

🔆 $`𝔽_q`$ has $q$ elements. The subscript in $`𝔽_q`$ always tells you the exact number of elements in the field—so when $`q = p^m`$, the field $`𝔽_{p^m}`$ has $p^m$ elements.

Because:
- $`f(z)`$ is an irreducible polynomial of degree $`m`$ in $`𝔽_p`$ so dividing (ie reducing) mod $`f(z)`$ results in polynomials of degree $<m$ ie lesser than degree of $`f(z)`$.
- Each element of $`𝔽_{p^m} = 𝔽_p[z] / (f(z))`$ is uniquely written as a polynomial of degree $<m$⁠:
```math
a_{m-1}z^{m-1}+a_{m-2}z^{m-2}+\dots +a_{1}z+a_{0}
```
- There are $m$ coefficient slots ($`a_0, a_1, \dots, a_{m-1}`$).
- Each slot can be filled with any of the $p$⁠ choices from $`\{0, 1, \dots, p-1\}`$.
- Multiplying the choices across all slots gives:
```math
\underbrace{p\times p\times \dots \times p}_{m\text{\ times}}=p^{m}\text{\ elements}
```

----
----

### Complete Worked Example: $`𝔽_{3^2}(C)`$ ($`𝔽_9(C)`$)

#### Layer 1: Building the Base Field $`𝔽_{3^2} = 𝔽_9`$ (Scalars)
Here $`p = 3`$ and $`m = 2`$. Choose the irreducible polynomial $`f(z) = z^2 + 1`$ over $`𝔽_3`$

Because: $`0^2+1=1`$, $`1^2+1=2`$, and $`2^2+1=5 \equiv 2 \pmod{3}`$ so $`z^2+1`$ has no roots in $`𝔽_3`$.

- **Construction:** $`𝔽_{3^2} = 𝔽_3[z] / (z^2 + 1)`$
- **The $`3^2 = 9`$ elements:** $`\{0, \, 1, \, 2, \, z, \, z+1, \, z+2, \, 2z, \, 2z+1, \, 2z+2\}`$
- **Scalar arithmetic rules:**
  1. Reduce number coefficients **$`\pmod{3}`$**.
  2. Replace **$`z^2 \equiv -1 \equiv 2 \pmod{z^2 + 1, \, 3}`$**.

---

#### Layer 2: Building $`𝔽_{3^2}(t)`$ (Rational Functions in $`t`$)
Introduce a transcendental variable $`t`$ whose powers ($`1, t, t^2, t^3, \dots`$) never wrap around.

- **Elements:** Ratios of polynomials $`\frac{P(t)}{Q(t)}`$ where the coefficients of $`P(t)`$ and $`Q(t)`$ come from the $`9`$ elements of $`𝔽_{3^2}`$.
- **Example element:** $`\frac{(z + 1)t^2 + 2zt + 1}{t + z} \in 𝔽_{3^2}(t)`$.

---

#### Layer 3: Defining the Curve $`C`$ and its Function Field $`𝔽_{3^2}(C)`$
Define an elliptic curve $`C`$ over $`𝔽_{3^2}`$ using coefficients from $`𝔽_{3^2}`$:

```math
y^2 = t^3 + zt + 1
```

Its function field is the degree-$`2`$ extension of $`𝔽_{3^2}(t)`$:

```math
𝔽_{3^2}(C) \cong 𝔽_{3^2}(t)[y] / (y^2 - t^3 - zt - 1)
```

- **Standard form of elements:** $`g(t) + h(t)y`$, where $`g(t), h(t) \in 𝔽_{3^2}(t)`$.
- **All active reduction rules at once:**
  1. **Numbers:** Reduced $`\pmod{3}`$ (so $`-1 \equiv 2`$ and $`-2 \equiv 1`$).
  2. **Scalar generator $`z`$:** $`z^2 = 2`$ (from $`z^2 + 1 = 0`$).
  3. **Curve coordinate $`y`$:** $`y^2 = t^3 + zt + 1`$.
  4. **Base variable $`t`$:** Never reduced.

---

#### 1. Multiplication Inside $`𝔽_{3^2}(C)`$
Multiply two elements of $`𝔽_{3^2}(C)`$: $`A = zt + y`$ and $`B = (z + 1)t + 2y`$.

1. **Expand normally like polynomials:** $`A \cdot B = (zt + y)\big((z + 1)t + 2y\big) = (z^2 + z)t^2 + (3z + 1)ty + 2y^2`$
2. **Apply Layer 1 rules to the coefficients ($`\pmod{3}`$ and $`z^2 = 2`$):**
   - Coefficient of $`t^2`$: $`z^2 + z = 2 + z = z + 2`$
   - Coefficient of $`ty`$: $`3z + 1 \equiv 0 \cdot z + 1 \equiv 1 \pmod{3}`$
   - Simplified expression: $`A \cdot B = (z + 2)t^2 + ty + 2y^2`$
3. **Apply Layer 3 rule to $`y^2`$ (substitute $`y^2 = t^3 + zt + 1`$):** $`A \cdot B = (z + 2)t^2 + ty + 2(t^3 + zt + 1) = 2t^3 + (z + 2)t^2 + 2zt + 2 + ty`$
4. **Write in standard form $`g(t) + h(t)y`$:** $`A \cdot B = \big(2t^3 + (z + 2)t^2 + 2zt + 2\big) + (t)y`$

---

#### 2. Division (Finding an Inverse) Inside $`𝔽_{3^2}(C)`$
Find the multiplicative inverse of $`A = zt + y`$, i.e., compute $`\frac{1}{zt + y}`$.

1. **Multiply top and bottom by the conjugate $`(zt - y)`$:** $`\frac{1}{zt + y} = \frac{zt - y}{(zt + y)(zt - y)} = \frac{zt - y}{z^2t^2 - y^2}`$
2. **Simplify the denominator using Layer 1 ($`z^2 = 2`$) and Layer 3 ($`y^2 = t^3 + zt + 1`$):**
   - Substitute: $`z^2t^2 - y^2 = 2t^2 - (t^3 + zt + 1) = -t^3 + 2t^2 - zt - 1`$
   - Reduce negative signs modulo $`3`$ (using $`-1 \equiv 2 \pmod{3}`$): $`\text{Denominator} = 2t^3 + 2t^2 + 2zt + 2`$
3. **Simplify the numerator modulo $`3`$:** $`\text{Numerator} = zt - y = zt + 2y`$
4. **Write in standard form $`g(t) + h(t)y`$:**
```math
   \frac{1}{zt + y} = \left(\frac{zt}{2t^3 + 2t^2 + 2zt + 2}\right) + \left(\frac{2}{2t^3 + 2t^2 + 2zt + 2}\right)y
   ```
   _(Optional monic form, multiplying top and bottom by $`2 \in 𝔽_3^\times`$ since $`2 \cdot 2 \equiv 1 \pmod{3}`$)_:
```math
   \frac{1}{zt + y} = \left(\frac{2zt}{t^3 + t^2 + zt + 1}\right) + \left(\frac{1}{t^3 + t^2 + zt + 1}\right)y
   ```

----
$`\Large \color{crimson}\text{TODO}`$
----

- Explore Higher-dimensional function fields like K(t₁, t₂) or K(S) for a surface S

- What happens when K is not algebraically closed inside K(C) (an example of a curve over $`ℝ`$ that splits over $`ℂ`$⁠)

- How to find multiplicative inverses in $`\text{GF}(p^m)`$ using the Extended Euclidean Algorithm

- Why different irreducible polynomials of the same degree $m$⁠ produce isomorphic (structurally identical) fields

- Real-world applications like AES encryption ($`\text{GF}(2^8)`$) or Reed-Solomon error correction

- How point addition works on $`E(\text{GF}(p^m))`$ (using the Extended Euclidean Algorithm for division $`\mathinner{\;\left(\mod \,f(z)\right)}`$)

- How the function field $`\text{GF}(p^m)(E)`$ builds one more layer of variables on top of this

----

- https://www.math.columbia.edu/~calebji/mordell-weil.pdf

- [The Mordell-Weil Theorem](https://www.math.iitb.ac.in/~jkv/acag/sury3.pdf)
  
- [An Introduction to Mordell Weil Theorem](https://arxiv.org/abs/1912.04401)

- [THE MORDELL-WEIL THEOREM FOR ELLIPTIC CURVES](https://www.math.canterbury.ac.nz/~j.booher/expos/mordellweil.pdf)
    
- https://mathworld.wolfram.com/EllipticCurveConductor.html

- https://en.wikipedia.org/wiki/Torsion_conjecture#Elliptic_curves

- https://en.wikipedia.org/wiki/Bombieri%E2%80%93Lang_conjecture

- https://mathworld.wolfram.com/Mordell-WeilTheorem.html

- [The rank of elliptic curves](https://math.berkeley.edu/~lott/bowen.pdf)

- [RANKS OF ELLIPTIC CURVES](https://coffeeintotheorems.com/wp-content/uploads/Talks/Temp/elliptic_rank2019.pdf)

- https://mathworld.wolfram.com/EllipticCurveRank.html

- [Analytic ranks of elliptic curves over number fields](https://arxiv.org/abs/2005.07909)

- [RANKS “CHEAT SHEET”](https://webapps.math.uci.edu/~asilverb/bibliography/RanksCheatSheet.pdf)

- https://mathworld.wolfram.com/Swinnerton-DyerConjecture.html

- [RANK OF ELLIPTIC CURVES AND THE BIRCH SWINNERTON-DYER CONJECTURE](https://web.williams.edu/Mathematics/sjmiller/public_html/mathlab/public_html/jr01/arank/arank_jon.pdf)

- [Elliptic curves by rank](https://math.uwaterloo.ca/~mrubinst/elliptic_curves/index.html)
  - [GitHub repository](https://github.com/mrubinst/elliptic-curves-by-rank)

- https://www.lmfdb.org/EllipticCurve/Q/14/a/5

- [Elliptic Curve Rank Leaderboard](https://elliptic-rank.icarm.cloud/)

- [New record breaking elliptic curve reported](https://icarm.io/news/new-record-breaking-elliptic-curve-reported/)

#### Point Addition and Visualization:
- https://rareskills.io/post/elliptic-curve-addition
- https://mathworld.wolfram.com/EllipticCurveGroupLaw.html
- https://en.wikipedia.org/wiki/Elliptic_curve_point_multiplication#Point_addition
- https://www.certicom.com/en/21-elliptic-curve-addition-a-geometric-approach
- https://www.titaneric.com/posts/elliptic-curve-math/
- https://curves.xargs.org/
- https://andrea.corbellini.blog/ecc/interactive/modk-add.html

----

## Appendix and References

- ⏯️ [![YouTube](https://img.shields.io/badge/YouTube-FF0000?style=flat&logo=youtube&logoColor=white)](https://www.youtube.com/playlist?list=PL300nJOfVNKZH3H-2J_g1bZRYOx-dQUp3)
   [RH Saga Season 1: Cosmology of L-functions](https://www.youtube.com/playlist?list=PL300nJOfVNKZH3H-2J_g1bZRYOx-dQUp3)
- [The LMFDB universe](https://www.lmfdb.org/universe)
- [Reciprocity Laws](https://link.springer.com/chapter/10.1007/978-3-662-12893-0_11)
- [Classical Reciprocity Laws](https://www.asiapacific-mathnews.com/04/0404/0005_0009.pdf)
- https://www.sciencedirect.com/topics/mathematics/reciprocity-law
- https://www.math.columbia.edu/~calebji/Reciprocity_laws.pdf
- https://www.math.columbia.edu/~calebji/expository.html
- https://en.wikipedia.org/wiki/Langlands_program
- https://en.wikipedia.org/wiki/Artin_reciprocity
- https://en.wikipedia.org/wiki/Generalized_Ramanujan_conjecture
- https://math.stackexchange.com/questions/4485824
- https://math.stackexchange.com/questions/265392
- https://kconrad.math.uconn.edu/blurbs/
- https://kconrad.math.uconn.edu/blurbs/gradnumthy/cfthistory.pdf
- https://euclid.colorado.edu/~grant/publications/publications.html
- https://euclid.colorado.edu/~grant/publications/kummer.pdf
- [Hensel's lemma](https://en.wikipedia.org/wiki/Hensel%27s_lemma)
- https://mathworld.wolfram.com/HenselsLemma.html
- https://www.geeksforgeeks.org/dsa/hensels-lemma/

### Directed Reading Programs
- [Columbia University Math Directed Reading Program (DRP)](https://www.math.columbia.edu/programs-math/undergraduate-program/undergraduate-research/drp/)
- [Stanford Math Directed Reading Program](https://mathdrp.stanford.edu/)

[^1]: 📄 [THE GENESIS AND GESTATION OF FUNCTORIALITY](https://publications.ias.edu/sites/default/files/TheGenesis.pdf), Professor Robert Langlands, TIFR, Mumbai, February 2005 \
[Author's comments](https://publications.ias.edu/node/2664)

    📃 [Functoriality in the theory of automorphic forms: its discovery and aims](https://www.jmilne.org/math/Documents/LanglandsF.pdf), Translation of: 
    Robert P. Langlands, Funktorialitat in der Theorie der automorphen Formen: Ihre Entdeckung und ihre Ziele, in Emil Artin and beyond — class field theory and L-functions, 
    European Math. Soc., 2015, pp. 175–209. (See https://www.jmilne.org/math/Documents)

    📃 See Interview Robert P. Langlands: [Newsletter - European Math Society, September 2018 Issue 109](https://www.ems-ph.org/journals/newsletter/pdf/2018-09-109.pdf) \
    (The EMS Newsletter is now published as [EMS Magazine](https://ems.press/journals/mag/read). Issues 1–118 were the Newsletter, ISSN 1027-488X)

    📃 [THE PRINCIPLE OF FUNCTORIALITY](https://www.claymath.org/library/cw/arthur/pdf/57.pdf), JAMES ARTHUR, BULLETIN (New Series) OF THE AMERICAN MATHEMATICAL SOCIETY,
    Volume 40, Number 1, Pages 39–53, S 0273-0979(02)00963-1, Article electronically published on October 10, 2002

[^2]: 📄 Langlands reciprocity: L-functions, automorphic forms, and Diophantine equations \
Appeared in The genesis of the Langlands program \
(Julia Mueller, Freydoon Shahidi eds.), \
London Mathematical Society Lecture Notes Series, vol. 467, 2021, 301-386. \
https://www.math.uchicago.edu/~emerton/pdffiles/reciprocity.pdf
