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
| **Number Fields** (e.g., ℚ(√d) ) | Algebraic Number Field | **Field structure:** Element factorization is trivial (all non-zero elements are units). Its associated **Ring of Integers ($𝓞_K$)** governs ideal factorization. |
| **Function Fields** (e.g., $F(t)$ ) | Algebraic Function Field | Geometric twin to number fields; "primes" correspond to points/places on algebraic curves. |
| **Quadratic Integer Rings** (ℤ[√d]) | Ring of Quadratic Integers | Split into **UFDs** (e.g., Gaussian integers $ℤ[i]$) and **Non-UFDs** (e.g., $ℤ[\sqrt{-5}]$ where unique factorization fails). |
| **Rings of Integers ($𝓞_K$)** | Dedekind Domain | Generalization of quadratic rings; element unique factorization fails, but **ideal factorization** always succeeds. |
| **Localizations ($ℤ_{(p)}$)** | Local Ring | Zooms in on a single prime $p$ by making all denominators coprime to $p$ invertible, stripping away other prime factors. |
| **Adele Rings ($𝔸_K$)** | Topological Ring | Glues all local fields ($ℚ_p$ and ℝ/ℂ) together to study global-local arithmetic simultaneously. |
| **Non-Commutative Rings** (e.g., Hurwitz Quaternions) | Non-Commutative Domain | Multiplication order matters ($AB \neq BA$); requires specialized frameworks for left- and right-factorization and primality. |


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

## Langlands Program (Main Branch)[^1]

Langlands Program has many branches today. But the original _main branch_ (which is directly relevant for L-functions) can be called **Global Langlands over Number Fields**.
This main branch consists of **two major themes**:
- Langlands Functoriality
- Langlands Reciprocity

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
> [Langlands Program](https://mathworld.wolfram.com/LanglandsProgram.html) includes a set of conjectures (many are proven, some are active research areas) about deep connections between:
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
  - **Cryptographic Examples (usually `1` generator):** Curves like **secp256k1** ($`\#E(𝔽_p) = n`$, prime) and **Curve25519** ($`E(𝔽_p) \cong ℤ/8ℤ ⊕ ℤ/\ellℤ \cong ℤ/8\ellℤ`$, where protocols use the prime-order-$`\ell`$ subgroup) are chosen so $`E(𝔽_p)`$ is **cyclic** ($`d_1 = 1`$), meaning all $`≈ 10^{77}`$ points are generated by **just `1` single generator point $`G`$**.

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
>     - Since $`\#E(𝔽_p) = \ell \cdot h`$, we have $`\ell = \#E(𝔽_p) \div 8 \approx 2^{255} \div 2^3 = 2^{252}`$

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
> 🔆 An Archimedean field of characteristic $p$ is mathematically impossible.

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

[^1]: Langlands reciprocity: L-functions, automorphic forms, and Diophantine equations \
Appeared in The genesis of the Langlands program \
(Julia Mueller, Freydoon Shahidi eds.), \
London Mathematical Society Lecture Notes Series, vol. 467, 2021, 301-386. \
https://www.math.uchicago.edu/~emerton/pdffiles/reciprocity.pdf
