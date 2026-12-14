# type-classes

<pre>
fmap = flip (>>=) . (.) return

Proof:

fmap = \f xs -> xs >>= (\x -> return (f x))           -- Defn of >>=
     = \f xs -> xs >>= (\x -> (return . f) x)         -- Since: f (g x) = (f . g) x
     = \f xs -> xs >>= (return . f)                   -- Since, by eta-reduction: \x -> f x = f
     = \f xs -> (>>=) xs (return . f)                 -- Writing >>= as prefix function from infix notation
     = \f xs -> flip (>>=) (return . f) xs            -- Defn of flip
     = \f -> flip (>>=) (return . f)                  -- Eta-reduction
     = \f -> flip (>>=) ((.) return f)                -- Writing (.) as prefix function
     = \f -> (flip (>>=)) (((.) return) f)            -- Rewrite with redundant parens, as f (g x)
     = \f -> ((flip (>>=)) . ((.) return)) f          -- Rewrite f (g x) as (f . g) x
     = ((flip (>>=)) . ((.) return))                  -- Eta-reduction
     = flip (>>=) . (.) return                        -- Remove redundant parens
</pre>

----

## Unification

- L-functions, Riemann Hypothesis (RH), (FunctionField/𝔽<sub>q</sub>)-Curve-RH, Generalized-RH, Extended-RH, Grand-RH
  
- Langlands Program (Analytic <-> Algebraic <-> Geometric)
  - Functoriality
  - Reciprocity

- 𝔽₁-Geometry
- Scheme, Variety, Ideal, [Sheaves](https://en.wikipedia.org/wiki/Sheaf_(mathematics)#Sheaves), [Bundle](https://en.wikipedia.org/wiki/Bundle_(mathematics)),
  [Fiber](https://en.wikipedia.org/wiki/Fiber_(mathematics))
- Spinor, Tensor
- {[Spinor Bundles](https://en.wikipedia.org/wiki/Spinor_bundle), [Tensor Bundles](https://en.wikipedia.org/wiki/Tensor_bundle)} ⊂
  [Vector Bundles](https://en.wikipedia.org/wiki/Vector_bundle) ⊂ [Fiber Bundles](https://en.wikipedia.org/wiki/Fiber_bundle)
- Field Theory & Differential Geometry: Geometric Field aka Physical Field aka [Section](https://en.wikipedia.org/wiki/Section_(category_theory))

- Ring Theory & Algebraic Geometry: Algebraic Field, Algebraic Curve (eg Elliptic Curve, Hyperelliptic Curve, Superelliptic Curve)
- Group Theory & Abstract Algebra: Symmetry, Group

- Homotopy Equivalence, Homothety, Homology, Cohomology, Homeomorphism
- Type Theory & Programming Language Theory: Category, Set, Type, Prop, Pred, Logic & Proof Theory, Computation-Model
- Computable (partial-recursive) Functions (**RE**), Decidable (total-recursive) Functions (**R**)
  - LL(1), LR(0), SLR, LALR(1), LR(1), LR(k), DCFL/DCFG, GLR, CFL/CFG

- [Order Theory](https://en.wikipedia.org/wiki/Template:Order_theory) & [Coding Theory](https://en.wikipedia.org/wiki/Template:Discrete_mathematics_topics)


### Symmetries Linking Continuous with Discrete in Math & Physics:

| Area                  | Continuous/Analytic   | Link                    | Discrete/Algebraic |
|----                   |----                   |----                     |----      |
| QFT                   | Fields                | Symmetry Groups         | Particles |
| QM                    | Wave Functions        | Quantization Operators  | Energy Levels / Eigenstates |
| Number Theory         | Analytic Num Theory   | L-functions             | Algebraic Num Theory |
| Algebraic Geometry    | Geometry              | L-functions, Scheme Theory / Functor of Points | Algebra |
| Langlands Reciprocity | Automorphic           | Matching L-functions    | Motivic |
| Langlands Program     | Number Theory         | Automorphic L-functions | Representation Theory |
| Geometric Langlands   | Algebraic Geometry    | Matching Categories     | Representation Theory |
| Algebraic Topology    | Topology              | Homology & Homotopy Functors | Abstract Algebra (Group Theory & Ring Theory) |
| Geometric (Clifford) Algebra | Rotational Topology & Geometry, Complex Vector Spaces | Linear Algebra & Matrices | Spinors |
| Lie Theory            | Continuous Lie Groups | Representation Theory   | Discrete Weight Lattices |
| Elliptic Curves       | Analytic Rank         | BSD                     | Algebraic Rank |

See ⏯️ [![YouTube](https://img.shields.io/badge/YouTube-FF0000?style=flat&logo=youtube&logoColor=white)](https://youtu.be/-OxVsVUesSc?list=PL300nJOfVNKZH3H-2J_g1bZRYOx-dQUp3&t=1410)
[L-functions and Quantum Field Theory (RH Saga S1E10) @ t=23m30s](https://youtu.be/-OxVsVUesSc?list=PL300nJOfVNKZH3H-2J_g1bZRYOx-dQUp3&t=1410)


----

> [!TIP]
> **L-functions always have symmetry**. Mostly about a vertical line, but the symmetry can be some other kind eg rotational
> symmetry about a point etc.
> 
> ----
>
> In Functorial Mathematical Physics, most Field Theories, including the topological & geometric FTs (eg Classical FT, QFT etc) can be modeled as a Functor.
> 
> 🔆 **QFT is a Functor**. 🔆 A QFT is a symmetric monoidal functor mapping a category of geometric spacetimes/cobordisms to the category of complex vector spaces.
> 
> Functorial Field Theory aims to formulate _every_ Field Theory as a Functor. The functorial definition of a Field Theory
> always maps spacetime geometry/topology to algebraic or state data. In any Field Theory, there's a deep geometric and 
> algebraic architecture governed by category theory.
>
> Categorical / functorial view of field theories: In modern mathematical physics, many well-behaved or formalized field theories—classical, quantum, topological, or
> statistical—are modeled via functors or close categorical cousins (sheaves, cosheaves, factorization algebras, or higher/extended functors).
> Lagrangians, equations of motion, and path integrals act as concrete descriptions or computational tools built on this underlying geometric and
> algebraic structure, associating algebraic or state/phase-space data to spacetime regions or cobordisms (covariantly or contravariantly depending on the setup).
>
> ----
> 
> ✨✨ [Fields](https://en.wikipedia.org/wiki/Field_(mathematics)) in [Ring Theory](https://en.wikipedia.org/wiki/Ring_theory) & Abstract Algebra (**algebraic fields**) \
> and \
> ✨✨ [Fields](https://en.wikipedia.org/wiki/Field_(physics)) in Mathematical Physics, [Field Theory](https://en.wikipedia.org/wiki/Field_(physics)#Field_theory) & Differential Geometry
> (**geometric fields** aka **sections**) \
> are _completely_ different concepts. They only share the English word "Field". 
> 
> **Algebraic Field** and **Geometric Field (Section)** are **disjoint classifications** once the object is specified (a field-axiom structure vs. a bundle section).
>
> ----
> 
> **Algebraic Field** = a _structure_ $(K, +, \cdot)$ obeying the field axioms. For example:
> - A [Function Field](https://en.wikipedia.org/wiki/Algebraic_function_field) (like $ℂ(z)$ or $k(X)$ ) is an **algebraic field**
>   _whose elements are functions arising from a geometric space_—so it is an algebraic field with a geometric origin and interpretation, rather than a section of a bundle.
>
> ----
> 
> **Geometric Field (Section)** = a _map_ $s : \\; M \to E$ over a manifold/space. It is a [Section](https://en.wikipedia.org/wiki/Section_(fiber_bundle)) of a Bundle over a Manifold.
> For example:
> - A [Vector Field](https://en.wikipedia.org/wiki/Vector_field) is a Section of a [Tangent Vector Bundle](https://en.wikipedia.org/wiki/Tangent_vector_bundle).
> - A [Tensor Field](https://en.wikipedia.org/wiki/Tensor_field) is a Section of a Tensor Bundle. ‼️ Note: A **tensor bundle** is already built out of the **tangent bundle** $TM$
>   and **cotangent bundle** $T^{*}M$ (which are the bundles of _tangent_ and _cotangent_ vectors), so people call it a **tensor bundle** rather than a "tangent tensor bundle."
>   - The bundle $T^{(p,q)}M \to M$ is called a **tensor bundle** (not a "tangent tensor bundle", partly because it mixes both _tangent_ factors $T_x M$ and 
>     _cotangent_ / dual factors $T_x^* M$, and partly because "tensor" already specifies the type of object in the fiber).
>
> ----
> 
> * **Algebraic Fields** (An abstract algebraic structure: A set equipped with two operations satisfying some well-defined properties)
>    * Number Field 
>    * Galois Field
>    * Function Field 
>  * **Geometric Fields** aka **Sections** aka **Physical Fields** (A quantity assigned to every point of space or spacetime. Formally, a Section of a Bundle over a manifold/space)
>    * Classical FT
>      * Scalar Field 
>      * Vector Field
>      * Tensor Field
>      * Electric Field
>      * Magnetic Field 
>      * EM Field 
>      * Gravitational Field 
>      * Force Field
>      * Potential Field 
>      * Pressure Field
>      * Temperature Field
>      * Velocity Field
>    * Relativistic FT
>      * (Spacetime) Tensor Field 
>    * Quantum FT (QFT) ≡ QM + Sp Rel ≡ (Special) Relativistic QM
>      * Internal Tensor Field 
>      * Spinor Field
>    * Unified FT (UFT) ≡ QM + Gen Rel ≡ Quantum Gravity

----

----

## Relationship between Field, Ring, Abelian Group, Group, Monoid, Semi-group, Set:

Field $(+, \times)$ ⟹ Ring $(+, \times)$ ⟹ Abelian Group $(+)$ ⟹ Group $(+)$ ⟹ Monoid $(+)$ ⟹ Semigroup $(+)$ ⟹ Set

## Summary of [Logic](https://www.rbjones.com/rbjpub/logic/)

<div align="center">

**[Formal Logic](https://en.wikipedia.org/wiki/Template:Non-classical_logic) & [Proof-Theory / Proof-System](https://en.wikipedia.org/wiki/Template:Mathematical_logic)** \
**$\cong$** \
**[Model of Computation](https://en.wikipedia.org/wiki/Model_of_computation) & [Type-Theory / Type-System](https://ncatlab.org/nlab/show/type+theory)** \
**$\cong$** \
**Category-Theory**

</div>

----

Each of the following characterizes the _exact_ same tier of computability (**Turing-completeness**), computing the _exact_ same set of 
[Computable functions](https://en.wikipedia.org/wiki/Computable_function#Definition) (the partial-recursive (µ-recursive) functions) and recognizing 
the _exact_ same class of decision problems (the **RE complexity class**).

<div align="center">

**Inconsistent Recursive Logic** (Set of all proofs) \
**$\cong$** (Structural Isomorphism)[§](#ext-equiv-only) \
**Untyped 𝝺-Calculus**(Set of all 𝝺-terms) \
**$\equiv$** (Extensional Equivalence)[§](#ext-equiv-only) \
**Untyped Combinatory-Logic eg [SKI combinator calculus](https://en.wikipedia.org/wiki/SKI_combinator_calculus)**(Set of all SK-terms) \
**$\equiv$** (Extensional Equivalence)[§](#ext-equiv-only) \
**Set of All Turing-Machines** \
**$\equiv$** (Extensional Equivalence)[§](#ext-equiv-only) \
**$\left\\{U_M\right\\}$ (A Parameterized UTM, aka Curried UTM / Specialized UTM / Programmable UTM)** \
(It first pre-loads the program ie fixes $M$ in the UTM $U(M, x)$ to produce a single-argument UTM $U_M(x)$ ) \
**$\equiv$** (Extensional Equivalence)[§§](#tm-mu-re) \
(via computation; many programs $\twoheadrightarrow$ one function) \
**Set of All [µ-recursive (or partial recursive) functions](https://en.wikipedia.org/wiki/Mu_recursive_function)** \
**$\equiv$** (Extensional Equivalence)[§§](#tm-mu-re) \
(via halting domains; many functions $\twoheadrightarrow$ one set) \
**Set of All [RE sets](https://en.wikipedia.org/wiki/Recursively_enumerable_set)** **$\equiv$** (by definition) **[The RE _complexity class_](https://en.wikipedia.org/wiki/RE_(complexity))**

</div>

> [!IMPORTANT]
> **RE sets** & **partial recursive functions** correspond to each other because:
> 
> - **Domain Characterization:**
>   - A set $A \subseteq ℕ$ is **RE** **_if and only if_** there exists a **partial recursive function** $f$ such that $A = \text{dom}(f)$.
> 
> - **Range Characterization:**
>   - A set $A \subseteq ℕ$ is **RE** **_if and only if_** there exists a **partial recursive function** $g$ such that $A = \text{range}(g)$. 
> (And if $A$ is non-empty, $g$ can always be chosen to be a **total recursive function**).
>
> - 🔆🔆 Domain Characterization & Range Characterization are equivalent.
> Both conditions are **individually necessary and sufficient** characterizations of a **Recursively Enumerable (RE)** set. 🔆🔆
>
> ----
>
> ### Untyped λ-Calculus (ULC) $\cong$ Inconsistent Recursive Logic (IRL)
> 
> In IRL, there is only **one proposition** ($D$, where $D \cong D \to D$), governed by two domain rules:
> - **Unfold:** $D \vdash D \implies D$ (treating a proof as a function)
> - **Fold:** $D \implies D \vdash D$ (packaging a function back into a proof)
> 
> In ULC, there's only one Type, the Universal Type $D$, corresponding to the Universal Proposition $D$.
>
> Every ULC λ-term corresponds 1-to-1 to a distinct proof tree of $D$:
>
> | ULC Term | Logical Meaning | IRL Proof Steps (Natural Deduction) | Proof Behavior (Normalization) |
> |--- |--- |--- |--- |
> | **`x`** | Variable assumption | 1. Assume $D$ (Hypothesis) | **Normal Form:** Already a direct atomic assumption. |
> | **`λx. x`** | Identity function | 1. Assume $D$ (`x`)<br>2. Conclude $D \implies D$ ($\implies\text{I}$)<br>3. Conclude $D$ ($\text{fold}$) | **Normal Form:** A valid, finite, direct > proof of $D$. |
> | **`λx. (x x)`** | Self-application | 1. Assume $D$ (`x`)<br>2. Unfold step 1 to $D \implies D$ ($\text{unfold}$)<br>3. Apply Modus Ponens to (2) & (1) $\to D$ ($\implies\text{E}$ <br>4. Discharge assumption $\to D \implies D$ ($\implies\text{I}$)<br>5. Conclude $D$ ($\text{fold}$) | **Normal Form:** Terminates, though contains a self-referential unfold. |
> | **`(λx. x x)(λx. x x)`** ($\Omega$) | Non-terminating loop | 1. Build proof of `λx. (x x)` concluding $D$<br>2. Unfold step 1 to $D \implies D$ ($\text{unfold}$)<br>3. Build second copy of `λx. (x x)` concluding $D$<br>4. Apply Modus Ponens to (2) & (3) $\to D$ ($\implies\text{E}$) | **Circular / Non-Normalizing:** Cut-elimination ($\beta$-reduction) loops infinitely into itself. |
> | **`Y = λf. (λx. f(x x))(λx. f(x x))`** | Fixed-point combinator (Curry's Paradox) | 1. Assume $D$ (`f`), unfold to $D \implies D$<br>2. Construct self-applying sub-proofs that apply `f` at each step<br>3. Conclude $D$ ($\text{fold}$) | **Paradox Generator:** Produces an infinite proof tree for *any* arbitrary proposition encoded in $D$. |
>
> ----
> 
> <a id="tm-mu-re"></a> §§ At the individual set element level, the TM-µ-RE relations are many-one onto
> ie [surjections](https://en.wikipedia.org/wiki/Surjective_function#Definition) ($\twoheadrightarrow$):
>
> ${\color{crimson}\text{One TM (or λ-term)} \twoheadrightarrow \text{One μ-recursive / partial-recursive / computable function} \twoheadrightarrow \text{One RE set's domain}}$
>
> - Infinitely many different TMs (λ-terms / SK-terms) compute the exact same partial-recursive function, and
> - Infinitely many different partial-recursive functions can share the exact same halting domain (an RE set).
>
> ----

> [!NOTE]
> <a id="ext-equiv-only"></a> § 🔆🔆 There is a 1-to-1 correspondence between ULC and IRL
> (every single λ-term in the Untyped λ-Calculus is literally a distinct proof tree in IRL). They have **structural isomorphism**:
> - Every function abstraction maps to an implication introduction,
> - Every application maps to Modus Ponens, and,
> - Every single step of β⁠-reduction maps 1-to-1 to a step of proof normalization
>
> 🔆🔆 But, There is no natural 1-to-1 bijection between raw syntax of λ⁠-calculus, Combinatory-Logic, and TM. They have **extensional (computational power) equivalence**:
> 
> - Every λ⁠-term or SK-term can be simulated by a Turing machine, and every Turing machine can be simulated by a λ⁠-term or SK-term.
> - Similarly, every λ⁠-term can be simulated by a SK-term, and vice versa.
> - Note: Even if λ⁠-calculus and SKI-Combinatory-Logic are just rewritings (S = λxλyλz.xz(yz) and K = λxλy.x), they are still not intensionally equivalent.
>   - Because: they differ in variable binding, reduction rules, and step-by-step execution.
> 
> **Structural Isomorphism vs Intensional Equivalence vs. Extensional Equivalence**
> - **Structural Isomorphism (Cross-system translation)**: (Strongest — System-to-System Bijection). Refers to **1-to-1 structure-preserving map** between
>   the rules, terms, and step-by-step evaluation rules of System A and System B. Untyped λ-Calculus (ULC) and Inconsistent Recursive Logic (IRL) are **structurally isomorphic**
>   ($\cong$) because there's a bijective mapping between these two entire formal systems that preserves their grammar, construction rules, and step-by-step reduction mechanics.
>
> - **Intension (White-box implementation: The *How* — Mechanism & Syntax)**: (Intermediate — White-Box Equality). Refers to internal structure, code, or operational rules.
>   - _Program vs. Program_: Same algorithm or syntax (e.g., identical λ-terms up to variable renaming).
>   - _Model vs. Model_: Turing Machines (states & tape) and Untyped λ-Calculus (variables & β-reduction) are **intensionally different**.
> - **Extension (Black-box behavior: The *What* — Result & Scope)**: (Weakest — Black-Box Equality). Refers strictly to observable input-output behavior.
>   - _Program vs. Program_: Behavioral/Semantic Equivalence. Two programs compute the exact same mathematical function (e.g., Bubble Sort vs. Merge Sort).
>   - _Model vs. Model_: Computational Power / Turing Equivalence. Turing Machines and Untyped λ-Calculus are **extensionally equivalent** ($\equiv$) because
>     they compute the exact same set of partial recursive functions.
>
> ----

### Why Type Systems Rather Than "Machines" Model Consistent Logics

Even if Logics, Models of Computation, and Type-Systems all correspond to each other, **not every logic system corresponds to a useful or Turing-complete model of computation**, 
though every _constructive_ logic corresponds to _some_ restricted computational system (often sub-Turing).

To see why, we have to separate **Turing completeness** (computing all Recursively Enumerable / RE sets) from **logical consistency** (not being able to prove `False`).

#### The Fundamental Trade-Off: Consistency vs. Turing Completeness

In the Curry–Howard correspondence, **non-termination is equivalent to logical inconsistency**.
- **Untyped λ-calculus (Turing-complete)**: Because you can write infinite loops (via the Y-combinator), you can construct a "proof" for any arbitrary type/proposition.
  Logically, this corresponds to an **inconsistent logic** (like IRL) where every statement is provable (the Principle of Explosion).
- **Consistent Logics (Strongly Normalizing)**: For a logic to be sound and consistent, every proof must simplify down to a finite, concrete value—meaning every program in its corresponding type system must **terminate**.

By **Gödel’s Incompleteness Theorems** and **Rice's Theorem**, no consistent formal system can capture all computable functions while guaranteeing termination. 
Therefore, consistent logics correspond to **sub-Turing** models of computation (they compute only _total_ recursive functions, not all RE sets ie not partial recursive functions).

#### Why do we name Type Systems instead of "Machines" for Consistent Logics?

Because no physical or tape-based machine naturally enforces "you may only loop in ways provable by second-order induction," the **typed λ-calculus itself is 
the cleanest model of computation** for those logics.

Automata/machine models (like Turing Machines or Pushdown Automata) are fundamentally the wrong abstraction for capturing the fine-grained computational power of logical systems.
- Tape/State Machines (Finite Automata, Pushdown Automata, Turing Machines) classify computation by **space and memory limits** (Chomsky hierarchy). A Turing Machine is an 
imperative state-transition system (moving a tape head and mutating symbols). It does not have the syntactic structure of proofs, propositions, or function abstraction.
- Type Systems / λ-Calculi classify computation by **termination guarantees and recursion strength** (logical consistency hierarchy).

- **Automata are too coarse:** Traditional machine models (Finite Automata, Pushdown Automata, Turing Machines) classify computation by **memory architecture**
  (finite state → stack → linear bounded tape → infinite tape).
  Once a machine has an infinite tape and unbounded loops, it jumps immediately to full Turing-completeness (computing all RE sets), skipping over intermediate sub-Turing classes.
  For example, there is no natural "hardware machine" with a special kind of tape that computes _only_ System F functions without accidentally becoming Turing-complete.
- **Logic restricts growth rate, not memory:** Consistent logics correspond to **total** (guaranteed-to-terminate) computation.
  Their computational power differs by **how fast functions are allowed to grow** (recursion strength / proof-theoretic ordinals) rather than tape size / _memory hardware_.
- **Type systems enforce termination:** Because no physical tape-based hardware naturally enforces "only loop in ways provable by second-order induction,"
  **typed λ-calculi** (STLC, System T, System F, CoC) serve directly as the exact computational models for those logics.
- **Closest machine analogues:** While we primarily name type systems, these total systems do map to **sub-Turing function classes** (e.g., extended polynomials,
  primitive/ε₀-recursive functions) and **restricted abstract evaluators** (e.g., loop-free circuits, bounded `LOOP` machines,
  or total Krivine/SECD machines without fixed-point instructions).

#### Closest "Machine" & Function Class Equivalents

Even though we usually classify consistent logics by function classes or abstract machines rather than tape-based automata, 
computer scientists _do_ have non-type-system names for their computational power:

| Logic / Type System | Computational Function Class | Closest Abstract Machine / Execution Model |
|--- |--- |--- |
| **Propositional Logic (STLC)** | **Extended Polynomials** (functions built only from `+`, `*`, and `if-then-else` over finite types; cannot even write subtraction or general loops) | **Loop-free Combinational Circuits** (evaluated via the **Krivine Machine** or **CEK Machine** with no recursion). |
| **First-Order Arithmetic (System T)** | **ε<sub>0</sub>-Recursive Functions** (strictly larger than **Primitive Recursive Functions**; includes the Ackermann function) | **Bounded-Loop Register Machines** (like Meyer & Ritchie's **LOOP language**, extended with higher-order function pointers). |
| **Second-Order Logic (System F)** | **Provably Total Functions of Second-Order Arithmetic** (vastly faster-growing than Ackermann; cannot be bounded by any standard hierarchy) | **Polymorphic Abstract Machines** (e.g., **SECD** or **Krivine machine** restricted to impredicative polymorphism without fixed-point instructions). |
| **Higher-Order Logic (CoC)** | **Provably Total Functions of Higher-Order Constructive Type Theory** (almost everything in standard mathematics) | **Total Functional Evaluators** (evaluators that forbid general `while` loops and restrict recursion strictly to structural induction). |

#### What About Logics _Without_ a Clean Computational Model?

1. **Non-Constructive / Arbitrary Classical Axioms**: If you take a logic and arbitrarily add non-constructive axioms (like the full Axiom of Choice without computational content),
   you can prove an object exists without giving an algorithm to construct it. The Curry–Howard correspondence breaks down unless you use advanced techniques like
   _realizability_ or _forcing_ to extract programs.
2. **Paraconsistent or Substructural Quirks**: Many exotic philosophical logics are designed purely to study truth tables or linguistic paradoxes. While you can technically turn their inference rules into a term-rewriting system, the resulting "computation model" often has no practical programming meaning.

If you want **all RE sets** (Turing machines / untyped λ-calculus / class RE / partial recursive functions), you must give up logical consistency 
(or explicitly separate _partial_ computation into a type like `IO` or `Partial a` in languages like Haskell/Idris). Otherwise, each consistent logic corresponds to a **total**, **terminating** subset of computation (a **_strict_ subset** of [total recursive functions](https://en.wikipedia.org/wiki/General_recursive_function#Total_recursive_function) / class R, **never all of R**).

Different logics correspond to different, increasingly large subsets of R. But no single consistent Logic / formal system can capture all of R.

----

#### Sub-Recursive & Computability Hierarchy (From STLC to RE)

**Inclusion Chain:**

`STLC ⊂ Primitive Recursive ⊂ System T ⊂ Predicative MLTT ⊂ System F ⊂ CoC ⊂ Full MLTT ⊂ CIC (Coq/Lean) ⊂ R ⊂ RE`

Only STLC has a simple, standalone algebraic name ("Extended Polynomials"). For stronger systems like MLTT, CoC, and CIC, their subsets of R are too vast 
to have simple algebraic names—instead, logicians classify them by provably total functions of equivalent set/arithmetic theories or by their proof-theoretic ordinals (sub-recursive hierarchies).

MLTT + W-types, CoC, and CIC grow so fast that their ordinals require **ordinal collapsing functions** (like the Bachmann–Howard ordinal and far beyond). 
At that point, they are simply named after the set theory they match (e.g., "the provably total functions of ZFC + inaccessible cardinals").

| System / Class | Core Features | Subset of Computable Functions Covered | Standard Name / Proof-Theoretic Strength |
|---- |---- |---- |---- |
| **STLC** (λ<sub>➝</sub>) | Simple function types (`A -> B`) over Church numerals; no primitive recursion | Functions built strictly from `0`, `1`, `+`, `*`, and `if n = 0` (cannot define general subtraction `n - 1` or loops) | **Extended Polynomials** (Schwichtenberg–Statman theorem) |
| **Primitive Recursive** (`FLOOP`) | Bounded `for` loops; first-order primitive recursion | Addition, multiplication, exponentiation, tetration (excludes Ackermann) | **ω-Recursive Functions** (Grzegorczyk hierarchy) |
| **System T** (Gödel) | STLC + `Nat` + higher-order primitive recursion (`rec`) | Includes Ackermann and tower-of-exponential functions; strictly total | **ε<sub>0</sub>-Recursive Functions** (Heyting / Peano Arithmetic) |
| **Predicative MLTT** *(no W-types)* | Dependent types + infinite predicative universes (`U₀ : U₁ : ...`), no W-types | Transfinite recursion up to the Feferman–Schütte ordinal | **Γ<sub>0</sub>-Recursive Functions** (Predicative Analysis) |
| **System F** (λ2) | Impredicative second-order polymorphism (`∀α. T`) | Vastly faster-growing than any predicative hierarchy; strictly total | **Provably Total Functions of Second-Order Arithmetic (Z<sub>2</sub>)** |
| **CoC** (λC) | Dependent types + impredicative `Prop` + type operators (no inductive types or universe hierarchy) | Matches full Higher-Order Arithmetic; strictly total | **Provably Total Functions of Higher-Order Arithmetic (Z<sub>ω</sub>)** |
| **Full MLTT** *(with W-types)* | Dependent types + primitive inductive W-types + infinite predicative universes | Surpasses plain CoC via transfinite well-founded trees; strictly total | **Provably Total Functions of CZF + ω Inaccessible Sets** |
| **CIC** (Coq / Lean) | CoC + inductive types + infinite predicative universe hierarchy (`Type 0 : Type 1 : ...`) | Surpasses standard ZFC set theory; strictly total | **Provably Total Functions of ZFC + ω Inaccessible Cardinals** |
| **Class R** *(Total Computable)* | **Every** algorithm guaranteed to halt on all inputs | **All total computable functions** (cannot be captured by any single consistent formal logic) | **Recursive Functions** (Undecidable whether an arbitrary program is in R) |
| **Class RE** *(Turing-Complete)* | Untyped λ-calculus (ULC), Turing Machines, Haskell (`System FC + fix`) | **All partial & total computable functions** (includes infinite loops; logically inconsistent) | **Recursively Enumerable Sets** (Church–Turing Thesis) |

----

#### How Haskell, Coq, Lean Bridge the Gap (Infinite Loops vs. Consistency)

Because R cannot be captured by any total language, practical languages must choose between **logical soundness** (Lean and Coq) and **Turing-completeness** (Haskell), 
and then build bridges to the other side:

- **Lean (Logic-First: Strict Termination + Escape Hatches)**: Built on CIC. So by default, every function in Lean must terminate (making Lean a sound theorem prover).
  To allow general recursion and infinite loops without breaking the logic, Lean splits computation into two worlds: `def` and `partial def`.
- **Coq/Rocq (Logic-First: Strict Termination + Escape Hatches)**: Similar to Lean. Provides Coinductive Types, Partiality / Delay Monad, Program Extraction to allow Turing-complete
  computation without breaking logical soundness.
- **Haskell (Computation-First: Turing-Complete + Simulated Logic)**: Haskell takes the opposite approach. It is Turing-complete by default, which means Haskell is logically inconsistent.
  In Haskell, you can write `loop :: a; loop = loop` (or `undefined`) for _any_ type `a`, including `Void (False)`. In practice, Haskell programmers write most functions
  using structural recursion over algebraic data types (which _would_ terminate in System F) and isolate real-world infinite loops and side effects inside the **`IO monad`**.
  Haskell's Type-System is called System FC which is Fω + Explicit Type Equality Coercions + Open Type-Level Axioms. It then also allows unrestricted fixed-point
  value-level recursion / infinite loops via `fix` / `undefined`. Even without value-level infinite loops (`fix` / `undefined`), GHC's type-level equality axioms in
  System FC are already Turing-complete and logically inconsistent (you can write a non-terminating type family or coerce `Int` into `Bool` if axioms aren't checked for termination,
  which is why GHC has flags like `UndecidableInstances`).

----

### [Lambda-Cube](https://www.rbjones.com/rbjpub/logic/cl/index.htm)

- λ<sub>➝</sub>  $\\;\qquad$ STLC (**_Terms_** can depend on **_Terms_**. No other dependency allowed.) $(\*, \*)$
- 2   $\quad \qquad$ Add Parametric Polymorphism (**_Terms_** can depend on **_Types_**.) $(\Box, \*)$
- ⍹   $\quad \qquad$ Add Type Constructors (**_Types_** can depend on **_Types_**.) $(\Box, \Box)$
- P   $\quad \qquad$ Add Dependent Types (**_Types_** can depend on **_Terms_**.) $(\*, \Box)$

| Logic   | Name of Logic (all are Intuitionistic)  | Type-System   | Type-System Components | Categorical Correspondence |
|----     |----                                     |----           |----                    |----  |
| `PROP`  | Propositional Logic                     | λ<sub>➝</sub> | λ + Types              | **Cartesian Closed Category (CCC)** |
| `PROP2` | Second-order Propositional Logic        | λ2 (F)        | λ<sub>➝</sub> + 2 | **Polymorphic / Seely Hyperdoctrine** (Indexed CCC with products over a base category of types) |
| `PROP⍹` | Weakly Higher-order Propositional Logic | λ⍹            | λ<sub>➝</sub> + ⍹      | **Indexed CCC** over a CCC base category (for type operators) |
| `PROPω` | Higher-order Propositional Logic        | λω (Fω)       | λ<sub>➝</sub> + 2 + ⍹  | **Higher-Order Hyperdoctrine** (Indexed CCC over a CCC base with internal quantification) |
| `PRED`  | Predicate Logic                         | λP (LF)       | λ<sub>➝</sub> + P      | **Locally Cartesian Closed Category (LCCC)** (or First-Order Hyperdoctrine) |
| `PRED2` | Second-order Predicate Logic            | λP2           | λ<sub>➝</sub> + 2 + P  | **Second-Order Comprehension Category** (LCCC + impredicative polymorphism) |
| `PRED⍹` | Weakly Higher-order Predicate Logic     | λP⍹           | λ<sub>➝</sub> + ⍹ + P  | **Comprehension Category** with dependent products and higher-kinded type constructors |
| `PREDω` | Higher-order Predicate Logic   | λPω (CoC or λC) | λ<sub>➝</sub> + 2 + ⍹ + P | **Calculus of Constructions (CoC) Category** (Impredicative Comprehension Category / Topos-like Fibration) |

> [!IMPORTANT]
> - 🔆 A **0-ary Predicate** is called as a **Proposition**.
>   - An $n$-ary Predicate has $n$ term-variables. So a Predicate with no term-variables in it _is_ a Proposition. A Proposition by definition, is a 0-ary Predicate.
> - ❇️ Predicate (non-Propositional) Logic $\equiv$ Dependent-Type-System
>   - A Predicate (non-zero-ary Predicate ie which is not a Proposition) in Logic corresponds to a Dependent-Type in Type-Theory.
>   - In Type Theory, a **Predicate** (of any arity ≥ 1) *is* (nothing but) a **Dependent-Type**. Hence, **Predicate Logic** (of any Order ≥ 1) requires **Dependent-typing**.
>     Propositional Logic (of any Order) doesn't require Dependent-typing.
>
> ----
> 
> ✨✨ **Classical Propositional Logic** corresponds to **λμ-calculus** (STLC + **`call/cc`**) ✨✨
> 
> ----

### The Classical λμ-Cube (Curry–Howard–Lambek Correspondence)

- Classical Logic = Intuitionistic Logic + Law of Excluded Middle.
  - Adding the Law of Excluded Middle ($A \lor \neg A$) requires adding advanced computational features like control operators (`call/cc` or continuations).
- Untyped models of computation (like raw Turing Machines or Untyped λ-calculus) correspond to _inconsistent_ logics, like Inconsistent Recursive Logic (IRL),
  where every proposition can be proven (via non-terminating loops).

| Intuitionistic λ-Cube | Classical λμ-Cube | λ-Calculus + Control Breakdown | Corresponding Classical Logic | Category Theory Correspondence |
|--- |--- |--- |--- |--- |
| **λ<sub>➝</sub>** (STLC) | **λμ** | **STLC + `call/cc`** <br> `call/cc` means first-class **continuations** (time-travel/jumps in control flow) | Classical Propositional Logic | **Control Category** (Selinger) / Kleisli category of Continuation Monad R<sup>(R<sup>−</sup>)</sup> over a CCC |
| **λ2** (System F) | **λμ2** | **System F + `call/cc`** | Classical Second-Order Propositional Logic | **Polymorphic Control Category** / Indexed Control Category (with impredicative products) |
| **λ⍹** (Weak ω) | **λμ⍹** | **λ⍹ + `call/cc`** | Classical Weakly Higher-Order Propositional Logic | **Control Category** enriched with higher-kinded type-operator functors |
| **λω** (System Fω) | **λμω** | **System Fω + `call/cc`** | Classical Higher-Order Propositional Logic | **Higher-Order Polymorphic Control Category** (CPS-transformed into a Cartesian Closed Hyperdoctrine) |
| **λP** (LF) | **λμP** | **λP + restricted `call/cc`** <br> restricted `call/cc` means _types cannot depend on control jumps_ | Classical First-Order Predicate Logic | **Locally Indexed Control Category** / Comprehension Category with a classical dualizing object |
| **λP2** | **λμP2** | **λP2 + restricted `call/cc`** | Classical Second-Order Predicate Logic | **Classical Hyperdoctrine** / Polymorphic Locally Indexed Control Category |
| **λP⍹** | **λμP⍹** | **λP⍹ + restricted `call/cc`** | Classical Weakly Higher-Order Predicate Logic | **Higher-Kinded Comprehension Control Category** |
| **λPω** (CoC or λC) | **λμPω** / **λμC** | **Calculus of Constructions + restricted `call/cc`** *(e.g., Curry-style or `Prop`-isolated)* | Classical Higher-Order Predicate Logic | **Classical Tripos / Control Hyperdoctrine** (via double-negation / CPS sheaf models) |

> **Caveat on Dependent Types (λμP – λμC):** Unrestricted `call/cc` combined with dependent types causes logical collapse (**Herbelin's Paradox**). Consistency requires restricting type dependency to pure terms or isolating classical reasoning inside a proof-irrelevant universe (like `Prop` in Lean/Coq).

----
----

### Taxonomy

| Dimension	                         | Question                                           |	Examples |
| ----                                  | ----                                               | ----     |
| <a id="l-1"></a>1. Logical foundation / principles	| What notion of validity/reasoning?	             | Classical, Intuitionistic, Minimal |
| <a id="l-2"></a>2. Structural discipline / rules	     | How may assumptions be used?	                  | Structural, Linear, Affine, Relevant |
| <a id="l-3"></a>3. Logical extensions	               | What additional operators/concepts?	             | Modal, Temporal, etc. |
| <a id="l-4"></a>4. Logical order / expressiveness	| What can propositions quantify over?	             | Propositional → First-order → Second-order → Higher-order |
| <a id="l-5"></a>5. Dependent type expressiveness	     | Can types/propositions depend on terms, types etc? | Dependent Type Theory, Simple, polymorphic, higher-kinded |
| <a id="l-6"></a>6. Semantics	                         | What gives the system meaning?	                  | Boolean algebras, Heyting algebras, Kripke models, categorical semantics, etc. |
| <a id="l-7"></a>7. Proof calculus	                    | How are proofs derived and presented?	             | Hilbert, Natural Deduction, Sequent Calculus |
| <a id="l-8"></a>8. Computational/proof-term calculus	| What computational objects correspond to proofs?   | [Combinatory logic](https://en.wikipedia.org/wiki/Combinatory_logic#See_also), λ-calculus, dependent λ-calculus, Cut-elimination |


## Specification of a Logic

**Specification** of a logic, is the **Quintuple** with the following elements: **([1](#l-1), [2](#l-2), [4](#l-4), [5](#l-5), [7](#l-7))**

And then, **Specification ⟶ {type/proof calculi satisfying it}**

where the result can have cardinality: 0, 1, or many.

## Dimensions of a Logic

### [1](#l-1). \[Logical foundation\] What kind of reasoning?
* Classical Logic (Propositional Logic, First Order Logic (FOL), HOL)
* Intuitionistic Logic (Constructive Logic (Brouwer))

### [2](#l-2). \[Structural discipline\] How may assumptions be used?
* Structural (Ordinary Logic)
* Substructural Logic
  * Linear Logic
  * Affine Logic
  * Relevant Logic

### [3](#l-3). \[Expressive logical extensions\] What extra concepts/operators?
* Modal Logic
* Temporal Logic (LTL, CTL, CTL*)

### [4](#l-4). \[Logic Order/Expressiveness/Strength\] What can propositions quantify over? & 
### [5](#l-5). \[Type Dependency/Expressiveness/Structure\] What can types depend upon?
* Propositional + Simple(Non-dependent) => Simply-typed λ-calculus (STLC)
* Propositional + Dependent => Not-applicable
* First Order + Non-dependent => No standard direct Curry–Howard λ-calculus counterpart
* First Order + Dependent => Π/Σ type systems eg λP
* Second-Order + Polymorphic(Non-dependent) => System F
* Second Order + Dependent => Dependent second-order type systems eg λP2
* Higher-Order + Higher-Kinded(Non-dependent-) => Fω / Higher-order λ-calculi
* Higher-Order + Dependent => CoC (Calculus of Constructions)
* CoC + Inductive Types/Constructions => CIC (Calculus of Inductive Constructions)
  * ie Higher-Order + Dependent + Inductive Types => CIC

> [!IMPORTANT]
> * The computation-calculi named on the RHS are **ONLY** for the LHS setting with `Foundation = Intuitionistic` AND `Proof-System = ND`.
> * For all the other settings, eg Second-order + Dependent + (Classical + ND, or, Intuitionistic + Hilbert, or, Classical + Hilbert), the computation-calculi potentially exist, but don't have names and do not necessarily uniquely determine a type system.
> 
> This is the crucial distinction:
> 
> `Foundation + Order + Dependency + Proof calculus` specifies a design point, but does not necessarily uniquely determine a type system.
>
> For example: `(Intuitionistic, Second-order, Non-dependent, ND)` has the canonical representative **System F**.
>
> But: `(Classical, Second-order, Non-dependent, ND)` has multiple possible classical λ-calculus formulations.

### [6](#l-6). \[Semantics\] What gives meaning to the logic?
* Heyting Algebras
* Boolean Algebras
* Kripke models
* Domain Semantics
* Categorical Semantics

### [7](#l-7). \[Proof system\] How do we formally derive proofs? & 
### [8](#l-8). \[Computational calculus\] What computational objects correspond to proofs? 
* Hilbert $\equiv$ Typed Combinatory Logic
* Natural Deduction $\equiv$ Typed λ-calculus
* Sequent Calculus (Gentzen) $\equiv$ Cut-elimination / computational calculi

----
----

## Boolean Algebras and Heyting Algebras:

#### **Boolean Algebras** model Classical Logic.

#### **Heyting Algebras** model Intuitionistic Logic.

#### **Boolean Algebras** are a special case/class of **Heyting Algebras**

$$
\text{ Boolean Algebras } = 
\begin{cases}
    & \text{ Heyting Algebras } & \\
    & \qquad \qquad + & \\
    & \text{ The Law of Excluded Middle: } p \lor \neg p = \top \qquad \qquad \qquad \qquad (\mathsf{p \parallel !p == True}) &
\end{cases}
$$

### Why Boolean/Heyting Algebra"s" in Plural?

BAs and HAs can technically have different (meanings or definitions of) operations (but always obeying _same core rules (**Axioms**)_ 
eg Commutativity, Associativity, Distributivity, De Morgan's laws) 
and the operations can be applied to different domains/sets with different number/range of elements, including continuous and infinite elements 
eg any set $S ⊆ ℝ$ is also allowed for a BA/HA.

So for each set of elements where the Algebra rules operate, the resulting Algebra is labelled differently as a separate distinct Algebra. Hence plural.

### What Distinguishes Two Boolean Algebras (BAs):

1. BAs can be Finite or Infinite (by cardinality of their set of elements).
2. For Finite BAs:
     - Operations, their definitions, meanings etc _CANNOT_ be different (ie _MUST_ be _identical_) for any two finite BAs, regardless of cardinality.
     - Cardinality of a Finite BA is _always_ a power of $2$ ($2^n, n ≥ 0$).
     - Finite BAs with equal cardinalities are **isomorphic**, hence need not be labelled separately.
     - The only aspect that distinguishes two finite BAs is unequal cardinalities. They'll be labelled as different BAs.
3. For Infinite BAs:
     - Operations, their definitions, meanings etc are same across infinite BAs _if and only if_ the **structure** of their element sets are same.
     - Two infinite BAs are **isomorphic** _if and only if_ the **structure** of their element sets are same.

### What Distinguishes Two Heyting Algebras (HAs):

- Two HAs are different if _at least one_ of the following holds:
  - Their operations, or, their definitions, or meanings, are different.
  - The nature of the relationship structure inside their element sets are different, even if cardinalities are equal.
  - The cardinality of their element sets are different.

> [!IMPORTANT]
> It is a common misconception that Boolean Algebra operates on only $2$ elements $\\{ 1, 0 \\}$ or `{True, False}` or $\\{ \top, \bot \\}$.
> It can operate on any set with any number of elements.
>
> It is just that the $2$-element version (called **$\mathbf{𝟚}$**) is Canonical,
> and all other versions (all other Boolean Algebras) have a **homomorphism** (ie can be (unidirectionally) mapped) to the Canonical **$\mathbf{𝟚}$** Boolean Algebra.
>
> Same is the case with Heyting Algebras as well. Even though Heyting algebras are a much broader and more general class than Boolean algebras,
> every non-trivial Heyting algebra can still be mapped homomorphically to **$\mathbf{𝟚}$ ($\\{0, 1\\}$)**.
>
> **$\mathbf{𝟚}$ ($\\{0, 1\\}$)** is the **ultimate Canonical universal landing pad** or "shadow" of all logic.
> No matter how infinitely complex, continuous, or non-classical an algebra (a BA, an HA, or any other algebra) is, you can always project it down into a **binary choice**
> (`True`/`False`) while respecting its internal structural laws.
>
> Hence:
> - All **Boolean Algebras** correspond to the same **Classical Logic**.
>
> But even though **Intuitionistic Logic** is the logic that is _valid across all Heyting algebras universally_,
> and it is the "lowest common denominator" logic that applies to every single HA:
> - All **Heyting Algebras** _DO NOT_ correspond to the same **Intuitionistic Logic**. Because:
>   - Individual Heyting algebras can satisfy stronger (extra) laws.
>     - eg a BA (which is also an HA) has en extra law (Law of Excluded Middle ie $p \lor \neg p = \top$), and corresponds to **Classical Logic**.
>   - Other HAs satisfy various **intermediate logics** (logics that sit strictly between intuitionistic logic and classical logic).
>   - While intuitionistic logic is the core logic of _all_ HAs collectively, individual HAs can represent many different intermediate logics depending on their internal shape.

----
----

## Terminology: Individual, Term, Proposition, Predicate

| Concept | Example | Meaning |
|---|---|---|
| Individual | `Alice`, `42` | The base (lowest-level) object in the domain. |
| Function | `cons`, `car`, `cdr`, `S`, `succ`, `λf.λx.x`, `fmap`, `join`, `>>=` `(.)` | An object that maps individuals to individuals. (HOFs map functions/HOFs to functions/HOFs). Term -> Term |
| Term | `x`, `42`, `f(x)` | Syntactic expression denoting an individual or a function. |
| Term variable | `x`, `y`, `f` | Variable ranging over terms. Term-variable of individual is aka First-order variable. Term variable of base-function (non-HOF) is Second-order variable. Term variable of HOF is Higher-order variable. |
| Predicate $\ddagger$ | `Human`, `Even`, `Loves` | Property/relation of individuals. An $n$-ary Predicate is a function from $n$ Terms to a Proposition (or, à la Currying, an $n$-ary Predicate is a function from a Term to a $n-1$-ary Predicate). So a unary Predicate has type (`Term` $\to$ `Proposition`), a binary Proposition has type (`Term` $\to$ `Term` $\to$ `Proposition`) and so on. |
| Proposition | `Human(Alice)`, `2+2=4` | Something that can be `True` or `False`. Proposition is the result when **all** the specific `Term` arguments are supplied to the Predicate. A Proposition is in fact a $0$-ary Predicate. |
| Propositional variable | `P`, `Q` | Variable ranging over propositions. |
| Predicate variable | `P`, `R` | Variable ranging over predicates/relations. Prop/Pred-variables are Second-order variables. |
| Predicate Function | `&&`, `\|\|` | Maps Predicates to Terms/Predicates. Special cases: <br> Functions-of-Predicates: (Pred...) -> Term. <br> Predicates-of-Predicates: (Pred...) -> Pred. <br> Functions-of-Propositions: (Prop...) -> Term. <br> Predicates-of-Propositions: (Prop...) -> Pred <br> Propositions-of-Props/Preds: No such thing since Propositions don't take arguments/inputs. |
| Predicate Function variable | `F`, `𝓕`, `𝓟`, `𝓠` , `𝓡`, `𝓢` | Variable ranging over Predicate Functions. Predicate Function variables are Higher-order variables. Order ≥ 3.|
| Type | `Nat`, `Bool`, `A`, `Int`, `Int -> Int`, `(a -> b) -> [a] -> [b]` | Class/category of terms. |
| Type variable | `X`, `Y`, `a`, `b`, `M` | Variable ranging over types. |
| Dependent type | `Vec(A,n)` | A type whose definition depends on a term. |
| Kind             | `Type`/`Prop`, `Term → Type`, `Type → Type` | A particular class of types, corresponding to predicates of the same arity and order. |
| Kind variable    | `K` | Variable ranging over Kinds. |
| Universe or Sort | `*`/`sort1`, `☐`/`sort2`,  `Type0`/`Set`, `Type1`, `Type2`, `Prop` | A classification of Kinds. |
| Universe variable | `𝒰₀`, `𝒰₁`, `𝒰₂` | Variable ranging over Universes. |
| Logic Formula | Propositional (Zeroth-order):<br> $(P \land (P \to Q)) \to Q$ <br> ${\color{blue}\text{Modus Ponens}}$ <br><br> First-order (Predicate):<br> $\forall x \\, (\text{Human}(x) \to \text{Mortal}(x))$ <br><br> Second-order Propositional:<br> $\forall P \\, (P \lor \neg P)$ <br> ${\color{blue}\text{Law of Excluded Middle expressed universally}}$ <br><br> Second-Order Predicate:<br> $\forall P \\, \Big( (P(0) \land \forall k \\, (P(k) \Rightarrow P(k+1))) \Rightarrow \forall n \\, P(n) \Big)$ <br> ${\color{blue}\text{Principle of Math Induction}}$ <br> $\forall x \\, \forall y \\, \Big( (x = y) \Leftrightarrow \forall P \\, (P(x) \Leftrightarrow P(y)) \Big)$ <br> ${\color{blue}\text{Leibniz's Law / Identity of Indiscernibles}}$ <br><br> Higher-Order Propositional:<br> $\forall F \\, \Big( F(P, Q) \Leftrightarrow F(Q, P) \Big)$ <br> $F$ is a **truth-function[§§](#truth-functions).** <br><br> Higher-Order Predicate:<br> $\forall 𝓠 \\, \Big( 𝓠(P) \Rightarrow 𝓠(R) \Big)$ <br> 𝓠 is a Predicate-Function (more specifically Predicate-of-predicates aka Second-order Predicate) that takes Predicates as input. <br> • Predicate-order = Variable-order - 1. Individuals have predicate-order 0, since their variable-order is 1. <br> • $n$-th order predicate is $(n+1)$-th order variable in $(n+1)$-th order logic. <br> • $n$-th order predicate takes _at least one_ input with variable-order $n$. It _may_ take inputs with variable-order < $n$ but _not_ > $n$. <br> • Logic-order is the maximum variable-order that can be quantified over in that logic. | A Logic Formula is an expression involving terms (term-variables), propositions, predicates, propositional-variables, predicate-variables, predicate-functions (eg functions/predicates of propositions/predicates etc), and operators like logic symbols, logical connectors, and quantifiers.

> [!NOTE]
> <a id="truth-functions"></a> **§§** In Higher-order propositional logic, **truth-functions** are operators that take propositions as inputs
> and output truth values.
> - **What the given example means:** _"For every binary truth function F (an operator that takes two propositions and returns True or False), applying it to P and Q
> is equivalent to applying it to Q and P."_ (This represents commutative propositional operators).
> - **Why $F$ is higher-order:** $F$ is a variable representing a function that operates on propositions, putting it above standard second-order propositional quantification.
>
> ----
> 
> $\ddagger$ A unary Predicate is sometimes called a **Property**. Because the (unary) Predicate $P(x)$ is a property of Term $x$.
>
> A binary Predicate is sometimes called a **Relation**. Because the (binary) Predicate $P(x,y)$ is a relation between Terms $x$ and $y$.
>
> Sometimes (2+)-ary Predicates are also called as Relations.
> 
> And as we saw, a $0$-ary Predicate is nothing but a **Proposition**.
>
> ----

> [!IMPORTANT]
> $0$-ary Predicate $\equiv$ **Proposition** $\equiv$ **Simple-Type** $\equiv$ **Base-Kind**
>
> ----

> [!NOTE]
> **Kind** decides Arity. **Quantification** decides Order.
> 
> **Kinds** (aka "types of types" aka meta-templates or factories used to build predicates, propositions, and functions.) are classified as:
> - `Type` / `Prop` $\equiv$ Base-Kind $\equiv$ Simple-Type $\equiv$ $0$-ary Predicate $\equiv$ **Proposition** (In CIC, `Prop` isn't same as `Type`, but is a **subtype** of `Type`)
> - `Term` ➝ `Type` $\equiv$ Dependent-Type $\equiv$ Unary Predicate $\equiv$ **Property**
> - `Term` ➝ `Term` ➝ `Type` $\equiv$ Dependent-Type $\equiv$ Binary Predicate $\equiv$ **Relation**
> - `Term` ➝ ... ➝ `Term` ➝ `Type` $\equiv$ Dependent-Type $\equiv$ $n$-ary Predicate
> - `Type` ➝ `Type` $\equiv$ Functions of Propositions $\equiv$ Unary Logical Connective $\equiv$ Unary Boolean Function $\equiv$ Unary **Higher-Order Predicate**
> - `Type` ➝ `Type` ➝ `Type` $\equiv$ Functions of Propositions $\equiv$ Binary Logical Connective $\equiv$ Binary Boolean Function $\equiv$ Binary **Higher-Order Predicate**
> - `Type` ➝ ... ➝ `Type` ➝ `Type` $\equiv$ Functions of Propositions $\equiv$ $n$-ary Logical Connective $\equiv$ $n$-ary Boolean Function $\equiv$ $n$-ary **Higher-Order Predicate**
>
> ----
> 
> **Dependent Types**: Live at Kind level if unsaturated (ie all args not supplied, so the type is not fully formed). Live at Type level otherwise (ie if saturated, so the. type is
> fully formed).
> 
> **Dependently Typed Terms**: Live at Term level. Terms, by definition, don't take args. So terms are always fully formed.
>
> - `P:A → Type₀` = Unsaturated dependent type (Type family / Predicate / Type-level Function).
> - `P(a):Type₀` = Saturated dependent type (Proposition / Indexed type).
> - `∀x:A, P(x)` is the same as `Π(x:A).P(x)`
> - `∃x:A, P(x)` is same as `Σ(x:A).P(x)`
> - `∀P:(A→*), B(P)` is the same as `Π(P:A→*).B(P)`
> - `∃P:(A→*), B(P)` is the same as `Σ(P:A→*).B(P)`
> - **Quantification over Dependent-type (saturated)**: `∀P:*, B(P)` or `Π(P:*).B(P)` (e.g., instantiating `P` with `Vec Nat 5 : *`).
> - **Quantification over Dependent-type family (unsaturated dependent-type)**: `∀P:(A→*), B(P)` or `Π(P:A→*).B(P)` (e.g., instantiating `P` with `Vec Nat : Nat → *`).
> - **Quantification over Unsaturated Type constructor**: `∀P:(*→*), B(P)` or `Π(P:*→*).B(P)` e.g., instantiating `P` with `List : * → *` or `Maybe : * → *`).
> - **Quantification over Saturated Type constructor**: `∀P:*, B(P)` or `Π(P:*).B(P)` (e.g., instantiating `P` with `List Nat : *`).
> - **Quantification over Second-order parametric polymorphic type**: `Π(P : *). B(P)` (impredicative) or `Π(P : U₁). B(P)` (predicative).
>   - **Why**: A polymorphic type itself (eg `idType ≡ Π (X : *). X → X`) is a complete, closed type, not an unsaturated function waiting for an argument:
>     - In impredicative systems (System F, λP2, CoC), `Π(X : *). X → X` has kind `*`, so `P` is quantified over `*`.
>     - In predicative systems (MLTT, CIC), `Π (X : U₀). X → X` gets bumped up to `U₁`, so quantifying over a variable `P` that can be instantiated with it requires `P : U₁`.
> - **Parametric polymorphism eg PROP2 / λ2 / System F**: Quantifies over propositions / base types `∀X:*, B(X)` or `Π(X:*).B(X)`
> - **Dependent typing feature eg λP**: Quantifies strictly over terms `∀x:A, B(x)` or `Π(x:A).B(x)`
> - **You _cannot_ distinguish between many of them by looking at the signature `Π(P : *). B(P)` alone, because in type theory, all four of those entities have
>   the exact same kind (`*`), which is the entire point of parametric polymorphism.**
> 
> Here is why they all collapse into `Π(P : *).B(P)` and where the distinction actually lives:
> ### 1. Why They All Have the Same Signature (`*`)
>
> The symbol `*` (or `Type`) is the universal bucket for **all fully formed, saturated types**, regardless of how those types were built internally:
> - `Nat` (a simple base type) has kind `*`.
> - `Vec Nat 5` (a saturated dependent type) has kind `*`.
> - `List Nat` (a saturated type constructor) has kind `*`.
> - `Π(X : *).X → X` (an impredicative polymorphic type) has kind `*`.
>
> Because `Π(P : *).B(P)` quantifies over **all types** in `*`, a single variable `P : *` can simultaneously accept **all** of them as valid arguments!
> There is no syntactic difference in`Π(P : *).B(P)` because `P` is a single universal variable ranging over the entire universe `*`.
> 
> ### 2. The Distinction Actually Lives in Instantiation, Not Declaration
>
> You only see the difference at the **call site (application)**—when you actually pass a concrete type into `P`
> 
> ----
>
> - **Universal Quantification (∀) is a Dependent Function Type (Π-type)**: A proof of `∀x:A, P(x)` or `Π(P:A).B` is a function that takes any term `a:A` (of type `A`) and
>   returns a proof of `P(a)`).
> - **Existential Quantification (∃) is a Dependent Pair Type (Σ⁠-type)**: A proof of `∃x:A, P(x)` or `Σ(P:A).B` is a tuple `(a,p)` where `a`⁠ is a witness of type `A`⁠, and
>   `p`⁠ is a proof of `P(a)`.
> 
> ----
> ----

### Table 1: The Signature & Form of Each Feature Itself

| Feature | Input / Parameter | Exact Signature / Syntax | Resulting Sort | Concrete Example |
|--- |--- |--- |--- |--- |
| **a) Dependent-type (saturated)** | None (already applied to `a : A`) | `B(a)` | `*` (or `U₀`) | `Vec Bool 5 : *` |
| **b) Dependent-type family** (unsaturated) | A **term** (`x : A`) | `A → *` (i.e., `Π (x : A). *`) | `□` (or `U₁`) | `Vec Bool : Nat → *` |
| **c) Type constructor** (unsaturated) | A **type** (`X : *`) | `* → *` (i.e., `Π (X : *). *`) | `□` (or `U₁`) | `List : * → *` |
| **d) Type constructor (saturated)** | None (already applied to `T : *`) | `F(T)` | `*` (or `U₀`) | `List Bool : *` |
| **e) 2nd-order polymorphic type** | Quantifies over **all types** (`X : *`) | `Π (X : *). B(X)` | `*` (impredicative) or `U₁` (predicative) | `Π (X : *). X → X : *` |

----

### Table 2: Universal Quantification *Over* Each Feature (`Π (P : _ ). B(P)`)

| Quantifying Over (`P`) | Signature in `Π (P : _ ). B(P)` | Predicative Equivalent (`MLTT` / `CIC`) | Example Instantiation of `P` | Minimal System Required |
|--- |--- |--- |--- |--- |
| **a) Saturated dependent-type** | `Π (P : *). B(P)` | `Π (P : U₀). B(P)` | `P = Vec Bool 5` | `λ2` / `λP2` |
| **b) Dependent-type family** (unsaturated) | `Π (P : A → *). B(P)` | `Π (P : A → U₀). B(P)` | `P = Vec Bool` | `λP2` (PRED2) |
| **c) Unsaturated type constructor** | `Π (P : * → *). B(P)` | `Π (P : U₀ → U₀). B(P)` | `P = List` | `λω` (System Fω) / `CoC` |
| **d) Saturated type constructor** | `Π (P : *). B(P)` | `Π (P : U₀). B(P)` | `P = List Bool` | `λ2` (System F) |
| **e) 2nd-order polymorphic type** | `Π (P : *). B(P)` | `Π (P : U₁). B(P)` | `P = Π (X : *). X → X` | `λ2` (System F) |

----

### Table 3: Propositional (0-ary) & Predicate (non-zero-ary) Logics of Different Orders. 

Order is decided by the maximum order of the variable that can be quantified over.

| $\underbrace{\text{Arity}}_\downarrow \mid \text{Order} \to$ | Zeroth-order | First-order | Second-order | Higher-order |
| ----                                                         | ----         | ----        | ----         | ----         |
| Propositional ($0$-ary Predicate) | λ<sub>➝</sub> (Simply Typed λ-Calculus) • No quantifiers allowed • Only static propositional constants (e.g., $P \to Q$). | Not Applicable (Requires a Term layer to exist in the syntax for first-order quantification). | λ2 (System F / SOPL) • Quantifies over Type • Binds 0-ary propositional variables: $\forall P : \text{Type}$. | λω (System Fω / HOPL) • Quantifies over $\text{Type} \to \text{Type}$ • Binds logical connectives/boolean functions: $\forall F : \text{Type} \to \text{Type}$. |
| Predicate ($n$-ary Predicate, $n \ge 1$) | Not Applicable (Requires term variables to saturate the internal $n$-ary predicate functions). | λP (Logical Framework LF) • Quantifies over Term • Binds individual objects: $\forall x : \text{Term}$. • Predicates ($\text{Term} \to \text{Type}$) are static constants. | λP2 (Second-Order Predicate) • Quantifies over $\text{Term} \to \text{Type}$ • Binds unary properties / sets of individuals: $\forall P : \text{Term} \to \text{Type}$. | λPω / CoC (Calculus of Constructions) • Quantifies over Kinds • Binds meta-predicates / properties of predicates: $\forall \mathcal{X} : (\text{Term} \to \text{Type}) \to \text{Type}$. |

----

```
What can the system quantify over?
│
├── Propositions
│     └── System F-style second-order propositional logic
│
├── Individuals
│     └── First-order logic
│
├── Predicates over individuals
│     └── Second-order predicate logic
│
├── Higher-order predicates/functions
│     └── Higher-order logic
│
└── Multiple levels simultaneously
      └── Higher-order dependent type theory / CoC
```

----
----

## Logical-Order & Type-Dependency

See also: [Curry-Howard Mapping](#curryhoward-mapping)

| Level | What is allowed to depend/quantify on what? | Typical example |
|---|---|---|
| L0️⃣: Propositional Logic | No quantification over individuals or propositions/types; propositions are atomic units. | STLC |
| L1️⃣: First-order (Predicate) Logic | Dependent Typing. Quantification over individuals/terms, including dependently-typed terms. But not over types themselves (_any_ type including dependent types that they support). | First-Order Dependent type-systems eg λP / LF, λP-extended, Martin-Löf Type Theory (MLTT) without Universes |
| L1️⃣: Second-order-propositional Logic | Quantification over propositions/types. Only over simple-types, not over any other higher types eg dependent-types etc. | System F |
| L2️⃣: Second-order-predicate Logic | Dependent Typing. First-order (Predicate) Logic + Quantification over predicates (ie over types, including dependent-types). | Richer/higher-order Dependent type-systems eg Second-Order (Polymorphic) Dependent λ-calculus (λP2 / PRED2) |
| L2️⃣: Higher-order-propositional Logic | Quantification over higher-order propositions by abstracting over logical-connectives (aka boolean-functions aka functions-of-propositions aka Higher-order-predicates) using higher-order quantification/type operators. | Fω / higher-order type systems |
| L3️⃣: Higher-order-predicate Logic | Dependent Typing. Second-order-predicate Logic + Quantification over higher-order/type-level abstractions (kinds, meta-predicates/predicates-of-predicates). | Calculus of Constructions (CoC) |
| L4️⃣: Full Higher-order Logic with Inductive Definitions | CoC features plus inductive types/constructions. | CIC |
| L5️⃣: Higher-order Mathematics (Logic + Arithmetic) | Dependent typing + native data-structures for logic and math + Universes. | MLTT |

> [!IMPORTANT]
> :sparkle: In Type Theory, a **Predicate** (of any arity ≥ 1) *is* (nothing but) a **Dependent-Type**. Hence, **Predicate Logic** (of any Order ≥ 1) requires **Dependent-typing**.
> Propositional Logic (of any Order) doesn't require Dependent-typing.
>
> :high_brightness: Logics at the same Level are on different axes, hence not comparable. Eg L1️⃣: First-order (Predicate) Logic (λP) and L1️⃣: Second-order-propositional Logic (System F)
> are not comparable since the former is along the x-axis and the latter along the y-axis of the Lambda Cube. Similarly, λP2 (λP+λ2) and Fω (λ2+λ⍹) are both L2️⃣.
>
> - **Where System F wins**: System F has vastly greater **computational and proof-theoretic strength**. Because of impredicative polymorphism, it can define
> complex recursive data types and write functions that are impossible to type in STLC or pure λP (such as Ackermann’s function without built-in recursion).
> - **Where λP wins**: System F has **no dependent types**, meaning types cannot talk about values. You cannot express "vectors of length $n$" or prove correctness properties
> about specific program inputs in System F, whereas λP is designed specifically for that.
>
> ----
> 
> Second-order predicate logic and second-order propositional logic are different logical formalisms, not simply successive levels of one hierarchy. However, a dependent type theory
> capable of representing second-order predicate logic has capabilities that System F lacks, particularly term-dependent types and quantification over predicates of individuals.
> The type-theoretic counterpart of 2nd-Order predicate logic can be richer than that of 2nd-order propositional logic even though the two source logics aren't naturally ordered by
> “second-order-ness.”
> 
> ----
>
> ### Is Second-Order Predicate Logic (λP2 / PRED2) the _lowest_ level type-system logic that can quantify over _dependent_ types, or is there a lower one that can do this?
>
> Yes, within the framework of Pure Type Systems (PTS) and the Lambda Cube, λP2 (PRED2) is the absolute lowest/minimal system that can quantify over dependent types.
>
> There is no smaller corner of the Lambda Cube that achieves this.
>
> **One Nuance: Predicative vs. Impredicative Quantification**
>
> While λP2 is the smallest system structurally (in terms of Lambda Cube rules), you can make it logically (Proof-Theoretically) weaker while retaining second-orderness
> (the ability to quantify over type families/predicates):
> - **Impredicative λP2 (Standard)**: In standard λP2, "`Π(P:A → *).B`" lives in `*` itself. This allows `P` to be instantiated with types that themselves contain quantifiers
>   over `A → *` (making it full second-order arithmetic).
> - **Predicative λP2 (MLTT with one Universe `U₀`)**: If you restrict quantification so that "`Π(P:A → U₀).B`" must live in a _higher_ universe `U₁` (as in Martin-Löf Type Theory
>   with a universe hierarchy), you get a logically weaker, **predicative** system. This is called Predicative Second-Order Logic (often called Ramified Second-Order Logic).
> - **Bottom Line**: Even in this weaker (by proof-theoretic strength/power) predicative setup, you are still operating at the **second-order level** (quantifying over type families),
>   just stratified by universe levels rather than impredicative.
>
> ----
> 
> **Strength Hierarchy**:
> 
> $$
> {\color{crimson}\text{λP} < \text{λP-extended} < \text{Universe-free MLTT} < \text{Single-universe MLTT} = \text{Single-universe pCIC}  < \text{λP2 (minimal)} = \text{λP2 (simulated)}}
> $$
>
> - In pure λP (with only ∀ and ➝), you cannot simulate ∃, ∧, ∨, ⊤, ⊥, or arithmetic (which require quantification over a proposition variable).
>   You must manually add them as extensions, to make **λP-extended**.
> - But λP2 is impredicative. So having just ∀ and ➝ gives you (via _simulation_) the exact same logical power as having all the connectives, inductive data types and arithmetic.
> - Logic Order (Quantification-level):
>   - First-order: λP, λP-extended, Universe-free MLTT
>   - Predicative Second-order: Single-universe MLTT, Single-Universe pCIC (CIC with only `Type0` universe. After removing `Prop` and all universes above `Type0`)
>   - Full (Impredicative) Second-order: λP2 _(The minimal λP2 with only ∀ and ➝ is sufficient to get all features of λP2, via simulation)_
>
> Because CIC's Type hierarchy is strictly predicative, truncating CIC to a single predicative universe (`Type₀`, with `Type₀ : Type₁` as its top sort) gives you
> the **exact same Predicative Second-Order Logic** as Single-Universe MLTT.
> 
> pCIC (Predicative-CIC) is achieved by not using `Prop` in Coq/Rocq directly or indirectly. Single-universe pCIC is achieved by additionally capping the universe to only `Type0`.
> - CIC/Coq universe tower structure: `Prop` ≤ `Type0` (aka `Set`) ≤ `Type1` ≤ `Type2` ≤ ...
> - Each is a **subtype** (denoted by ≤) of all the others to its right. In Coq (Rocq), this subtyping chain is called **universe cumulativity**.
>   - A term/type/object/anything living in one universe, also lives in all the universes to the right. Eg `nat:Prop` also means `nat:Type0`, `nat:Type1`, `nat:Type2` and so on.
>   - A universe itself has the type of any universe to its right: `Prop:Type0`, `Type0:Type1`, `Type1:Type2`, `Type2:Type3` and so on. We can put any higher universe to the right of
>     the `:` ie `Prop:Type1`, `Prop:Type2`, ..., `Type0:Type2`, `Type0:Type3`, ..., `Type1:Type3`, `Type1:Type4`, and so on.
> - `Prop` is the _only_ **impredicative** Universe. All the rest are **predicative** Universes. But with `Prop` present, the entire system become impredicative.
> - `Type` (written without a subscript number) is **not a single fixed sort—it is syntactic sugar (an alias) for `Typeᵢ` with an automatically inferred universe level `i`**.
>   Whenever you type `Type` in your code, the proof assistant silently attaches a hidden universe variable behind the scenes.
>   - **In Pure Type Systems / Lambda Cube**: `Type` and `Prop` are **synonyms** for the single base sort `*` (0-ary predicate / base kind).
>   - **In CIC (Coq/Rocq, Lean)**: The system **splits** that single conceptual role into two separate universes—an impredicative `Prop` (for erased logic) and
>     a predicative `Type₀ : Type₁ : ...` tower (for computational data). `Type` is syntactic-sugar auto-assigned to one of the `Typeᵢ`
> - To restrict your own code to only ever use `Type₀` (which automatically means you never write `Prop`, never climb to `Type₂`, the truncated tower is `Type₀ : Type₁`):
>   - Use `Type` instead of `Prop`. In Coq, `Prop` is subtype of `Type`. But still they are distinct universes with different typing rules. `Prop` is impredicative, `Type` is predicative.
>   - **Predicative Logic:**: Instead of defining predicates as `A -> Prop`, define them as `A -> Type`.
>   - **Predicative Connectives**: Instead of `and` / `or` / `ex` (which live in `Prop`), use their Type-level counterparts: prod (`*`), sum (`+`), and `sigT` (`{ x : A & P x }`).
>   - **Predicative Universes**: Whenever you write `forall (P : A -> Type@{i}), B`, Coq's universe checker automatically enforces predicativity by bumping the resulting type
>     to `Type@{i+1}`.
>   - **Avoid built-in Equality (=)**: Coq's standard equality `a = b (eq)` is defined in `Prop`. To stay 100% predicative, you must define your own identity type in `Type`
>     (e.g., `Inductive Id {A : Type} (x : A) : A -> Type := refl : Id x x.`), which is exactly what **Homotopy Type Theory (HoTT)** libraries in Coq do.
>   - **Avoid built-in False/True (`False`, `True`)**: Standard `False` and `True` live in `Prop`. You use `Empty_set` and `unit` that live in `Type` instead.
>   - **Avoid Standard Library & Tactics**: Many standard library lemmas and automated tactics expect `Prop` (specifically `eq` and `False`).
>     Libraries like **Coq-HoTT** work around this by compiling Coq with `-noinit` (disabling the standard prelude) and building a completely predicative library from scratch in `Type`.




| System	                                     | Individuals	| Predicates over individuals	| Quantification over propositions/types | Term-dependent types |
| ----                                         | ----            | ----                        | ----                                   | ----                 |
| Propositional logic	                      | ❌	          | ❌	                         | ❌	                                    | ❌ |
| Second-order propositional logic / System F  | ❌	          | ❌	                         | ✅	                                    | ❌ |
| First-order logic	                           | ✅	          | Fixed predicate symbols	| ❌	                                    | Conceptually representable via dependent types |
| Second-order predicate logic	            | ✅	          | ✅	                         | Not as a separate quantifier	      | Conceptually representable via dependent types |
| Rich dependent type theory	                 | ✅	          | ✅	                         | ✅	                                    | ✅ |

## Logical-Order & Proof Calculus

| Logical order / strength | Hilbert | Natural Deduction | Sequent Calculus |
|---|---|---|---|
| Propositional | Propositional Hilbert calculus ↔ typed combinatory logic | Intuitionistic ND ↔ STLC | Propositional sequent calculus |
| First-order | First-order Hilbert calculus | First-order natural deduction | First-order sequent calculus |
| Second-order | Second-order Hilbert calculus | Second-order **propositional** intuitionistic ND ↔ System F | Second-order sequent calculus |
| Higher-order | Higher-order Hilbert systems | Higher-order ND ↔ higher-order λ-calculi / Fω-related systems | Higher-order sequent calculus |

> [!IMPORTANT]
> Second-order logic can be Second-order-**propositional** logic (quantifies over propositions/types) or Second-order-**predicate** logic (quantifies over individuals + predicates).

## Type-Dependency & Proof Calculus

| Type/proposition dependency | Meaning | Typical calculus | Feature added | Main capability |
|---|---|---|---|---|
| Non-dependent | No dependence between Types and Terms | **STLC** (**λ<sub>➝</sub>**) | None(Baseline) | Terms can depend on terms only $(*, *)$ |
| Polymorphic | Quantification over types. Terms can be parametrized by types. | **System F** (**λ2**) | Type abstraction (∀) | Terms can depend on types/terms $(\Box/\*, \*)$ |
| Higher-kinded | Types/type operators can be higher-order. Types can be parametrized by types. | **Fω** (**λ2 + λ⍹**) | Type Constructors aka type-level functions | Types can depend on types $(\Box, \Box)$. (In addition to **System F** capability $(\Box/\*, \*)$ ) |
| Dependent | Types can be parametrized by terms | Dependent λ-calculus (**λP** / LF) | Dependent types (Π-types) | Types/terms can depend on terms $(\*, \Box/\*)$ |
| Dependent + Polymorphic | Types can be parametrized by terms. Terms can be parametrized by types. | Second-Order (Polymorphic) Dependent λ-calculus (**λP2** / **PRED2**)[^15] | Dependent types (Π-types) & Type abstraction (∀) | Types can depend on terms $(\*, \Box)$. (In addition to **System F** capability $(\Box/\*, \*)$ ) |
| Higher-order + dependent + inductive | Term-dependent types with native data structures and universes | Martin-Löf Type Theory (MLTT) | In addition to Dependent types (Π-types): Dependent pairs (Σ-types), Identity-types, Inductive trees (W-types) + Predicative Universes | Types can depend on terms + Native mathematical induction. Does not fit the Barendregt $(\text{sort}_1, \text{sort}_2)$ Lambda Cube notation. |
| Higher-order + dependent | Polymorphic + Higher-kinded + Dependent | Calculus of Constructions (CoC) | Full Lambda Cube integration | Terms/Types can depend on Terms/Types $(*/\Box, */\Box)$ |
| Higher-order + dependent + inductive | CoC extended with inductive data types and universes | Calculus of Inductive Constructions (CIC) | Inductive types + Predicative Universes (replacing the $\Box$ of CoC) + Impredicative `Prop` (replacing the $\ast$ of CoC) | CoC + Native data structures + Consistent mathematical proofs |

> [!IMPORTANT]
> Standard MLTT does not cleanly fit the Barendregt $(\text{sort}_1, \text{sort}_2)$ Lambda Cube notation.
> The Lambda Cube is strictly bounded by two specific sorts: $\ast$ (the universe of terms/types) and $\Box$ (the universe of kinds).
> MLTT breaks this geometry because it uses an **infinite, cumulative hierarchy of universes** (𝒰₀, 𝒰₁, 𝒰₂, …).
> Because it lacks a single, absolute top sort like $\Box$ and rejects global impredicativity, it cannot be modeled as a simple corner of the standard 3-axis cube.
>
> **MLTT Universes vs. CIC Predicative Universes:**
> 
> Both MLTT and the Calculus of Inductive Constructions (CIC) use a matching **infinite, cumulative, stratified** hierarchy of Predicative Universes (𝒰₀, 𝒰₁, 𝒰₂, …) (often called **`Type0`** or `Set`,
>  **`Type1`**,**`Type2`**, etc. in programming syntax) to prevent Russel-style paradoxes.
> 
> **The main difference:** CIC adds one extra, special universe that MLTT refuses to include: an **impredicative** universe called `Prop` (used for mathematical propositions).
> MLTT disallows such "Impredicative Polymorphism" and remains strictly predicative throughout its entire universe structure.
>
> When looking at the above table's classification system (which follows Barendregt's Lambda Cube),
> "Higher-order" specifically refers to systems like System F and Fω that have **impredicative, parametric polymorphism** (∀ X. T).
> 
> - **System F / CoC / CIC:** You can write a function that works for absolutely every type that will ever exist, including the type of the function itself (impredicativity).
>
> - **MLTT:** To avoid paradoxes while including inductive types, MLTT rejects this kind of global impredicativity. Instead, it uses a stratified hierarchy of **Universes**
>   (𝒰₀, 𝒰₁, …). A type in universe 𝒰₀ cannot quantify over 𝒰₀ itself; it must step up to 𝒰₁.
> 


##  Curry–Howard Mapping 

| Logic | Type-theoretic / λ-calculus counterpart |
|---|---|
| Intuitionistic Propositional Logic (aka Zeroth-order Propositional Logic aka Zeroth-order Predicate Logic) | STLC |
| ~~First-Order intuitionistic propositional logic~~ | No such logic. Unlike Predicates (eg $\forall x \text{ Human}(x)$ ) that take **individual/term** (aka first-order) variables (eg $x$) as arguments, Propositions by definition don't take any arguments. Propositions already have truth-values. A Proposition is either an atomic statement that is `T`/`F` to begin with, or is a predicate that is already evaluated to `T`/`F` by supplying values (like a function call) to **individual/term** variables in the predicate. "First-order" quantifies over **individual/term** variables (aka first-order variables), but a Proposition simply does not have them. And Second-order (quantification over second-order variables ie Propositions/Predicates themselves eg $\forall P \\, P(x)$ ), Third & Higher-orders (quantification over third & higher-order variables ie Propositions of Propositions, Predicates of Predicates, and so on) can be achieved for Propositions, just as well as for Predicates. |
| Second-order Intuitionistic Propositional Logic (Polymorphic) | System F |
| Higher-order Intuitionistic Propositional Logic (Higher-kinded) | Fω |
| First-Order (Predicate) Intuitionistic Logic (Minimal Fragment) (only $\forall, \to$) | First-Order Dependent λ-calculus (**λP** / LF)[^15]. <br> • **$\Pi$-types** only = **($\forall, \to$)** |
| Full First-Order Intuitionistic Logic (All connectives, no native arithmetic/induction) | **λP-extended** (Must manually/explicitly add `T`/`F` and the other connectives. $\Pi$-types / ($\forall, \to$) cannot simulate them). <br> • **$\Pi$-types** (already in λP), <br> • **$\Sigma$-types** = ($\land$, $\exists$), <br> • **Sum-types**(**$+$**) = ($\lor$), <br> • **$\mathbf{0}$** = ($\bot$ / **`False`**), <br> • **$\mathbf{1}$** = ($\top$ / **`True`**) |
| Full First-Order Intuitionistic Logic with Native Induction and Arithmetic (∀, ∃) | Martin-Löf Type Theory (MLTT) **without Universes (Universe-free MLTT)** **$\dagger$** |
| Predicative (Ramified) Second-Order Intuitionistic Logic with Native Induction and Arithmetic | Martin-Löf Type Theory (MLTT) **with one Universe `U₀` (Single-universe MLTT)** **$\ddagger$**  | 
| Second-Order Intuitionistic Predicate Logic with inductive data types and arithmetic | Second-Order (Polymorphic) Dependent λ-calculus (**λP2** / **PRED2**)[^15] <br> • Syntactically, it only has `Π`-types (`∀` and `→`) as primitives, just like λP. However, because its second-order quantification is _impredicative_, it can internally encode all remaining logical connectives (`∃`, `∧`, `∨`, `⊤`, `⊥`) as well as inductive data types and arithmetic (unlike λP, which needed manual extensions for them).**$\S\S$** |
| Higher-Order Intuitionistic Predicate Logic (All Second-order quantifications + Quantification over predicates-of-predicates and predicate functions up to any finite higher-order level, though it cannot quantify over □ (the sort of kinds) itself.) | Calculus of Constructions (CoC). <br> • It can construct and quantify over predicates-of-predicates, type operators, and higher-order functions to any arbitrary finite level, stopping just short of kind polymorphism (`Π(K:□)`). |
| Full Higher-Order Intuitionistic Logic with Inductive Definitions | Calculus of Inductive Constructions (CIC). CIC _can_ quantify over □ (and much higher), because it replaces the single top sort □ with an **infinite hierarchy of universes** (`Type₀ : Type₁ : Type₂ : ...`).**$\S$**   |
| Higher-Order Intuitionistic (Constructive) Mathematics (Heyting Arithmetic) with Universes | Standard Martin-Löf Type Theory (MLTT) |

> [!IMPORTANT]
> ### $\dagger$ Restricting Martin-Löf Type Theory (MLTT) by removing all type universes does not introduce impredicativity. The resulting system remains strictly predicative.
>
> ----
> 
> ### $\ddagger$ The Predicative Caveat:
> Because "`Π(P:A→U₀).B`" gets bumped up to `U₁` (or a judgmental large type), you can quantify over all "small" predicates in `U₀`,
> but you cannot quantify over _all_ predicates in the entire system (including the `U₁` predicate you just defined).
>
> ----
> 
> ### $\S$ Both CIC and MLTT have **infinite hierarchy of (predicative) universes**:
> CIC has an **impredicative `Prop`** at the bottom for logic but MLTT is purely Predicative without anything like `Prop`.
> - **MLTT**: Purely predicative (`U₀ : U₁ : U₂ : ...`), with no impredicative `Prop`.
> - **CIC**: Hybrid—an **impredicative** `Prop` at the bottom for logic, paired with a **strictly predicative** `Type₀ : Type₁ : Type₂ : ...` tower above it for data and mathematics.
>
> ----
> 
> ### $\S\S$ Full Second-Order Intuitionistic Logic (via Impredicative Encodings):
> Because λP2 allows impredicative quantification over all propositions (`*`) and predicates (`A → *`), you **do not** need to add `Σ`-types, sum types,
> `⊤`, or `⊥` as primitive extensions.
> You can define all of them natively using second-order `Π`-types (the **Russell-Prawitz encodings**):
> - **Falsehood (`⊥`)**: `Π (X : *). X`
> - **Truth (`⊤`)**: `Π (X : *). X → X`
> - **Conjunction (`A ∧ B`)**: `Π (X : *). (A → B → X) → X`
> - **Disjunction (`A ∨ B`)**: `Π (X : *). (A → X) → (B → X) → X`
> - **First-Order Existential (`∃ x : A. P(x)`)**: `Π (X : *). (Π (x : A). P(x) → X) → X`
> - **Second-Order Existential (`∃ P : A → *. Φ(P)`)**: `Π (X : *). (Π (P : A → *). Φ(P) → X) → X`
>
> ----
> ----

### Correspondence between components of: Logic, Type Theory, Category Theory:

| Formal Logic (Proof Theory) | Computation (Type Theory) | Abstract Algebra (Category Theory) |
|--- |--- |--- |
| Propositions (0-ary predicates) ($A, B$) | Types ($A, B$) | Objects ($A, B$) |
| A Predicate (non-0-ary predicate) | Type Family / Type-Level Function | Object in Slice-Category 𝓒/Γ <br> _aka_ **Display-Map** / **Bundle**: ($p:E\to$ Γ in 𝓒) |
| **Constructions**: Proofs ($p$ of $A$) | Programs / Terms ($t: A$) | Morphisms / Arrows ($f: A \to B$) |
| True ($\top$) | Unit Type (`()` or `void`) | Terminal Object ($1$) |
| False ($\bot$) | Empty Type / Bottom Type (`Never`) | Initial Object ($0$) |
| Conjunction ($A \land B$) | Product Type ($A \times B$) | Categorical Product |
| Disjunction ($A \lor B$) | Sum Type / Tagged-Union Type ($A + B$) | Coproduct |
| Implication ($A \implies B$) | Function Type ($A \to B$) | Exponential Object ($B^A$) |
| Universal Quantifier ($\forall x:A.\\, B(x)$ ) | Dependent Product Type / Dependent Function Type ($\Pi_{x:A} B(x)$ ) | $\Pi_f$ (Right Adjoint to Pullback Functor $`f^*`$) |
| Existential Quantifier ($\exists x:A.\\, B(x)$ ) | Dependent Sum Type / Dependent Pair Type ($\Sigma_{x:A} B(x)$ ) | $\Sigma_f$ (Left Adjoint to Pullback Functor $`f^*`$) |
| Propositional Equality ($a =_A b$) | Identity Type ($\text{Id}_A(a, b)$ ) | Diagonal Morphism ($\Delta_A : A \to A \times A$ ) |
| **Execution**: Proof Normalization / Cut-Elimination | Program Evaluation / β-reduction | Composition of Morphisms |

> [!NOTE]
> #### Quick Intuition on the Adjoints ($\Sigma_f \dashv f^* \dashv \Pi_f$):
>
> - **$\forall$ generalizes $\implies$ and $\land$ (just as $\Pi$ generalizes $\to$ and $\times$)**:
>   - **To $\implies$**: If P(x) doesn't depend on x, then ∀ x:A. P reduces to A $`\implies`$ P (you just need an inhabitant of A to conclude P).
>   - **To $\land$**: Over a finite domain like $`\{0, 1\}`$, $`\forall x \in \{0, 1\}.\, P(x)`$ is equivalent to $`P(0) \land P(1)`$ (it holds for _every_ index).
> - **$\exists$ generalizes $\land$ and $\lor$ (just as $\Sigma$ generalizes $\times$ and $+$)**:
>   - **To $\land$**: If P(x) doesn't depend on x, then ∃ x:A. P reduces to A $`\land`$ P (there exists an x:A, _and_ P holds).
>   - **To $\lor$**: Over a finite domain like $`\{0, 1\}`$, $`\exists x \in \{0, 1\}.\, P(x)`$ is equivalent to $`P(0) \lor P(1)`$ (it holds for _at least one_ index).
>   -  A term of $\Sigma_{x:A} B(x)$ is a pair (a, b) where a : A is a witness and b : B(a) is a proof that a satisfies B.
> - **Substitution as Pullback Functor ($`f^{*}`$)**: Substituting a term into a predicate (dependent type) corresponds to pulling back along a morphism $f : X \to Y$,
>   forming the adjoint triple $\Sigma_f \dashv f^* \dashv \Pi_f$ (also written $f_! \dashv f^* \dashv f_*$).
>   - And quantification is literally the left and right adjoints to that substitution ($`\Sigma_f \dashv f^* \dashv \Pi_f`$).
>
> #### Hyperdoctrine vs Slice-Category:
> _(Note: If you are working in a **Hyperdoctrine** rather than a slice category, the single unifying term for any n-ary predicate is an **Object
> in the Fiber Category** 𝓟(Γ) over the context Γ.)_

### How Dependent Types & Quantifiers Generalize Connectives

| Dependent / Predicate Form | Condition | Collapses To (Type Theory) | Collapses To (Logic) |
|--- |--- |--- |--- |
| **$\Pi_{x:A} B(x)$** / **$\forall x:A.\\, B(x)$** | $B(x)$ does not depend on $x$ | $A \to B$ *(Function Type)* | $A \implies B$ *(Implication)* |
| **$\Pi_{x:A} B(x)$** / **$\forall x:A.\\, B(x)$** | $A = \mathbf{2}$ *(e.g., $`\{0, 1\}`$ )* | $B(0) \times B(1)$ *(Product Type)* | $B(0) \land B(1)$ *(Conjunction)* |
| **$\Sigma_{x:A} B(x)$** / **$\exists x:A.\\, B(x)$** | $B(x)$ does not depend on $x$ | $A \times B$ *(Product Type)* | $A \land B$ *(Conjunction)* |
| **$\Sigma_{x:A} B(x)$** / **$\exists x:A.\\, B(x)$** | $A = \mathbf{2}$ *(e.g., $`\{0, 1\}`$ )* | $B(0) + B(1)$ *(Sum Type)* | $B(0) \lor B(1)$ *(Disjunction)* |

----
----

## Decidability / Computability

### Strong-normalization (SN)

For an arbitrary λ-term $M$, in an arbitrary Type-System, let:

$\text{SN}(M) \equiv \text{ Every reduction sequence starting from } M \text{ terminates.}$

The **General** problem **"Is $\text{SN}(M)$ True?"** is **Undecidable**.

> [!CAUTION]
> Are there particular type-systems for which **SN** is **Decidable**?
> 
> Answer: Yes. Strong Normalization (SN) is decidable for all systems within the Lambda Cube, as well as standard Dependent Type Theories (like MLTT and CIC), and Pure Type Systems.
> 
> Reason:
> - For all Type Systems within the Lambda Cube, **The Strong Normalization Theorem** have been structurally and mathematically proven.
> - For Pure Type Systems & Dependent Type Systems, modern constructive type theories enforce strict structural termination checks (like ensuring recursive calls are
>   only made on strictly smaller sub-components), the system ensures that both type-checking and strong normalization remain fully decidable.
>   
> There are of course other Type-Systems whose SN status are **Undecidable**.
> - eg: SN status of Intersection Type Systems as a whole is Undecidable. (Even if the SN status of a given a well-typed SN term in this system is decidable.)

* **Strong-normalization (SN)**: All paths lead to termination.
* **Weak-normalization (WN)**: At least one path leads to termination.
* **Non-WN** / **Non-termination**: No path leads to termination.

> [!NOTE]
> * Pure type-systems (eg STLC, System F, Fω, λP / LF, CoC, MLTT, CIC etc) are **Strongly-normalizing**.
>   * Strong-normalization $\implies$ (**ONE-WAY-ONLY**) Weak-normalization
>     * So, Strong-normalization $\subset$ (**PROPER**) Weak-normalization
>   * Weak-normalization $\implies$ (**ONE-WAY-ONLY**) **Only total** (No partial) functions allowed.
>   * Hence, by transitivity, Strong-normalization $\implies$ (**ONE-WAY-ONLY**) **Only total** (No partial) functions allowed.
>   
> * Type-System of Haskell is **System FC** (Fω + Coercions)
>   * Coercions = First-class type equality proofs
>   *  **System FC** allows **partial functions**. Hence, Haskell the language, is non-WN, even if it has terms that are SN (terms that always terminate) or WN (terms that terminate only by lazy-evaluation eg `head [1, infiniteLoop]`)
>   *  Hence a Haskell program may not terminate.
>   *  But: Since Coq uses CIC, a Coq program will always terminate. And Coq _only_ allows [total functions](https://en.wikipedia.org/wiki/Total_functional_programming).

### Type-related Computations

| Type-System	| Type-Checking	| Definitional-equality[^16]	| Type-Inference[^17]  |
| ----         | ----              | ----                        | -----                |
| STLC	     | ✅ Decidable	     | ✅ Decidable	               | ✅ Decidable         |
| System F	| ✅ Decidable*	| ✅ Decidable	               | ❌ Undecidable       |
| Fω	          | ✅ Decidable*	| ✅ Decidable	               | ❌ Undecidable       |
| λP / LF      | ✅ Decidable*	| ✅ Decidable	               | ❌ Undecidable       |
| CoC	     | ✅ Decidable*	| ✅ Decidable	               | ❌ Undecidable       |
| MLTT	     | ✅ Decidable**	| ✅ Decidable**	          | ❌ Undecidable       |
| CIC	     | ✅ Decidable**	| ✅ Decidable**	          | ❌ Undecidable       |
| GHC Haskell	| ❌ Undecidable	| ❌ Undecidable	          | ❌ Undecidable       |


\* Assuming the explicitly typed formulation.

\*\* For standard, well-behaved versions with a decidable conversion procedure and strictly positive inductives/universe rules.

## Appendix and References[^1][^2][^3][^4][^5][^6][^7][^8][^9][^10][^11][^12][^13][^14]

[^1]: https://en.wikipedia.org/wiki/Lambda_cube
[^2]: https://en.wikipedia.org/wiki/Intuitionistic_type_theory#Martin-Löf_type_theories
[^3]: https://en.wikipedia.org/wiki/Template:Foundations-footer
[^4]: https://en.wikipedia.org/wiki/Template:Non-classical_logic
[^5]: https://en.wikipedia.org/wiki/Curry-Howard_correspondence
[^6]: https://archive-pml.github.io/martin-lof/pdfs/Bibliopolis-Book-retypeset-1984.pdf
[^7]: [The collected works of Per Martin-Löf](https://archive-pml.github.io/)
[^8]: https://en.wikipedia.org/wiki/Template:Logic
[^9]: https://en.wikipedia.org/wiki/Template:Mathematical_logic
[^10]: https://wiki.haskell.org/index.php?title=Typeclassopedia
[^11]: https://en.wikipedia.org/wiki/Template:Formal_semantics
[^12]: https://en.wikipedia.org/wiki/Template:Programming_paradigms_navbox
[^13]: https://en.wikipedia.org/wiki/Template:Design_patterns
[^14]: :play_or_pause_button: [Chris Casinghino - Making Dependent Types Practical](https://youtu.be/_2jrmgO_Gq0)
[^15]: https://en.wikipedia.org/wiki/Dependent_type#First_order_dependent_type_theory
[^16]: Definitional-equality (aka Type-conversion: Are two terms definitionally equal?)
[^17]: Type-Inference (aka Type-inhabitation)
