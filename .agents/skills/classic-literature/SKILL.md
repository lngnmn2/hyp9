with the emphasis on mechanical derivation rather than stylistic advice:

Liskov/Guttag — abstraction by parameterization and specification, representation independence, abstraction barriers.
Parnas — decomposition around hidden design decisions.
Kiczales/How to Code — data definition → type shape → function template → examples → implementation.
Bird — algebraic/equational reasoning and total functional programming.
Feldman/King/Wlaschin — make illegal states unrepresentable and parse, don't validate.
Cockburn — domain/ports/adapters separation.
Farley + XP/TDD — executable specifications, fast feedback, property/law testing, incremental refactoring.
Category-theoretic structure — products, coproducts, exponentials, universal properties, composition, naturality.
GADTs/typestate — type-level state-transition constraints.
Monads/Kleisli arrows — contextual composition introduced only at genuine effect boundaries.
Rust translation — enum, products, functions, newtypes, private representations, typestate, Result/Option, and an explicitly referentially-transparent subset.

Most importantly, the file turns the philosophy into an actionable Codex procedure: requirements → examples → algebra → signatures → function derivation → specification → implementation → laws → executable tests → abstraction barrier → refactoring.

The governing rule distilled in the file is:

Derive the representation from the domain, derive the function from the type, derive the implementation from the function's shape, derive the abstraction from its specification, and derive confidence from executable laws and tests.

That gives us a much stronger foundation than simply saying "write idiomatic Haskell": it is effectively a design-recipe compiler for functional programs, applicable to both Haskell and the deliberately pure-functional subset of Rust.
