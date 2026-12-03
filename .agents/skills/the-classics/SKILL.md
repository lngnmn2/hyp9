---
name: the-classics
description:
The set of principles and rules from the classic CS literature to be systematically applied as a discipline or a methodology for program construction.
---

# The Fundamental Principles

Programming is not an arcane art, but an engineering discipline.

There are useful principles that can and should be applied.

Abstraction and specification must be the linchpins of any effective approach to
programming.

The main focus is on the decomposition process: how to decompose large
programming problems into small ones (individual concepts of the Problem
Domain), what kinds of modules are most useful in this process, so that they
will be later properly combined and reused to solve the original problem.

Doing decomposition properly becomes more and more important as the size of the
program increases. The units of decomposition are types, and then whole modules.

The methodology is to create a Executable Mathematical Specification (out of
Algebraic Data Types and pure functions) of the Problem Domain in a
pure-functional, ad-hoc referentially transparent subset of the language,
encapsulation all the "effects" behind distinct abstraction boundaries at the
"edges".

The Hexagonal Architecture comes from Biology, not some talking heads. Use it
right from the start.

Sum-types (a disjoint union of data-constrictors) as a Gentzen's Introduction
rule, and pattern-matching as an Elimination rule are not arbitrary either.

Sum-types and pattern-matching are the universal syntactic forms to properly
capture and define the possible states, conditions or events.

Initial Algebras are defined as a set of data-constructors, producing terms,
while Catamorphisms which fold them are universally defined by exhaustive
structural pattern-matching expressions (one clause per constructor).

So we must decompose the Problem Domain all the way down to a set of Algebraic
Data Types, which capture and represent every distinct Domain Concept. This is
the main principle from which everything else just follows.

Then we hide all the representation and implementation details behind Abstract
Interfaces exported by individual modules (Abstract Data Types).

The discipline and methodology is in actually doing all this systematically and
consistently.

The goal is to construct programs of high quality-programs that are reliable and
reasonably easy to understand, modify, and maintain.

To achieve this goal we have to push to the extremes -- extreme separation of
concerns, extreme loose coupling, extreme orthogonality, extreme modularity (one
Domain Concept per module) and thus extreme testability and modifiability.

Modules must be focused (one Domain Concept per module), self-contained (no
external dependencies) and small (be split into a set of sub-modules when
necessary).

Use data abstraction (ADTs) to produce highly modular programs.

A systematic approach is important, but it is no substitute for cleverness,
diligence, and good taste and striving to perfection.

Elegance, which comes from structurally and semantically optimal choices, is not
optional.

The emphasis is on constructing moderately large programs rather than on
inventing or implementing algorithms.

That means abstraction, modularity and proper structure of the code at all
levels, from functions to abstract interfaces of loosely coupled, orthogonal
modules.

The various kinds of abstractions are the basic building blocks of our method.

Abstraction by specification, abstraction by parameterization through all the
levels, from individual functions, to parameterized (polymorphic) types, to
Abstract Data Types, all the way to parameterized modules (OCaml Functors) and
Abstract Interfaces of such modules.

We must do the most important things "Just Right" (an empirically verified
structurally and semantically optimal way) right from the start.

Thus Data Abstraction (opaque, fully encapsulated Abstract Data Types) is the
main principle to be systematically and consistently applied.

Abstraction by Specification discipline defines these stable Abstract Interfaces
(of Abstract Data Types) in semi-formal, mathematical way, stating relations
between functions.

Precise mathematical specifications of data representations, completely hidden
by module's Abstract Data Type (OCaml's signature), state the underlying
principal Algebraic Data Type, and define the representation invariants.

The Algebraic Data Types are either a sum-type (a coproduct), a product type (a
Record type -- position-independent encoding) or a function type (a table-like
immutable mapping).

The Representation Invariants must be checked and enforced in data-constructors,
so that any semantically illegal states are unrepresentable.

This discipline provides a guarantee that every value is semantically validated
(the "Parse, Not Validate" meme).

Every "path" through the code must be a chain of nested steps, precisely
according to the rules of Gentzen's Natural Deduction.

An Introduction (using a particular data-constructor) shall follow by an
Elimination (using a corresponding pattern-matching expression).

Every "unhappy path" shall be captured by a corresponding clause of an "error
sum-type", which captures all expected "error" conditions.

Expected "error" is not an error, it is an expected and anticipated condition
(an event).

Expected (possible and anticipated) conditions must be systematically and
consistently encoded using sum-types (OCaml's variants).

Thus every potential path through the code is a set of connected edges of a
single DAG which defines a computational process.

This is why sum-types and function composition are at the most fundamental
building blocks -- they implicitly define the structure of a process DAG.

Product types are capturing the universal notions "being present in the same
location" (which implies and defines "at the same time").

There is nothing mythical about products -- for us they are just Record types,
which are more general that tuples.

The main focus must be on three kinds of abstractions: pure functions,
parameterized types, and abstract interfaces (a set of type-signatures).

The most effort shall be exerted on how to specify, use, and implement these
abstractions (defined by stable, stateless abstract interfaces) in the most
modular way using the appropriate language features.

Abstraction and Modularity constitute the whole discipline.

Interface specifications and the corresponding validation tests must always be
written first, prior to the implementation.

The actual Test Driven Development practices must be actually applied, not just
mentioned.

The validation tests for each abstract interface (of each module) must actually
be written and ran with the initial stubs (Kiczales).

## The Rules to be systematically applied

The methodology is to develop programs by means of problem decomposition based
on a recognition of proper abstractions. Decomposition and abstraction, the two
key concepts.

When we decompose a problem, we factor it into separable subproblems in such a
way that:

1. each subproblem is at the same level of detail;
2. each subproblem can be solved independently; and
3. the solutions to the subproblems can be combined to solve the original
   problem.

Staying at the same high-level of details is the most important principle.
Orthogonality and decoupling is the second.

Large or poorly understood problems are difficult to decompose properly.
Abstraction is a way to do decomposition productively by changing the level of
detail to be considered.

To Decompose the Problem Domain in the most meaningful way, the Domain Driven
Development practices and techniques must be systematically applied.

We use the language of the Domain Experts to extract and capture the individual
Concepts (nouns) and Processes (verbs) they use to communicate their knowledge.

The main concern is to stay at the same level of abstraction, without reaching
to the lower, and especially the upper, levels of abstraction.

This is where the proper, impenetrable Abstraction Barriers come into play as
actual physical boundaries (or biological membranes). We must explicitly
introduce them.

Stateless Abstract Interfaces (a set of type signatures together with a
specification and "laws", not the representation invariants, which must be
hidden) is what define Abstraction Boundaries and establish impenetrable
Abstraction Barriers.

The process of designing a set of stable, stateless abstract interfaces, which
define an "algebra" of the system, is central, and must be prioritized.

As the next step we develop "high-level domain-specific languages," built around
some fixed set of relatively general data structures (trees, queues, tables) and
a powerful set of domain-specific primitives that can be used to manipulate
them.

A clear hierarchy of layers of pure-functional embedded DSLs, which have an
one-to-one correspondence with (is isomorphic to) the layered structure of the
Problem Domain is the ultimate design goal.

To actually achieve such structural isomorphism is what Domain Driven Design
practices are for. Use Domain Driven Design techniques to capture and extract a
clear conceptual hierarchy of the Problem Domain.

This is how we must design and write down our code.

The notion of an "Algebra" goes back to Richard Bird (and Phillip Wadler), and
must be applied within the pure functional subset of a programming language.

The notion of having explicitly defined mathematical "relations" in the
specification of an Abstract Interface goes back to Barbara Liskov.

A mathematical declarative purity (the Referential Transparency property) is
necessary and sufficient to establish an Algebra of the mathematical domain
model.

Thus enforcing the Referential Transparency for the Domain Model of a system is
absolutely necessary and must be enforced by the language semantics and
validated the compiler.

The language shall be restricted to the subset in which the ad-hoc referential
transparency can be operationally guaranteed by language semantics and validated
by the type-checker.

- One Domain Concept -> One Module -> One Abstract Data Type -> One Algebraic
  Data Type (encapsulated representation, with invariants).

- Abstract Data Types (OCaml's "signatures") hide (encapsulate) the underlying
  Algebraic Data Types (within OCaml's "structures"), which define
  representation.

- Abstract Interfaces of each module must be explicitly specified in the
  docstings (Odoc comments) in a "signature/interface file".

- Each module must be small, self-contained, orthogonal, loosely-coupled and
  have absolute minimum or no dependencies whatsoever.

- Necessary dependencies must be explicitly "injected" (using the Dependency
  Injection design pattern) by parameterization, at a whole module level
  (OCaml's functors) or at a function level (passing a function as a parameter).

- Every useful "design-pattern" can be encoded using high-order functions and
  function composition. No OO features are necessary (Norvig, Wlaschin).

- Each module must have its Abstract Interface explicitly checked and validated
  according to the specification in the test suite.

## The Coding guidelines to follow

The most powerful kind of code constructs other code that has been bundled with
just the right amount of curated data; such a bundle is not just a “function
pointer” but a closure (in a functional language).

Use lexical Closures.

Don't just use functions; use generic functions, which are open-ended in a way
that plain functions are not.

Keep functions small.

Often the best thing for a function to return is another function (that has been
customized with curated data) -- a closure that captured some of its arguments.

Use currying and partial application systematically and consistently.

Explicitly design for the first argument of a function to be curried on (and
partially applied), and the last argument to be pattern-matched on (using the
`= function` syntactic form in OCaml).

Use partial application for implementing the dependency injection pattern.

From these building blocks construct a domain-specific language (an embedded
DSL) for each sub-problem.

The best way to attack a family of hard problems is to make a language—a set of
primitives, means of combination, and means of abstraction—that makes the
solutions for those problems easy to express in it.

## The summary

Systematically and consistently applying the techniques from the Domain Driven
Design discipline to capture the conceptual hierarchical structure of the
Problem Domain and to build the corresponding layers of embedded functional DSLs
is the main methodology.

The goal is to establish a structural isomorphism between an inherent structure
of the problem and the layers of DSLs used to "talk"" about it, the way domain
experts do.
