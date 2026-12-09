import Html exposing (..)
import Html.Attributes exposing (..)
import Markdown

import Skeleton
import Center


main =
  Skeleton.news
    "Proofs for Free"
    ""
    Skeleton.evan
    (Skeleton.Date 2026 12 9)
    [ Center.markdown "600px" content
    ]


content : String
content = """
There are three main approaches to writing proofs about programs. You can try to prove that:

1. Your program is wrong. (Testing)
2. Your program is right. (Proof assistants like Lean and Rocq)
3. All programs ever written are correct. (Soundness, immutability, etc.)

Surprisingly, it turns out the easiest path is option three! Rather than manually constructing proofs yourself, a language author can give you a bunch of proofs for free. This is the whole point of languages like Elm! Let me explain.


## Proving All Programs Correct

Back in 1973, Robin Milner started working on a language called ML to help develop proof tactics. This work blossomed into “the ML family” of typed functional languages that includes OCaml, Haskell, Elm, Lean, Rocq, etc. These languages are all oriented towards provably correct programs, which is why they look different from languages in “the C family”.

Since then, there have been four landmark results in typed functional languages that offer us **proofs for free**. Just use a language like Elm and the Turing Award winning proofs of Robin Milner will guarantee that your programs are correct in various ways! We will briefly get into these four results before comparing “proofs for free” with testing and proof assistants.


### 1. Type Soundness (inferred in linear time)

Elm programmers often observe that “if it compiles, it works.” They feel this way because Elm’s type system is based on a classic proof technique. The standard technique described in [A Syntactic Approach to Type Soundness](/assets/papers/type-soundness.pdf) is to prove:

  1. **Progress.** A well-typed program can always step forward one step.
  2. **Preservation.** The next step is always another well-typed program.

If both of these things are true, we have a proof that the language will never run into unexpected data! Type soundness is why **Elm programs never crash**, and why TypeScript programs sometimes do...

In 1976, two independent PhDs showed how these types can be inferred in linear time. Elm uses those exact techniques, which is why Elm 0.19.4 can [compile 850k lines of code from scratch in 1.8 seconds](https://bsky.app/profile/evancz.dev/post/3n3rhrgowr22i)! And if your code compiles, you have a proof that the program cannot go wrong. Proofs for free! This is an incredibly powerful result that we will build upon in subsequent approaches.


### 2. Algebraic Data Types

Do you ever get null pointer exceptions? Do you ever get exceptions you were not expecting? It turns out that proving the absence of these bugs in programming languages with `null` and with `throw`/`catch` is pretty difficult.

Rather than adding these error-prone language features, what if a language could express equivalent ideas as normal data? That way they would be subject to the type soundness proof that guarantees that we never run into unexpected data and our programs never crash. This became possible when a language called Hope introduced Algebraic Data Types (ADTs) and Exhaustiveness Checking [in 1980](/assets/papers/hope.pdf). (You may know this feature as enums in Rust, custom types in Elm, or union types in Java and C#.)

Proving progress and preservation for ADTs is relatively simple, and from there, some very nasty categories of bugs become impossible! Nullable values can instead be represented explicitly as `Maybe` values. Exceptions can instead be represented explicitly as `Result` values. This is how Elm can make guarantees like **no null pointer exceptions** and **no uncaught exceptions**.

Two more proofs for free.

> **Note:** You can also use Algebraic Data Types to rule out invalid data. The rough idea is that if there are N valid states *in theory*, your program should only allow those exact N states to exist *in practice*. No more, no less. This is not quite a “proof for free” because you do have to personally design a precise type, so ruling out invalid data with Algebraic Data Types is more of a “proof for cheap”. You can read about this idea in [types as sets](https://guide.elm-lang.org/appendix/types_as_sets).


### 3. Immutability

Have you ever experienced a Heisenbug that is only reproducible under very specific conditions? Spending hours looking at stack traces to try to figure out the exact event order needed to reproduce? The formal name for this problem is **aliasing**. It is when two seemingly independent functions are mutating the same data. It is common in JavaScript because the language itself makes it so easy to (1) bounce between promises, async/await, callbacks, etc. and (2) accidentally share mutable state in unexpected ways. All of your most annoying bugs are probably aliasing bugs!

It is extremely difficult to prove anything about aliasing, and static analysis techniques can take pretty high polynomial time depending on your specific goals.

Our goal is proofs for free though, so in Elm, all values are immutable. If mutation is not possible, then aliasing is not possible either... Therefore, we know that **every single program ever written in Elm will be free of aliasing bugs!** The viability of sidestepping aliasing entirely was established over decades in Standard ML, OCaml, Haskell, Erlang, etc. They developed practical immutable data structures that cover a wide range of scenarios. Read about them in [Purely Functional Data Structures](/assets/papers/purely-functional-data-structures.pdf) from 1996. Going for full immutability is particularly suitable for concurrent systems like databases, servers, and web apps. (JavaScript is single-threaded, but async/await introduces cooperative concurrency!)

Another proof for free.


### 4. Managed Effects

Do you worry about supply chain attacks? It feels like every month there is another JS package that starts trying to exfiltrate private keys in a patch release.

The core issue is that every JS function can have arbitrary side-effects: sending HTTP requests, fingerprinting your browser, etc. Such an exploit may also be constructed dynamically, so the only way to figure out if a JS program does this is to audit all possible execution paths. This makes it very difficult to prove that JS programs lack such behaviors.

Just like with null and try/catch, side-effects are a language feature that make proofs very difficult. And just like with `Maybe` and `Result`, side-effects can instead be represented explicitly as `Cmd` and `Task` values. This idea was pioneered by [Imperative Functional Programming](/assets/papers/imperative-fp.pdf) in 1993, and the goal of my undergraduate thesis work was to make these interactive functional programs easier to write. You can check out [The Elm Architecture](https://guide.elm-lang.org/effects/) to see the ideas in a more accessible form.

The end result is that Elm can provide guarantees like **this function has no side-effects**. From there, a security audit can often be as simple as checking the API of a package. If none of the functions return a `Cmd` or `Task` value, patch releases becomes much less risky.

> **Note:** This is why 3rd party Elm packages must be written 100% in Elm. If packages could contain JS code, our nice security properties would be ruined!


## What else do you want to prove?

Elm gives you a bunch of proofs for free. Elm programs never crash. No null pointer exceptions. No unexpected exceptions. No aliasing bugs. No unexpected effects. So the question from there is, **what else do you want to prove?** Are there interesting theorems and properties you have in mind? What is an interesting property about an email inbox or a language learning app?

This is where our other two proof approaches come in. Trying to prove your specific program is wrong with tests, and trying to prove that your specific program is right with a proof assistant.


### Testing

With testing, you are essentially attempting a proof-by-contradiction. You claim that “this property holds about my program” and then you try to provide a counter-example. Proof-by-contradiction! My program is actually wrong! The trouble is that it is not possible to try all possible inputs for anything beyond the most trivial programs. This is why Dijkstra observed in [Notes on Structured Programming](/assets/papers/structured-programming.pdf) in 1970 that “Program testing can be used to show the presence of bugs, but never to show their absence!”

That said, obviously testing is a useful technique! It is easy to set up, and it often turns up mistakes. (Especially in languages that do not offer any proofs for free!)


### Proof Assistants

With proof assistants, you are attempting a proof by whatever mechanism you want. The trouble is that these proofs are often pretty difficult to construct.

When I was an undergraduate, I took a graduate seminar about using Rocq to write provably correct compilers. We started by proving that a compiler for a simple functional programming language was correct. The method was:

1. Write a simple evaluator that was obviously correct.
2. Write a fancy optimizer that produces assembly and a simple evaluator for that assembly.
3. Prove that the code from steps (1) and (2) always produced the same outputs for the same inputs.

It was pretty cool! But wait, what if there is a mistake in the simple evaluator from step (1)? Well, the fact that a theorem is true does not mean that it is the theorem you *wanted* to prove! This is why the evaluator needed to be *obviously* correct. No funny business!

Our final project was to add mutable references to the language. A curse upon my formerly simple and elegant inductive proofs! This is not a situation where you implement the feature and then “just write a proof” afterwards. You need to know up front exactly what proof techniques you want to use and specifially structure your code around that. I must have spent 10 days straight trying to figure out the appropriate formulation for the proof, and I ultimately ran out of time. (I heard many years later that there was some mistake in the formulation of the assignment, so maybe I was doomed from the start...)

Now obviously proof assistants are useful, especially in areas like cryptography and compression where there are clear and useful theorems that you would like to prove: `input == decrypt (encrypt input)`, the obviously correct `encrypt` function is equal to the fancier `optimizedEncrypt`, etc.

That said, not all programs have properties that are so elegant and useful. What are the important theorems about an email inbox? Or about a text editor? And even if you can formulate some true theorems, are they true for the right reasons? (E.g. I can prove that “bank account balances never go below zero” if the code just turns all negative numbers into zeros!)


## Conclusion

Ultimately, all three of these proof techniques are valuable. There is no universal approach. Sometimes it is useful to prove your program is wrong. Other times it is important to prove your program is right. My point is just that you can already get a lot of useful proofs for free with languages like Elm!

Why *default* to a language like JS or TS where you face the literally impossible task of trying to prove correctness properties with tests? Many common categories of bugs have been fully solved since the 1970s and 1990s, and you have easy access to languages like Elm which adapt the proofs to the specific domain of web browsers.

And if you want to get into the fancier proof assistants, languages like Lean and Rocq are essentially Elm with way fancier types. (ML family languages are designed to be good for proving program properties, so they all share the same essential details.) If you start with a simple functional language like Elm, when you come up with your own theorems to prove, you will have a solid foundation in the subset of typed functional languages where it is possible to infer types in linear time.

It will be interesting to see where people end up, and I hope you have fun as you work with the various typed functional languages that are built for writing provably correct programs. And if you end up liking Elm, please consider supporting the project through [GitHub](https://github.com/sponsors/elm) or [Acadia](https://acadia.engineering/support). The proofs are free, but the development is only possible with your help!

"""
