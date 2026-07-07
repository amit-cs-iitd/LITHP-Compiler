<p align="center">
  <h1 align="center">🗣️ LITHP</h1>
  <p align="center">
    <em>LISP said with a Lisp — A statically type-checked Lisp dialect with arbitrary-precision arithmetic</em>
  </p>
  <p align="center">
    <img src="https://img.shields.io/badge/language-OCaml-orange?style=flat-square" alt="OCaml">
    <img src="https://img.shields.io/badge/build-ocamlc-green?style=flat-square" alt="Build">
    <img src="https://img.shields.io/badge/precision-arbitrary-purple?style=flat-square" alt="Arbitrary Precision">
  </p>
</p>

---

LITHP is a Lisp-family language implementation written entirely in OCaml. It features a hand-crafted **lexer**, **parser**, **AST**, **type system**, and **type checker** — all built from scratch with no external dependencies beyond the OCaml standard library.

The type checker implements **weak typing with overloading**, allowing expressions like the empty list `()` to inhabit multiple types (`Bool` and `List(0)`) simultaneously, with resolution deferred to usage context.

## ✨ Features

- **Full Compiler Frontend** — Lexer (`ocamllex`), Parser (`ocamlyacc`), AST, Type System, and Type Checker
- **Arbitrary-Precision Integers** — Custom `BIGNUM` library handles integers of any size
- **Weak Type System with Overloading** — Expressions can have multiple valid types; resolved contextually
- **First-Class Functions** — `lambda`, `label` (recursive binding), and `defun` with full type inference
- **Compound List Operations** — Generalized `c[ad]+r` accessor chains (e.g., `cadr`, `caddr`, `cddar`)
- **Rich Operator Set** — Arithmetic, comparison, boolean, and list operations with arity checking

## 📐 Architecture

```mermaid
graph LR
    A["📄 Source Code\n(LITHP)"] --> B["🔤 Lexer\n(lexer.mll)"]
    B --> C["🧩 Parser\n(parser.mly)"]
    C --> D["🌳 AST\n(Ast.ml)"]
    D --> E["🔍 TypeChecker\n(TypeChecker.ml)"]
    E --> F["✅ Output\n(Types)"]

    G["📐 Type.ml"] -.-> E
    H["🔢 BIGNUM.ml"] -.-> B
    H -.-> E
    I["🏷️ Token.ml"] -.-> B
    I -.-> C

    style A fill:#2d3748,stroke:#63b3ed,color:#e2e8f0
    style B fill:#2d3748,stroke:#f6ad55,color:#e2e8f0
    style C fill:#2d3748,stroke:#f6ad55,color:#e2e8f0
    style D fill:#2d3748,stroke:#68d391,color:#e2e8f0
    style E fill:#2d3748,stroke:#fc8181,color:#e2e8f0
    style F fill:#2d3748,stroke:#b794f4,color:#e2e8f0
    style G fill:#1a202c,stroke:#fc8181,color:#a0aec0,stroke-dasharray: 5 5
    style H fill:#1a202c,stroke:#f6ad55,color:#a0aec0,stroke-dasharray: 5 5
    style I fill:#1a202c,stroke:#f6ad55,color:#a0aec0,stroke-dasharray: 5 5
```

## 📦 Project Structure

| File | Description |
|------|-------------|
| `lexer.mll` | Tokenizer — handles whitespace, comments, compound `c[ad]+r` ops, negative integers, and all operators |
| `parser.mly` | Grammar — S-expression parser producing an AST with support for quote sugar (`'expr`) |
| `Token.ml` | Token type definitions for the lexer–parser interface |
| `Ast.ml` | Abstract Syntax Tree — `atom` (Num, Ident, Sym) and `exp` (Atom, List) |
| `Type.ml` | Type definitions — `TInt`, `TBool`, `TList(n)`, `TFun(args, ret)`, `TAny`, `TAtom` |
| `TypeChecker.ml` | Type inference engine with overloading resolution, environment threading, and error reporting |
| `BIGNUM.ml` | Arbitrary-precision integer library — addition, subtraction, multiplication, division, modulo, comparisons |

## 🚀 Getting Started

### Prerequisites

- [OCaml](https://ocaml.org/install) (≥ 4.14 recommended)
- `ocamllex` and `ocamlyacc` (bundled with the OCaml distribution)

### Build

```bash
# Generate lexer and parser
ocamlyacc parser.mly
ocamllex lexer.mll

# Compile all modules
ocamlc -c BIGNUM.ml Ast.ml Type.ml parser.mli parser.ml lexer.ml TypeChecker.ml

# Link into executable
ocamlc -o lithp BIGNUM.cmo Ast.cmo Type.cmo parser.cmo lexer.cmo TypeChecker.cmo
```

### Quick Test

You can test the type checker by uncommenting the test block at the bottom of `TypeChecker.ml` and then building as above and running:

```bash
./lithp
```

Expected output:
```
=== LITHP Type Checker Results ===

<num> : Int
t : Bool
() : Bool | List(0)
(quote ...) : List(3)
(+ ...) : Int
(> ...) : Bool
(lambda ...) : (Any) -> Int
```

## 📖 Language Reference

### Primitives

| Expression | Type | Description |
|-----------|------|-------------|
| `42`, `-7` | `Int` | Arbitrary-precision integer constants |
| `t` | `Bool` | Boolean true |
| `()` | `Bool \| List(0)` | Nil — overloaded as false and empty list |
| `'x` | `Atom \| Any` | Quoted symbol |
| `'(a b c)` | `List(3)` | Quoted list with length tracking |

### Arithmetic

| Expression | Signature | Notes |
|-----------|-----------|-------|
| `(+ a b ...)` | `Int × Int × ... → Int` | Variadic, ≥ 2 args |
| `(* a b ...)` | `Int × Int × ... → Int` | Variadic, ≥ 2 args |
| `(- a b)` | `Int × Int → Int` | Exactly 2 args |
| `(div a b)` | `Int × Int → Int` | Integer division |
| `(mod a b)` | `Int × Int → Int` | Remainder |

### Comparison & Boolean

| Expression | Signature |
|-----------|-----------|
| `(> a b)`, `(< a b)`, `(>= a b)`, `(<= a b)` | `Int × Int → Bool` |
| `(= a b)`, `(=/= a b)` | `Int × Int → Bool` |
| `(eq a b)` | `τ × τ → Bool` (same type required) |
| `(not a)` | `Bool → Bool` |
| `(and a b)`, `(or a b)` | `Bool × Bool → Bool` |

### List Operations

| Expression | Signature | Notes |
|-----------|-----------|-------|
| `(cons x lst)` | `τ × List(n) → List(n+1)` | Prepend element |
| `(car lst)` | `List(n) → Any` where n ≥ 1 | First element |
| `(cdr lst)` | `List(n) → Any` where n ≥ 1 | Rest of list |
| `(c[ad]+r lst)` | `List(n) → Any` where n ≥ depth | Compound accessor |
| `(atom x)` | `τ → Bool` | Atom check |
| `(quote x)` | `τ → τ'` | Quote expression |

### Functions

```lisp
;; Anonymous function
(lambda (x y) (+ x y))          ;; (Any × Any) → Int

;; Recursive binding
(label fact
  (lambda (n)
    (cond ((eq n 0) 1)
          (t (* n (fact (- n 1)))))))

;; Named function definition (sugar for label + lambda)
(defun add (x y) (+ x y))       ;; (Any × Any) → Int
```

### Conditionals

```lisp
;; Multi-branch conditional
(cond (pred₁ expr₁)
      (pred₂ expr₂)
      ...
      (t     default))
```

Each predicate must type-check as `Bool`. Branch result types may differ (weak typing) — the checker returns the union of all possible result types.

## 🔬 Type System Design

### Overloading

The nil value `()` is **overloaded** — it simultaneously inhabits `Bool` and `List(0)`. The type checker propagates both possibilities and lets the usage context determine which type applies:

```lisp
(not ())          ;; () used as Bool → ok
(cons 1 ())       ;; () used as List(0) → ok, result: List(1)
(+ () 1)          ;; () has no Int type → TYPE ERROR
```

### Weak Typing for `cond`

Branch result types in `cond` are **not required to unify**. Instead, the type checker collects the union of all branch types:

```lisp
(cond (t 42)
      (t (quote hello)))
;; Type: Int | Atom | Any
```

### Type Inference for Functions

Lambda parameters are assigned the polymorphic type `TAny`. Return types are inferred from the function body. `label` and `defun` support recursive definitions through environment pre-binding with placeholder types.

## 🧮 BIGNUM Library

The `BIGNUM` module provides arbitrary-precision integer arithmetic with no external dependencies:

- **Representation**: Sign + digit list (MSD-first, no leading zeros)
- **Operations**: `+`, `-`, `×`, `÷`, `mod`, all comparisons
- **Performance**: Easily handles `2^10000` and beyond
- **Testing**: Uncomment the code at the end of `BIGNUM.ml` for testing