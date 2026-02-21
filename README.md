# Functional Programming in OCaml — List Shifting, Card Game Logic & Nonogram Solver

A collection of three functional programming problems implemented entirely in **OCaml**, showcasing idiomatic use of **algebraic data types**, **recursive pattern matching**, **higher-order functions**, and **combinatorial search**. Built with **Dune** and tested via **QCheck**.

---

## Overview

This repository contains three self-contained OCaml modules, each tackling a distinct problem domain:

| Module | Problem | Key Concepts |
|---|---|---|
| `question1.ml` | Cyclic list shifting & shift detection | Recursive list manipulation, modular arithmetic |
| `question2.ml` | Card game winner determination | Algebraic type design, string parsing, option types |
| `question3.ml` | Nonogram puzzle validator & 1D solver | Combinatorial enumeration, 2D grid transposition, recursive search |

---

## Project Structure

```
Coursework-1/
├── src/
│   ├── question1.ml      # List shift functions
│   ├── question1.mli     # Interface: shiftL, shiftR, isShiftedL
│   ├── question2.ml      # Card game logic
│   ├── question2.mli     # Interface: suit, card, parseSuit, parseCard, winner
│   ├── question3.ml      # Nonogram validator and 1D solver
│   ├── question3.mli     # Interface: pict, rdesc, nondesc, validPict, validNondesc, checkPict, nonSols1d
│   └── dune
├── test/
│   ├── testCw1.ml        # QCheck test harness for all three modules
│   └── dune
├── dune-project
├── cw1.opam
└── .gitlab-ci.yml
```

---

## Module 1 — Cyclic List Shifting (`question1.ml`)

### What it does

Implements **cyclic left and right rotation** of a generic `'a list` by `n` positions, along with a function that **detects whether one list is a left-shifted version of another** and returns the shift amount.

### Functions

#### `shiftL : int -> 'a list -> 'a list`

Left-shifts list `xs` by `n` positions cyclically.

**Design:** The actual shift amount is normalised to `n mod length` before applying, so any `n ≥ length` is handled correctly without redundant computation. The shift is performed by splitting the list into two parts using `drop` and `take`, then appending the tail to the front:

```
shiftL 2 [1; 2; 3; 4; 5]
→ drop 2 [1;2;3;4;5] = [3;4;5]
  take 2 [1;2;3;4;5] = [1;2]
→ append [3;4;5] [1;2] = [3;4;5;1;2]
```

#### `shiftR : int -> 'a list -> 'a list`

Right-shifts list `xs` by `n` positions cyclically. Mirrors `shiftL` by splitting at `length - shiftSpaceAct` instead:

```
shiftR 2 [1; 2; 3; 4; 5]  →  [4; 5; 1; 2; 3]
```

#### `isShiftedL : 'a list -> 'a list -> bool * int`

Checks whether `ys` is equal to `xs` left-shifted by some amount `n`. Returns `(true, n)` if so, or `(false, -1)` if no left-shift of `xs` produces `ys`.

**Algorithm:** An inner recursive function `shiftLNum` iteratively applies `shiftL 1` and compares with `ys`, up to `length` times. Early exit on length mismatch.

**Recursive complexity:** Both `shiftL` and `shiftR` perform O(n + |xs|) recursive calls across their helpers (`len`, `take`, `drop`, `append`). `isShiftedL` adds an outer loop of up to `|xs|` iterations, yielding O(|xs|²) in the worst case.

### Helper functions (all hand-rolled, no stdlib)

| Helper | Signature | Purpose |
|---|---|---|
| `take` | `int -> 'a list -> 'a list` | First `n` elements |
| `drop` | `int -> 'a list -> 'a list` | All but first `n` elements |
| `append` | `'a list -> 'a list -> 'a list` | List concatenation |
| `len` | `'a list -> int` | List length |

---

## Module 2 — Card Game Winner (`question2.ml`)

### What it does

Models a standard 52-card deck in OCaml's type system and determines the **winner of a trick** in a card game given an optional trump suit and a list of played cards.

### Type Design

```ocaml
type suit = char        (* 'S' | 'H' | 'D' | 'C' *)
type card = int * suit  (* rank 2–14 × suit *)
```

**Rationale for `suit = char`:** The four suits have distinct initials, making `char` a natural, lightweight representation. Pattern matching on `'S' | 'H' | 'D' | 'C'` is direct and exhaustive. `String.get` enables trivial parsing from string input.

**Rationale for `card = int * suit`:** A tuple cleanly separates rank and suit. Ranks are encoded as integers 2–14 (Jack = 11, Queen = 12, King = 13, Ace = 14), making rank comparisons arithmetic rather than requiring a separate comparison function.

### Functions

| Function | Signature | Description |
|---|---|---|
| `validSuit` | `suit -> bool` | Returns `true` iff suit is one of `'S'`, `'H'`, `'D'`, `'C'` |
| `validCard` | `card -> bool` | Returns `true` iff rank ∈ [2, 14] and suit is valid |
| `parseSuit` | `string -> suit` | Converts `"H"` → `'H'` etc. using `String.get` |
| `parseCard` | `string -> card` | Parses a card string (e.g. `"10H"`, `"AH"`) into a `card` tuple |
| `winner` | `suit option -> card list -> int` | Returns the **1-based index** of the winning card given an optional trump suit |

**`winner` logic:**
- The **lead suit** is taken from the first card played.
- If a trump suit is active (`Some s`), the highest trump card wins; if no trump cards were played, the highest card of the lead suit wins.
- If no trump is active (`None`), the highest card of the lead suit wins.
- Rank comparison uses the integer encoding directly.

---

## Module 3 — Nonogram Validator & 1D Solver (`question3.ml`)

### What it does

Implements a **nonogram puzzle** engine in three parts:
- **Part a:** Validate a picture (`pict`) and a nonogram description (`nondesc`)
- **Part b:** Check whether a given picture is a correct solution to a given description
- **Part c:** Enumerate **all valid 1D row solutions** for a given row description and cell count

### Types

```ocaml
type pict    = bool list list        (* grid: rows of cells, true = filled *)
type rdesc   = int list              (* row/col description: run lengths *)
type nondesc = rdesc list * rdesc list  (* (row descriptions, column descriptions) *)
```

### Part a — Validation

#### `validPict : pict -> bool`

A picture is valid if:
1. It is non-empty
2. No row is empty
3. All rows have equal length (rectangular grid)

#### `validNondesc : nondesc -> bool`

A nonogram description is valid if:
1. Neither the row nor column description list is empty
2. All individual `rdesc` values contain only positive integers
3. The grid dimensions are mutually consistent: the number of rows must accommodate the most demanding column description, and vice versa — checked via `greatestMinSlots`

**`minSlots`** computes the minimum cells needed by a single `rdesc`: the sum of all run lengths plus the mandatory gaps between them: `Σ runᵢ + (number_of_runs − 1)`.

### Part b — Picture Checking

#### `checkPict : nondesc -> pict -> bool`

Verifies that a picture is a correct solution to a nonogram description:

1. Validates both inputs
2. Checks that dimensions match
3. **Transposes** the row-based `pict` into a column-based `pict` using `colPictDesc`
4. Uses `actualDesc` to derive the `rdesc` of each row/column from the boolean encoding
5. Compares derived descriptions against the specification with `matchRowColDesc`

**`colPictDesc`** performs matrix transposition without the stdlib, using a `splitter` + `merger` approach:
- `splitter xs` wraps each element of a list into a singleton list: `[a; b; c] → [[a]; [b]; [c]]`
- `merger xs ys` zips two lists of lists, concatenating elements pairwise
- `colPictDesc` seeds with the first row split into singletons, then iteratively merges each subsequent row into the growing column lists

**`actualDesc`** scans a `bool list` and produces its run-length encoding as an `rdesc`, using an accumulator `acc` that counts consecutive `true` values and appends to `res` on each `false` transition.

### Part c — 1D Nonogram Solver

#### `nonSols1d : rdesc -> int -> bool list list`

Generates **all valid boolean row assignments** of length `noCells` that satisfy the given `rdesc`.

**Algorithm — recursive decomposition:**

1. **Base cases:**
   - `desc = []` (empty description) → one solution: all `false`
   - `minSlots desc = noCells` → exactly one solution: the minimum-length fill via `fillUp`
   - `minSlots desc > noCells` → no solution (error: `[[false]]`)

2. **Recursive case** (`minSlots desc < noCells`):
   - `variationCount = noCells − minSlots desc` (the number of free cells to distribute as leading padding)
   - For the first run length `a` in `desc`, generate all **prefix variations** — every possible placement of `a` consecutive `true` values followed by a mandatory `false` separator, with varying amounts of leading `false` padding — using the `prefix` helper
   - Special case: if `desc` has only one run, also include the variation with no trailing `false` (filling to the right edge)
   - For each prefix, recursively solve the **remainder** of the description (`b = tail of desc`) over the remaining cells (`noCells − length of prefix`)
   - Attach each sub-solution to the back of its prefix using `map` + `concatenate`
   - Collect all results with `iterator`

**Example:**
```
nonSols1d [2] 4
→ [ [true; true; false; false];
    [false; true; true; false];
    [false; false; true; true] ]
```

---

## How to Build & Run

### Prerequisites

- OCaml ≥ 4.14
- [Dune](https://dune.build/) ≥ 3.6
- [QCheck](https://github.com/c-cube/qcheck) (installed via opam)

### Install dependencies

```bash
opam install dune qcheck
```

### Build

```bash
dune build
```

### Run tests

```bash
dune runtest
```

### Interactive exploration (utop)

```bash
dune utop
# Then:
open Cw1.Question1;;
shiftL 2 [1;2;3;4;5];;
isShiftedL [1;2;3;4;5] [3;4;5;1;2];;

open Cw1.Question3;;
nonSols1d [2] 4;;
```

---

## Key Design Principles

Throughout all three modules, **no standard library functions** are used for list operations — every helper (`take`, `drop`, `append`, `len`, `concatenate`, `map`, `splitter`, `merger`) is implemented from scratch using structural recursion and pattern matching. This demonstrates a thorough understanding of OCaml's core functional paradigm.

---

## Technologies

- **OCaml** — purely functional implementation
- **Dune 3.6** — build system
- **QCheck** — property-based testing framework
- **GitLab CI** — automated build and test pipeline (`.gitlab-ci.yml`)
