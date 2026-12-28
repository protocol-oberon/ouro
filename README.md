# Ouro

Ouro is an ontological elaborator. A model of things (artworks, people, provenance, exhibitions) is written once, via the language's type system, and elaborated into the data it describes, rendered as JSON-LD. Types in Ouro are sets of values, and every value is checked against its type. Nothing is rendered until the document fully satisfies the model.

All 211 of linked.art's examples are written in it.

# A Vertical Slice

A catalogue of two works, from the types that describe it to the JSON it renders.

```ouro
refinement Year =
  doc "A year between 1000 and 2100."
  Integer ∩ Gt 999 ∩ Lt 2101

refinement Work =
  doc "A work, with its title, maker and year."
  Record title -> Text
         maker -> Text
         year  -> Year

(* A work's caption, its title and maker read by binders *)
let caption (work : Record title -> ?t; maker -> ?m ..) : Text = t ++ ", by " ++ m

let works : Array Work = [ title = "Olympia"
                           maker = "Édouard Manet"
                           year  = 1863
                           ---
                           title = "The Bath"
                           maker = "Mary Cassatt"
                           year  = 1893 ]

let catalogue : Document =
  title    = "Paris, 1860–1900"
  captions = map works caption
  works    = works
```

`ouro build` renders the catalogue to `out/catalogue/catalogue.json`:

```json
{
  "title": "Paris, 1860–1900",
  "captions": [
    "Olympia, by Édouard Manet",
    "The Bath, by Mary Cassatt"
  ],
  "works": [
    { "title": "Olympia",  "maker": "Édouard Manet", "year": 1863 },
    { "title": "The Bath", "maker": "Mary Cassatt",  "year": 1893 }
  ]
}
```

Every value is checked against its type before anything is rendered. Mistype a year, `1893` as `18930`, and nothing is written; the error follows the value down through each type to the part that failed, and states the rules it broke:

```text
Error [TYP0002]: Refinement Failed
   ┌── │catalogue.ouro:14:26│
   │
14 │ let works : Array Work = [ title = "Olympia"
   │                          ^
   │                          required:  Array Work
   │                          given:     an array whose element 2 is Record
   │                          in:        the result of works
   │                          blaming:   works (assuming the requirement is correct)
   │                          └─ element 2: Work
   │                            └─ Work asks: Record title -> Text; maker -> Text; year -> Year
   │                              └─ key year: Year
   │                                └─ Year asks: Integer ∩ Gt 999 ∩ Lt 2101
   │                                  └─ the value: Lt 2101, given a number
   │
Work: A work, with its title, maker and year.
Year: A year between 1000 and 2100.
Build Failed: nothing was written, due to compiler errors.
```

# The Type System

Every value in Ouro is dynamic: a text, a number, a record or an array is what it is when it is made, and carries no type of its own. Types are confinements placed over those values, each the set of values that meet it, nested to narrow what a value may be.

Where a Haskell type narrows `forall a.` with constraints, `forall a. (Titled a, Dated a) => a`, an Ouro value begins as any value at all and each type narrows it, `Titled ∩ Dated`, the constraints being sets the value itself is checked against. A model can only be rendered once its data satisfies it, and every value in that data is known to the compiler, so Ouro does not try to prove a type holds for every possible value; it simply asks and checks.

In Ouro types are terms, written in the same language as the values they confine: they can be built, combined and passed just as values are, and a value outside its type is assigned blame where it is required.

Ouro is **μ-typed**: a type is a formula over the document its value sits in, read as in the modal μ-calculus, the document's records its states and their keys the paths between them. `Work` holds of a record whose `title` leads to a text and whose `year` leads to a `Year`, and, being closed, from which no other key leads; a type that names itself, `Record _label -> Text; part -> Array Labelled ..`, holds of every part however deep, the μ being that fixed point. Each document is checked against those formulas as it is made.

## Types as Sets

A type in Ouro is a set of values, a *refinement*, and types combine as sets do: `∪` for either, `∩` for both, `∖` for one without the other, and `<x ∈ T : φ>` for the values of `T` where `φ` holds. A value is *asked* whether it is in a type with `∈`, which answers `true` or `false`, or *asserted* to be with `::`, which stops the build if it is not.

```ouro
refinement Maker =
  doc "Whoever made a work: a person or a group."
  Person ∪ Group

refinement Early =
  doc "A work made before 1800."
  <w ∈ Record year -> ?y .. : y < 1800>

refinement Modern =
  doc "A dated work made from 1800 on."
  Dated ∖ Early

let works = [ title = "The Night Watch"; year = 1642 | title = "Olympia"; year = 1863 ]

let out : Document =
  early  = filter works (fn w => w ∈ Early)     (* The Night Watch, 1642 *)
  modern = filter works (fn w => w ∈ Modern)    (* Olympia, 1863 *)
  maker  = (type = "Group"; _label = "Rembrandt's workshop") :: Maker
```

Assert a place is a maker, and the build stops with the rule it broke:

```text
   │   maker  = (type = "Place"; _label = "Amsterdam") :: Maker
   │            ^
   │            required:  Maker
   │            given:     a record
   │            in:        an assertion
   │            blaming:   the assertion
   │            └─ Maker asks: Person ∪ Group, given Record
   │
Maker: Whoever made a work: a person or a group.
```

## Monitored Dependent Typing

A signature can say what holds *between* its values. A parameter's type may name the parameters before it, and the result's type any of them, so a span's end is required to come after its beginning:

```ouro
let span (begun : Year) (ended : Year ∩ Gt begun) : Record =
  doc "A span of years, ending after it begins."
  begin_of_the_begin = begun
  end_of_the_end     = ended
```

```text
   │   made = span 1863 1862
   │                    ^
   │                    required:  Year ∩ Gt 1863
   │                    given:     1862
   │                    in:        the 2nd argument of span
   │                    blaming:   the caller (assuming the requirement is correct)
   │                    └─ the value: Gt 1863, given a number
```

A type variable says what a function keeps: `(x : a) : a` gives back what it was given. Ask the result whether it is a `Year`, and a call that did not conserve it is told what it should have kept:

```ouro
let later (x : a) : a =
  doc "A century after."
  x + 100
```

```text
   │   wrong = later 2063 :: Year
   │           ^
   │           required:  Year
   │           given:     2163
   │           conserves: later keeps what its arguments share; they are Year, so its result should be too
   │           └─ Year asks: Integer ∩ Gt 999 ∩ Lt 2101
   │             └─ the value: Lt 2101, given a number
   │
Year: A year between 1000 and 2100.
```

These are dependent types, *monitored*: Ouro checks each one on the values a call has, where it is made, rather than proving it for every value it could have. Every value in a model is known when it is rendered, so for a model the check is complete.

## No Null, No Partial Functions

Ouro has no `null`. Absence is never a value: a key is left out, and the types say whether it may be, or the absence is stated as data, with its reason, such as a search that found nothing. `null` is refused wherever it is written:

```text
   │   b = null
   │       ^
   │       null is no value in Ouro: absence is structure. Leave the key out, or state the absence as data, with its reason
```

Nor does a typed function have a domain it does not state: its parameters' types are its domain. A function reads the parts of a record through its parameter's type, never by a getter that might find nothing, so a record without the key is refused at the call, the caller blamed, before the body runs:

```ouro
let caption (work : Record title -> ?t ..) : Text = t
```

```text
   │   a = caption (maker = "Manet")
   │               ^
   │               required:  Record title -> ?t ..
   │               given:     a record without title
   │               in:        the 1st argument of caption
   │               blaming:   the caller (assuming the requirement is correct)
   │               └─ key title, missing: ?t
```

The built-ins state their domains the same way: `/` takes a non-zero divisor, and `10 / copies` with `copies = 0` is refused, not rendered as infinity or an error value.

## Types Can Describe Any Data Configuration

A record type lists its keys and the type of each value. It is closed: a record with a key it does not list is outside it, and the error names the key.

```ouro
let circa_span = (begin = 1640; end = 1642; circa = true) :: Record begin -> Year; end -> Year
```

```text
   │ let circa_span = (begin = 1640; end = 1642; circa = true) :: Record begin -> Year; end -> Year
   │                  ^
   │                  required:  Record begin -> Year; end -> Year
   │                  given:     a record with circa
   │                  in:        an assertion
   │                  blaming:   the assertion
   │                  └─ key circa, not in the type: Record begin -> Year; end -> Year
```

`..` opens it to other keys, so a type can say only what it needs and leave the rest to the data. Types nest as the data does: a record within a record, an array of records, its length bounded, and a set of shapes any of which will do.

```ouro
refinement Span =
  doc "A span of years: both ends, or either one."
  (Record begin -> Year; end -> Year) ∪ (Record begin -> Year) ∪ (Record end -> Year)

refinement Production =
  doc "A production: who made the work, and when."
  Record carried_out_by -> Array (Record _label -> Text ..) ∩ Size (Gt 0)
         timespan       -> Span
         ..

let night_watch : Production =
  carried_out_by = [ _label = "Rembrandt" ]
  timespan       = (begin = 1640; end = 1642)
```

A binder, `?x`, names a part a type reads, so a function takes what it needs from the data's shape rather than through a getter: `(work : Record title -> ?t ..)` binds `t` to the work's title.

## Ontological Modelling with Types

An ontology in Ouro is written as types. Ouro has no ontological classes of its own: each type is a set of values, a *refinement*, whose doc, when written, states its rule. Types in Ouro can approximate a class of an ontology.

Linked Art ontological classes such as `HumanMadeObject`, or a Getty vocabulary term such as painting, can be approximated as types, by rule. A value is in every type whose rule it meets, decided by its data, never declared, so one painting is at once a `Work`, a `Painting` and, once classified so, a `Portrait`. Such overlap can be made explicit as a new type, their intersection: `Print ∩ Wood ∩ Chiaroscuro` is every chiaroscuro woodcut.

This means that an ontological hierarchy can be expressed as a series of increasingly constraining types. In Ouro the ontology is drawn in the types themselves, not a separate schema, and the compiler knows no vocabulary of its own: every type is written in Ouro, as the bundled Linked Art library is.

```ouro
import std/array

refinement Work =
  doc "A work: something made, with a title."
  Record title -> Text ..

refinement Classified (term : Text) =
  doc "A record classified as the term."
  <r ∈ Record classified_as -> ?terms .. : array/contains terms term>

refinement Painting =
  doc "A work classified as a painting."
  Work ∩ Classified "painting"

refinement Portrait =
  doc "A painting classified as a portrait."
  Painting ∩ Classified "portrait"

let olympia : Painting =
  title         = "Olympia"
  classified_as = [ "painting" ]

let out : Document =
  painting = olympia ∈ Painting    (* true *)
  portrait = olympia ∈ Portrait    (* false *)
```

Assert a print is a portrait, and the error walks down the hierarchy to the type it falls out of, then states each rule it broke on the way:

```text
   │   wrong = (title = "Self-Portrait"; classified_as = [ "print" ]) :: Portrait
   │           ^
   │           required:  Portrait
   │           given:     a record
   │           in:        an assertion
   │           blaming:   the assertion
   │           └─ Portrait asks: Painting ∩ Classified "portrait"
   │             └─ the value: Painting
   │               └─ Painting asks: Work ∩ Classified "painting"
   │                 └─ the value: Classified "painting", given a record
   │
Portrait: A painting classified as a portrait.
Painting: A work classified as a painting.
Classified "painting": A record classified as the term.
```

# Signs Used in Types

| Sign              | Word                   | Means                                           | Example                           |
|:------------------|:-----------------------|:------------------------------------------------|:----------------------------------|
| `->`              |                        | maps to: a type at a key                        | `Record title -> Text`            |
| `..`              |                        | a record type open to other keys                | `Record title -> Text ..`         |
| `?x`              |                        | a binder, naming the part a type reads          | `Record title -> ?t ..`           |
| `::`              |                        | asserts a value is in a type                    | `map works caption :: Array Text` |
| `∈`               | `in`                   | asks whether a value is in a type               | `w ∈ Dated`                       |
| `∩`               | `Intersect` *(0.10.x)* | the values in both types                        | `Integer ∩ Gt 0`                  |
| `∪`               | `Union` *(0.10.x)*     | the values in either type                       | `Number ∪ Text`                   |
| `∖`               | `Setminus` *(0.10.x)*  | the values in the first type and not the second | `Number ∖ Integer`                |
| `<x ∈ T : φ>`     |                        | the values of `T` for which `φ` holds           | `<n ∈ Integer : n > 0>`           |

# Linked Art in Ouro

Ouro comes with [Linked Art](https://linked.art/) as a library, written in Ouro and imported like any module: `linked_art` for a document and its context, and `linked_art/base`, `object`, `actor`, `time`, `provenance`, `exhibition`, `digital` and `vocab` for its patterns. Beside it, `aat/` holds 249 terms of the Getty's Art & Architecture Thesaurus by name, `material/poplar`, `iso/british_pounds`, each with its id, its label and, where Linked Art gives one, its classification, so a term is written once and never mistyped.

A purchase at auction, from linked.art's own examples: the title passes from the seller to the buyer, and the money the other way. Each party is written once, and the library writes Linked Art's shape for each half of the sale:

```ouro
import linked_art/provenance
import aat/currency/iso

(* A museum's own records, at its own URIs *)
let museum (path : Line) (type : Line) (label : Line) : Record =
  id     = "http://example.museum/" ++ path :: Uri
  type   = type
  _label = label

let st_george = museum "object/1" "HumanMadeObject" "St George and the Dragon"
let simpson   = museum "person/2" "Person" "Simpson"
let adams     = museum "person/1" "Person" "Adams"

let sale : Document =
  part = [ provenance/acquisition st_george simpson adams
           ---
           provenance/payment (provenance/money 8.8 iso/british_pounds with _label = "8.8 pounds") adams simpson ]
```

```json
{
  "part": [
    {
      "type": "Acquisition",
      "transferred_title_of":   [ { "id": "http://example.museum/object/1", "type": "HumanMadeObject", "_label": "St George and the Dragon" } ],
      "transferred_title_from": [ { "id": "http://example.museum/person/2", "type": "Person", "_label": "Simpson" } ],
      "transferred_title_to":   [ { "id": "http://example.museum/person/1", "type": "Person", "_label": "Adams" } ]
    },
    {
      "type": "Payment",
      "paid_amount": {
        "type": "MonetaryAmount",
        "value": 8.8,
        "currency": { "id": "http://vocab.getty.edu/aat/300411998", "type": "Currency", "_label": "British Pounds", "notation": "GBP" },
        "_label": "8.8 pounds"
      },
      "paid_from": [ { "id": "http://example.museum/person/1", "type": "Person", "_label": "Adams" } ],
      "paid_to":   [ { "id": "http://example.museum/person/2", "type": "Person", "_label": "Simpson" } ]
    }
  ]
}
```

Every example on linked.art's model pages, all 211, is written in Ouro in the compiler's test suite, and each renders to the JSON-LD linked.art publishes, compared as JSON-LD reads it.

# Installation

Ouro can either be installed via **Nix** as a `flake`, or by compiling with the **GHC** toolchain.

## Nix

1. Installing Nix Tutorial: https://nixos.org/download/
2. Enable Nix Flakes and Nix Commands: https://nixos.wiki/wiki/Flakes#Enable_flakes

The Ouro compiler is packaged with **Nix**. To try out Ouro without installation, you can simply use:
`nix run "github:protocol-oberon/ouro" -- [flags]`

## GHC

If you prefer a traditional Haskell environment, you can build Ouro directly from source using the GHC toolchain.

### Prerequisites

* **GHC**: We recommend using [GHCup](https://www.haskell.org/ghcup/) to manage your toolchain.
* **Cabal**: The standard Haskell build system.
* **Dependencies**: Ensure you have the necessary system-level libraries for Ouro's dependencies (e.g., `zlib`, `gmp`).

### Steps

1. **Clone the repository**:
   ```bash
   git clone https://github.com/protocol-oberon/ouro
   cd ouro
   ```
2. **Build the project**:
   ```bash
   cabal build
   ```
3. **Install to your path**:
   ```bash
   cabal install --install-method=copy --installdir=$HOME/.local/bin
   ```
4. **Verify installation**
   ```bash
   ouro --version
   ```

## Editors

An Emacs mode for Ouro is kept apart from the compiler, as [a gist](https://gist.github.com/ShilohAlleyne/49ab3c0168b504189df85687ca28e888). It was written for Ouro's Lisp syntax, and its highlighting and indentation are not yet updated for the ML; its input method works as it is, typing Ouro's symbols by their TeX names, `\in` as `∈` and `\cup` as `∪`.

# Using the Compiler

`ouro build` renders a project: a folder of `.ouro` files, with no file needed to describe it. Every document of every module is rendered to `out/<module>/<document>.json`; a module is named by its path, so `purchase_of_spring` in `provenance/spring.ouro` is written to `out/provenance/spring/purchase-of-spring.json`. If any document fails, nothing is written, and every error is reported.

```bash
ouro build                                         # the project in this folder
ouro build christies                               # the project in christies/
ouro build -t provenance/spring/purchase_of_spring # one document, and only the modules it needs
```

A `package.ouro` beside the modules changes the defaults. It holds one document, `package`, none of its settings required:

```ouro
let package : Document =
  sources   = "src"                                       (* where the modules are, . by default *)
  outputs   = "dist"                                      (* where documents are written, out by default *)
  documents = [ "provenance/spring/purchase_of_spring" ]  (* the documents rendered, every one by default *)
  ouro      = "0.10"                                      (* the Ouro the project needs *)
  prelude   = "house/prelude"                             (* a module its modules see unqualified, ouro/prelude by default *)
```

A library is used by copying its folder into `vendor/`, beside `package.ouro`, and imported by the folder's name. Nothing is fetched, and there is no other place for libraries. Ouro's build is modelled on Odin's: the folder is the project.

# Addendum

## Status

Ouro is pre-1.0: a release may still break what an earlier one accepted. Breaking changes are gathered into a release about every three months, and additions arrive between them as minor releases. Every release's changes are in [CHANGELOG.md](CHANGELOG.md), each breaking one marked so.

## Contributing

Every change is a pull request, squash-merged into `main`, so `main` is always releasable. A pull request holds one change. Its title is its kind, a moniker, then one short lower-case sentence: `fix: a key named twice in a record type is refused naming the key`. The kind decides the release it reaches:

| Kind                     | What it is                                                     | Released as                   |
|--------------------------|----------------------------------------------------------------|-------------------------------|
| `break`                  | a program that compiled is refused, or means something else    | the next breaking release     |
| `add`                    | something Ouro can do that it could not                        | a minor release               |
| `warn`                   | a new warning                                                  | a minor release               |
| `fix`                    | the compiler made right where it was wrong                     | a patch release               |
| `msg`                    | a message's wording                                            | a patch release               |
| `render`                 | an output's bytes or file names, its meaning the same          | a patch release               |
| `revert`                 | a change undone, its title the one it undoes: `revert: fix: …` | as the change it undoes       |
| `perf`                   | faster, with the same outputs                                  | with the next release         |
| `inner`                  | the compiler's insides, with the same outputs                  | with the next release         |
| `pin` `test` `bench`     | a known gap pinned, a test, a benchmark                        | with the next release         |
| `doc` `ci` `deps`        | documentation, the workflows and tools, a dependency           | with the next release         |

A `break` waits as an open pull request until the breaking release gathers it. `spike` and `wip` mark a draft, never merged.

A pull request's description has two headings: `# Goal`, one sentence of what it does and why, and `# Changelog`, its entries for [CHANGELOG.md](CHANGELOG.md) as bullets. Every kind released on its own, and `perf`, needs its bullets.

Before opening one, build everything without a warning and run both test suites, as CI does:

```bash
cabal build all --enable-tests --enable-benchmarks --ghc-options=-Werror
cabal test ouro-test ouro-cli-test
```

A bug is pinned before it is fixed. A test in `test/Ouro/GapsTest.hs`, or `test-cli/Ouro/Cli/GapsTest.hs` for the command line, holds today's behaviour, and the gap is written at the top of *Known gaps › Open* in [the specification](docs/spec.org). The fix renames its pin `gap N (was)`, adds a test `gap N (fixed)`, and moves the gap to the current release. A change to what the compiler accepts, refuses, warns of or renders updates the specification in the same pull request.

## Licence

Ouro is released under the BSD 3-Clause licence; see [LICENSE](LICENSE). The Linked Art examples in `test/fixtures/json` are © the Linked Art community, published under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
