# Changelog

All notable changes to Ouro are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/), and Ouro's
versions follow the [Haskell Package Versioning Policy](https://pvp.haskell.org/): while the
version is 0.x, a new minor version may break programs, and each change that does is marked
**Breaking**. Each entry links the commit that made it.

## [Unreleased]

## [0.10.0.0] - 2026-12-29

### Added
- A type's argument may be a value computed, written in ML in parentheses, `Gt (limit + 1)`,
  `(n : Gt (1 + 1))`: a built-in that is no relation applied to values written, or names bound
  where the type is written, its result the argument's singleton. Ouro being pure, the type always
  holds the same values; an argument that errs, `Gt (1 / 0)`, is the check's error. A function of
  the program's own is not yet run there. The conversion writes the Lisp's `(gt (+ limit 1))` so,
  which no Lisp type read. ([6a5b375])
- In ML, a `fn`'s parameters may be typed as a definition's are, `fn (n : Number) => n + 1`, beside
  untyped ones, `fn sum (n : Number) => sum + n`: the type asserted of the argument, one outside it
  refused and blamed on the `fn`, as the Lisp's `(fn (<n ⊢ number>) …)` did; the conversion writes
  the Lisp's so. ([0c12d5c])
- `linked_art`, the bundled module of a Linked Art document: `linked_art/document`, which writes
  Linked Art's context, `@context`, before its root entity's pairs, the root asked to be `Root`,
  a record with an `id` that is a `Uri` and a `type` that is a `Line`, refused at the call
  otherwise; `linked_art/context`, the context itself; and `Root`. A function may be named
  `document`, which the Lisp read by its syntax. ([1ac359e])
- `std/record`, the operations on records, and `ouro/prim/record` beneath it. Its first is
  `record/eq-unordered`: two records holding the same attribute pairs in any order, as `eq`
  compared them before, the records inside them compared the same way and an array's values in
  order. It takes records only. ([e85c452])
- `record/distinct` and `record/union`, in `std/record`: the set operations over arrays of
  records, comparing records as `record/eq-unordered` does, so two records whose attribute pairs
  differ only in order count once. The first of each is kept, in order, and `record/union` puts
  its first array's first. `array/distinct` and `array/union` compare as `eq` does, keeping
  both. ([cbfdfdf])
- The parser of ML Ouro, the syntax 0.10.0.0 moves to, reading it into the same tree as the
  Lisp, names into the compiler's spelling (`to_string` as `to-string`). It is not yet reachable
  from `ouro`: the library's `compileML` compiles a file written in it, importing the bundled
  modules by their ML names, and linked.art's object/0 and provenance/1, written in it, compile
  to the JSON-LD linked.art publishes. It reads definitions, documents (a constant of type
  `Document`), refinements as a set-builder or a type alone, record types by their maplets, and
  binders in types; a line that lines up with no block is an error naming both columns.
  ([86ae375])
- In ML Ouro a space is always application, and the parser never guesses: a run made only of
  literals is elements, `[ 1 2 3 4 ]`, a literal applied to anything is an error saying where
  `|` or `( )` goes, and operators are grouped by a partial order, so two with no order between
  them, `a ++ b + c` or `1 < x < 3`, ask for parentheses where a table would have chosen. The
  printer writes Lisp Ouro as ML Ouro, the conversion of a file keeping its order and the
  comments above its definitions. ([c03ff57])
- In ML Ouro a key may be any word, a keyword among them, `where = "Amsterdam"`, keys being
  data; a value's name never one. The empty values are written `empty` with their kind beside
  them, `let r : Record = empty` or `empty :: Array`, the empty array also `[ ]`; an `empty` with
  no type written is an error saying where one goes. ([6473993])
- ML Ouro's operators are ordered by declaration, as Fortress orders them: a module defines an
  operator as any other value, `let (<+>) (a : Number) (b : Number) : Number = …`, and declares
  its order with an infix line, `infix left (<+>) above (+) below ( * )`. The order is not
  transitive: two operators are grouped only by an edge declared between them, or by sharing a
  line, so `1 <+> 2 ++ 3` asks for parentheses, and `1 < x < 3` is refused as `<` not chaining.
  An operator is declared once in a program and by the module defining it, and no pair is
  ordered both ways; an importer groups by its imports' lines. An operator is a value written
  in parentheses, `fold xs 0 (+)`, `number/(-)`, spaced where it begins with `*`, `( * )`, as
  `(*` opens a comment. ([ab41544])
- `record/adjoin r additions`, in `ouro/prim/record` and `std/record`: `adjoin` as an ordinary
  function, its additions one record, `(record/adjoin r (:k v))`, each value added to its key's
  values as `adjoin` adds them. ML Ouro writes `adjoin` so, `record/adjoin r (k = v)`.
  ([75f0b32])
- In ML Ouro a case may stand in parentheses, `(x | 1 = "one" | otherwise = "other") :: Line`,
  so an assertion around it states what it gives. A case states no type of its own: the written
  type around it does, the function's result, a constant's type or an assertion. ([6268f63])
- In ML Ouro a record type is closed, the records with exactly its keys, unless it ends in `..`,
  those with at least them: `Record a -> Number` refuses `(a = 1 b = 2)`, its trail naming the
  key, `key b, not in the type`, and `Record a -> Number ..` takes it. A closed type met with
  one asking a key it does not list holds nothing, and is warned of. The Lisp's record types stay
  open, written with `..` in messages and when converted. ([36a39a2])
- In ML Ouro a line may begin with the infix operator that continues the line above, at the
  column of what it continues, as F# allows: a pipeline's `|>` steps under its subject, a `++`
  under the text it joins. A `where` at a record's column, after its pairs, scopes over the whole
  record; and a definition's result type runs to its `=`, so `: Array a =` reads `a` as the
  type's argument. A definition may be laid out as F*'s: its parameters, its result's type on a
  line of its own, `: Record`, then `= ` and the body, its lines under its first; the printer
  writes a function's body of more than one line so, and indents by two. A range is Haskell's,
  `[1 .. n]`, the Lisp's `(1..n)`. ([a2a36d0])
- In ML Ouro a key may hold hyphens, `sitter-null = true`, a key being data and never an
  expression, so its `-` never subtracts; `x-1` in an expression still does. `Has` reads its
  argument as a key, so `Has classified_as` names `classified_as`. The conversion lists a value
  pattern heading a case branch as a form ML cannot yet spell. ([d343e8f])
- A refinement an import exports is asked by its qualified name in a type,
  `<x ∈ people/titled>`, `(<r ⊢ people/titled>)`, checked where it is defined, as a module's own
  is; a procedure an import exports is refused there as no refinement. ([4e6fa6e])

### Changed
- **Breaking**: a maplet is written `↦`, `Record title ↦ Text`, or `|->` in ASCII: a key maps to
  its type, where `->` read as producing it. A maplet written `->` is refused at the sign, the
  message naming `↦`, and so is `|>` slipped for `|->`. Types are printed with `↦` in messages,
  trails and hints. ([ef85e0e])
- A value's errors are found once: every check, a built-in's argument or a signature's, asked
  whether the value held an error anywhere, and walked it whole to answer, so an array given to
  each of n calls was walked n times. A record or an array now keeps the errors it holds, found
  the first time they are asked, so mapping over 2000 coins a function that takes the whole
  array, the `len in map` benchmark, is about five times faster, back to 0.8.0.0's time and
  growing linearly again. ([8dbb3ac])
- An array is read once: it was read whole as a range, `[1 .. n]`, and when no `..` followed,
  read again as elements, so an array within an array was read four times and one nested n
  deep 2^n times. Its first element is now read once and a range told by the `..` after it.
  Parsing linked.art's `object/nightwatch/70`, arrays nested four deep on one line, is about
  five times faster, and every array about twice as fast. ([df8c0ce])
- **Breaking**: `ouro/prim/legacy` is deleted, its operations each kind's. `+` adds numbers
  only, `ouro/prim/number`'s: texts join with `++`, arrays with `array/join`, and a date moves
  by a duration with `shift/forward`. `len`, `contains` and `join` are gone, for
  `text/length` or `array/length`, `text/contains` or `array/contains`, and `text/join_with`.
  The prelude holds the operators, the comparisons, `not`, `++`, `to_string`, `size`, `asks`,
  `min` and `max`; the text and array operations it re-exported are `std/text`'s and
  `std/array`'s, imported. A name it held is refused bare, naming its replacement and its
  import, `'upper_case' is now text/upper_case, from std/text: import std/text`, where it was
  warned of. ([5a85c26])
- **Breaking**: the words of the forms to come are reserved, so that each arrives as an
  addition: `the` and its plural `members` (the value a type determines, 0.10.x), `absurd`
  (the branch no value reaches, 0.10.x), `establish` and `admitted` (goals for the model),
  `doctest` (a function's example, run at every build), `subset` (`⊆`'s word, arrays keeping
  `array/subset`), `negate` (`~`'s word) and `rec` (`let rec` and `refinement rec`, a procedure or
  a refinement on a cycle of calls) ([e9a453c]). No function, parameter, `where` binding, `fn` parameter or binder may be named one, each
  refused where it is written with the form it is kept for and a name to use instead; a key
  may be one, keys being data, `members = […]`, `Record members ↦ ?m ..`, and so may a longer
  name, `the_one`. A key after `has` in an expression is still read as a name (gap 79), so
  `has r the` is refused, where `r ∈ Has the` is not. ([3772ae9], [033fa0c])
- **Breaking**: the signs of the operators to come are reserved as the words are, so that each
  arrives as an addition: `⊕`, `⊔` and `⊎` (the record operators), `⊢` (`establish`), `⊆`
  (`subset`), `~` (negation), `⋃` and `⋂` (the union and intersection of an array of types),
  `∀` and `∃` (`forall` and `exists`, the quantifiers of a refinement's condition), and `.` (a
  binder's end, `λx. e`, `∀ x ∈ xs. φ`). `¬` is not among them: a refinement's complement is
  `⊤ ∖ R` and a Boolean's is `not`, so it would repeat both, and is a program's to define, as
  `∧` and `∨` are. An operator is declared once in a program, so one a program defined would
  meet the built-in's; `let (⊕) r s = …` and `infix left (⊕) …` are refused at the sign, with the
  form it is kept for. A longer operator holding one, `<⊕>`, `~>` or `<.>`, is still a program's
  to define, and an `infix` line may still order its operators above or below one.
  ([d26c110], [0d84fe3], [6ee4bc4])
- **Breaking**: `λ` is kept for a function written as the math writes it, its body after a dot,
  `λx. x + 1`, so that it arrives as an addition: `λ x => e`, read as `fn` until now, is refused
  at the `λ`, `write it fn x => x + 1, the word's form, meanwhile`; and no name begins with `λ`,
  `λx` being `λ` and its parameter there. `fn x => e` is unchanged. ([6ee4bc4])
- **Breaking**: the names of the built-in refinements to come are reserved, so that each arrives
  as an addition: `Union`, `Intersect`, `Setminus`, `Unions`, `Intersections`, `Some`, `Wkt`,
  `Grapheme`, `Code-Point`, `Nfc`, `Language`, `Shape` (the refinements that render as SHACL
  shapes), `Finite` (the numbers data holds, infinity not among them) and `Module` (a module, the
  record of what it exports); a module's refinement named one is refused at its name, with what
  the built-in will be. Those `std` will hold, `Vector` and `Pair` among them,
  are imported and qualified, so a module may still name its own so. ([0f16c6d])
- **Breaking**: the Lisp's variadic `adjoin` and its `inlay`, which ML had kept as forms read by
  their syntax, are gone, so that `adjoin`, `⊔`'s word, arrives as an ordinary function. Each is
  now an unbound name answered with what replaces it: `record/adjoin r (k = v)` for a record,
  `array/union xs [ … ]` for an array, `include r` for an inlay. An array's union drops repeats
  its base held, where `adjoin [ 1 | 1 ] 2` kept them. `adjoin` may now name a function or a
  binding, and a binding of it is called as any is. ([d7d7b07])

- **Breaking**: a type that holds no value, as far as the lattice decides from what is written,
  is an error where a value is required of it: a parameter's type, a result type, a
  constant's among them, or an assertion's, `let f (x : Number ∩ Text) = x`, no argument
  able to be given (`TYP0003`, Empty Type Required). Elsewhere it stays a warning
  (`WRN0013`): a refinement defined so, its domain, or the type `∈` asks, which answers
  `false`. The empty set is the lattice's bottom, useful named or computed; 0.9.0.0 promised
  an error everywhere, and this is narrower. And a case branch whose known result shares no
  value with the type the case states, its own or its function's result, is an error
  (`TYP0004`, Branch Outside), whether or not the branch is ever taken; `WRN0017` retires,
  its number kept. Both are decided in the linter's walks and reported with the analysis's
  errors, before anything is evaluated, an imported module's and `package.ouro`'s too.
  ([68b90c3])
- **Breaking**: `get` and `get_or`, warned of since 0.9.0.0, are gone: a binder in the type that
  asks the record for the key names its value, `f (r : Record k ↦ ?v ..) = v`, the call
  checking the key is there; where a key may be missing, a case's `otherwise` says what that
  means. Each is refused as unbound, naming
  its replacement. `has` reads one key, `has r k`: a path, `has r x y`, is refused, a nested
  key being asked with a nested type, and an index, `has xs 0`, an Array's elements being read
  with a case; a path in `image` reads keys only. `nth`'s error names a case, no longer `get`.
  PTH0000, a missing key, is raised only by the Lisp's parameter patterns, and has no fixture.
  ([1376b40])
- **Breaking**: the old spellings of a shift, warned of since 0.9.0.0, are errors. `shift d dur`
  is refused as unbound, naming `shift/forward` and `shift/backward`; `thru`, naming
  `shift/forward_through` and `shift/backward_through`; and `-` subtracts numbers only, a date
  moving back with `shift/backward`. The Canon pass that read `thru` is gone, and the warnings
  with it. ([5b4bc73])
- **Breaking**: a unit refuses a negative amount (gap 64): `years`, `months`, `days`, `hours`
  and `minutes` take a natural number, and `seconds` an amount from 0, a duration being a
  length of time and the direction its shift's. `days (0 - 1)` was `"-P1D"`, outside `Duration`,
  kept for the old `shift d (days -1)`; `shift/backward d (days 1)` moves a date back.
  ([cc6b8b0])
- **Breaking**: the old paths of Linked Art's modules, `std/base` and the rest, warned of since
  0.9.0.0, are errors naming the path to import, `linked_art/base`. ([e4995a5])
- **Breaking**: `String`, `Text`'s old name, is no type, its message naming `Text`; it was read
  as `Text`, warned of until the Lisp's lints went. ([f12d69b])
- **Breaking**: a project's `graphs` setting, `documents`' old name, warned of since 0.7.0.0,
  is an error naming `documents`. ([4eec88d])
- **Breaking**: the Lisp is deleted, and ML Ouro is the only surface. The library's `compile`,
  `compileWith` and `compileUsing` read ML, and `compileML` and `compileUsingML` are gone; the
  loader reads a module's source with `readModuleSource`, where `readMLSource` read ML and
  `readSource` the Lisp. A module's declarations are assembled by ML's parser, the Lisp's
  parser having done it for both. The Lisp's lexer, parser and token lints are gone, and with
  them the conversion from the Lisp; its printer is kept as `ouro fmt`'s core,
  `Data.Ouro.ML.Fmt`, writing what ML parses (gaps 83 and 92, the conversion's, go with it).
  The test suites share one set of helpers, the Lisp's and ML's having been two. Canon's passes
  for what only the Lisp wrote, placeholders, a branch of alternatives and a parameter's
  pattern, are gone. ([d4190f2], [bfef077], [9b76a6f], [baaf300], [b9a8a37])
- **Breaking**: in ML, items written on one line are separated by `;`: a record's pairs,
  `(a = 1; b = 2)`, a record type's maplets, `Record a ↦ Number; b ↦ Text ..`, and a `where`'s
  bindings, `where a = 1; b = 2`, the offside rule's block written flat. A value ends at its `;`,
  where the parser found the next `key =`; a missing `;` is refused with the rule. A block on one
  line needs no `( )`, `let r = a = 1; b = 2`; a record nested in a value on its line does,
  `x = (a = 1; b = 2)`. Messages and hints write record types so. ([e6ef5a3], [7893c4d])
- The bundled modules are written in ML Ouro, converted from the Lisp and read back as the same
  tree, and their files and folders named in snake_case, `lib/linked_art/base.ouro`,
  `lib/aat/activity_type.ouro`; a program imports them as before, the loader alone translating
  a module's name to its file until names are kept as ML writes them. ([f45fc37], [c0293b9])
- **Breaking**: `package.ouro` is written in ML, its one document `let package : Document =
  (sources = "src")`, evaluated as any document is, its operator chains grouped as a module's
  are. A `package` not typed `Document` is refused, saying so, as is one with parameters; any
  other definition, document or export is, as before. ([573f6fc])
- **Breaking**: `ouro` reads every file as ML Ouro, a project's modules, a file built alone,
  and what they import. A module's file is named in snake_case, `import people/person_list`
  reading `people/person_list.ouro`, and its documents are written to a folder named so,
  `out/person_list/`, each document's file named as before, `object-0.json`, until names are
  kept as ML writes them. `-t` and `documents` name a document as ML does, `people/object_0`.
  The fixtures, the CLI's tests and their message fixtures, and the benchmarks are ML,
  converted and every document's JSON the same; a message only the Lisp's syntax raises has no
  fixture now. ([5219830], [328feb0], [7b1b0f4])
- The compiler's test suites write their programs in ML Ouro and compile them as ML, every
  file's converted and the conversion's faults written by hand; a test of the Lisp's own syntax,
  lints or forms ML has none of, and one the conversion could not write, stays the Lisp's until
  it goes. ([2d494fe], [27c5b54], [d79577d], [2882e1b], [2cc8394], [79d27f6], [c4c96d2], [74c18c3], [2721a96], [dda144f], [7f9ac94], [0c751cf], [d006402])
- The ML parser has a suite of its own, needing no Lisp: the offside rule, each declaration,
  expression, record and array, type and text form, and what is refused where, each read as two
  spellings to one tree, compiled to its JSON, or refused at its place. The ML programs tested
  against their Lisp twins' trees are tested so too, and the twins retired. ([c35a641], [ab40cd2], [1812c68])
- The tests the Lisp kept are written in ML where ML has the meaning, and deleted where only the
  Lisp's syntax had it: the functions' first, then the language's, the imports', the
  bindings', the analysis's, the refinements', the scoping's, the library's and the CLI's
  release removals, so that no test is written in the Lisp. What ML spells differently or
  cannot yet write is pinned as a gap (118–127, 130). ([3a8a3a8], [28a302c], [16d5f6f], [67953f2], [42bbfbf])
- **Breaking**: `linked_art`'s constructors take a `Line` where they took a `Text`, an id, a
  label, a name's or an identifier's content, a date: a text holding a line break is refused at
  the call, blamed there. A statement's content alone stays a `Text`, `base/description`,
  `base/statement`, `object/material_statement` and `object/dimension_statement`, since a prose
  may hold paragraphs. The fixtures' own functions take lines too. ([3315444], [76191ff])
- ML Ouro's layout, the printer's and the bundled modules' and fixtures': a function's
  signature stays on the `let`'s line when it fits, `let concept (slug : Line) (label : Line) :
  Record =`, its body below; a longer one keeps F*'s layout, its result type and `=` on lines of
  their own. Imports are grouped by root, `linked_art/`, `aat/`, `std/`, with no blank line
  within a group and one between groups. ([f82e535], [3f3b360])
- `scripts/aat/generate.pl` writes the `aat/` modules in ML Ouro, each term `let name =` with
  its doc, a doc too long for its line as a prose, as the printer writes one, at its snake_case
  path; the modules regenerated are the same but for each naming itself in snake_case,
  `aat/statement_type`. It knows a file it wrote by its whole opening comment. ([231532f])
- **Breaking**: a record is data, with no scope: its pairs' keys bind nothing, so a pair never
  names its sibling, `b = a + 1` beside `a = 1`, nor a pair of a record around it; each value
  is read in the scope around the record. Such a name is unbound (`SCP0000`), the message saying
  it is a key of a record around it and to bind the value once with `where`. A key may be any
  key, a `/` in it included, no longer checked as a name. A cycle is a `where`'s or a `let`'s
  alone. ([ec7c99f])
- **Breaking**: a code only the Lisp raises is never met building with `ouro`: `SYN0001`,
  `SYN0006`, `SYN0008`, `SYN0009`, `SYN0011`, `WRN0001`, `WRN0002`, `WRN0006`, `WRN0008`,
  `WRN0009`, and `BLD0020`, a document's name in ML having one case. They go with the Lisp. ([7b1b0f4])
- **Breaking**: a refinement is never called. `(titled x)` is an error, asked instead,
  `x ∈ Titled` in ML and `<x ∈ titled>` in the Lisp, as is one given where a function is called,
  `(forall xs titled)`, given as `fn x => x ∈ Titled` or `(asks titled)`; the module's own, an
  import's and a parameter typed refinement alike. It was a warning (`WRN0001`). ([4e6fa6e])
- ML Ouro writes a type's name in Big-Kebab-case, every part capitalised, `Aat-Term`,
  `Non-Empty`, in programs and messages alike, and a parameter holding a type as a type
  variable, `(a : Refinement)`. ([4e6fa6e])
- **Breaking**: a type's name has one spelling: a part not capitalised, `Aat-term`, is refused
  as it is read, naming `Aat-Term`, never taken for it. ([f3efb3d])
- **Breaking**: type variables follow Lean's strict rule one to one: a letter, lowercase or
  Greek, alone or followed by digits, subscripts, `_` and `'`, `a`, `α`, `a1`, `α₂`, `b'`.
  A word between tildes is no longer one, and names a refinement as any word does. ([f3efb3d])
- Messages write types as ML Ouro writes them, the printer and the messages sharing one
  renderer: `Gt 3`, `Array Number`, `Data ∩ Record`, `Record label ↦ Text`, where they wrote
  `(gt 3)`, `(array number)`, `(∩ data record)` and `(record <label ↦ text>)`; a refinement's
  name in Kebab-case, `Year asks`, `Unknown refinement: Titled`, and a value's kind too, `given
  Text`. A refinement whose body only asks types is suggested as its type,
  `refinement Painting = Record type ↦ "HumanMadeObject"`. ([2a9f50f])
- Messages name values as ML Ouro writes them: a function, a parameter or an export in
  snake_case, `'same_kind'`, `the 1st argument of marker_note`; an operator as a value,
  `'( * )' is not bound`, `numbers/(-)`; a module as an import writes it, `linked_art/base`, its
  folders and files on disk as they are. ([7f9203c])
- Hints write ML Ouro: a call without parentheses, `array/length xs`, `fold [a | b | c] start
  (+)`, `map [1 2 3] (fn n => n + 1)`; `let c = value` and `refinement Titled = <r ∈ Record : …>`
  where they wrote `define/constant` and `define/refinement`; `import linked_art/base`;
  `package.ouro` as `let package = (sources = "src")`, its settings by their keys, `sources`; a
  refinement given to be called as `fn x => x ∈ Small`. Hints about forms only the Lisp has keep
  the Lisp's spelling until it goes. ([c61d5cb])
- **Breaking**: two records are `eq` only when they hold the same attribute pairs in the same
  order, as two arrays are: `(eq (:a 1 :b 2) (:b 2 :a 1))` is `false`. A record is an ordered
  sequence of its pairs. `distinct` and the set operations over arrays compare as `eq` does, so
  they keep records whose pairs differ only in order. ([105aafb])
- **Breaking**: a record is its attribute pairs and nothing else, and a context is the ordinary
  key `@context`. It is no longer read as a JSON-LD context, so it is not checked: a term mapped
  to a number, or a remote context that is not a URL, is written as it is (`SYN0010` is no
  longer raised). An inlay's context is a pair like any other, so a context the record writes,
  or a later inlay's, wins over it, where contexts were layered into an array; `adjoin` gathers
  a context's values as any key's; and a repeat in a context array is kept, where it was
  dropped. `@context` is written where it is written, and `context` is a key as any other, no
  longer read as `@context` nor put first; a vocabulary's function puts its context first,
  `linked_art/document`, which every fixture's document now calls, and the Lisp's `(context …)`
  form is no longer met with its own message. Checking a vocabulary's context and shape is for
  the vocabulary's own functions. ([0741009], [e17b83a], [54465c0])
- A `where` inside another `where`'s scope may not bind a name the `where` around it binds: the
  name is refused at the inner binding, "'b' is bound by the where around it too", where it
  silently shadowed the outer one. A name means one thing wherever it is read, so
  `where x = x + 1` under `where x = 1` is now written with a new name, `where y = x + 1`
  (gap 155). ([80795a2])

### Fixed
- `when` written as a call is refused pointing to a case on the condition, `cond | true = result |
  otherwise = …`, as WRN0001 does, where it pointed to `x | When (cond) = result`, the form WRN0001
  retires (gap 171). ([411e61f])
- `ouro validate` no longer offers `merge`, which its help listed and which only printed that it
  was not implemented (gap 162). ([329ae2b])
- SCP0006 names the bundled folders as an import writes them, `aat, linked_art, ouro and std`,
  where it wrote `linked-art`, which ML reads as a subtraction (gap 161). ([a5adde1])
- `with` or `include` of a value that is no record is refused expecting `a record, which with and
  include take`, where it was told the Lisp's `a valid Record to inlay into the current Record
  scope` (gap 154). ([2bb6328])
- A package setting of the wrong type is told as ML writes it, `The package setting sources is a
  text.`, expecting `a text`, and an unknown setting is labelled as written, `Setting: sorces`,
  where they wrote the Lisp's `:sources`, `String` and `:sorces` (gap 149). ([bb03bf1])
- A function written in place and followed by arguments, `(fn x => x + 1) 2`, is refused where it
  is written, with the hint to name it or give it its argument with `|>`, where it was the
  function itself, its arguments dropped without a word (gap 168). ([029ebc8])
- A refinement given the wrong number of arguments in a type is named as a type and counted as a
  type gives them, `'Aat-Term' takes 1 argument`, where it was named as a value and counted with
  its subject, `'aat_term' takes 2 arguments`. A call is shown as ML writes it, `It is called
  price_of a b.`, `Perhaps call it: inc x.`, where it was the Lisp's `(price-of a b)`, and a
  relation's argument not a value is told `Gt 1600`, not `(gt 1600)` (gap 170). ([3506faa])
- The built-ins' messages name types and calls as ML writes them: a text's kind is `Text`, not
  `String`, and a URI's `Uri`. Each operation is named as ML reaches it, `text/split`,
  `array/union`, `replace_at`, and its hint is an ML call, `text/split "Manet, Monet" ", "`,
  `all bs`, where the hints were the Lisp's, `(split "Manet, Monet" ", ")`, `(all array)`
  (gap 167). ([fcae0e7])
- An imported refinement may be given arguments, `vector/Vector Number 3`, where it was refused as
  an unknown refinement. It is asked where it is defined, as one without parameters is, its
  arguments checked against its parameters (gap 169). ([c69f1e2])
- A diagnostic's detail too long for its line continues in the frame, after the gutter and under
  the caret, where the part wrapped was printed at the left margin (gap 166). ([83c3b7d])
- WRN0003 and SCP0000 explain themselves in ML's terms. WRN0003 says a function named after a
  built-in or the prelude's name replaces it "throughout the module: in calls, in case heads and
  under any operator it is also written as", where it compared it to Scheme and said `=` is `eq`.
  SCP0000 expects "a name bound here", not "a defined symbol" (gap 160). ([6945158])
- WRN0004 asks a value named with capitals for snake_case, "not named in snake_case", "Perhaps
  rename it 'bad_name'", where it asked for the Lisp's kebab-case, `bad-name`, which ML reads as a
  subtraction (gap 159). ([9ec680a])
- A parse error's every line is printed in the diagnostic's frame, under its caret, where its
  `expecting …` line was printed at the left margin (gap 158). ([cdc58ae])
- WRN0010 and WRN0020 name the type `Value` as ML writes it, where they wrote the Lisp's `value`:
  "declared over Value", "Perhaps write Value" (gap 157). ([cb16d7d])
- A relation's argument computed in `( )` may hold an assertion, `date/Before ("1900-01-01T00:00:00Z"
  :: Date)` and `Gt (3 :: Number)`, where it was refused as no value written. The value is
  required to be in the type asserted of it, and one outside it is a type error inside the type,
  asked or asserted, never the answer that the value is outside (gap 156). ([9a73436])
- The package settings are named as ML writes them, in BLD0005 (`package.ouro's sources is a
  folder beside it`), BLD0015 (`or lower ouro, the setting`), BLD0016 (`The package setting
  ouro`), the error for `documents` not an array (now `as in [ "people/person" ]`) and `ouro build
  -h` (`replaces the setting documents`), where they wrote the Lisp's `:sources`, `:ouro` and
  `:documents` (gap 147). ([3b04aaa])
- `null` is refused wherever it is written, as no value and no name, `null is no value in Ouro:
  absence is structure. Leave the key out, or state the absence as data, with its reason`, as it
  was in the Lisp; ML had read it as an ordinary name, `let null = 1` defining it and `null`
  unbound told only that no binding has the name (gap 146). A name beginning with it,
  `null_result`, is a name, and a key may be `null`, keys being data. ([910f32b])
- A value outside a refinement nested in another states every documented rule it crossed,
  outermost first, one a line, where only the outermost refinement's was stated:
  `(year = 18930) :: Work` states `Work: A work, with its year.` and then `Year: A year between
  1000 and 2100.`, the rule the value broke; inside an array's type, `Array Year`, where none was
  stated, the element's. A refinement given arguments is named as applied, `Vector Number 3: …`
  for `Vector: …` (gap 141). ([c76e6eb])
- An error inside a parenthesised type, `makers ↦ (Array Text ∩ <0 ↦ Text>)`, is reported where
  it is, `unexpected "<0 ↦ "`, where it was reported at the `(`, `unexpected "(Array"`, the type
  inside never named (gap 145). ([dc4fff1])
- A value refused by a type naming an earlier parameter inside a compound type, `(ended : Year ∩
  Gt begun)`, is shown with the caller's value in place, `required: Year ∩ Gt 1863`, as it was
  for the relation alone, where it showed the parameter's name capitalised, `Gt Begun` (gap 142).
  ([a1719d9])
- A binding named `adjoin`, `where adjoin = …`, is called as any binding is, where the call was
  read as the Lisp's form by its syntax and the binding ignored (gap 45); and `adjoin`'s hint no
  longer writes a form it refuses (gap 138), the form being gone. ([d7d7b07])
- A refinement named as a built-in, `refinement Text = Number`, is refused at its name, `'Text'
  is a built-in refinement: name the refinement otherwise`, where it was silently ignored, the
  built-in asked wherever the name stood (gap 139). ([0f16c6d])
- `+` or `-` refused for an operand not a number names the operation that takes it, after the
  type's own words: a text is joined with `++`, an array with `array/join`, and a date moves
  with `shift/forward` or `shift/backward` (gap 133). ([2102c49])
- In ML, an array pattern's element may be a literal, matched by value, or an array pattern,
  `[ 6 | ?x ]`, `[ [ 1 | ?y ] | ?..rest ]`, where only binders were read; and a pattern of
  literals alone, `[ "a" | true ]` or `[ ]`, matches an array equal to it, where it was the
  Lisp's alternatives, warned of and then an error as it ran (gap 130). ([fa26158])
  ([32484e6])
- In ML, a number may have an exponent, `1e308`, `2.5e-3`, `1E+2`, where only digits and a
  fraction were read (gap 89). ([0b41beb])
- An import may be qualified `define` or `defn`, `import linked_art/base as define`, refused
  for the Lisp's `define/` keywords, which ML has none of (gap 132). ([93955b4])
- Messages and hints write ML, where many wrote the Lisp: a document's pairs as a record's
  lines, `[ 1 | 2 ]`, `date + duration`, `x | Gt 3 = …`, `(r : Record k ↦ ?v ..)`, and a
  deprecation's replacement in ML's spelling, `shift/forward_through` (gap 105).
  ([a50e9d7])
- In ML, `λ` is `fn`'s sign, `λ x => x + 1`, and like `fn` names no value; `λx`, joined to a
  name, is a name (gap 131). ([7f60776])
- In ML, a record on the lines below its key has a `where` of its own, at its column or right of
  it, scoping over that record alone. Such a `where` was the enclosing record's: alone it scoped
  over the whole document, silently, and with the enclosing record's own `where` after it, the
  second was refused (gap 94). ([ebbaea9])
- In ML, a `where` alone on its line has its bindings at its column after an expression as after
  a record, where it was an unknown parse error (gap 117). ([685faed])
- A built-in given a value holding an error, `record/adjoin (k = 1) (k = 2 k = 3)`, reports that
  error, the key written twice, as a function of the program does, where it reported only that
  the value was not in the argument's type (gap 115). ([91c701b])
- In ML, a `)` before an operator's character is read, so a set-builder's condition may end in
  `( )`, `<r ∈ Refinement : not (r ∈ R)>`, where it was refused, the closing `>` an operator's
  character (gaps 114, 85). ([df2ff04])
- A constant given arguments is its value called with them, so `let add_one = fn n => n + 1` is
  the function `let add_one n = n + 1` is, and `let plus = (+)` is `+`, where the call was refused
  as one of a function of no parameters; a constant whose value is plainly no function, a literal,
  a record or an array, is still refused where it is called (gap 113). ([b6ee289])
- A module whose file's name has a hyphen, `test-ml.ouro`, is the module `test_ml`, chosen by
  `-t test_ml/g` and imported as `import test_ml`, where a project holding one failed to build;
  two files naming one module, `test-ml.ouro` and `test_ml.ouro`, are refused (gap 112).
  ([b11ea66])
- In ML, a `|` inside brackets separates elements, so `[key = 1 | key2 = 2]` is two records,
  where the first pair's value was read as a case and refused for its missing `otherwise`; a
  case in an array is written in `( )` (gap 111). ([8bb5951])
- In ML, input ending inside a form, `(1 + 2` or `fn x x`, is refused saying the input ended and
  what was expected, `)` or `=>`, where it was a line offside that is not there (gap 106).
  ([3493b0e])
- In ML, a key's `=` with no value, nothing on its line and nothing deeper below, is refused at
  the `=` saying where a value is written, where it was an unknown parse error (gap 108).
  ([26da17c])
- In ML, a refinement named in lower case, `refinement big`, is refused naming what is expected,
  a type's name in Big-Kebab-Case (gap 109); an export's name out of its names' column is refused
  as a line out of their block, where it was refused as a definition right of column 1 (gap 110).
  ([2ce42e1])
- In ML, a refinement is given as an argument by its type's name, `filter xs (asks Big)`, or as a
  type in `( )` beginning with one, where a type's name was read in a type's place only and the
  call refused. A built-in's, `asks Number`, and any type, `asks (Gt n)`, `(Number ∪ Text)`, is
  given so too, its names read where it is written, as a refinement's type argument is; it is no
  data (gap 101). ([ccab268], [953012f])
- In ML, a key beginning with `@` ends the value before it on one line, `(a = 1 @id = 2)`, where
  `@` was read as an operator given `id` and the record refused (gap 99). ([fcd8cac])
- In ML, a definition begins at column 1: one right of it, under another, is refused in layout's
  words, a local definition pointed to `where`, where it was silently a definition of the
  module's own (gap 100); a token left mid-line, `import a//b`, is refused as unexpected there,
  not as a definition (gap 107). ([df227d4], [ab4bab5])
- In ML, a second pair on one line outside `( )`, `let r = a = 1 b = 2`, is refused saying a
  record on one line is written in `( )`, where the message spoke of its line as out of the block
  it began (gap 102). ([1c9acdb])
- In ML, a line going on an item but not right of its column is refused in layout's words,
  naming the item's column, where it was `this line is at column 9, not right of 9` among
  Megaparsec's expectations (gap 103). ([f576862])
- In ML, a text's escapes are `\n`, `\t`, `\r`, `\"` and `\\`, and a code point by its hex
  digits, `"a\u{2028}b"`; an escape ML does not know, `\q`, is refused where it was read as the
  character after it, so `"a\rb"` was `arb` (gap 98). The conversion writes the Lisp's escapes so.
  ([e05a07c])
- In ML, a refinement's body comparing its subject, `<x ∈ Text : x == "print" or x == "painting">`,
  is offered as the type `Text ∩ ("print" ∪ "painting")`, the singletons, where it was offered
  as `Eq "print" ∪ Eq "painting"` (gap 97). ([a80af68])
- Two imports qualified alike, or one qualified by a reserved word, are hinted in ML: "Perhaps name
  one with as: import linked_art/base as another_name.", where the hint wrote the Lisp's import.
  ([7f9ac94])
- In ML, `..` is read right before a set-builder's `>`, `<r ∈ Record : r ∈ Record k ↦ Text ..>`
  (gap 95), and a qualified type wherever a type is, `x ∈ text/Contains "dam"`, `k ->
  (date/After "…")`, where a value's name was read first and stopped at the `/` (gap 96).
  ([fbf7a49])
- The conversion writes the Lisp's `(make record :k v)` as the record, a case inside an
  expression as `(x | h = r | otherwise = e)`, and a case stating its type, `(case ⊢ T x …)`, as
  `(x | …) :: T`, each compiling to the Lisp's document; the last asserts the case's result, so a
  branch outside the type is blamed as an assertion, not as the case's result. ([76fbf31])
- In ML, an import takes another name, `import aat/currency/iso as currency_iso`, its functions
  then `currency_iso/us_dollars`, as the Lisp's `as` did, so two modules whose paths end alike
  can both be imported (gap 90). ([4ac400f])
- In ML, an export names a refinement as a type is written, `export Root`, where it read only
  value names and operators; the conversion writes an exported refinement so, `export Titled`
  (gap 87). ([a6c2284])
- In ML, a boolean is read in a type, its singleton, `(framed : true)`, as a text or a number
  is (gap 84). ([7b1b0f4])
- In ML, a value's name is a type alone, a type variable or a value's singleton, `: α`,
  `(x : a)`, where it was read only as an argument, `Array a` (gap 81); and an error in a
  parameter's type is reported in the type, not at the parameter's `(` (gap 82). ([f3efb3d])
- A case is judged only against the type that states its value: a function's result reaches its
  body, a `let`'s body and a branch's result, never a case given as an argument, which was warned
  of as outside it (`WRN0017`, gap 77); and an assertion states the type of a case it asserts,
  `<(case …) ⊢ text>`. ([a3a1d43])

## [0.9.0.0] - 2026-12-09

### Added
- The primitive modules, `ouro/prim`'s, whose functions are built-ins: `(import ouro/prim/number)`
  gives `number/-`, `number/*`, `number//`, `number/gt`, `number/geq`, `number/lt`, `number/leq`,
  `number/min` and `number/max`. Each takes the arguments its built-in does. `+` joins them once
  texts have an operator of their own. ([9e311b4])
- Re-exports: a module exports an import's function by naming it as it calls it,
  `(export number/- text/length)`, and offers it by the part after the qualifier, `-` and
  `length`. It is the same function, with its own arguments, and closes over its own module; a
  re-export can be re-exported. Two exports offering one name are an error, and a qualifier or
  name the imports do not have is `SCP0007` or `SCP0008`, at the export. ([a983fe8])
- `++` joins two texts, `(++ "Ma" "net")`, and texts only: a number is written with `to-string`
  first. It is in scope without an import. ([a494160])
- `ouro/prim/text` and `ouro/prim/array`, each kind's operations. `text/length` counts a text's
  code points and `text/contains` looks for a part of a text; `array/length`, `array/contains`
  and `array/join`, two arrays' elements in turn, take arrays. Each takes its own kind only.
  `ouro/prim/text` also has `++`, `split`, `upper-case`, `lower-case`, `trim`, `starts-with`,
  `ends-with`, `slice`, `pad-start` and `replace-all`, and `ouro/prim/array` has `zip`,
  `distinct` and the set operations. ([a494160])
- `std/text` and `std/array`, written in Ouro: each re-exports its kind's operations from
  `ouro/prim`, all but `++`. `std/text` adds `join-with`, texts joined with a separator between
  each, `(text/join-with (make array "a" "b") ", ")` being `"a, b"`. A qualifier naming a kind,
  `text/length` without its import, suggests `(import std/text)`. ([e5a45c4])
- A project's own prelude, `:prelude "rijks/prelude"` in `package.ouro`: its names are in scope
  unqualified in the project's modules in `ouro/prelude`'s place, its own functions written in
  Ouro and the names it passes on listed, `(export prelude/- prelude/eq accession)`. A name it
  does not list is not in scope; dates, durations and their shifts are in scope beside any
  prelude. The prelude and the modules it imports see `ouro/prelude`, as do the bundled modules,
  a vendored library's and `package.ouro`. One that does not exist is `SCP0006`, at the package.
  ([9601a58])
- A function named after a name its module's prelude puts in scope is warned of with the prelude
  named, "The procedure 'greet' replaces house's 'greet'" (`WRN0003`), and a name of
  `ouro/prelude` that a project's prelude does not pass on is unbound with a message saying so,
  and how to pass it on. A name the prelude leaves out is not warned of when defined.
  ([377caed])
- Maplet types, `<label ↦ line>`, written `|->` in ASCII and read as `at`: a record type is
  built from them, `(record <label ↦ line> <id ↦ uri>)`, and messages write record types so.
  Alone, `<x ↦ number>` is the records whose value at `x` is a number, and with a position,
  `<1 ↦ text>`, the arrays whose element at 1, counted from 0, is a text. `(has x)` is the
  records with the key `x`, whatever its value. `(record :label line)` is still read.
  ([ed8c1ea])
- Singletons: a text, a number or a boolean written in a type is that one value, so a maplet type
  can fix a key's value, `(record <type ↦ "Person">)`, and a union of such types is told apart
  by the data, `(∪ (record <type ↦ "Person">) (record <type ↦ "Group">))`. ([60e8ea6])
- Binders, `?l`: a part named where a refinement holds. In a parameter's type,
  `<r ⊢ <_label ↦ ?l>>`, the value at `_label` is `l` in the body, and an argument without it
  is the caller's error; in a `case` branch, `((∈ (record <type ↦ "Person"> <_label ↦ ?l>))
  l)`, the branch is taken when the subject is in the refinement, its binders bound around the
  body. Binders nest, `<0 ↦ <name ↦ ?n>>`, and hold types, `<_label ↦ <?l ⊢ line>>`. A binder
  under `∪` or `(array p)` names no one value and is an error, and recursion through one
  descends, as through a pattern's hole. ([b422428])
- Body-less refinements: a refinement whose signature says everything leaves its body out, and is
  its domain, `(define/refinement person <p ⊢ (record <type ↦ "Person">)> (doc "A person."))`,
  its subject written bare or in parentheses. Where a type names it, its domain is checked in
  the role it is required in, so a value outside it is the refinement's own failure, with the
  trail through the domain and the doc as the rule; `∈` answers by the domain. A body of `true`
  is warned of (`WRN0011`), and a body that only asks types of its subject, `and`, `or` and `not`
  over `∈`, `has` and `eq` of a text or a number, is warned of with the binder that says it
  (`WRN0012`). ([d67f0d2])
- Types are read as a lattice, decided from what is written, soundly: what is not known is not
  claimed. A type that holds no value, `(∩ number text)`, two different values met, or a key no
  record can have, is warned of where it is written (`WRN0013`), and will be an error from
  0.10.0.0. A `case` branch never taken is warned of (`WRN0014`): one whose type shares no value
  with the subject's, a parameter of a declared type, and one within an earlier branch's, a value
  written twice, `(∈ person)` after `(∈ record)`. A refinement's body that its domain already
  lies within adds nothing (`WRN0011`), and one that meets it in nothing holds of no value
  (`WRN0013`). ([b2662d9])
- `size`, an array's length as a relation: `(size xs 3)` is `true` when `xs` has three elements.
  In scope without an import, as the comparisons are, and `std/array`'s `array/size`.
  ([96f5e1f])
- Relations in types: a relation given all but its subject is a set, `<year ⊢ (∩ number (gt
  1600))>`, asked, `<x ∈ (date/after "2020-01-01T00:00:00Z")>`, or in a record type, `(record
  <begin_of_the_begin ↦ (date/after …)>)`. Its arguments are values written; `size`'s is a type
  of lengths, `(size 3)`, `(size (gt 0))`. A value outside the relation's domain is outside it,
  so `∈` answers `false`, and a failure reports the relation's rule. An unknown relation, a
  module's refinement given arguments, an argument that is no value, and a boolean are each an
  error where written. ([23f1f39])
- Bounds in the lattice: a comparison with a number written is an interval, so `(∩ (gt 5) (lt 3))`
  holds no value (`WRN0013`), a branch asking `(gt 3)` after one asking `(gt 1)` is never taken
  (`WRN0014`), and `(∩ (gt 1) (gt 3))` is written `(gt 3)`. A refinement's body that compares
  its subject with a value written is a type, `(gt x 1600)` suggested as `<x ⊢ (gt 1600)>`
  (`WRN0012`). ([84b9d71])
- `<` and `>` are `lt` and `gt` when written apart: `<` with a space or a `)` after it, `>` with
  a space or a `(` before it and a space or a `)` after. So `(< 1 2)`, `<year > 1600>` and
  `<x ⊢ (> 1600)>`, while `<x ⊢ p>` still delimits infix, its brackets written against their
  operands. `≤`, `≥` and `≠` are `leq`, `geq` and `neq`; `<=`, `>=` and `/=` are errors that
  name them. ([36d5983])
- A `case` branch's head is a type, written raw, asked of the subject, the first that holds
  taken: a refinement's name, `(person …)`, a built-in, `(number …)`, a set expression, `((∪
  "painting" "print") …)`, a record or maplet type, `(<_label ↦ ?l> l)`, its binders bound, and
  a binder naming the subject, `(<?n ⊢ number> (* n 2))`. A value written is matched as before,
  `true` and `false` among them. ([fc19839])
- A boolean is a value like any other in a type, its singleton a set like any other's:
  `(eq true)`, `(record <done ↦ true>)`. As the whole of a parameter's, a result's or an
  assertion's type, `<flag ⊢ true>`, it is warned of (`WRN0015`): a parameter fixed so is a
  constant in disguise, and the flag hides what it stands for. ([57d9dad])
- A `case`'s branches are judged against its subject's declared type wherever it is known: a
  parameter's, an assertion's, `(case <x ⊢ number> …)`, or a call's declared result, a function's
  or a built-in's, `(case (kind-of w) …)`, so a branch its subject never reaches is warned of
  (`WRN0014`). ([cd81fb9])
- The lattice decides inclusion in a union as a union: a type is within one when every kind it
  holds is held whole by it, `(> 3)` within `(∪ number text)`, and numbers' bounds are unions of
  intervals, merged where they meet, so `(≥ 0)` lies within `(∪ (> 3) (≤ 3))`. NaN is within
  only a union that holds it. ([af735aa])
- What reaches a `case` branch is its subject's type met with its head, less the earlier heads:
  a branch the earlier ones cover between them is never taken (`WRN0014`), `(("painting" …)
  ("print" …) ((∪ "painting" "print") …))`. Two heads that certainly share values, neither
  within the other, `((> 1850) …)` then `((< 1900) …)`, are warned of with what they share
  (`WRN0016`): heads are disjoint, or nested, the narrower first. ([af26b86])
- A `case` states what it gives, `(case ⊢ text subject …)`, as `fn` does: each branch's result
  is checked against it as it returns, the case blamed. A branch whose result is known and
  shares nothing with the stated type, or with the function's result when the case is its body,
  is warned of where written (`WRN0017`), an error from 0.10.0.0; and a case whose branches give
  more than one kind, with nothing stating what it gives, is warned of (`WRN0018`). ([deb2143])
- As a `case` runs, a head the earlier heads already decide is not asked: one within a type the
  subject was found not to be in, or sharing nothing with one it was found in. The branch taken
  is the same; a refinement written in Ouro is run less often. ([dc76772])
- `line`, the texts with no line break anywhere: no line feed or carriage return, and none of
  Unicode's other mandatory breaks, the line and paragraph separators among them. `""` is a line,
  and so is every `uri`, `date` and `duration`, which lie within it. ([14532bd])
- In a type, `∪` and `∩` take two operands or more, `(∪ "EUR" "GBP" "FRF")`,
  `(∩ number (gt 1) (lt 5))`, as `<a ∪ b ∪ c>` already did: each is associative, so one set however
  many are written. A message writes a chain as one, `required: (∪ "EUR" "GBP" "FRF")`. Fewer than
  two is refused, and `∖` takes two. On arrays, in an expression, nothing changes. ([bf2219f])
- A refinement's subject typed `refinement` is a type in its body, asked of itself as of any
  value: Russell's refinement, `(define/refinement russell <r ⊢ refinement> (doc "…") (not <r ∈ r>))`,
  holds `small`, and asked of itself, `<russell ∈ russell>`, is refused as "a refinement asked of
  itself", whose answer depends on itself, called as `(russell russell)` too. No type of a refinement's signature names its subject, `<r ⊢ (∖ refinement r)>`, and a
  body asking its subject of itself is no longer offered as one (`WRN0012`). ([66e222a])
- Dependent signatures: a parameter's type names the parameters before it, as values,
  `(define/procedure later ⊢ number (<n ⊢ number> <m ⊢ (gt n)>) …)`, or as types where they are
  declared `⊢ refinement`, `(<p ⊢ refinement> <xs ⊢ (array p)>)`. A result's type names any of
  them, `⊢ (gt n)`, and a refinement's arguments see one another the same way. Each argument's
  type is checked with the arguments before it, never the caller's names for them, so `(later 9
  5)` is refused wherever it is called. A type naming its own parameter, or one after it, is an
  error where it is written. ([b068ebd], [38f16b8])
- A value named in a type is its singleton, `<m ⊢ n>` asking that `m` is `n`: a parameter given
  data, a binding holding no `fn` or a constant, in a signature, an assertion, a refinement's
  argument, `(vector m 3)`, or heading a `case` branch. A record or an array named so is refused,
  being no singleton. A later parameter's type also names the parts an earlier one's type binds,
  `(<r ⊢ (record <_label ↦ ?l>)> <s ⊢ (size l)>)`, and the earlier argument refused is the one
  error. ([2512884])
- `sequence`, the containers, a record or an array, holding any value: `<(make array 1) ∈
  sequence>` is `true`. The kinds are shapes, each under `value`: `text`, `number`, `boolean`,
  `sequence`, `procedure` and `refinement`, a refinement a set of values, asked and asserted.
  Messages draw the tree so, with `data` below it, a region across the kinds. ([d1e21e3])
- `asks`, in the prelude: a refinement's question as a procedure, true of a value in it, where a
  procedure is called, `(forall xs (asks titled))`. A refinement is asked, never called; a
  refinement given to a procedure of another module is asked where it is defined. ([eb1d121])
- The number tower, `natural ⊂ integer ⊂ number`: `integer` the whole numbers, finite, and
  `natural` those from 0, each a refinement of the next, no new kind of value and no change to
  arithmetic. A value outside says why, `given: 2.5, a number with a fraction` or `-1, a negative
  integer`. ([0ac60ac])
- Type variables, as Lean names them: a single letter, `a` or `α`, or a word between tildes,
  `~element~`, where nothing of its name is bound, `(define/procedure first ⊢ a (<xs ⊢ (array a)>)
  …)`. A variable is read as `value` where it is checked. A single-letter value bound where the
  type is written is that value, and a refinement of the name that refinement, warned of
  (`WRN0019`), as in its module the name is never a variable. A variable in the result's type
  that no parameter's type names is refused, as it would put the result in every refinement; one
  in the parameters' types and no result is warned of (`WRN0020`), conserving nothing, every
  variable of a refinement's signature among them. `distinct`, `union`, `intersect`, `setminus`,
  `min` and `max` conserve their elements' refinements, `(array (∩ data a))` giving `(array a)`;
  a built-in's variable is never a name of the program, and is written as value where a failure
  says what was required, `(array number)`. A failure on a conserving call's result says what
  broke the conservation, the variable read off the type asserted: an argument, `conserves: min
  keeps what its arguments share, and an element of years is not year`, or the body, `…; they
  are year, so its result should be too`, through a `let`'s binding too. A failure's lines align
  one column wider for it. ([1b0e653], [8c4c908], [320c68b], [6d50a66])

### Changed
- **Breaking**: a record and an array hold any value, a procedure or a refinement among them, as a
  handle: `(make record :inc (fn (x) (+ x n)))` is a record, asserted or asked, and a binder reads
  its function, `<r ⊢ (record <inc ↦ ?f>)>`. `data`, what can be written, is checked through, a
  sequence being data only when every value it holds is, so such a record is no data, and a
  document refuses it where it writes it, at the value or at the nearest key above it written as
  a literal. A value holding an error is that error where a type is asked or asserted of it.
  ([d1e21e3], [62b8c59])
- **Breaking**: `eq`, `neq`, `array/contains` and the set operations, `union`, `intersect`,
  `setminus`, `subset`, `distinct`, `unions` and `intersections`, take data, comparing as `eq`
  does, so an array holding a function, wherever it lies, is outside their domain, where it was
  compared as never equal. ([d1e21e3], [ae4b7e3])
- A length is a `natural`, `text/length`, `array/length` and `len` giving one and `size` taking
  one, and an index or a unit's amount an `integer`: `slice`'s bounds, `pad-start`'s width, a
  natural, `insert`'s and `replace-at`'s positions, and the units but `seconds`. A fraction there
  is a requirement failing, `required: integer`, `given: 1.5, a number with a fraction`, where
  each built-in refused it in its own words; a range keeps its own, having no one signature.
  ([aa3754a])
- **Breaking**: `∖` no longer chains in infix, `<a ∖ b ∖ c>`: `(a ∖ b) ∖ c` is not `a ∖ (b ∖ c)`,
  so it is written as one of them, nested, or as `(∖ a (∪ b c))`. It was folded left.
  ([bf2219f])
- **Breaking**: a comparison with values written heading a `case` branch, `((gt 3) …)`, asks it,
  as `((∈ (gt 3)) …)` does: a subject outside its domain, a text where a number is compared,
  takes the next branch where it was an error, and a branch within an earlier one is warned of,
  `(5 …)` after `((gt 3) …)`, and so does one naming a value, `((gt limit) …)`, read as any name
  in a type is. A comparison of a value computed, `((gt (+ limit 1)) …)`, is still a call on the
  subject. A module's procedure named as a comparison, `eq`, is refused heading a branch,
  being no relation, where it was called. ([486a432], [eb6bf96])
- **Breaking**: a binding named as a refinement shadows it in a type, as a binding shadows any
  name: inside `(let ($small 5) …)`, `<x ⊢ small>` asks that `x` is 5, where it asked the
  refinement `small`. ([2512884])
- A refinement failure shows the type as it was checked, its values put in place, `required: (gt
  9)` for `(gt n)` given 9, as a refinement's arguments already were; and the value given as
  itself where it is a text, a number or a boolean, `given: 5`, beside what more is known of it,
  `given: "Spring", a text without a URI scheme`. Any other value is sketched as before.
  ([1cd7e40])
- The built-ins that answer yes or no about their subject are relations, refinements of it given
  the rest: `lt`, `leq`, `gt`, `geq`, `eq`, `neq`, `date/before`, `date/after`, `text/contains`,
  `array/contains` and `size`. Each is called as before, and its value is of the refinement kind,
  `<gt ∈ refinement>`. ([96f5e1f])
- Messages write a type as simply as the built-ins allow, the same set of values: an operand of
  `∩` that another lies within is left out, one of `∪` within another too, record types side by
  side are one, and a record type of one key of any value is `(has k)`. A failure's "required"
  and a body's suggested binder read so: `<w ⊢ (record <classified_as ↦ value> <type ↦
  "HumanMadeObject">)>`, not `(∩ record (∩ …))`. ([b2662d9])
- Linked Art's patterns are in `linked-art/`, beside `aat/`: `linked-art/base`, `vocab`, `time`,
  `object`, `actor`, `provenance`, `exhibition` and `digital`, which were `std/`'s. A module's
  qualifier is its path's last part, so calls read as before, `base/name`; only the imports
  change. `std` is left for the language's own library. ([902052b])
- The roots `ouro`, `std`, `linked-art` and `aat` are reserved for the modules bundled with the
  compiler, so a project's own folder under one of them, `linked-art/people`, is not found; it
  takes another name. ([e81f41b])
- What is in scope without an import is `ouro/prelude`, a bundled module written in Ouro that a
  reader can open: it re-exports the operators, the comparisons, `eq`, `neq`, `not`, `++`,
  `to-string`, `min` and `max`, and, until 0.10.0.0, the names that have moved to `std`. Dates,
  durations and their shifts are in scope beside it. Nothing in scope changes. It is imported as
  any module too, `prelude/eq`. `eq` and `neq` are `ouro/prim/value`'s, `not` is
  `ouro/prim/boolean`'s and `to-string` is `ouro/prim/text`'s; `+`, `len`, `contains` and `join`,
  which take more than one kind, are `ouro/prim/legacy`'s, which goes at 0.10.0.0. ([1c6d54c])
- The kind of text is `text`, `<label ⊢ text>`, and messages name it so: `required: text`, `a
  text that is not a date`. ([14532bd])
- Every built-in has a signature, and its arguments are checked against it as an Ouro function's
  typed arguments are, wherever it is called, through `map` and `fold` too. An argument of the
  wrong kind is `TYP0002`, at the argument, naming the built-in and which argument it is, `in:
  the 2nd argument of ++`, and blaming the caller; an array's element that fails has its trail.
  Each was the built-in's own message before, `TYP0000` or `TYP0001`. `eq`, `neq` and the
  element `contains` looks for take data, so a function given to one is outside it. What no
  signature states is still the built-in's to report: a fraction of days, a division by zero,
  arrays of different lengths for `zip`, an index outside a text. ([6a2d1f3])
- An argument that does not match its parameter's pattern says what the pattern needs and where,
  in place of "an argument with the shape of the parameter's pattern": a missing key is `PTH0000`,
  as a path's is, naming the key and the keys the record has, `Missing: _label`, `Available:
  ["name"]`; a nested one says where, "which needs 'carried_out_by' at produced_by". An array of
  another length names both lengths, and a value written in the pattern names both values.
  ([ab826db])
- `linked-art/time`'s `between` requires each span to have its bounds, `(record
  :begin_of_the_begin date :end_of_the_end date)`, where it required a record. ([3e2a314])

### Deprecated
- `function` as a type, naming procedures and refinements together, which nothing does alike:
  warned of (`WRN0001`) until it is an error at 0.10.0.0, `procedure` or `refinement` in its
  place. ([d1e21e3])
- Calling a refinement, `(titled x)`, warned of (`WRN0001`) until it is an error at 0.10.0.0: a
  refinement is asked, `<x ∈ titled>`, and one given where a procedure is called, `(forall xs
  titled)`, is its question as one, `(forall xs (asks titled))`. ([eb1d121])
- `(∈ T)` heading a `case` branch, now `T` alone, and a branch of alternatives, `(("a" "b") e)`,
  now a union, `((∪ "a" "b") e)`: each warned of (`WRN0001`) until it is an error at 0.10.0.0.
  ([fc19839])
- `(when c)` heading a `case` branch, being no refinement, warned of (`WRN0001`) until it is an
  error at 0.10.0.0, with what replaces it: a relation of the subject with values written or
  named is that relation given all but the subject, `((gt limit) …)` for `(when (gt x limit))`,
  and any other condition a `case` on it, `(case c (true …) (otherwise …))`. ([aaa5af3])
- Importing Linked Art's modules by their old paths, `(import std/base)`: each still imports the
  same module, warned of with the path to write, `linked-art/base` (`WRN0001`), until it is an
  error. ([8291eb5])
- The text and array built-ins in scope everywhere, `upper-case`, `split`, `distinct`, `zip` and
  the rest: each is warned of with its `std` module's name, `text/upper-case` (`WRN0001`). `len`
  and `contains`, which took either kind, name both, `text/length` or `array/length`, and `join`
  is `text/join-with`. ([757eb7e])
- `+` of a text, `(+ "https://linked.art/example/" path)`: it is now written `++`, and warned of
  when an operand is a text written out. `linked-art`'s modules join texts with `++`.
  ([757eb7e])
- `string`, text's old name: it still means `text`, warned of where it is written (`WRN0001`).
  `linked-art`'s and `std`'s modules write `text`. ([14532bd])
- `get`, warned of (`WRN0001`) until it is an error at 0.10.0.0: a record's part is named by a
  binder where the record is asked, in a parameter's type, `<r ⊢ <_label ↦ ?l>>`, or a `case`
  branch, `((∈ <_label ↦ ?l>) l)`. `linked-art/time`'s `between` reads its spans so.
  ([69cbf0d])
- `get-or`, and a path or an index in `get` or `has`, each warned of (`WRN0001`) until it is an
  error at 0.10.0.0. `has` asks of one key, a path being a nested type, `<produced_by ↦ (has
  carried_out_by)>`. A key a type guarantees needs no default; `image` reads a key as a set of
  values, a missing one the empty set. ([3e2a314])
- `(record :k p)`, a record type's old spelling, warned of (`WRN0001`) until it is an error at
  0.10.0.0: a record type is built from maplet types, `(record <k ↦ p>)`. ([7566b71])
- Record patterns, in a `case` branch, `((:_label ?l) …)`, or a parameter, warned of (`WRN0001`)
  until they are errors at 0.10.0.0: a record pattern is open, so the refinement it writes in a
  value's shape means the same, asked, `((∈ (record <_label ↦ ?l>)) …)`, or a binder in the
  parameter's type. Array patterns, and a record pattern with a `?..rest` hole, are not warned of
  yet: `size` and slices give the first their refinement in 0.8.2.0. ([7566b71])

### Fixed
- A name in a signature's type was read where the call was written, so a caller's binding of it
  took its place: inside `(let ($cutoff 100) …)`, `<x ⊢ (gt cutoff)>` read `(gt 100)`. A
  signature's names are read where it is written; the argument, where the call is. ([636422c])
- A record built with a function as a value was asked a record and data, `<r ∈ data>` true,
  though asserting either refused it; it is a record now, and no data. ([d1e21e3], [62b8c59])
- Arrays holding a function were never equal, `(eq xs xs)` `false`: `eq` takes data, and such an
  array is outside it. ([d1e21e3])
- Every compile read the bundled modules it used afresh, `ouro/prelude` among them, lexing,
  parsing and linting the compiler's own source: about half a millisecond for any program, three
  times the whole compile of one of five lines, and more for each `std`, `linked-art` or `aat`
  module imported. A bundled module is read once a run, when first loaded; a small program
  compiles in a third of the time, and one importing Linked Art's modules in a fifth (gap 71).
  ([1502ba2])
- A bundled module was still analysed and linked again in every compile, once read: with this
  release's static checks, a few tenths of a millisecond for any program, `ouro/prelude` being
  imported by all. A bundled module is loaded once a run, analysed and linked as it is read, its
  imports and its prelude being bundled too, so a build of many files, or a run of many compiles,
  pays for each once. ([3d090ba])
- Hints wrote types by their old names, `string`, `(record :label string)` and `(⊢ x string)`, and
  a case branch's head as `((∈ string) …)`, all warned of; they write `text`,
  `(record <label ↦ text>)`, `<x ⊢ text>` and the type alone, `(text "a text")` (gap 70).
  ([4dbb490])
- A name heading a `case` branch, `(number …)`, failed as an inexhaustive case with an internal
  message; it is a type, asked of the subject (gap 68). ([fc19839])
- A refinement naming itself in its subject's type, at a key or an element, `<part ↦ (array
  name-tree)>`, was refused as a recursion that might never finish, though it checks only parts
  of its subject; it goes down, and is accepted (gap 67). ([d67f0d2])
- A hole took a following `>` into its name, so `<k ↦ ?v>` did not close; a hole's name holds
  no `<` or `>`. ([b422428])
- A unit given an amount that is not finite, `(days (* 1e308 10))`, wrote a duration of 309
  digits; it is refused, a finite number of days required (gap 63). ([2447b1a])
- A shift that moved a date before the year 0, `(shift/backward "0001-01-01T00:00:00Z" (years
  2))`, gave `"-0001-01-01T00:00:00Z"`, which is no date; it is refused, by the shifts and by
  the old spellings with `+`, `-` and `shift` alike (gap 66). ([2447b1a])

## [0.8.0.1] - 2026-11-26

### Changed
- The tree of built-in refinements a message draws opens only the branches that lead to what was
  required and what was given; any other branch is one row, with `…` after its name.
  ([3d462cd])
- A function is named by its kind in messages and warnings: "a procedure", "a refinement" or
  "a built-in procedure", where it was "an unexecuted function" or "a Built-in function", and a
  Refinement Failed's `given:` agrees with the tree's mark. `WRN0003` and `WRN0004` say "the
  procedure 'len'". ([c5c4fcd])
- A refinement whose body only asks a type, `<r ∈ (record :label string)>`, is checked against
  that type, and a failure keeps its trail through it, `└─ labelled asks: (record :label string)`,
  `└─ key label: string`, where it named the refinement alone. ([f5af7b2])
- A failure's trail ends with what was found there, `└─ element 2: number, given string`.
  ([f5af7b2])

### Fixed
- A function where data is needed, `(:f +)`, expects `data` and draws it in the tree, where the
  message listed eight built-in refinements by hand, from before `value`, `data`, `procedure`,
  `refinement` and `duration`, and called a function "not a value" (gap 60). ([3d462cd])
- An unknown refinement's suggestion is drawn from every built-in refinement, so `duraton`
  suggests `duration`, where it chose from the first eight only. ([c5c4fcd])
- An error inside an array or a record is reported once, where it was made, where checking the
  array or record against a type later reported it again, "an array whose element 1 is an error"
  (gap 62). ([402b157])
- A built-in written where data belongs, `(:f +)` or `(1 2 +)`, is reported at the built-in,
  where it was reported at the document (gap 61). ([651d03d])
- An operator given operands it does not take says what it takes, `two numbers, two strings or
  two arrays` for `+` and `two numbers` for the rest, and states its rule, with a hint to
  `to-string` for a number joined to a string, where it named date and duration pairs and asked
  to "verify that your input data matches the expected structural schema". ([04f1576])
- A value without a key in a record, `(1 :a 2)`, is "a value without a key", and the message
  says both ways to mend it: give it a key, or, if an array was meant, put the attribute pair in
  a record of its own, `(1 (:a 2))`, where it was "an unbound expression" (gap 18).
  ([8b6f459])

## [0.8.0.0] - 2026-11-25

### Added
- `value`, `data`, `procedure` and `refinement` are built-in refinements beside `function`, so
  every level of the type tree can be written: `value` every value, `data` what can be written
  to JSON-LD, `procedure` and `refinement` the two kinds of function, decided on the value,
  a built-in counting as a procedure. ([b6b8350], [d42fa2c])
- A value outside a built-in refinement is shown where it sits in the tree of built-in
  refinements, the refinement required and the value's own kind marked; left out where the two
  are kinds of data side by side, a string required and a number given. ([d42fa2c])
- `WRN0010`, a refinement declared over `value`, `(<x ⊢ value>)`, which says nothing about its
  subject: allowed, for a refinement that decides across kinds, but warned of, a narrower domain
  saying more. ([d42fa2c])
- `duration`, a built-in refinement of `string`: the strings in `xsd:duration` form that are
  magnitudes, `"P19D"`, `"PT3H"`. ([6520853])
- The four shifts of a date, `shift/forward`, `shift/backward`, `shift/forward-through` and
  `shift/backward-through`, the last two to the end, or the start, of the duration's largest
  unit; `duration/add`, which adds durations part by part; and `date/before` and `date/after`,
  which compare dates. ([221bc7f])

### Changed
- A duration is a string, `(days 19)` writing `"P19D"`, so it is data and may be written, where
  it was a value of its own with no JSON form. `(+ (days 1) (days 2))` joins them, `"P1DP2D"`:
  durations are added with `duration/add`. A duration is now in `string`, so
  `<(days 1) ∈ string>` is `true`. ([a79bc97])
- **Breaking**: a unit's amount is a whole number but for seconds, `(days 1.5)` being an error
  where it was floored to a day. ([a79bc97])
- **Breaking**: `thru` is read as a shift through, `(+ d (thru (days 1)))` as
  `(shift/forward-through d (days 1))`: a date not at midnight now goes on to the end of the
  day, where 23:59:59 was added to it, and `(- d (thru (days 1)))` goes back to the start of the
  day before, where it ended a second after midnight two days back. `(- d (thru (months 1)))`
  goes back to the start of the month before, where it went to that month's end, and a negative
  amount in a `thru`, `(thru (months -1))`, is refused. ([a79bc97])
- A value outside a signature's requirement or an assertion is `TYP0002`, Refinement Failed,
  which names what was required and what was given on lines of their own, the role the value
  was required in, `the 1st argument of describe`, who is blamed, the caller for an argument and
  the function for its result, and the trail down to the part that failed, `element 2`, then
  `key _label`. A built-in's own operand check stays `TYP0001`. ([73d5779])

- `∈` answers `false` for a value outside a defined refinement's domain,
  `<"a" ∈ titled>` where `titled` takes a record, which was an error. Such a value asserted,
  `<"a" ⊢ titled>`, is reported at the value, where it was at the refinement's name.
  ([44b6293])

### Deprecated
- `+` and `-` of a date and a duration, `(+ d (days 1))`; the two-argument `shift`, whose
  duration's sign said its direction; and `thru`: each still works, warned of with what
  replaces it (`WRN0001`), until they are errors. ([a79bc97])

### Fixed
- A value failing a refinement is named with its article, `an array`, where it was `a array`
  (gap 59). ([73d5779])
- A refinement that breaks inside its body, an assertion there failing, is that error under `∈`
  and inside a union, where it was read as the value outside the refinement (gap 50).
  ([44b6293])
- `(∈ p)` written anywhere but a case branch's head says so, where it was an unbound `%in`
  (gap 57). ([44b6293])

## [0.7.0.1] - 2026-11-23

### Fixed
- A diagnostic in no file, such as one about the argument `-t ouro-mode`, a vendored folder or
  an unreadable file, names where it is, `│-t ouro-mode│`, where it was framed as line 1 of an
  empty file with a caret under nothing (gap 58). ([ec69b48])

## [0.7.0.0] - 2026-11-23

Types are written as sets. A refinement is a set of values, built in or defined in Ouro, and is
written by its name: `⊢` asserts that a value is in one, and `∈` asks. The old spellings still
work, each with a warning that names what replaces it, until 0.8.0.0.

### Added
- `⊢` (also `assert` or `|-`) asserts that a value is in a refinement, passing it on unchanged
  or stopping with a type error; `∈` (also `in`) asks, answering `true` or `false`. Each is
  written prefix, `(⊢ x string)`, or infix, `<x ⊢ string>`, and a `case` branch's head
  `(∈ p)` asks it of the case's target. ([c6d1213], [69e2c2e])
- Any form can be written infix between angle brackets, `<a op b>` being `(op a b)`, and a
  chain threads, `<x ⊢ record ⊢ titled>`. ([3529b6b])
- Signatures are written with binders, `(<id ⊢ uri> <label ⊢ string>)`, a pattern's too,
  `<(?a ?b) ⊢ array>`, and a return type after the name, `(define/procedure f ⊢ record (...)
  ...)`. A signature is kept with its function, and checked when it is called.
  ([764c698], [9a72541])
- Refinements defined in Ouro, with `define/refinement`: one typed parameter, a body that
  answers `true` or `false`, and a `doc` that a failure reports as the rule it broke,
  `titled: Has a label.` A refinement is asserted by its name, `<r ⊢ titled>`, in a signature
  as anywhere, and may go down into its value, so a tree is checked at every depth. One
  without a doc warns (`WRN0007`). ([cbbe699], [4f77773], [305b528], [ab52bac])
- Types combine as sets: `(∪ a b)`, `(∩ a b)`, `(∖ a b)`, `(array p)` for an array whose every
  element is in `p`, and `(record :k p ...)` for a record with at least these keys, each value
  in its type. A failure names the part that failed, `an array whose element 3 is string`, `a
  record without label`. `(record)`, with no keys, warns that it is every record (`WRN0008`).
  ([96dd471], [eba4e3e], [b518516], [386ce4a])
- `(make record ...)` and `(make array ...)` build a record or an array whatever the shape of
  what follows, and `(make record)` and `(make array)` are the empty ones: a record of only
  inlays can now be written (gap 14). ([4642487])
- `(shift date duration)` moves a date, back with a negative duration. ([70a95b1])
- `prose` writes long text as bar lines, each raw to the end of its line, joined into one
  string, a bar alone being a paragraph break. A triple-quoted string warns that it is three
  strings, and points to `prose` (`WRN0009`). ([9e4e75f], [0f86ded])
- `(document name expr)` declares a document, the output file, in place of `graph`.
  ([4636b37])

### Changed
- **Breaking:** comparisons are words: `<`, `>`, `<=` and `>=` are errors that name `lt`,
  `gt`, `leq` and `geq`, since `<` and `>` now write infix forms. ([de25bf6])
- **Breaking:** `make`, `assert` and `in` are read by their syntax, so a function cannot take
  their names (`SYN0008`). ([4642487], [c6d1213])
- `uri` and `date` are refinements of strings: an asserted value passes on as it was written,
  never converted, and a date is read where it is used, by `shift`. ([70a95b1])
- Messages name refinements as they are written, `Expected data to have the refinement
  number, got string instead.`, and their examples are in the current syntax.
  ([01996c7], [9a809e7])
- `std` and the fixtures are written in the current syntax. ([d77d37a])
- A build of one document says `1 document`. ([86c0c71])

### Deprecated
- The old spellings with a hash mark, a refinement before a value or a parameter or after a
  definition's name, the empty record and array, and `satisfies` before such a refinement,
  still work, each with a warning that names its replacement where it is written, `<x ⊢
  string>`, `⊢ string`, `(make record)`, `<x ∈ string>` (`WRN0001`). They are errors in
  0.8.0.0. ([50021e0], [c419ea6])
- `graph` still declares a document, with a warning that names `document` (`WRN0001`).
  ([4636b37])
- `ouro build -g` still chooses documents, left out of the help, with a warning that names
  `-t`, `--target`, which replaces it. ([4636b37], [c419ea6])
- The build setting `:graphs` still chooses documents, read when `:documents` is not given,
  with a warning that names `:documents` (`WRN0001`). ([4636b37], [60a3e94])

### Removed
- **Breaking:** `(list a b)` is an error that names `array`, as 0.6.2.0 warned (gap 55).
  ([6e7bba8])

## [0.6.2.0] - 2026-11-17

### Added
- `(array a b)` builds an Array, as `(list a b)` did: the value is an Array everywhere else,
  in `#array`, in messages and in JSON (gap 55). `std` builds its arrays with it. ([74c4e09])

### Changed
- A graph compiles in about a fifth less time, allocation and memory: a hoard of 2000 coins
  takes 0.59 s where it took 0.76 s, measured together, and its peak memory is 100 MB where
  it was 125 MB. The JSON writer no longer holds its whole output as work left to do, and
  writes a string a run of characters at a time. ([e59379f], [e5502f9], [fb96aed])

### Deprecated
- `(list a b)` still builds an Array, with a warning that names `array`, `'list' is now called
  'array'` (`WRN0001`). It will be an error in 0.7 (gap 55). ([74c4e09])

### Removed
- The warning `WRN0000`, that a string after `#record-empty` or `#array-empty` would be
  discarded: it never was. In an array the string is an element, and in a record a loose value
  is an error already. Its code is not reused (gap 41). ([c197912])

### Fixed
- Set operations (`union`, `intersect`, `setminus`, `subset`, `distinct`, `unions`,
  `intersections`, `image` and `adjoin`) take time near linear in their arrays' length, not
  near its square: the union of 2000 records with themselves takes 0.52 s, where it took
  4.4 s (gap 56). ([8b2a239])
- `ouro validate` checks a TimeSpan's dates: `begin_of_the_begin`, `end_of_the_begin`,
  `begin_of_the_end` and `end_of_the_end` must each be a date, where a value that was not one
  was written back as a string, and the middle two were never read as dates (gap 54).
  ([fee0e02])
- Diagnostics are coloured only when stderr is a terminal and `NO_COLOR` is not set, so a log,
  a pipe or a CI report holds plain text, without escape codes (gap 37). ([1867050])
- `ouro validate` reports invalid JSON on stderr, as `build` reports its diagnostics, so
  `ouro validate in.json > out.json` never writes an error as the JSON (gap 38). ([18551ae])
- A string that is never closed is reported at its opening quote, `This string is never
  closed`, where the error was at the end of the file, far from its cause (gap 23).
  ([5d05989])
- `ouro validate` reads JSON's escapes in strings: `\u00e9` is `é`, a surrogate pair one
  character, and `\/` a slash. Haskell's escapes, such as `\x41`, a lone surrogate and a raw
  control character are errors, as JSON has them (gap 21). ([cb6ce34])
- `ouro build` writes all or nothing: every graph is staged first, and moved into place only
  when all are, so a graph that cannot be written, such as one whose folder is a file, leaves
  none written and ends in `Build Failed`, where the graphs before it were written and the
  build ended in a Haskell exception (gap 35). ([784d109])

## [0.6.1.0] - 2026-11-17

### Added
- A `define/procedure` of no parameters warns (`WRN0006`) and suggests `define/constant`: a
  function of no parameters is a constant, worked out once per graph. ([60c1d69])
- `aat/language/iso` and `aat/currency/iso`: each language and currency with its ISO code as
  its notation, ISO 639 and ISO 4217, as Linked Art's examples mostly write them.
  `(import aat/language/iso)` gives `iso/english`, written `en`. Both are qualified `iso`, so
  a module using both imports one under another name: `(import aat/currency/iso as
  currency-iso)`. ([34eb2df], [170007b])
- Ten `aat` modules of the terms Linked Art's examples use: `activity-type`, `gender`,
  `part-type`, `price-type`, `provenance-type`, `right-type`, `role-type`, `style`,
  `technique` and `visual-type`. ([e1637aa], [170007b], [8681536], [f8e9c5b], [ca4ae1d],
  [80a3525], [28b1562])
- The terms Linked Art's examples use beyond its recommended list, in the modules that already
  existed: object types such as `exhibition-catalog` and `page`, and terms of the dimension,
  group, identifier, name, place, set and statement types, units, currencies and materials.
  Each says so in its documentation: "From Linked Art's examples, not its recommended list."
  ([e1637aa])
- `base/core` is exported: the constructor of the `id`, `type` and `_label` that every node
  with an id begins with. ([d737e5c])
- `std/object` has the units `day-unit`, `pixels` and `kilobytes`. ([e1637aa])

### Fixed
- `aat`'s material and unit labels match Linked Art's recommended list, which `aat` is
  generated from: they were capitalised, and are written as the list and Linked Art's examples
  write them, lower-case. `material/oil-paint` is labelled `"oil"`, where it was `"Oil"`, and
  `unit/centimeters` `"centimeters"`. A graph that uses them writes the corrected labels.
  ([d70655d])
- `ouro validate` without `-o` writes the JSON to stdout, and nothing else, so it can be piped;
  it no longer writes over its input (gap 13). ([6f09853])
- A `[` or `]` is an error that says an array is written in parentheses, `(1 2 3)`. The bracket
  syntax parsed, but meant nothing (gap 13). ([6f09853])
- A graph of many records compiles in time near linear in their number, not near its square:
  a hoard of 2000 coins takes 0.76 s, where it took 7.7 s (gap 52). ([194bf69])
- `insert` and `replace-at` reject a fractional index, as `get` does, where they rounded it
  down without a word: `(insert (1 2) 1.5 "x")` is an error (gap 39). ([69ced62])
- A form a file's top level cannot hold is named as it is written, `'defun' cannot begin a
  form at the top level of a file`, with what a top level may hold, where the message named
  Ouro's own Haskell, `Invalid top-level keyword: Symbol "defun"` (gap 46). ([037edac])
- A `#uri` is written as it was written: `"https://a.org/"` keeps its slash, and
  `"https://a.org/x//y"` its empty segment, in the output and in `ouro validate`'s
  (gaps 17, 22). ([0e55fc3])
- A `#date`'s year has at least four digits, as ISO 8601 and `xsd:dateTime` require: a year
  before 1000 is written with its leading zeros, `0079-08-24T12:00:00Z`, and a shorter year,
  `"81-01-01T00:00:00Z"`, is not a date (gaps 24, 53). ([0e55fc3])
- A graph built must have a name that is a file name on every system (`BLD0019`), and two graphs
  of a module cannot be named apart only by case (`BLD0020`), since either would be lost or
  written over on Windows or macOS; `ex:g` was written to a hidden stream (gap 34). ([773a992])

## [0.6.0.0] - 2026-11-15

### Changed
- **Breaking:** `define/procedure`, `define/property` and `define/constant` replace `defn`,
  `defn/property` and `defn/const`. A `/` always means a variant of what comes before it. The
  old words, and a bare `define`, are errors that name their replacement. ([03d7e99])
- **Breaking:** every form takes its subject first, so `->` threads through all of them:
  `(map xs f)`, `(filter xs f)`, `(forall xs f)`, `(exists xs f)`, `(omits xs f)`,
  `(insert coll i x)`, `(replace-at coll i x)` and `(get-or record default key ...)`. ([8cd535e])
- **Breaking:** `satisfies` asks its question value first, `(satisfies x #p)`, so it never looks
  like the assertion `#p x`. As the head of a `case` branch, `(satisfies #p)` is an ordinary
  guard, with the target put first. ([8cd535e])
- **Breaking:** every built-in takes a fixed number of arguments, and many values are an Array.
  Arithmetic and comparisons take two operands; `(+ 1 2 3)` and `(< a b c)` are arity errors
  whose hint is the fold or `all`. `and`, `or`, `union`, `intersect` and `setminus` take two. ([bea690a])
- **Breaking:** `min` and `max` take one Array of Numbers. ([aaeb9bd])
- A call of a built-in with the wrong number of arguments is reported where it is written,
  even in a function nothing calls, as a call of a defined function already was. ([db079b8])
- **Breaking:** Ouro has no null. The word is an error where it is written, and a context
  cannot clear another or set anything to null. ([5a22957])
- A function of no parameters is evaluated once per graph. ([0b7120c])
- A property tag is any name, qualified or not; until properties are checked, one is an
  unknown property. ([e53a1ad])
- Recursion that goes down into a value is allowed, checked by size-change termination; the
  evaluator runs a call the analysis accepted. ([c67f5ea], [e36ea9e])
- The static analysis checks names, the arity of calls of known functions, and recursion
  wherever they are written, called or not. ([bf1c90d], [7207d0b], [0b3d932])
- Special forms are bindings, as in Scheme: a binding of a form's name shadows the form, and
  Canon's own forms use heads no source can write. `define` and `defun` are ordinary names.
  ([3d956b9], [2c00794])

### Added
- `fold`, a left fold: `(fold (1 2 3) 0 +)` is `6`. ([bea690a])
- `all` and `any`, the n-ary `and` and `or` over an Array of Booleans, also written `⋀` and
  `⋁`. Over an Array written in place they stop at the element that decides. ([bea690a])
- String built-ins: `to-string`, `split`, `join`, `upper-case`, `lower-case`, `trim`,
  `starts-with`, `ends-with`, `slice`, `pad-start` and `replace-all`, each taking its String
  first. ([7d06946])
- Ranges, `(1..5)` and `(2 4 .. 10)`, as in Haskell, and `zip`, which pairs two Arrays of one
  length. ([bc6a009])
- The README shows how to build a String of many pieces with `->`. ([834261a])

### Fixed
- A whole number is written whole, and any other in plain decimal, as JavaScript writes
  numbers, not in scientific notation (gap 48). ([7d06946])
- A `define/constant` or `define/property` written in an expression is reported as a local
  definition, as a `define/procedure` is (gap 49). ([abd6f0b])
- A name that only begins with `true`, `false` or `null` is read as a name (gap 47). ([176a723])
- A failed module is reported once, however many modules import it (gap 40). ([6adb240])
- The names of removed forms are free as keys and bindings (gap 42). ([b09d13c])

## [0.5.0.0] - 2026-11-07

### Added
- Functions: `defn`, `fn` (also `λ`) and `let`, with typed parameters and return types, `doc`
  strings, destructuring parameters, and placeholders, `(+ ? 1)`.
  ([fe5b5b7], [5b4e959], [6c28a7a], [4e794d6], [cfba031])
- `map`, `with`, `->` and `adjoin`, the dual of `with`. ([e950f0c], [fdcbd53], [963372f])
- Quantifiers and filters: `exists`, `forall`, `omits`, `filter`, `contains`, `distinct`,
  `has`, `get-or` and `not`. ([0dabd87], [f3a5911])
- Sets: `union`, `intersect`, `setminus`, `subset`, `unions` and `intersections`, and the
  symbols of logic and sets, with `=` and `/=`. ([31f4612])
- `case` conditions: `when`, comparison guards and `satisfies` (`⊨`). ([53ffd3c], [a9e990e])
- Paths: `image` reads a path as a set, and indexes are written in a path. ([4fa290e], [35c85c2])
- `len`. ([03f3479])
- Imports and exports, with modules read from disk and each error shown in its own file.
  ([b3a0631], [9590273])
- `std`, Linked Art's patterns as bundled modules: `std/base`, `std/vocab`, `std/time`,
  `std/object`, `std/actor`, `std/provenance`, `std/exhibition` and `std/digital`.
  ([3e5cabc], [dd79750], [331a6b3])
- `aat`, Linked Art's recommended terms, generated from its list. ([a92e8e5])
- `ouro build`: a folder is a project, with an optional `package.ouro`, vendored libraries in
  `vendor/`, and `-g` or `:graphs` to choose the graphs. ([5c06dd6], [54a6a6e], [dbfbe0d],
  [f12a5f1])
- Warnings for a function that replaces a built-in, and for a name not in kebab-case.
  ([fc10b69], [6682173])
- Every error code's message is pinned by a golden file. ([104ffff])

### Changed
- **Breaking:** scoping is lexical, as in Scheme, with memoised promises; quoting is removed.
  ([f72bc72], [712b962])
- **Breaking:** `defun` is `defn`, and functions are called without a `!`. ([fe5b5b7], [fe27307])
- **Breaking:** a local binding is written `$name` in a `let`. ([63279df])
- **Breaking:** an attribute pair is written `:key value`, and `attr` and `nth` are removed: a
  key is never computed, and an index is written in `get`'s path. ([7511251], [0f55e2b])
- **Breaking:** the connectives and quantifiers are `and`, `or`, `exists` and `forall`.
  ([f3a5911])
- **Breaking:** built-in properties are written in full: `#string`, `#number`, `#boolean`,
  `#record`, `#array`, `#function`, `#record-empty` and `#array-empty`. ([983fcfd])
- **Breaking:** `ouro compile` is removed; `ouro build` builds a project. ([f12a5f1])
- **Breaking:** `inlay` overrides attributes. ([24f5ea4])
- A function of no parameters, named, is its value. ([5941eec])
- A key always has a value, and a compact IRI is one key. ([4e263a2])
- The compiler's errors are collected with `ValidateT`. ([d85706c])

### Fixed
- Source and messages are read and written as UTF-8 on Windows. ([173e95e])
- Strings are escaped in the output. ([94cc827])
- Shifting by months clips to the end of a shorter month. ([2a3dc94])
- A variadic operation under a built-in property is desugared. ([8e9c445])
- A binding never sees itself. ([e8a90cb])
- `@context` is written as JSON-LD writes it. ([facb4df])

## [0.0.0.1] - 2026-05-27

### Added
- The first Ouro: a Lisp that compiles to JSON-LD, with primitives, typed URIs and dates,
  records and arrays, serialisation to JSON, and a command line. ([45edabc], [9e10f0e],
  [0fabbf6], [4ef6457], [4db16ac])

[Unreleased]: https://github.com/protocol-oberon/ouro/compare/v0.10.0.0...HEAD
[0.10.0.0]: https://github.com/protocol-oberon/ouro/compare/v0.9.0.0...v0.10.0.0
[0.9.0.0]: https://github.com/protocol-oberon/ouro/compare/v0.8.0.1...v0.9.0.0
[0.8.0.1]: https://github.com/protocol-oberon/ouro/compare/v0.8.0.0...v0.8.0.1
[0.8.0.0]: https://github.com/protocol-oberon/ouro/compare/v0.7.0.1...v0.8.0.0
[0.7.0.1]: https://github.com/protocol-oberon/ouro/compare/v0.7.0.0...v0.7.0.1
[0.7.0.0]: https://github.com/protocol-oberon/ouro/compare/v0.6.2.0...v0.7.0.0
[0.6.2.0]: https://github.com/protocol-oberon/ouro/compare/v0.6.1.0...v0.6.2.0
[0.6.1.0]: https://github.com/protocol-oberon/ouro/compare/v0.6.0.0...v0.6.1.0
[0.6.0.0]: https://github.com/protocol-oberon/ouro/compare/v0.5.0.0...v0.6.0.0
[0.5.0.0]: https://github.com/protocol-oberon/ouro/compare/v0.0.0.1...v0.5.0.0
[0.0.0.1]: https://github.com/protocol-oberon/ouro/releases/tag/v0.0.0.1
[6a5b375]: https://github.com/protocol-oberon/ouro/commit/6a5b375
[0c12d5c]: https://github.com/protocol-oberon/ouro/commit/0c12d5c
[1ac359e]: https://github.com/protocol-oberon/ouro/commit/1ac359e
[e85c452]: https://github.com/protocol-oberon/ouro/commit/e85c452
[cbfdfdf]: https://github.com/protocol-oberon/ouro/commit/cbfdfdf
[86ae375]: https://github.com/protocol-oberon/ouro/commit/86ae375
[c03ff57]: https://github.com/protocol-oberon/ouro/commit/c03ff57
[6473993]: https://github.com/protocol-oberon/ouro/commit/6473993
[ab41544]: https://github.com/protocol-oberon/ouro/commit/ab41544
[75f0b32]: https://github.com/protocol-oberon/ouro/commit/75f0b32
[6268f63]: https://github.com/protocol-oberon/ouro/commit/6268f63
[36a39a2]: https://github.com/protocol-oberon/ouro/commit/36a39a2
[a2a36d0]: https://github.com/protocol-oberon/ouro/commit/a2a36d0
[d343e8f]: https://github.com/protocol-oberon/ouro/commit/d343e8f
[4e6fa6e]: https://github.com/protocol-oberon/ouro/commit/4e6fa6e
[ef85e0e]: https://github.com/protocol-oberon/ouro/commit/ef85e0e
[8dbb3ac]: https://github.com/protocol-oberon/ouro/commit/8dbb3ac
[df8c0ce]: https://github.com/protocol-oberon/ouro/commit/df8c0ce
[5a85c26]: https://github.com/protocol-oberon/ouro/commit/5a85c26
[e9a453c]: https://github.com/protocol-oberon/ouro/commit/e9a453c
[3772ae9]: https://github.com/protocol-oberon/ouro/commit/3772ae9
[033fa0c]: https://github.com/protocol-oberon/ouro/commit/033fa0c
[d26c110]: https://github.com/protocol-oberon/ouro/commit/d26c110
[0d84fe3]: https://github.com/protocol-oberon/ouro/commit/0d84fe3
[6ee4bc4]: https://github.com/protocol-oberon/ouro/commit/6ee4bc4
[0f16c6d]: https://github.com/protocol-oberon/ouro/commit/0f16c6d
[d7d7b07]: https://github.com/protocol-oberon/ouro/commit/d7d7b07
[68b90c3]: https://github.com/protocol-oberon/ouro/commit/68b90c3
[1376b40]: https://github.com/protocol-oberon/ouro/commit/1376b40
[5b4bc73]: https://github.com/protocol-oberon/ouro/commit/5b4bc73
[cc6b8b0]: https://github.com/protocol-oberon/ouro/commit/cc6b8b0
[e4995a5]: https://github.com/protocol-oberon/ouro/commit/e4995a5
[f12d69b]: https://github.com/protocol-oberon/ouro/commit/f12d69b
[4eec88d]: https://github.com/protocol-oberon/ouro/commit/4eec88d
[d4190f2]: https://github.com/protocol-oberon/ouro/commit/d4190f2
[bfef077]: https://github.com/protocol-oberon/ouro/commit/bfef077
[9b76a6f]: https://github.com/protocol-oberon/ouro/commit/9b76a6f
[baaf300]: https://github.com/protocol-oberon/ouro/commit/baaf300
[b9a8a37]: https://github.com/protocol-oberon/ouro/commit/b9a8a37
[e6ef5a3]: https://github.com/protocol-oberon/ouro/commit/e6ef5a3
[7893c4d]: https://github.com/protocol-oberon/ouro/commit/7893c4d
[f45fc37]: https://github.com/protocol-oberon/ouro/commit/f45fc37
[c0293b9]: https://github.com/protocol-oberon/ouro/commit/c0293b9
[573f6fc]: https://github.com/protocol-oberon/ouro/commit/573f6fc
[5219830]: https://github.com/protocol-oberon/ouro/commit/5219830
[328feb0]: https://github.com/protocol-oberon/ouro/commit/328feb0
[7b1b0f4]: https://github.com/protocol-oberon/ouro/commit/7b1b0f4
[2d494fe]: https://github.com/protocol-oberon/ouro/commit/2d494fe
[27c5b54]: https://github.com/protocol-oberon/ouro/commit/27c5b54
[d79577d]: https://github.com/protocol-oberon/ouro/commit/d79577d
[2882e1b]: https://github.com/protocol-oberon/ouro/commit/2882e1b
[2cc8394]: https://github.com/protocol-oberon/ouro/commit/2cc8394
[79d27f6]: https://github.com/protocol-oberon/ouro/commit/79d27f6
[c4c96d2]: https://github.com/protocol-oberon/ouro/commit/c4c96d2
[74c18c3]: https://github.com/protocol-oberon/ouro/commit/74c18c3
[2721a96]: https://github.com/protocol-oberon/ouro/commit/2721a96
[dda144f]: https://github.com/protocol-oberon/ouro/commit/dda144f
[7f9ac94]: https://github.com/protocol-oberon/ouro/commit/7f9ac94
[0c751cf]: https://github.com/protocol-oberon/ouro/commit/0c751cf
[d006402]: https://github.com/protocol-oberon/ouro/commit/d006402
[c35a641]: https://github.com/protocol-oberon/ouro/commit/c35a641
[ab40cd2]: https://github.com/protocol-oberon/ouro/commit/ab40cd2
[1812c68]: https://github.com/protocol-oberon/ouro/commit/1812c68
[3a8a3a8]: https://github.com/protocol-oberon/ouro/commit/3a8a3a8
[28a302c]: https://github.com/protocol-oberon/ouro/commit/28a302c
[16d5f6f]: https://github.com/protocol-oberon/ouro/commit/16d5f6f
[67953f2]: https://github.com/protocol-oberon/ouro/commit/67953f2
[42bbfbf]: https://github.com/protocol-oberon/ouro/commit/42bbfbf
[3315444]: https://github.com/protocol-oberon/ouro/commit/3315444
[76191ff]: https://github.com/protocol-oberon/ouro/commit/76191ff
[f82e535]: https://github.com/protocol-oberon/ouro/commit/f82e535
[3f3b360]: https://github.com/protocol-oberon/ouro/commit/3f3b360
[231532f]: https://github.com/protocol-oberon/ouro/commit/231532f
[ec7c99f]: https://github.com/protocol-oberon/ouro/commit/ec7c99f
[f3efb3d]: https://github.com/protocol-oberon/ouro/commit/f3efb3d
[2a9f50f]: https://github.com/protocol-oberon/ouro/commit/2a9f50f
[7f9203c]: https://github.com/protocol-oberon/ouro/commit/7f9203c
[c61d5cb]: https://github.com/protocol-oberon/ouro/commit/c61d5cb
[105aafb]: https://github.com/protocol-oberon/ouro/commit/105aafb
[0741009]: https://github.com/protocol-oberon/ouro/commit/0741009
[e17b83a]: https://github.com/protocol-oberon/ouro/commit/e17b83a
[54465c0]: https://github.com/protocol-oberon/ouro/commit/54465c0
[80795a2]: https://github.com/protocol-oberon/ouro/commit/80795a2
[411e61f]: https://github.com/protocol-oberon/ouro/commit/411e61f
[329ae2b]: https://github.com/protocol-oberon/ouro/commit/329ae2b
[a5adde1]: https://github.com/protocol-oberon/ouro/commit/a5adde1
[2bb6328]: https://github.com/protocol-oberon/ouro/commit/2bb6328
[bb03bf1]: https://github.com/protocol-oberon/ouro/commit/bb03bf1
[029ebc8]: https://github.com/protocol-oberon/ouro/commit/029ebc8
[3506faa]: https://github.com/protocol-oberon/ouro/commit/3506faa
[fcae0e7]: https://github.com/protocol-oberon/ouro/commit/fcae0e7
[c69f1e2]: https://github.com/protocol-oberon/ouro/commit/c69f1e2
[83c3b7d]: https://github.com/protocol-oberon/ouro/commit/83c3b7d
[6945158]: https://github.com/protocol-oberon/ouro/commit/6945158
[9ec680a]: https://github.com/protocol-oberon/ouro/commit/9ec680a
[cdc58ae]: https://github.com/protocol-oberon/ouro/commit/cdc58ae
[cb16d7d]: https://github.com/protocol-oberon/ouro/commit/cb16d7d
[9a73436]: https://github.com/protocol-oberon/ouro/commit/9a73436
[3b04aaa]: https://github.com/protocol-oberon/ouro/commit/3b04aaa
[910f32b]: https://github.com/protocol-oberon/ouro/commit/910f32b
[c76e6eb]: https://github.com/protocol-oberon/ouro/commit/c76e6eb
[dc4fff1]: https://github.com/protocol-oberon/ouro/commit/dc4fff1
[a1719d9]: https://github.com/protocol-oberon/ouro/commit/a1719d9
[2102c49]: https://github.com/protocol-oberon/ouro/commit/2102c49
[fa26158]: https://github.com/protocol-oberon/ouro/commit/fa26158
[32484e6]: https://github.com/protocol-oberon/ouro/commit/32484e6
[0b41beb]: https://github.com/protocol-oberon/ouro/commit/0b41beb
[93955b4]: https://github.com/protocol-oberon/ouro/commit/93955b4
[a50e9d7]: https://github.com/protocol-oberon/ouro/commit/a50e9d7
[7f60776]: https://github.com/protocol-oberon/ouro/commit/7f60776
[ebbaea9]: https://github.com/protocol-oberon/ouro/commit/ebbaea9
[685faed]: https://github.com/protocol-oberon/ouro/commit/685faed
[91c701b]: https://github.com/protocol-oberon/ouro/commit/91c701b
[df2ff04]: https://github.com/protocol-oberon/ouro/commit/df2ff04
[b6ee289]: https://github.com/protocol-oberon/ouro/commit/b6ee289
[b11ea66]: https://github.com/protocol-oberon/ouro/commit/b11ea66
[8bb5951]: https://github.com/protocol-oberon/ouro/commit/8bb5951
[3493b0e]: https://github.com/protocol-oberon/ouro/commit/3493b0e
[26da17c]: https://github.com/protocol-oberon/ouro/commit/26da17c
[2ce42e1]: https://github.com/protocol-oberon/ouro/commit/2ce42e1
[ccab268]: https://github.com/protocol-oberon/ouro/commit/ccab268
[953012f]: https://github.com/protocol-oberon/ouro/commit/953012f
[fcd8cac]: https://github.com/protocol-oberon/ouro/commit/fcd8cac
[df227d4]: https://github.com/protocol-oberon/ouro/commit/df227d4
[ab4bab5]: https://github.com/protocol-oberon/ouro/commit/ab4bab5
[1c9acdb]: https://github.com/protocol-oberon/ouro/commit/1c9acdb
[f576862]: https://github.com/protocol-oberon/ouro/commit/f576862
[e05a07c]: https://github.com/protocol-oberon/ouro/commit/e05a07c
[a80af68]: https://github.com/protocol-oberon/ouro/commit/a80af68
[fbf7a49]: https://github.com/protocol-oberon/ouro/commit/fbf7a49
[76fbf31]: https://github.com/protocol-oberon/ouro/commit/76fbf31
[4ac400f]: https://github.com/protocol-oberon/ouro/commit/4ac400f
[a6c2284]: https://github.com/protocol-oberon/ouro/commit/a6c2284
[a3a1d43]: https://github.com/protocol-oberon/ouro/commit/a3a1d43
[9e311b4]: https://github.com/protocol-oberon/ouro/commit/9e311b4
[a983fe8]: https://github.com/protocol-oberon/ouro/commit/a983fe8
[a494160]: https://github.com/protocol-oberon/ouro/commit/a494160
[e5a45c4]: https://github.com/protocol-oberon/ouro/commit/e5a45c4
[9601a58]: https://github.com/protocol-oberon/ouro/commit/9601a58
[377caed]: https://github.com/protocol-oberon/ouro/commit/377caed
[ed8c1ea]: https://github.com/protocol-oberon/ouro/commit/ed8c1ea
[60e8ea6]: https://github.com/protocol-oberon/ouro/commit/60e8ea6
[b422428]: https://github.com/protocol-oberon/ouro/commit/b422428
[d67f0d2]: https://github.com/protocol-oberon/ouro/commit/d67f0d2
[b2662d9]: https://github.com/protocol-oberon/ouro/commit/b2662d9
[96f5e1f]: https://github.com/protocol-oberon/ouro/commit/96f5e1f
[23f1f39]: https://github.com/protocol-oberon/ouro/commit/23f1f39
[84b9d71]: https://github.com/protocol-oberon/ouro/commit/84b9d71
[36d5983]: https://github.com/protocol-oberon/ouro/commit/36d5983
[fc19839]: https://github.com/protocol-oberon/ouro/commit/fc19839
[57d9dad]: https://github.com/protocol-oberon/ouro/commit/57d9dad
[cd81fb9]: https://github.com/protocol-oberon/ouro/commit/cd81fb9
[af735aa]: https://github.com/protocol-oberon/ouro/commit/af735aa
[af26b86]: https://github.com/protocol-oberon/ouro/commit/af26b86
[deb2143]: https://github.com/protocol-oberon/ouro/commit/deb2143
[dc76772]: https://github.com/protocol-oberon/ouro/commit/dc76772
[14532bd]: https://github.com/protocol-oberon/ouro/commit/14532bd
[bf2219f]: https://github.com/protocol-oberon/ouro/commit/bf2219f
[66e222a]: https://github.com/protocol-oberon/ouro/commit/66e222a
[b068ebd]: https://github.com/protocol-oberon/ouro/commit/b068ebd
[38f16b8]: https://github.com/protocol-oberon/ouro/commit/38f16b8
[2512884]: https://github.com/protocol-oberon/ouro/commit/2512884
[d1e21e3]: https://github.com/protocol-oberon/ouro/commit/d1e21e3
[eb1d121]: https://github.com/protocol-oberon/ouro/commit/eb1d121
[0ac60ac]: https://github.com/protocol-oberon/ouro/commit/0ac60ac
[1b0e653]: https://github.com/protocol-oberon/ouro/commit/1b0e653
[8c4c908]: https://github.com/protocol-oberon/ouro/commit/8c4c908
[320c68b]: https://github.com/protocol-oberon/ouro/commit/320c68b
[6d50a66]: https://github.com/protocol-oberon/ouro/commit/6d50a66
[62b8c59]: https://github.com/protocol-oberon/ouro/commit/62b8c59
[ae4b7e3]: https://github.com/protocol-oberon/ouro/commit/ae4b7e3
[aa3754a]: https://github.com/protocol-oberon/ouro/commit/aa3754a
[486a432]: https://github.com/protocol-oberon/ouro/commit/486a432
[eb6bf96]: https://github.com/protocol-oberon/ouro/commit/eb6bf96
[1cd7e40]: https://github.com/protocol-oberon/ouro/commit/1cd7e40
[902052b]: https://github.com/protocol-oberon/ouro/commit/902052b
[e81f41b]: https://github.com/protocol-oberon/ouro/commit/e81f41b
[1c6d54c]: https://github.com/protocol-oberon/ouro/commit/1c6d54c
[6a2d1f3]: https://github.com/protocol-oberon/ouro/commit/6a2d1f3
[ab826db]: https://github.com/protocol-oberon/ouro/commit/ab826db
[3e2a314]: https://github.com/protocol-oberon/ouro/commit/3e2a314
[aaa5af3]: https://github.com/protocol-oberon/ouro/commit/aaa5af3
[8291eb5]: https://github.com/protocol-oberon/ouro/commit/8291eb5
[757eb7e]: https://github.com/protocol-oberon/ouro/commit/757eb7e
[69cbf0d]: https://github.com/protocol-oberon/ouro/commit/69cbf0d
[7566b71]: https://github.com/protocol-oberon/ouro/commit/7566b71
[636422c]: https://github.com/protocol-oberon/ouro/commit/636422c
[1502ba2]: https://github.com/protocol-oberon/ouro/commit/1502ba2
[3d090ba]: https://github.com/protocol-oberon/ouro/commit/3d090ba
[4dbb490]: https://github.com/protocol-oberon/ouro/commit/4dbb490
[2447b1a]: https://github.com/protocol-oberon/ouro/commit/2447b1a
[3d462cd]: https://github.com/protocol-oberon/ouro/commit/3d462cd
[c5c4fcd]: https://github.com/protocol-oberon/ouro/commit/c5c4fcd
[f5af7b2]: https://github.com/protocol-oberon/ouro/commit/f5af7b2
[402b157]: https://github.com/protocol-oberon/ouro/commit/402b157
[651d03d]: https://github.com/protocol-oberon/ouro/commit/651d03d
[04f1576]: https://github.com/protocol-oberon/ouro/commit/04f1576
[8b6f459]: https://github.com/protocol-oberon/ouro/commit/8b6f459
[b6b8350]: https://github.com/protocol-oberon/ouro/commit/b6b8350
[d42fa2c]: https://github.com/protocol-oberon/ouro/commit/d42fa2c
[6520853]: https://github.com/protocol-oberon/ouro/commit/6520853
[221bc7f]: https://github.com/protocol-oberon/ouro/commit/221bc7f
[a79bc97]: https://github.com/protocol-oberon/ouro/commit/a79bc97
[73d5779]: https://github.com/protocol-oberon/ouro/commit/73d5779
[44b6293]: https://github.com/protocol-oberon/ouro/commit/44b6293
[ec69b48]: https://github.com/protocol-oberon/ouro/commit/ec69b48
[c6d1213]: https://github.com/protocol-oberon/ouro/commit/c6d1213
[69e2c2e]: https://github.com/protocol-oberon/ouro/commit/69e2c2e
[3529b6b]: https://github.com/protocol-oberon/ouro/commit/3529b6b
[764c698]: https://github.com/protocol-oberon/ouro/commit/764c698
[9a72541]: https://github.com/protocol-oberon/ouro/commit/9a72541
[cbbe699]: https://github.com/protocol-oberon/ouro/commit/cbbe699
[4f77773]: https://github.com/protocol-oberon/ouro/commit/4f77773
[305b528]: https://github.com/protocol-oberon/ouro/commit/305b528
[ab52bac]: https://github.com/protocol-oberon/ouro/commit/ab52bac
[96dd471]: https://github.com/protocol-oberon/ouro/commit/96dd471
[eba4e3e]: https://github.com/protocol-oberon/ouro/commit/eba4e3e
[b518516]: https://github.com/protocol-oberon/ouro/commit/b518516
[386ce4a]: https://github.com/protocol-oberon/ouro/commit/386ce4a
[4642487]: https://github.com/protocol-oberon/ouro/commit/4642487
[70a95b1]: https://github.com/protocol-oberon/ouro/commit/70a95b1
[9e4e75f]: https://github.com/protocol-oberon/ouro/commit/9e4e75f
[0f86ded]: https://github.com/protocol-oberon/ouro/commit/0f86ded
[4636b37]: https://github.com/protocol-oberon/ouro/commit/4636b37
[de25bf6]: https://github.com/protocol-oberon/ouro/commit/de25bf6
[01996c7]: https://github.com/protocol-oberon/ouro/commit/01996c7
[9a809e7]: https://github.com/protocol-oberon/ouro/commit/9a809e7
[d77d37a]: https://github.com/protocol-oberon/ouro/commit/d77d37a
[86c0c71]: https://github.com/protocol-oberon/ouro/commit/86c0c71
[50021e0]: https://github.com/protocol-oberon/ouro/commit/50021e0
[c419ea6]: https://github.com/protocol-oberon/ouro/commit/c419ea6
[60a3e94]: https://github.com/protocol-oberon/ouro/commit/60a3e94
[6e7bba8]: https://github.com/protocol-oberon/ouro/commit/6e7bba8

[74c4e09]: https://github.com/protocol-oberon/ouro/commit/74c4e09
[e59379f]: https://github.com/protocol-oberon/ouro/commit/e59379f
[e5502f9]: https://github.com/protocol-oberon/ouro/commit/e5502f9
[fb96aed]: https://github.com/protocol-oberon/ouro/commit/fb96aed
[c197912]: https://github.com/protocol-oberon/ouro/commit/c197912
[8b2a239]: https://github.com/protocol-oberon/ouro/commit/8b2a239
[fee0e02]: https://github.com/protocol-oberon/ouro/commit/fee0e02
[1867050]: https://github.com/protocol-oberon/ouro/commit/1867050
[18551ae]: https://github.com/protocol-oberon/ouro/commit/18551ae
[5d05989]: https://github.com/protocol-oberon/ouro/commit/5d05989
[cb6ce34]: https://github.com/protocol-oberon/ouro/commit/cb6ce34
[784d109]: https://github.com/protocol-oberon/ouro/commit/784d109

[60c1d69]: https://github.com/protocol-oberon/ouro/commit/60c1d69
[34eb2df]: https://github.com/protocol-oberon/ouro/commit/34eb2df
[170007b]: https://github.com/protocol-oberon/ouro/commit/170007b
[e1637aa]: https://github.com/protocol-oberon/ouro/commit/e1637aa
[8681536]: https://github.com/protocol-oberon/ouro/commit/8681536
[f8e9c5b]: https://github.com/protocol-oberon/ouro/commit/f8e9c5b
[ca4ae1d]: https://github.com/protocol-oberon/ouro/commit/ca4ae1d
[80a3525]: https://github.com/protocol-oberon/ouro/commit/80a3525
[28b1562]: https://github.com/protocol-oberon/ouro/commit/28b1562
[d737e5c]: https://github.com/protocol-oberon/ouro/commit/d737e5c
[d70655d]: https://github.com/protocol-oberon/ouro/commit/d70655d
[6f09853]: https://github.com/protocol-oberon/ouro/commit/6f09853
[194bf69]: https://github.com/protocol-oberon/ouro/commit/194bf69
[69ced62]: https://github.com/protocol-oberon/ouro/commit/69ced62
[037edac]: https://github.com/protocol-oberon/ouro/commit/037edac
[0e55fc3]: https://github.com/protocol-oberon/ouro/commit/0e55fc3
[773a992]: https://github.com/protocol-oberon/ouro/commit/773a992

[03d7e99]: https://github.com/protocol-oberon/ouro/commit/03d7e99
[8cd535e]: https://github.com/protocol-oberon/ouro/commit/8cd535e
[bea690a]: https://github.com/protocol-oberon/ouro/commit/bea690a
[aaeb9bd]: https://github.com/protocol-oberon/ouro/commit/aaeb9bd
[db079b8]: https://github.com/protocol-oberon/ouro/commit/db079b8
[7d06946]: https://github.com/protocol-oberon/ouro/commit/7d06946
[bc6a009]: https://github.com/protocol-oberon/ouro/commit/bc6a009
[834261a]: https://github.com/protocol-oberon/ouro/commit/834261a
[abd6f0b]: https://github.com/protocol-oberon/ouro/commit/abd6f0b
[5a22957]: https://github.com/protocol-oberon/ouro/commit/5a22957
[0b7120c]: https://github.com/protocol-oberon/ouro/commit/0b7120c
[e53a1ad]: https://github.com/protocol-oberon/ouro/commit/e53a1ad
[c67f5ea]: https://github.com/protocol-oberon/ouro/commit/c67f5ea
[e36ea9e]: https://github.com/protocol-oberon/ouro/commit/e36ea9e
[bf1c90d]: https://github.com/protocol-oberon/ouro/commit/bf1c90d
[7207d0b]: https://github.com/protocol-oberon/ouro/commit/7207d0b
[0b3d932]: https://github.com/protocol-oberon/ouro/commit/0b3d932
[3d956b9]: https://github.com/protocol-oberon/ouro/commit/3d956b9
[2c00794]: https://github.com/protocol-oberon/ouro/commit/2c00794
[176a723]: https://github.com/protocol-oberon/ouro/commit/176a723
[6adb240]: https://github.com/protocol-oberon/ouro/commit/6adb240
[b09d13c]: https://github.com/protocol-oberon/ouro/commit/b09d13c
[fe5b5b7]: https://github.com/protocol-oberon/ouro/commit/fe5b5b7
[5b4e959]: https://github.com/protocol-oberon/ouro/commit/5b4e959
[6c28a7a]: https://github.com/protocol-oberon/ouro/commit/6c28a7a
[4e794d6]: https://github.com/protocol-oberon/ouro/commit/4e794d6
[cfba031]: https://github.com/protocol-oberon/ouro/commit/cfba031
[e950f0c]: https://github.com/protocol-oberon/ouro/commit/e950f0c
[fdcbd53]: https://github.com/protocol-oberon/ouro/commit/fdcbd53
[963372f]: https://github.com/protocol-oberon/ouro/commit/963372f
[0dabd87]: https://github.com/protocol-oberon/ouro/commit/0dabd87
[f3a5911]: https://github.com/protocol-oberon/ouro/commit/f3a5911
[31f4612]: https://github.com/protocol-oberon/ouro/commit/31f4612
[53ffd3c]: https://github.com/protocol-oberon/ouro/commit/53ffd3c
[a9e990e]: https://github.com/protocol-oberon/ouro/commit/a9e990e
[4fa290e]: https://github.com/protocol-oberon/ouro/commit/4fa290e
[35c85c2]: https://github.com/protocol-oberon/ouro/commit/35c85c2
[03f3479]: https://github.com/protocol-oberon/ouro/commit/03f3479
[b3a0631]: https://github.com/protocol-oberon/ouro/commit/b3a0631
[9590273]: https://github.com/protocol-oberon/ouro/commit/9590273
[3e5cabc]: https://github.com/protocol-oberon/ouro/commit/3e5cabc
[dd79750]: https://github.com/protocol-oberon/ouro/commit/dd79750
[331a6b3]: https://github.com/protocol-oberon/ouro/commit/331a6b3
[a92e8e5]: https://github.com/protocol-oberon/ouro/commit/a92e8e5
[5c06dd6]: https://github.com/protocol-oberon/ouro/commit/5c06dd6
[54a6a6e]: https://github.com/protocol-oberon/ouro/commit/54a6a6e
[dbfbe0d]: https://github.com/protocol-oberon/ouro/commit/dbfbe0d
[f12a5f1]: https://github.com/protocol-oberon/ouro/commit/f12a5f1
[fc10b69]: https://github.com/protocol-oberon/ouro/commit/fc10b69
[6682173]: https://github.com/protocol-oberon/ouro/commit/6682173
[104ffff]: https://github.com/protocol-oberon/ouro/commit/104ffff
[f72bc72]: https://github.com/protocol-oberon/ouro/commit/f72bc72
[712b962]: https://github.com/protocol-oberon/ouro/commit/712b962
[fe27307]: https://github.com/protocol-oberon/ouro/commit/fe27307
[63279df]: https://github.com/protocol-oberon/ouro/commit/63279df
[7511251]: https://github.com/protocol-oberon/ouro/commit/7511251
[0f55e2b]: https://github.com/protocol-oberon/ouro/commit/0f55e2b
[983fcfd]: https://github.com/protocol-oberon/ouro/commit/983fcfd
[24f5ea4]: https://github.com/protocol-oberon/ouro/commit/24f5ea4
[5941eec]: https://github.com/protocol-oberon/ouro/commit/5941eec
[4e263a2]: https://github.com/protocol-oberon/ouro/commit/4e263a2
[d85706c]: https://github.com/protocol-oberon/ouro/commit/d85706c
[173e95e]: https://github.com/protocol-oberon/ouro/commit/173e95e
[94cc827]: https://github.com/protocol-oberon/ouro/commit/94cc827
[2a3dc94]: https://github.com/protocol-oberon/ouro/commit/2a3dc94
[8e9c445]: https://github.com/protocol-oberon/ouro/commit/8e9c445
[e8a90cb]: https://github.com/protocol-oberon/ouro/commit/e8a90cb
[facb4df]: https://github.com/protocol-oberon/ouro/commit/facb4df
[45edabc]: https://github.com/protocol-oberon/ouro/commit/45edabc
[9e10f0e]: https://github.com/protocol-oberon/ouro/commit/9e10f0e
[0fabbf6]: https://github.com/protocol-oberon/ouro/commit/0fabbf6
[4ef6457]: https://github.com/protocol-oberon/ouro/commit/4ef6457
[4db16ac]: https://github.com/protocol-oberon/ouro/commit/4db16ac
