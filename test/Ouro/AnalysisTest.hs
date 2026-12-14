module Ouro.AnalysisTest
( calls
, descending
, names
, recursion
) where

import qualified Data.Map                     as Map
import           Data.Ouro.Lisp.Eval.Builtins (builtinRegistry, primitiveRegistry)
import           Data.Ouro.Lisp.Eval.Signatures (Signature (..), builtinArity, builtinSignatures)
import           Data.Ouro.Lisp.Eval.Prelude  (PreludeEntry (..), defaultPrelude, kernelNames, readPrelude)
import qualified Data.Text                    as T
import           Hedgehog
import           MLUtils                      (compilesToJSON, failsWith,
                                               failsWithout, importsFailAt,
                                               importsFailTimes)
import qualified Utils                        as Lisp


-- The static analysis checks every module as written, before anything is evaluated, so a
-- name is checked where it is written, whether or not that code is ever evaluated. Its scope
-- rules are the evaluator's: what compiles today still compiles.
names :: Group
names = Group "Static analysis: names are checked where they are written"
    [ ("an uncalled function's unbound name",     importsFailAt "SCP0000" ("inline-test", 1, 9) ["variableName = \"nope\""] []
                                                                "let f = nope\nlet g : Document =\n  r = 1\n")
    , ("a branch not taken",                      importsFailAt "SCP0000" ("inline-test", 4, 23) ["variableName = \"nope\""] []
                                                                "let g : Document =\n  r = 1\n        | Eq 1 = \"a\"\n        | otherwise = nope\n")
    , ("an uncalled fn's body",                   importsFailAt "SCP0000" ("inline-test", 3, 21) ["variableName = \"nope\""] []
                                                                "let g : Document =\n  r = 1\n  where f = fn x => nope\n")
    , ("a qualifier never imported",              importsFailAt "SCP0007" ("inline-test", 1, 9) ["people"] []
                                                                "let f = people/person\nlet g : Document =\n  r = 1\n")
    , ("a name its import does not export",       importsFailAt "SCP0008" ("inline-test", 2, 9) ["hidden"]
                                                                [("lib", "export ok\nlet ok = 1\nlet hidden = 2\n")]
                                                                "import lib\nlet f = lib/hidden\nlet g : Document =\n  r = 1\n")
    , ("an imported module's uncalled function",  importsFailAt "SCP0000" ("lib.ouro", 3, 14) ["variableName = \"nope\""]
                                                                [("lib", "export ok\nlet ok = 1\nlet broken = nope\n")]
                                                                "import lib\nlet g : Document =\n  r = lib/ok\n")
    , ("every unbound name is reported",          importsFailTimes 2 []
                                                                "let f = x\nlet h = y\nlet g : Document =\n  r = 1\n")
    , ("its errors end the compile",              failsWithout "TypeMismatch"
                                                                "let f = nope\nlet g : Document =\n  r = 1 + \"a\"\n")
    , ("a local name is suggested",               failsWith "Perhaps you meant: 'artist'"
                                                                "let g : Document =\n  r = artst\n  where artist = 1\n")

      -- The scope rules, as the evaluator has them
      -- A parameter's pattern is the Lisp's, going with it: ML matches in a case
    , ("a parameter's pattern binds its holes",   Lisp.compilesToJSON "(define/procedure f ((?a ?b)) a) (document g (:r 1))"
                                                                 "{\"r\": 1}")
    , ("a pattern's values cannot see the parameters", Lisp.importsFailAt "SCP0000" ("inline-test", 1, 28) ["variableName = \"x\""] []
                                                                "(define/procedure f (x (:k x)) 1) (document g (:r 1))")
    , ("a case pattern binds its holes",          compilesToJSON "let f x =\n  x\n    | [?a | ?b] = a\n    | otherwise = 0\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("an attribute pair never sees itself",     importsFailAt "SCP0000" ("inline-test", 2, 11) ["variableName = \"label\""] []
                                                                "let f =\n  label = label\nlet g : Document =\n  r = 1\n")
    , ("but sees the names around its record",    compilesToJSON "let f label =\n  label = label\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("nor its siblings",                        importsFailAt "SCP0000" ("inline-test", 2, 7) ["variableName = \"b\"", "is a key of a record around it"] []
                                                                "let f =\n  a = b\n  b = 1\nlet g : Document =\n  r = 1\n")
    , ("a let binding never sees itself",         importsFailAt "SCP0000" ("inline-test", 3, 13) ["variableName = \"x\""] []
                                                                "let f =\n  x\n  where x = x\nlet g : Document =\n  r = 1\n")
    , ("a path's keys are not names",             compilesToJSON "let f r = get r nope\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    ]


-- A call written with a function's name, of the module or exported by an import, has as many
-- arguments as the function has parameters, wherever it is written
calls :: Group
calls = Group "Static analysis: a call of a known function has its arity"
    [ ("an uncalled function's wrong arity",      importsFailAt "SCP0002" ("inline-test", 2, 9) ["nameOfFunc = \"f\"", "It is called (f x)."] []
                                                                "let f x = x\nlet h = f 1 2\nlet g : Document =\n  r = 1\n")
    , ("an imported function's, by its own name", importsFailAt "SCP0002" ("inline-test", 2, 9) ["nameOfFunc = \"f\"", "It is called (f x)."]
                                                                [("lib", "export f\nlet f x = x\n")]
                                                                "import lib\nlet h = lib/f 1 2\nlet g : Document =\n  r = 1\n")
    , ("in a branch not taken",                   failsWith "IncorrectArity"
                                                                "let f x = x\nlet g : Document =\n  r = 1\n        | Eq 1 = 1\n        | otherwise = f 1 2\n")
    , ("a constant called with an argument",      failsWith "IncorrectArity"
                                                                "let c = 1\nlet h = c 1\nlet g : Document =\n  r = 1\n")
    , ("a name bound around the call is its own", compilesToJSON "let f x = x\nlet g : Document =\n  r = f 1 2\n  where f = fn a b => a\n"
                                                                 "{\"r\": 1}")

      -- A built-in takes a fixed number of arguments, checked as a function's are
    , ("a built-in's wrong arity, uncalled",      importsFailAt "SCP0002" ("inline-test", 1, 9) ["nameOfFunc = \"(+)\"", "(+) takes two operands, a + b. For more, fold them: fold [a | b | c] start (+)."] []
                                                                "let h = (+) 1 2 3\nlet g : Document =\n  r = 1\n")
    , ("in a branch not taken",                   importsFailAt "SCP0002" ("inline-test", 4, 23) ["nameOfFunc = \"len\"", "len takes one Array or String: len xs."] []
                                                                "let g : Document =\n  r = 1\n        | Eq 1 = 1\n        | otherwise = len [ 1 ] [ 2 ]\n")
    , ("with the hint for many sets",             importsFailAt "SCP0002" ("inline-test", 1, 9) ["For more, unions takes one Array of them: unions [a | b | c]."] []
                                                                "let h = union [ 1 ] [ 2 ] [ 3 ]\nlet g : Document =\n  r = 1\n")
    , ("and in a guard, with the target",         importsFailAt "SCP0002" ("inline-test", 3, 11) ["nameOfFunc = \"lt\""] []
                                                                "let g : Document =\n  r = 5\n        | Lt 1 9 = \"a\"\n        | otherwise = \"b\"\n")
    , ("a binding of a built-in's name is its own", compilesToJSON "let g : Document =\n  r = len 1 2\n  where len = fn a b => a\n"
                                                                   "{\"r\": 1}")
    , ("and so is a function of the module",      compilesToJSON "let len a b = a\nlet g : Document =\n  r = len 1 2\n"
                                                                 "{\"r\": 1}")
    , ("every built-in Ouro can write has a signature", withTests 1 . property $
                                                      [ name | name <- Map.keys primitiveRegistry, not ("%" `T.isPrefixOf` name), not (Map.member name builtinSignatures) ] === [])
    , ("its arity, its parameters",                 withTests 1 . property $
                                                      [ name | (name, s) <- Map.toList builtinSignatures, Map.lookup name builtinArity /= Just (length (signatureParams s), signatureHint s) ] === [])

      -- The prelude: what is in scope without an import, read by the evaluator, the analysis and
      -- the linter alike: ouro/prelude's re-exports and the compiler's own names, every built-in
      -- in scope as before it was a file, each with its arity
    , ("the prelude holds every built-in",          withTests 1 . property $
                                                      Map.keys defaultPrelude === Map.keys builtinRegistry)
    , ("and every signature belongs to one of them", withTests 1 . property $
                                                      [ name | name <- Map.keys builtinSignatures, not (Map.member name primitiveRegistry) ] === [])
    , ("a built-in of one kind is in no prelude",   withTests 1 . property $
                                                      [ name | name <- Map.keys primitiveRegistry, Map.member name defaultPrelude, not (Map.member name builtinRegistry) ] === [])
    , ("each with its arity",                       withTests 1 . property $
                                                      [ name | (name, entry) <- Map.toList defaultPrelude, entryArity entry /= Map.lookup name builtinArity ] === [])
    , ("ouro/prelude is read",                      withTests 1 . property $
                                                      either Just (const Nothing) readPrelude === Nothing)
    , ("each from ouro/prelude",                    withTests 1 . property $
                                                      [ name | (name, entry) <- Map.toList defaultPrelude, entryOrigin entry /= "ouro/prelude", name `notElem` kernelNames ] === [])
    , ("but the compiler's own, from ouro/prim",    withTests 1 . property $
                                                      [ name | name <- kernelNames, fmap entryOrigin (Map.lookup name defaultPrelude) /= Just "ouro/prim" ] === [])
    , ("which ouro/prelude does not hold",          withTests 1 . property $
                                                      [ name | name <- kernelNames, Map.member name (either (const Map.empty) id readPrelude) ] === [])
    ]


-- A function that reaches itself by its name, a define/procedure or a fn bound by name, must go down into
-- a value each time round, so it finishes: some call on every way round passes a part of one
-- of its parameters. One that might not is reported once for each circle of functions, at the
-- name that closes it, whether or not anything calls it. A function reached through a value
-- is the evaluator's to check.
recursion :: Group
recursion = Group "Static analysis: recursion goes down into a value"
    [ ("an uncalled function's recursion",        importsFailAt "TYP0000" ("inline-test", 1, 9) ["'f' calls itself, and might never finish."] []
                                                                "let f = f\nlet g : Document =\n  r = 1\n")
    , ("mutual recursion, at the name that closes it", importsFailAt "TYP0000" ("inline-test", 2, 11) ["'f' calls itself, through f "] []
                                                                "let f n = h n\nlet h n = f n\nlet g : Document =\n  r = 1\n")
    , ("once for each circle",                    importsFailTimes 1 []
                                                                "let f n = h n\nlet h n = f n\nlet g : Document =\n  r = 1\n")
    , ("a constant naming itself",                importsFailAt "TYP0000" ("inline-test", 1, 9) ["'a' calls itself, and might never finish."] []
                                                                "let a = a\nlet g : Document =\n  r = 1\n")
    , ("a function in its own pattern",           Lisp.failsWith "'f' calls itself, and might never finish."
                                                                "(define/procedure f (((f 1) ?x)) x) (document g (:r 1))")
    , ("let-bound fns naming each other",         importsFailAt "TYP0000" ("inline-test", 4, 21) ["'a' calls itself, through a "] []
                                                                "let g : Document =\n  r = 1\n  where a = fn x => b x\n        b = fn x => a x\n")
    , ("a function and the fn it binds",          failsWith "'f' calls itself, through f "
                                                                "let f x =\n  g x\n  where g = fn y => f y\nlet g : Document =\n  r = 1\n")
    , ("a fn it returns may not name it either",  failsWith "'f' calls itself, and might never finish."
                                                                "let f x = fn y => f x\nlet g : Document =\n  r = 1\n")

      -- Only the function itself: names are resolved as the evaluator resolves them
    , ("a parameter of its name is not the function", compilesToJSON "let f f = f 1\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("a binding never sees itself, so names the function", failsWith "'f' calls itself, through f "
                                                                "let f x =\n  f x\n  where f = fn y => f y\nlet g : Document =\n  r = 1\n")
    , ("nesting a call is not recursion",         compilesToJSON "let id a = a\nlet g : Document =\n  r = id (id 1)\n"
                                                                 "{\"r\": 1}")
    , ("a self-application is the evaluator's",   failsWith "called itself through a value"
                                                                "let w x = x x\nlet g : Document =\n  r = w w\n")

      -- What goes down: a part of a parameter, passed on
    , ("a hole of a case pattern",                compilesToJSON "let f n =\n  n\n    | [?h | ?..t] = f t\n    | otherwise = 0\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("a hole of a parameter's pattern",         Lisp.compilesToJSON "(define/procedure f ((?h ?..t)) (f t)) (document g (:r 1))"
                                                                 "{\"r\": 1}")
    , ("a path into it",                          compilesToJSON "let f n = f (get n part)\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("a let binding of a part",                 compilesToJSON "let f n =\n  f p\n  where p = get n part\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("an element, through map by name",         compilesToJSON "let f x = map x f\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
      -- get's path is the Lisp's, going with it: ML reads a key by a binder (gap 79)
    , ("an element of get-or, through a fn",      Lisp.compilesToJSON "(define/procedure walk (n) (map (get-or n () part) (fn (p) (walk p)))) (document g (:r 1))"
                                                                 "{\"r\": 1}")
    , ("an element of image, through forall",     compilesToJSON "let named n = forall (image n part) named\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("mutual, one call going down is enough",   compilesToJSON "let f n = h n\nlet h n = f (get n b)\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("one parameter going down is enough",      compilesToJSON "let f n acc = f (get n part) (acc + 1)\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")
    , ("arguments that change places",            compilesToJSON "let f a b = f b (get a k)\nlet g : Document =\n  r = 1\n"
                                                                 "{\"r\": 1}")

      -- What does not: the same value, a value computed, or one no part of a parameter
    , ("the same argument again",                 failsWith "'f' calls itself, and might never finish."
                                                                "let f n = f n\nlet g : Document =\n  r = 1\n")
    , ("a computed argument",                     failsWith "'f' calls itself, and might never finish."
                                                                "let f n = f (n + 1)\nlet g : Document =\n  r = 1\n")
    , ("a number counting down",                  failsWith "A number counting down is not a part."
                                                                "let f n =\n  n\n    | 0 = 0\n    | otherwise = f (n - 1)\nlet g : Document =\n  r = 1\n")
    , ("get-or may pass its fallback, again",     failsWith "'f' calls itself, and might never finish."
                                                                "let f n = f (get_or n [ ] part)\nlet g : Document =\n  r = 1\n")
    , ("a rest hole alone may be all of it",      Lisp.failsWith "'f' calls itself, and might never finish."
                                                                "(define/procedure f ((?..t)) (f t)) (document g (:r 1))")
    , ("a let binding of the whole",              failsWith "'f' calls itself, and might never finish."
                                                                "let f n =\n  f m\n  where m = n\nlet g : Document =\n  r = 1\n")
    , ("a sibling of the parameter's name is not it", failsWith "'f' calls itself, and might never finish."
                                                                "let f n =\n  f m\n  where n = 1\n        m = get n k\nlet g : Document =\n  r = 1\n")
    , ("one way round that does not go down",     failsWith "'f' calls itself, and might never finish."
                                                                "let f n =\n  n\n    | [?h | ?..t] = f t\n    | otherwise = f n\nlet g : Document =\n  r = 1\n")
    , ("arguments that change places, neither going down", failsWith "'f' calls itself, and might never finish."
                                                                "let f a b = f b a\nlet g : Document =\n  r = 1\n")
    , ("a part captured by a fn is not the fn's parameter", failsWith "'f' calls itself, through f "
                                                                "let f n =\n  g 1\n  where g = fn y => f (get n k)\nlet g : Document =\n  r = 1\n")
    ]


-- A call the analysis found to go down into a value runs, though its function is already
-- being called. Its arguments are evaluated first, and an error in one ends the recursion, as
-- its value. A function calling itself any other way is still stopped when it does.
descending :: Group
descending = Group "Recursion: a call that goes down into a value runs"
      -- get's path is the Lisp's, going with it: ML reads a key by a binder (gap 79)
    [ ("a tree, at every depth",                  Lisp.compilesToJSON "(define/procedure outline (n) (:label (get n _label) :parts (map (get-or n () part) outline))) (document g (:r (outline (:_label \"Altarpiece\" :part ((:_label \"Panel\") (:_label \"Predella\" :part ((:_label \"Scene\"))))))))"
                                                                 "{\"r\": {\"label\": \"Altarpiece\", \"parts\": [{\"label\": \"Panel\", \"parts\": []}, {\"label\": \"Predella\", \"parts\": [{\"label\": \"Scene\", \"parts\": []}]}]}}")
    , ("the rest of an Array",                    compilesToJSON "let final xs =\n  xs\n    | [?x] = x\n    | [?h | ?..t] = final t\n    | otherwise = 0\nlet g : Document =\n  r = final [ 1 | 2 | 3 ]\n"
                                                                 "{\"r\": 3}")
    , ("through a fn given to map",               Lisp.compilesToJSON "(define/procedure depth (n) (map (get-or n () part) (fn (p) (depth p)))) (document g (:r (depth (:part ((:part ()))))))"
                                                                 "{\"r\": [[]]}")
    , ("mutual recursion",                        compilesToJSON "let a n =\n  n\n    | [?h | ?..t] = b t\n    | otherwise = \"a\"\nlet b n =\n  n\n    | [?h | ?..t] = a t\n    | otherwise = \"b\"\nlet g : Document =\n  r = a [ 1 | 2 | 3 ]\n"
                                                                 "{\"r\": \"b\"}")
    , ("arguments that change places",            compilesToJSON "let f a b =\n  a\n    | [?h | ?..t] = f b t\n    | otherwise = b\nlet g : Document =\n  r = f [ 1 | 2 ] [ 3 | 4 | 5 ]\n"
                                                                 "{\"r\": [5]}")
    , ("a let-bound fn through its sibling",      compilesToJSON "let g : Document =\n  r = a [ 1 | 2 ]\n  where a = fn n => (n\n                      | [ ?h | ?..t ] = b t\n                      | otherwise = 1)\n        b = fn n => a n\n"
                                                                 "{\"r\": 1}")

      -- An error is no part of a value, so it ends the recursion
    , ("a path past a leaf ends at its error",    failsWithout "a recursive function call"
                                                                "let f n = f (get n part)\nlet g : Document =\n  r = f (part = (part = 1))\n")
    , ("an error in an argument ends it",         failsWith "a Number + a String"
                                                                "let f n junk =\n  n\n    | [?h | ?..t] = f t (1 + \"a\")\n    | otherwise = 0\nlet g : Document =\n  r = f [ 1 | 2 ] 0\n")

      -- Only the calls the analysis accepted
    , ("a descending function given itself is stopped", failsWith "called itself through a value"
                                                                "let walk n k =\n  n\n    | [?h | ?..t] = walk t k\n    | otherwise = k n k\nlet g : Document =\n  r = walk [ 1 | 2 ] walk\n")
    ]
