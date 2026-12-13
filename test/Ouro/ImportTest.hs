{-# LANGUAGE GADTs #-}

module Ouro.ImportTest
( importedModules
, imports
, moduleErrors
, primitiveModules
, reexports
, stdModules
, housePreludes
, sourceFrames
) where

import           Data.Char                     (isSpace)
import           Data.Foldable                 (toList)
import           Data.Functor.Identity         (runIdentity)
import           Data.List                     (findIndex, isSuffixOf, sort)
import           Data.List.NonEmpty            (NonEmpty (..))
import qualified Data.Map.Strict               as Map
import           Data.Ouro                     (CompilationResult (..),
                                                OuroError (..), OuroWarning (..),
                                                SourceFrame (..), bundledFile,
                                                compileUsing, defaultOptions,
                                                sourceFrame, toJSON)
import           Data.Ouro.Lisp.Eval.Builtins  (primitiveRegistry)
import           Data.Ouro.Lisp.Lexer          (tokenize)
import           Data.Ouro.Lisp.Module.Bundled (bundled)
import           Data.Ouro.Lisp.Module.Loader  (LoadEnv (..), Lookup (..),
                                                Resolved (..), bundledRead, bundledRoots,
                                                fromSources, hostLoader,
                                                movedModules)
import           Data.Ouro.Lisp.Module.Prim    (primModules)
import qualified Data.Set                      as Set
import qualified Data.Ouro.Lisp.Module.Types   as M
import           Data.Ouro.Lisp.Parser         (parseModule)
import qualified Data.Text                     as T
import qualified Data.Text.Lazy                as TL
import           Hedgehog
import           System.Directory              (doesDirectoryExist,
                                                listDirectory)
import           Text.Megaparsec               (SourcePos (..), initialPos, mkPos)
import           Utils                         (compileG, compileWithModules,
                                                compilesToJSON,
                                                compilesWithoutWarnings,
                                                describe, failsWith,
                                                importsFailAt, importsFailIn,
                                                importsFailTimes,
                                                importsFailWith,
                                                importsFailWithEach,
                                                importsToJSON, importsWarnIn,
                                                importsWarnTimes, warningText,
                                                warnsWith, warnsWithout)


-- The primitive modules, ouro/prim's, by kind: each name is a built-in, imported and
-- qualified as any module's function is, with no file behind it
primitiveModules :: Group
primitiveModules = Group "Modules: the primitive modules, ouro/prim"
    [ ("a primitive is its built-in",              compilesToJSON "(import ouro/prim/number) (document g (:a (number/- 3 1) :b (number// 6 2) :c (number/max (make array 1 5 2))))"
                                                                  "{\"a\": 2, \"b\": 3, \"c\": 5}")
    , ("an alias qualifies a primitive module",    compilesToJSON "(import ouro/prim/number as n) (document g (:a (n/gt 2 1)))"
                                                                  "{\"a\": true}")
    , ("and the built-in is still in scope",       compilesToJSON "(import ouro/prim/number) (document g (:a (- 3 1) :b (number/- 3 1)))"
                                                                  "{\"a\": 2, \"b\": 2}")
    , ("a primitive takes its built-in's arguments", importsFailWith ["IncorrectArity", "nameOfFunc = \"number/gt\"", "expectNoArgs = 2", "gt takes two operands"] []
                                                                  "(import ouro/prim/number) (document g (:a (number/gt 1)))")
    , ("and its signature, the built-in named",    failsWith "role = ArgumentOf (Primitive \"gt\") 1"
                                                                  "(import ouro/prim/number as n) (document g (:a (n/gt \"a\" 1)))")
    , ("a module exports only its primitives",     importsFailWith ["NotExported", "exports: ( * ), (-), (/), geq, gt, leq, lt, max, min."] []
                                                                  "(import ouro/prim/number) (document g (:a (number/+ 1 2)))")
    , ("what takes more than one kind is legacy's", withTests 1 . property $
                                                   [ path | (path, names) <- Map.toList primModules, any (`elem` ["+", "len", "contains"]) (Map.elems names) ] === ["ouro/prim/legacy"])
    , ("a primitive module that does not exist",   importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"ouro/prim/nope\""] []
                                                                  "(import ouro/prim/nope) (document g (:r 1))")
    , ("ouro/prim is a folder of modules",         importsFailAt "SCP0006" ("inline-test", 1, 1) ["'ouro/prim' is a folder of modules, not a module", "Its modules are: ouro/prim/array, ouro/prim/boolean, ouro/prim/legacy, ouro/prim/number, ouro/prim/record, ouro/prim/text, ouro/prim/value."] []
                                                                  "(import ouro/prim) (document g (:r 1))")
    , ("a project's module never stands in for one", importsToJSON [("ouro/prim/number", "(export gt)\n(define/procedure gt (a b) \"mine\")")]
                                                                  "(import ouro/prim/number) (document g (:a (number/gt 2 1)))"
                                                                  "{\"a\": true}")
    , ("++ joins two texts, imported or not",      compilesToJSON "(import ouro/prim/text) (document g (:a (++ \"Ma\" \"net\") :b (text/++ \"Mo\" \"net\")))"
                                                                  "{\"a\": \"Manet\", \"b\": \"Monet\"}")
    , ("and texts only",                           failsWith "role = ArgumentOf (Primitive \"++\") 2" "(document g (:a (++ \"a\" 1)))")
    , ("text's length counts code points",         compilesToJSON "(import ouro/prim/text) (document g (:a (text/length \"Manet\") :b (text/length \"e\x0301\") :c (text/length \"\")))"
                                                                  "{\"a\": 5, \"b\": 2, \"c\": 0}")
    , ("and takes a text only",                    failsWith "role = ArgumentOf (Primitive \"text/length\") 1" "(import ouro/prim/text) (document g (:a (text/length (make array 1))))")
    , ("text's contains looks for a part",         compilesToJSON "(import ouro/prim/text) (document g (:a (text/contains \"Amsterdam\" \"dam\") :b (text/contains \"Amsterdam\" \"Dam\")))"
                                                                  "{\"a\": true, \"b\": false}")
    , ("and an array's for an element",            compilesToJSON "(import ouro/prim/array) (document g (:a (array/contains (make array 1 2) 2) :b (array/length (make array 1 2 3))))"
                                                                  "{\"a\": true, \"b\": 3}")
    , ("array's contains takes an array only",     failsWith "role = ArgumentOf (Primitive \"array/contains\") 1" "(import ouro/prim/array) (document g (:a (array/contains \"Amsterdam\" \"dam\")))")
    , ("an array of data, comparing as eq does",    failsWith "expectedRefinement = \"Array Data\"" "(import ouro/prim/array) (document g (:a (array/contains (make array 1 not) 1)))")
    , ("array's join, of two arrays",              compilesToJSON "(import ouro/prim/array) (document g (:a (array/join (make array 1) (make array \"a\"))))"
                                                                  "{\"a\": [1, \"a\"]}")
    , ("and arrays only",                          failsWith "role = ArgumentOf (Primitive \"array/join\") 2" "(import ouro/prim/array) (document g (:a (array/join (make array 1) \"b\")))")
    , ("record's eq-unordered, pairs in any order", compilesToJSON "(import ouro/prim/record) (document g (:a (record/eq-unordered (:a 1 :b 2) (:b 2 :a 1)) :b (record/eq-unordered (:a 1) (:a 2))))"
                                                                  "{\"a\": true, \"b\": false}")
    , ("the records inside too, an array's in order", compilesToJSON "(import ouro/prim/record) (document g (:a (record/eq-unordered (:r (:c 1 :d 2)) (:r (:d 2 :c 1))) :b (record/eq-unordered (:r (make array 1 2)) (:r (make array 2 1)))))"
                                                                  "{\"a\": true, \"b\": false}")
    , ("and records only",                         failsWith "role = ArgumentOf (Primitive \"record/eq-unordered\") 1" "(import ouro/prim/record) (document g (:a (record/eq-unordered (make array 1) (:a 1))))")
    , ("the empty record is one value, eq and eq-unordered to itself", compilesToJSON "(import ouro/prim/record) (document g (:a (eq (make record) (make record)) :b (record/eq-unordered (make record) (make record)) :c (record/eq-unordered (make record) (:a 1)) :d (make record)))"
                                                                  "{\"a\": true, \"b\": true, \"c\": false, \"d\": {}}")
    , ("the empty array is one value, whether written or left by an operation", compilesToJSON "(import ouro/prim/array) (document g (:a (eq (make array) (filter (make array 1) (fn (x) false))) :b (eq (make array) (array/setminus (make array 1) (make array 1))) :c (make array)))"
                                                                  "{\"a\": true, \"b\": true, \"c\": []}")
    , ("an empty record as a context is an empty context", compilesToJSON "(document g (:context (make record) :a 1))"
                                                                  "{\"@context\": {}, \"a\": 1}")
    , ("the two empties, never eq",                compilesToJSON "(document g (:a (make record) :b (make array) :c (eq (make record) (make array))))"
                                                                  "{\"a\": {}, \"b\": [], \"c\": false}")
    , ("each in its own kind, never the other's",  compilesToJSON "(document g (:a <(make record) ∈ record> :b <(make record) ∈ array> :c <(make array) ∈ array> :d <(make array) ∈ record>))"
                                                                  "{\"a\": true, \"b\": false, \"c\": true, \"d\": false}")
    , ("record/adjoin adds each value to its key's, as adjoin does", compilesToJSON "(import std/record) (document g (:a (record/adjoin (:k 1 :l 2) (:k 3 :m 4)) :b (eq (record/adjoin (:k 1) (:k 2)) (adjoin (:k 1) :k 2))))"
                                                                  "{\"a\": {\"k\": [1, 3], \"l\": 2, \"m\": [4]}, \"b\": true}")
    , ("record/adjoin takes records alone",        failsWith "expectedRefinement = \"Data \\8745 Record\", actualRefinement = \"Array\""
                                                             "(import std/record) (document g (:a (record/adjoin (make array 1) (:k 2))))")
    , ("record/distinct drops a record whose pairs differ only in order", compilesToJSON "(import std/record) (document g (:a (record/distinct (make array (:a 1 :b 2) (:c 3) (:b 2 :a 1)))))"
                                                                  "{\"a\": [{\"a\": 1, \"b\": 2}, {\"c\": 3}]}")
    , ("where array/distinct keeps both",          compilesToJSON "(import std/array) (document g (:a (array/distinct (make array (:a 1 :b 2) (:b 2 :a 1)))))"
                                                                  "{\"a\": [{\"a\": 1, \"b\": 2}, {\"b\": 2, \"a\": 1}]}")
    , ("the records inside them too",              compilesToJSON "(import std/record) (import std/array) (document g (:a (array/length (record/distinct (make array (:r (:c 1 :d 2)) (:r (:d 2 :c 1)))))))"
                                                                  "{\"a\": 1}")
    , ("record/union, the first array's first",    compilesToJSON "(import std/record) (document g (:a (record/union (make array (:a 1) (:b 2)) (make array (:b 2) (:c 3)))))"
                                                                  "{\"a\": [{\"a\": 1}, {\"b\": 2}, {\"c\": 3}]}")
    , ("arrays of records only",                   failsWith "role = ArgumentOf (Primitive \"record/distinct\") 1" "(import std/record) (document g (:a (record/distinct (make array (:a 1) 2))))")
    , ("std/record offers it",                     compilesToJSON "(import std/record) (document g (:a (record/eq-unordered (:a 1 :b 2) (:b 2 :a 1))))"
                                                                  "{\"a\": true}")
    , ("a kind's own built-in is never in scope",  failsWith "UnknownQualifier" "(document g (:a (text/length \"a\")))")
    , ("the rest of text's are its built-ins",     compilesToJSON "(import ouro/prim/text) (document g (:a (text/upper-case \"a\") :b (text/split \"a, b\" \", \")))"
                                                                  "{\"a\": \"A\", \"b\": [\"a\", \"b\"]}")
    , ("every primitive names a built-in",         withTests 1 . property $
                                                   [ builtin | names <- Map.elems primModules, builtin <- Map.elems names, not (Map.member builtin primitiveRegistry) ] === [])
    , ("every primitive module is in ouro/prim",   withTests 1 . property $
                                                   [ path | path <- Map.keys primModules, not ("ouro/prim/" `T.isPrefixOf` path) ] === [])
    , ("and none is also a file",                  withTests 1 . property $
                                                   [ path | path <- Map.keys primModules, Map.member path bundled ] === [])
    , ("every bundled module reads, once a run",   withTests 1 . property $
                                                   [ path | (path, (warnings, outcome)) <- Map.toList bundledRead
                                                          , not (null warnings) || either (const True) (const False) outcome ] === [])
    , ("eq, neq, not and to-string have theirs",   compilesToJSON "(import ouro/prim/value) (import ouro/prim/boolean) (import ouro/prim/text) (document g (:a (value/eq 1 1) :b (value/neq 1 1) :c (boolean/not true) :d (text/to-string 2)))"
                                                                  "{\"a\": true, \"b\": false, \"c\": false, \"d\": \"2\"}")
    , ("legacy holds what takes more than one kind", compilesToJSON "(import ouro/prim/legacy) (document g (:a (legacy/+ 1 2) :b (legacy/len \"ab\")))"
                                                                  "{\"a\": 3, \"b\": 2}")

      -- ouro/prelude is what is in scope without an import, and a module as any other
    , ("ouro/prelude is imported as any module",   compilesToJSON "(import ouro/prelude) (document g (:a (prelude/- 3 1) :b (prelude/++ \"a\" \"b\") :c (prelude/eq 1 1)))"
                                                                  "{\"a\": 2, \"b\": \"ab\", \"c\": true}")
    , ("and offers no more than its exports",      failsWith "unexportedName = \"days\"" "(import ouro/prelude) (document g (:a (prelude/days 1)))")
    ]


-- A module re-exports an import's function by naming it as it calls it, qualified, and offers
-- it by the part after the qualifier: the same function, closing over its own module
reexports :: Group
reexports = Group "Modules: re-exports"
    [ ("a primitive, re-exported",                 importsToJSON [helpers, numbers] "(import numbers) (document g (:a (numbers/- 5 2) :b (numbers/max (make array 1 9))))"
                                                                  "{\"a\": 3, \"b\": 9}")
    , ("a function, re-exported, beside its own",  importsToJSON [helpers, numbers] "(import numbers) (document g (:a (numbers/greet \"Ann\") :b (numbers/double 4)))"
                                                                  "{\"a\": \"Hello, Ann\", \"b\": 8}")
    , ("closing over its own module",              importsToJSON [helpers, numbers] "(import numbers) (define/procedure salutation () \"Bye, \") (document g (:a (numbers/greet \"Ann\")))"
                                                                  "{\"a\": \"Hello, Ann\"}")
    , ("a re-export, re-exported",                 importsToJSON [helpers, numbers, top] "(import top) (document g (:a (top/- 10 1) :b (top/greet \"Bo\")))"
                                                                  "{\"a\": 9, \"b\": \"Hello, Bo\"}")
    , ("its arguments are its function's",         importsFailWith ["IncorrectArity", "nameOfFunc = \"numbers/(-)\"", "expectNoArgs = 2"] [helpers, numbers]
                                                                  "(import numbers) (document g (:a (numbers/- 1)))")
    , ("and a function's, through re-exports",     importsFailWith ["IncorrectArity", "nameOfFunc = \"greet\"", "expectNoArgs = 1", "It is called (greet who)."] [helpers, numbers, top]
                                                                  "(import top) (document g (:a (top/greet)))")
    , ("the module's exports list it",             importsFailWith ["NotExported", "exports: (-), double, greet, max."] [helpers, numbers]
                                                                  "(import numbers) (document g (:a (numbers/nope 1)))")
    , ("an import's name it does not re-export is not its own", importsFailWith ["NotExported", "unexportedName = \"( * )\""] [helpers, numbers]
                                                                  "(import numbers) (document g (:a (numbers/* 1 2)))")
    , ("a qualifier naming no import",             importsFailAt "SCP0007" ("bad.ouro", 1, 9) ["qualifierName = \"nope\""] [("bad", "(export nope/x)")]
                                                                  "(import bad) (document g (:r 1))")
    , ("a name the import does not export",        importsFailAt "SCP0008" ("bad.ouro", 2, 9) ["unexportedName = \"plus\"", "exports: ( * ), (-), (/), geq, gt, leq, lt, max, min."]
                                                                  [("bad", "(import ouro/prim/number)\n(export number/plus)")]
                                                                  "(import bad) (document g (:r 1))")
    , ("two exports offering one name",            importsFailAt "SYN0000" ("bad.ouro", 2, 18) ["'number/-' and '-' are both exported as '-'.", "perhaps wrap one"]
                                                                  [("bad", "(import ouro/prim/number)\n(export number/- -)\n(define/procedure - (a) a)")]
                                                                  "(import bad) (document g (:r 1))")
    , ("one re-export written twice",              importsFailAt "SYN0000" ("bad.ouro", 2, 18) ["The function 'number/-' is exported twice."]
                                                                  [("bad", "(import ouro/prim/number)\n(export number/- number/-)")]
                                                                  "(import bad) (document g (:r 1))")
    ]
    where
    helpers = ("helpers", "(export greet)\n(define/constant salutation \"Hello, \")\n(define/procedure greet (<who ⊢ text>) (+ salutation who))")
    numbers = ("numbers", "(import ouro/prim/number)\n(import helpers)\n(export number/-\n        number/max\n        helpers/greet\n        double)\n(define/procedure double (x) (number/* x 2))")
    top     = ("top", "(import numbers)\n(export numbers/-\n        numbers/greet)")


-- std holds a module for each kind, written in Ouro: ouro/prim's operations, re-exported, and
-- those written in Ouro on them
stdModules :: Group
stdModules = Group "Modules: std, each kind's operations"
    [ ("std/text re-exports text's primitives",    compilesToJSON "(import std/text) (document g (:a (text/length \"Manet\") :b (text/upper-case \"a\") :c (text/contains \"Amsterdam\" \"dam\")))"
                                                                  "{\"a\": 5, \"b\": \"A\", \"c\": true}")
    , ("std/array re-exports array's",             compilesToJSON "(import std/array) (document g (:a (array/length (make array 1 2)) :b (array/join (make array 1) (make array 2))))"
                                                                  "{\"a\": 2, \"b\": [1, 2]}")
    , ("std/text exports these",                   failsWith "exports: contains, ends_with, join_with, length, lower_case, pad_start, replace_all, slice, split, starts_with, trim, upper_case."
                                                             "(import std/text) (document g (:a (text/nope \"a\")))")
    , ("but not ++, always in scope",              failsWith "unexportedName = \"(++)\"" "(import std/text) (document g (:a (text/++ \"a\" \"b\")))")
    , ("std/array exports these",                  failsWith "exports: contains, distinct, intersect, intersections, join, length, setminus, size, subset, union, unions, zip."
                                                             "(import std/array) (document g (:a (array/nope 1)))")
    , ("a re-export takes its primitive's arguments", failsWith "expectNoArgs = 1" "(import std/text) (document g (:a (text/length \"a\" \"b\")))")
    , ("join-with joins texts with a separator",   compilesToJSON "(import std/text) (document g (:a (text/join-with (make array \"a\" \"b\" \"c\") \", \")))"
                                                                  "{\"a\": \"a, b, c\"}")
    , ("one text, with nothing to join",           compilesToJSON "(import std/text) (document g (:a (text/join-with (make array \"a\") \", \")))"
                                                                  "{\"a\": \"a\"}")
    , ("none, an empty text",                      compilesToJSON "(import std/text) (document g (:a (text/join-with (make array) \", \")))"
                                                                  "{\"a\": \"\"}")
    , ("an empty text is joined as any",           compilesToJSON "(import std/text) (document g (:a (text/join-with (make array \"\" \"b\") \"-\")))"
                                                                  "{\"a\": \"-b\"}")
    , ("join-with takes texts",                    failsWith "actualRefinement = \"an array whose element 2 is Number\"" "(import std/text) (document g (:a (text/join-with (make array \"a\" 1) \", \")))")
    , ("and a text to join with",                  failsWith "role = ArgumentOf (Defined \"join-with\") 2" "(import std/text) (document g (:a (text/join-with (make array \"a\") 1)))")
    , ("join-with is called with both",            failsWith "It is called (join-with texts sep)." "(import std/text) (document g (:a (text/join-with (make array \"a\"))))")
    , ("a kind's name suggests std's module",      failsWith "perhaps add import std/text at the top of the file" "(document g (:a (text/length \"a\")))")
    , ("a project's std/text never stands in for it", importsToJSON [("std/text", "(export join-with)\n(define/procedure join-with (a b) \"mine\")")]
                                                                  "(import std/text) (document g (:a (text/join-with (make array \"a\" \"b\") \"-\")))"
                                                                  "{\"a\": \"a-b\"}")

      -- The built-ins that became their kind's still work, warned of with std's name for each
    , ("a text's built-in is now text's",          warnsWith "'upper-case' is now written 'text/upper-case'" "(document g (:a (upper-case \"a\")))")
    , ("an array's, array's",                      warnsWith "'distinct' is now written 'array/distinct'" "(document g (:a (distinct (make array 1 1))))")
    , ("but ∪ in a type is no built-in",           warnsWithout "'union' is now written" "(document g (:a <1 ∈ (∪ number text)> :b <\"a\" ⊢ (∪ number text)>))")
    , ("len, which took either, names both",       warnsWith "'len' is now written 'text/length or array/length'" "(document g (:a (len \"a\")))")
    , ("and contains",                             warnsWith "'contains' is now written 'text/contains or array/contains'" "(document g (:a (contains \"ab\" \"a\")))")
    , ("join is text/join-with",                   warnsWith "'join' is now written 'text/join-with'" "(document g (:a (join (make array \"a\") \",\")))")
    , ("a name passed as a value too",             warnsWith "'upper-case' is now written 'text/upper-case'" "(document g (:a (map (make array \"a\") upper-case)))")
    , ("inside a procedure",                       warnsWith "'trim' is now written 'text/trim'" "(define/procedure f (s) (trim s)) (document g (:a (f \" a \")))")
    , ("+ of a text is ++",                        warnsWith "'+ of texts' is now written '++'" "(document g (:a (+ \"a\" \"b\")))")
    , ("+ of numbers is not",                      warnsWithout "'(+ text text)'" "(document g (:a (+ 1 2)))")
    , ("nor is std's name",                        compilesWithoutWarnings "(import std/text) (document g (:a (text/upper-case \"a\") :b (text/length \"a\")))")
    , ("nor is ++",                                compilesWithoutWarnings "(document g (:a (++ \"a\" \"b\")))")
    ]


-- A project's prelude, in ouro/prelude's place: its names are in scope unqualified in the
-- project's modules and the file compiled, its own written in Ouro and closing over its module.
-- The prelude, every module it reaches, the bundled modules and a module the host keeps from
-- it see ouro/prelude; the compiler's own names are in scope beside any prelude.
housePreludes :: Group
housePreludes = Group "Modules: a project's own prelude"
    [ ("its own function, unqualified",            housedToJSON "(document g (:a (greet \"Ann\")))"
                                                                "{\"a\": \"Hello, Ann\"}")
    , ("closing over its own module",              housedToJSON "(define/constant salutation \"Bye, \") (document g (:a (greet \"Ann\")))"
                                                                "{\"a\": \"Hello, Ann\"}")
    , ("and the names it passes on",               housedToJSON "(document g (:a (- 3 1) :b (eq 1 1)))"
                                                                "{\"a\": 2, \"b\": true}")
    , ("its arity, checked as written",            housedFails ["IncorrectArity", "It is called (greet who)."] "(document g (:a (greet)))")
    , ("a name it does not pass on is unbound",    housedFails ["ScopeError", "variableName = \"( * )\""] "(document g (:a (* 2 3)))")
    , ("and named as ouro/prelude's",              housedFails ["it is ouro/prelude's, and this project's prelude, house, does not pass it on", "Perhaps add prelude/( * ) to house's exports"]
                                                               "(document g (:a (* 2 3)))")
    , ("a name of neither is unbound as ever",     housedFails ["'nope' is not bound here: no attribute pair"] "(document g (:a (nope 1)))")
    , ("a function named after its name warns",    housedWarns "The procedure 'greet' replaces house's 'greet'" "(define/procedure greet (x) x) (document g (:a (greet 1)))")
    , ("but not after one it leaves out",          housedQuiet "(define/procedure max (x) x) (document g (:a (max 1)))")
    , ("nor in a module it imports, for its own",  housedQuiet "(document g (:a (double 1)))")
    , ("the compiler's own names warn as ever",    warnsWith "The procedure 'days' replaces the built-in 'days'" "(define/procedure days (x) x) (document g (:a (days 1)))")
    , ("the compiler's own are in scope beside it", housedToJSON "(document g (:a (days 1)))"
                                                                "{\"a\": \"P1D\"}")
    , ("a project's module sees it",               housedToJSON "(import people) (document g (:a (people/hi)))"
                                                                "{\"a\": \"Hello, Bo\"}")
    , ("a module it imports sees ouro/prelude",    housedToJSON "(document g (:a (double 4)))"
                                                                "{\"a\": 8}")
    , ("so does a module the host keeps from it",  housedToJSON "(import outside) (document g (:a (outside/triple 2)))"
                                                                "{\"a\": 6}")
    , ("and a bundled module, joining with ++",    housedToJSON "(import linked-art/base) (document g (:a (base/aat \"1\" \"A\")))"
                                                                "{\"a\": {\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}}")
    , ("which the prelude does not pass on",       housedFails ["ScopeError", "variableName = \"(++)\""] "(document g (:a (++ \"a\" \"b\")))")
    , ("a prelude that does not exist",            withTests 1 . property $
                                                   case housedWith "nope" "(document g (:a 1))" of
                                                       CompilationFailure _ errs -> annotate (show errs) >> assert (any (\err -> sourceName (errPos err) == "package.ouro" && all (`T.isInfixOf` T.pack (show err)) ["ModuleNotFound", "missingModule = \"nope\""]) errs)
                                                       other                     -> annotate (describe other) >> failure)
    ]
    where
    housedToJSON src expected = withTests 1 . property $
        case housedWith "house" src of
            CompilationSuccess _ ast -> T.filter (not . isSpace) (TL.toStrict (toJSON defaultOptions ast)) === T.filter (not . isSpace) expected
            failed                   -> annotate (describe failed) >> failure

    housedFails messages src = withTests 1 . property $
        case housedWith "house" src of
            CompilationFailure _ errs -> annotate (show errs) >> assert (any (\err -> all (`T.isInfixOf` T.pack (show err)) messages) errs)
            other                     -> annotate (describe other) >> failure

    housedWarns message src = withTests 1 . property $
        case housedWith "house" src of
            CompilationSuccess warnings _ -> annotate (show warnings) >> assert (any (T.isInfixOf message . warningText) warnings)
            failed                        -> annotate (describe failed) >> failure

    housedQuiet src = withTests 1 . property $
        case housedWith "house" src of
            CompilationSuccess warnings _ -> [ warningText w | w <- warnings, "replaces" `T.isInfixOf` warningText w ] === []
            failed                        -> annotate (describe failed) >> failure

    housedWith prelude src = runIdentity (compileUsing loader "inline-test" "g" src)
        where
        loader = (fromSources sources) { projectPrelude = Just (initialPos "package.ouro", prelude), seesProjectPrelude = (/= "outside") }

    sources = Map.fromList
        [ ("house",   "(import ouro/prelude)\n(import helpers)\n(export prelude/-\n        prelude/eq\n        greet\n        helpers/double)\n"
                      <> "(define/constant salutation \"Hello, \")\n(define/procedure greet (<who ⊢ text>) (++ salutation who))")
        , ("helpers", "(export double)\n(define/procedure double (n) (* n 2))")
        , ("people",  "(export hi)\n(define/procedure hi () (greet \"Bo\"))")
        , ("outside", "(export triple)\n(define/procedure triple (n) (* n 3))")
        ]


-- A module imports others with (import path), and is qualified by the path's last segment
-- or an alias; it exports functions with one (export f g). Both come first in a file.
-- linked-art is bundled with the compiler, and holds Linked Art's own patterns.
imports :: Group
imports = Group "Modules: import, export and the bundled libraries"
    [ ("linked-art's aat builds a Type",           compilesToJSON "(import linked-art/base) (document g (base/aat \"1\" \"A\"))"
                                                                  "{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}")
    , ("linked-art's name builds a Name",          compilesToJSON "(import linked-art/base) (document g (:identified_by ((base/name (:type \"T\") \"A\"))))"
                                                                  "{\"identified_by\": [{\"type\": \"Name\", \"classified_as\": [{\"type\": \"T\"}], \"content\": \"A\"}]}")
    , ("an alias qualifies the module",            compilesToJSON "(import linked-art/base as la) (document g (la/aat \"1\" \"A\"))"
                                                                  "{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}")
    , ("linked-art compiles without warnings",     compilesWithoutWarnings "(import linked-art/base) (document g (base/aat \"1\" \"A\"))")
    , ("a local function and an import's apart",   compilesToJSON "(import linked-art/base) (define/procedure aat (x) \"mine\") (document g (:a (aat 1) :b (base/aat \"1\" \"A\")))"
                                                                  "{\"a\": \"mine\", \"b\": {\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}}")
    , ("every bundled module is under a reserved root", withTests 1 . property $
                                                   [ name | name <- Map.keys bundled, T.takeWhile (/= '/') name `notElem` bundledRoots ] === [])
    , ("and the roots are reserved before they hold one", withTests 1 . property $
                                                   bundledRoots === Set.fromList ["ouro", "std", "linked-art", "aat"])
    , ("/ and /= are not qualified names",         compilesToJSON "(document g (:a (/ 6 3) :b (neq 1 2)))"
                                                                  "{\"a\": 2, \"b\": true}")

      -- Finding modules and names
    , ("the module must exist",                    failsWith "missingModule = \"nope\""
                                                             "(import nope) (document g (:r 1))")
    , ("every missing module is reported",         everyMissingModule)
    , ("a qualifier must be imported",             failsWith "perhaps add import linked_art/base"
                                                             "(document g (base/name \"A\"))")
    , ("an unknown qualifier suggests one",        failsWith "Perhaps you meant 'base'"
                                                             "(import linked-art/base) (document g (basee/name \"A\"))")
    , ("a name must be exported",                  failsWith "unexportedName = \"nope\""
                                                             "(import linked-art/base) (document g (base/nope 1))")

      -- Writing imports and exports
    , ("imports come first",                       failsWith "Imports and exports come first"
                                                             "(define/procedure f () 1) (import linked-art/base) (document g (:r 1))")
    , ("two imports need two qualifiers",          failsWith "Perhaps name one with as"
                                                             "(import linked-art/base) (import linked-art/base) (document g (:r 1))")
    , ("an alias is one name",                     failsWith "has a '/' in it"
                                                             "(import linked-art/base as a/b) (document g (:r 1))")
    , ("no import is qualified defn",              failsWith "would be qualified 'defn', which begins the keywords defn/const and defn/property"
                                                             "(import lib/defn) (document g (:r 1))")
    , ("nor is one qualified define",              failsWith "would be qualified 'define', which begins the keywords define/procedure, define/refinement and define/constant"
                                                             "(import lib/define) (document g (:r 1))")
    , ("as defn is a retired keyword",             failsWith "defn is now define/procedure"
                                                             "(import linked-art/base as defn) (document g (:r 1))")
    , ("and as define is no definition",           failsWith "'define' is not a definition"
                                                             "(import linked-art/base as define) (document g (:r 1))")
    , ("an export names a defn of the module",     failsWith "defines no function by that name"
                                                             "(export nope) (document g (:r 1))")
    , ("and suggests a close one",                 failsWith "Perhaps you meant 'mine'"
                                                             "(export mien) (define/procedure mine () 1) (document g (:r 1))")
    , ("a module has one export",                  failsWith "A module has one export"
                                                             "(export f) (export h) (define/procedure f () 1) (define/procedure h () 2) (document g (:r 1))")
    , ("an export names a function once",          failsWith "exported twice"
                                                             "(export f f) (define/procedure f () 1) (document g (:r 1))")
    , ("an export names at least one",             failsWith "An export names at least one function"
                                                             "(export) (document g (:r 1))")

      -- A '/' qualifies an imported name, so no other name has one
    , ("a defn's name has no /",                   failsWith "has a '/' in its name"
                                                             "(define/procedure std/inc (n) (+ n 1)) (document g (:r (std/inc 1)))")
    , ("nor a let binding's",                      failsWith "has a '/' in it"
                                                             "(document g (let ($std/x 1) (:r 1)))")

      -- Linked Art's patterns were std's, and are linked-art's: an old path is the same module,
      -- warned of with the path to write, until it is an error
    , ("an old std path is warned of",             warnsWith "'std/base' is now written 'linked-art/base'"
                                                             "(import std/base) (document g (base/aat \"1\" \"A\"))")
    , ("and compiles as the new one does",         withTests 1 . property $ sameAsMoved ("std/base", "linked-art/base") === True)
    , ("for every one of std's old modules",       withTests 1 . property $
                                                   [ old | (old, new) <- Map.toList movedModules, not (sameAsMoved (old, new)) ] === [])
    , ("each warned of once",                      importsWarnTimes 1 "is now written 'linked-art/time'" []
                                                             "(import std/time) (document g (:r (time/year \"1881\")))")
    ]

    where
    -- An old path compiles to the same document as its new one, with one warning more, naming it
    sameAsMoved (old, new) = case (compileG (program old), compileG (program new)) of
        (CompilationSuccess oldWarnings oldAst, CompilationSuccess newWarnings newAst)
            -> oldAst == newAst && length oldWarnings == length newWarnings + 1
        _failed
            -> False

    program path = "(import " <> path <> ") (document g (:r 1))"


-- Imports are independent, so two missing modules are both reported
everyMissingModule :: Property
everyMissingModule = withTests 1 . property $
    case compileG "(import nope) (import nada) (document g (:r 1))" of
        CompilationFailure _ errs
            -> do
               let shown = T.pack (show (toList errs))
               annotate (T.unpack shown)
               assert ("\"nope\"" `T.isInfixOf` shown && "\"nada\"" `T.isInfixOf` shown)
        _compiled
            -> failure


-- Modules held in memory, imported as files would be: closures, privacy, the graph of
-- imports, cycles, using imported functions, and errors and warnings from inside a module
importedModules :: Group
importedModules = Group "Modules: imported modules, in memory"
    [ -- Each module is its own: its functions close over its own functions and imports
      ("an imported function uses its own helper", importsToJSON [helpers] "(import helpers) (document g (:r (helpers/greet \"Ann\")))"
                                                                          "{\"r\": \"Hello, Ann\"}")
    , ("not the importer's of the same name",      importsToJSON [helpers] "(import helpers) (define/procedure salutation () \"Bye, \") (document g (:a (helpers/greet \"Ann\") :b (salutation)))"
                                                                          "{\"a\": \"Hello, Ann\", \"b\": \"Bye, \"}")
    , ("an exported property is asked with its qualifier", importsToJSON [people] "(import people) (document g (:a <(:_label \"A\") ∈ people/titled> :b <(:x 1) ∈ people/titled>))"
                                                                          "{\"a\": true, \"b\": false}")
    , ("and never called, imported or not",        importsFailWith ["'people/Titled' is a refinement, a set of values, and never called."] [people]
                                                                          "(import people) (document g (:a (people/titled (:_label \"A\"))))")
    , ("it types a parameter, checked at the call", importsFailWith ["expectedRefinement = \"Titled\""] [people]
                                                                          "(import people) (define/procedure f (<r ⊢ people/titled>) (doc \"d\") r) (document g (:a (f (:x 1))))")
    , ("and passes a value in it",                 importsToJSON [people] "(import people) (define/procedure f (<r ⊢ people/titled>) (doc \"d\") r) (document g (:a (f (:_label \"A\"))))"
                                                                          "{\"a\": {\"_label\": \"A\"}}")
    , ("asserted too",                             importsFailWith ["expectedRefinement = \"Titled\""] [people]
                                                                          "(import people) (document g (:a <(:x 1) ⊢ people/titled>))")
    , ("an import's procedure is no refinement",   importsFailWith ["is a function, not a refinement"] [people, helpers]
                                                                          "(import people) (import helpers) (document g (:a <1 ∈ helpers/greet>))")
    , ("a module's own imports resolve in it",     importsToJSON [lower, middle] "(import middle) (document g (:r (middle/call \"hi\")))"
                                                                                "{\"r\": \"hi!\"}")
    , ("imports are not passed on to importers",   importsFailWith ["qualifierName = \"lower\""] [lower, middle]
                                                                   "(import middle) (document g (:r (lower/shout \"hi\")))")
    , ("nor an importer's imports to a module",    importsFailIn "unaware.ouro" ["qualifierName = \"lower\""] [lower, unaware]
                                                                   "(import lower) (import unaware) (document g (:r (unaware/call \"hi\")))")
    , ("one path, a module of each importer's own", hostKeys)

      -- Privacy
    , ("an unexported helper is private",          importsFailWith ["unexportedName = \"salutation\""] [helpers]
                                                                   "(import helpers) (document g (:r (helpers/salutation)))")
    , ("a module's graphs are never imported",     importsFailWith ["unexportedName = \"secret\""] [withGraph]
                                                                   "(import with-graph) (document g (:r (with-graph/secret)))")
    , ("a module with no export offers nothing",   importsFailWith ["unexportedName = \"f\""] [("quiet", "(define/procedure f () 1)")]
                                                                   "(import quiet) (document g (:r (quiet/f)))")

      -- The graph of imports
    , ("a module under two names",                 importsToJSON [helpers] "(import helpers) (import helpers as h) (document g (:a (helpers/greet \"A\") :b (h/greet \"B\")))"
                                                                          "{\"a\": \"Hello, A\", \"b\": \"Hello, B\"}")
    , ("a qualifier is the path's last part",      importsToJSON [("catalogue/people", "(export person)\n(define/procedure person (n) (+ \"Person: \" n))")]
                                                                 "(import catalogue/people) (document g (:r (people/person \"A\")))"
                                                                 "{\"r\": \"Person: A\"}")
    , ("two last parts the same need as",          importsFailWith ["Perhaps name one with as"] [peopleA, peopleB]
                                                                   "(import a/people) (import b/people) (document g (:r 1))")
    , ("and with as they are apart",               importsToJSON [peopleA, peopleB]
                                                                 "(import a/people) (import b/people as others) (document g (:a (people/f) :b (others/f)))"
                                                                 "{\"a\": 1, \"b\": 2}")
    , ("a diamond shares its base",                importsToJSON [base, left, right] "(import left) (import right) (document g (:r (+ (left/f) (right/f))))"
                                                                                     "{\"r\": 32}")
    , ("a module imported twice is loaded once",   importsWarnTimes 1 "badName" [badlyNamed, usesBadly "one", usesBadly "two"]
                                                                    "(import one) (import two) (document g (:r (+ (one/f) (two/f))))")

      -- Cycles: imports go one way
    , ("a module cannot import itself",            importsFailWith ["cyclePath = [\"a\",\"a\"]"] [("a", "(import a)\n(export f)\n(define/procedure f () 1)")]
                                                                   "(import a) (document g (:r (a/f)))")
    , ("nor two each other",                       importsFailIn "b.ouro" ["cyclePath = [\"a\",\"b\",\"a\"]"]
                                                                   [("a", "(import b)\n(export f)\n(define/procedure f () 1)"), ("b", "(import a)\n(export f)\n(define/procedure f () 2)")]
                                                                   "(import a) (document g (:r (a/f)))")
    , ("nor three in a circle",                    importsFailWith ["cyclePath = [\"a\",\"b\",\"c\",\"a\"]"]
                                                                   [("a", "(import b)\n(export f)\n(define/procedure f () 1)"), ("b", "(import c)\n(export f)\n(define/procedure f () 2)"), ("c", "(import a)\n(export f)\n(define/procedure f () 3)")]
                                                                   "(import a) (document g (:r (a/f)))")

      -- Imported functions are values like any other
    , ("an imported function as a value",          compilesToJSON "(import linked-art/base) (document g (let ($f base/aat) (f \"1\" \"A\")))"
                                                                  "{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}")
    , ("with a hole",                              compilesToJSON "(import linked-art/base) (document g (:r (map (\"1\" \"2\") (base/aat ? \"A\"))))"
                                                                  "{\"r\": [{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}, {\"id\": \"http://vocab.getty.edu/aat/2\", \"type\": \"Type\", \"_label\": \"A\"}]}")
    , ("passed to map",                            compilesToJSON "(import linked-art/base) (document g (:r (len (map (\"A\" \"B\") base/description))))"
                                                                  "{\"r\": 2}")
    , ("as a step of ->",                          importsToJSON [helpers] "(import helpers) (document g (:r (-> \"Ann\" (helpers/greet))))"
                                                                          "{\"r\": \"Hello, Ann\"}")
    , ("in a case condition",                      importsToJSON [("checks", "(export big)\n(define/procedure big (n) (gt n 10))")]
                                                                 "(import checks) (document g (:r (case 20 ((when (checks/big 20)) \"big\") (otherwise \"small\"))))"
                                                                 "{\"r\": \"big\"}")
    , ("a wrong number of arguments",              failsWith "nameOfFunc = \"aat\""
                                                             "(import linked-art/base) (document g (base/aat 1 2 3))")
    , ("a bad argument is blamed at the call",     importsFailIn "inline-test" ["expectedRefinement = \"Text\""] []
                                                                   "(import linked-art/base) (document g (base/aat 5 \"A\"))")
    , ("an error in its body is in its module",    importsFailIn "broken-body.ouro" ["Index"] [("broken-body", "(export bad)\n(define/procedure bad () (get () 5))")]
                                                                   "(import broken-body) (document g (:r (broken-body/bad)))")

      -- Errors and warnings inside an imported module are reported, in its file
    , ("a lexical error in a module",              importsFailIn "unterminated.ouro" ["LexicalError"] [("unterminated", "(export f)\n(define/procedure f () \"open)")]
                                                                   "(import unterminated) (document g (:r 1))")
    , ("a parse error in a module",                importsFailIn "unparsed.ouro" ["LexicalError"] [unparsed]
                                                                   "(import unparsed) (document g (:r 1))")
    , ("a bad export in a module",                 importsFailIn "misexported.ouro" ["defines no function by that name"] [("misexported", "(export g)\n(define/procedure f () 1)")]
                                                                   "(import misexported) (document g (:r 1))")
    , ("a missing import in a module",             importsFailIn "needy.ouro" ["missingModule = \"nope\""] [("needy", "(import nope)\n(export f)\n(define/procedure f () 1)")]
                                                                   "(import needy) (document g (:r 1))")
    , ("every missing import in a module",         importsFailWithEach ["\"nope\"", "\"nada\""] [("needy", "(import nope)\n(import nada)\n(export f)\n(define/procedure f () 1)")]
                                                                       "(import needy) (document g (:r 1))")
    , ("a missing module and a broken one",        importsFailWithEach ["missingModule = \"nope\"", "Expected argument list"] [unparsed]
                                                                       "(import nope) (import unparsed) (document g (:r 1))")
    , ("a module's warnings reach the importer",   importsWarnTimes 1 "The procedure 'badName' is not named in kebab-case" [badlyNamed]
                                                                    "(import badly-named) (document g (:r (badly-named/badName)))")

      -- Names
    , ("a binding named like a qualifier",         compilesToJSON "(import linked-art/base) (document g (let ($base 1) (:a base :b (base/aat \"1\" \"A\"))))"
                                                                  "{\"a\": 1, \"b\": {\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}}")
    , ("a parameter's name has no /",              failsWith "The parameter 'a/b' has a '/' in it"
                                                             "(define/procedure f (a/b) 1) (document g (:r (f 1)))")
    , ("nor a fn's",                               failsWith "The parameter 'a/b' has a '/' in it"
                                                             "(document g (:r ((fn (a/b) 1) 1)))")

      -- Writing imports and exports
    , ("an import names a module",                 failsWith "An import is written (import path) or (import path as name)"
                                                             "(import) (document g (:r 1))")
    , ("as needs a name after it",                 failsWith "An import is written (import path) or (import path as name)"
                                                             "(import linked-art/base as) (document g (:r 1))")
    , ("an import names one module",               failsWith "An import is written (import path) or (import path as name)"
                                                             "(import linked-art/base extra) (document g (:r 1))")
    , ("a path has no empty part",                 failsWith "has an empty part"
                                                             "(import a//b) (document g (:r 1))")
    , ("an export names functions",                failsWith "An export names the module's functions"
                                                             "(export 1) (document g (:r 1))")
    , ("an export may come before imports",        compilesToJSON "(export f) (import linked-art/base) (define/procedure f () 1) (document g (:r (f)))"
                                                                  "{\"r\": 1}")

      -- The bundled std
    , ("linked-art/base exports exactly its patterns",    failsWith "exports: aat, core, description, identifier, language, name, nationality, occupation, shape, statement, statement_kind, style, tgn, ulan, work_type."
                                                             "(import linked-art/base) (document g (base/nope 1))")
    , ("every bundled function is documented",     stdIsDocumented)
    , ("bundled modules are named with /",        bundledNamesUseSlash)
    , ("every file in lib/ is bundled",            bundledMatchesLib)
    ]

    where
    helpers     = ("helpers", "(export greet)\n(define/procedure salutation () \"Hello, \")\n(define/procedure greet (n) (+ (salutation) n))")
    people      = ("people", "(export titled)\n(define/refinement titled (#record r) (has r _label))")
    lower       = ("lower", "(export shout)\n(define/procedure shout (s) (+ s \"!\"))")
    middle      = ("middle", "(import lower)\n(export call)\n(define/procedure call (s) (lower/shout s))")
    unaware     = ("unaware", "(export call)\n(define/procedure call (s) (lower/shout s))")
    withGraph   = ("with-graph", "(export f)\n(define/procedure f () 1)\n(document secret (:x 1))")
    peopleA     = ("a/people", "(export f)\n(define/procedure f () 1)")
    peopleB     = ("b/people", "(export f)\n(define/procedure f () 2)")
    base        = ("base", "(export one)\n(define/procedure one () 1)")
    left        = ("left", "(import base)\n(export f)\n(define/procedure f () (+ (base/one) 10))")
    right       = ("right", "(import base)\n(export f)\n(define/procedure f () (+ (base/one) 20))")
    badlyNamed  = ("badly-named", "(export badName)\n(define/constant badName 1)")
    usesBadly n = (n, "(import badly-named)\n(export f)\n(define/constant f (badly-named/badName))")
    unparsed    = ("unparsed", "(export f)\n(define/procedure f)")


-- The host keys each module: here a library's imports are its own, as a vendored library's
-- are, so lib/m's (import helpers) is lib/helpers, and the file's is helpers
hostKeys :: Property
hostKeys = withTests 1 . property $
    case runIdentity (compileUsing host "inline-test" "g" "(import lib/m) (import helpers) (document g (:a (m/f) :b (helpers/v)))") of
        CompilationSuccess _ ast -> T.filter (not . isSpace) (TL.toStrict (toJSON defaultOptions ast)) === "{\"a\":1,\"b\":2}"
        failed                   -> annotate (describe failed) >> failure
    where
    sources = Map.fromList
        [ ("lib/m",       "(import helpers)\n(export f)\n(define/procedure f () (helpers/v))")
        , ("lib/helpers", "(export v)\n(define/procedure v () 1)")
        , ("helpers",     "(export v)\n(define/procedure v () 2)")
        ]
    host = hostLoader resolver reader
    resolver importer path = pure $
        let key = case T.breakOn "/" <$> importer of
                      Just (lib, rest) | not (T.null rest) -> lib <> "/" <> path
                      _other                               -> path
        in case Map.member key sources of
               True  -> Resolved key
               False -> Missing [T.unpack key <> ".ouro"]
    reader key = pure (maybe (Unreadable (T.unpack key) "No such module.") (Found (T.unpack key <> ".ouro")) (Map.lookup key sources))


-- Every function a bundled module defines has a (doc "..."), since the bundled modules are
-- where curators look things up
stdIsDocumented :: Property
stdIsDocumented = withTests 1 . property $ do
    assert (not (Map.null bundled))
    undocumented <- fmap concat . traverse undocumentedIn $ Map.elems bundled
    undocumented === []
    where
    undocumentedIn (file, source) =
        case tokenize file source >>= parseModule of
            Left err -> annotate (show err) >> failure
            Right m  -> pure [ (file, name) | M.SomeFunction (M.Function _ _ name Nothing _ _ _) <- Map.elems (M._functionRegistry m) ]


-- Bundled modules are named with '/' on every platform: file-embed joins a folder's files
-- with the platform's separator, '\' on Windows, which would make linked-art/base unreachable there
bundledNamesUseSlash :: Property
bundledNamesUseSlash = withTests 1 . property $ do
    annotate (show (Map.keys bundled))
    assert (Map.member "linked-art/base" bundled)
    assert (not (any (T.isInfixOf "\\") (Map.keys bundled)))
    assert (not (any (T.isInfixOf "\\" . T.pack . fst) (Map.elems bundled)))


-- The bundled modules are exactly the files in lib/. A file added there is not noticed by the
-- build: file-embed tracks the files it embedded, and neither GHC nor cabal watches the folder,
-- so a stale build would leave a new module out without a word. This test says which.
bundledMatchesLib :: Property
bundledMatchesLib = withTests 1 . property $ do
    onDisk <- evalIO (ouroFiles "lib")
    annotate "A module in lib/ is not in the build: run cabal clean, then cabal build all"
    sort onDisk === sort (map fst (Map.elems bundled))
    where
    ouroFiles dir = do
        entries <- listDirectory dir
        concat <$> traverse (inside dir) entries
    inside dir entry = do
        let path = dir <> "/" <> entry
        isFolder <- doesDirectoryExist path
        case isFolder of
            True  -> ouroFiles path
            False -> pure [ path | ".ouro" `isSuffixOf` entry ]


-- Every error modules can raise, each with its code, the file, line and column it is
-- reported at, and what its message and hint tell the reader
moduleErrors :: Group
moduleErrors = Group "Modules: every error, with its code, place and hint"
    [ -- Imports and exports come first
      ("an import after a definition",             importsFailAt "SYN0000" ("inline-test", 1, 27) ["Imports and exports come first", "Perhaps move it to the top of the file"] []
                                                                 "(define/procedure f () 1) (import linked-art/base) (document g (:r 1))")
    , ("an export after a graph",                  importsFailAt "SYN0000" ("inline-test", 1, 21) ["Imports and exports come first"] []
                                                                 "(document g (:r 1)) (export f) (define/procedure f () 1)")

      -- Writing an import
    , ("an import with no module",                 importsFailAt "SYN0000" ("inline-test", 1, 8) ["An import is written (import path) or (import path as name)"] []
                                                                 "(import) (document g (:r 1))")
    , ("an import with as and no name",            importsFailAt "SYN0000" ("inline-test", 1, 25) ["An import is written (import path) or (import path as name)"] []
                                                                 "(import linked-art/base as) (document g (:r 1))")
    , ("an import of two modules",                 importsFailAt "SYN0000" ("inline-test", 1, 25) ["An import is written (import path) or (import path as name)"] []
                                                                 "(import linked-art/base extra) (document g (:r 1))")
    , ("a path with an empty part inside",         importsFailAt "SYN0000" ("inline-test", 1, 1) ["The module path 'a//b' has an empty part", "names joined by '/'"] []
                                                                 "(import a//b) (document g (:r 1))")
    , ("a path ending in /",                       importsFailAt "SYN0000" ("inline-test", 1, 1) ["The module path 'a/' has an empty part"] []
                                                                 "(import a/) (document g (:r 1))")
    , ("a path starting with /",                   importsFailAt "SYN0000" ("inline-test", 1, 1) ["The module path '/a' has an empty part"] []
                                                                 "(import /a) (document g (:r 1))")
    , ("a path is written with /, never \\",       importsFailAt "SYN0000" ("inline-test", 1, 12) ["Unexpected token"] []
                                                                 "(import std\\base) (document g (:r 1))")
    , ("an alias with a /",                        importsFailAt "SYN0000" ("inline-test", 1, 28) ["The import's name 'a/b' has a '/' in it", "so it is one name"] []
                                                                 "(import linked-art/base as a/b) (document g (:r 1))")
    , ("one module imported twice",                importsFailAt "SYN0000" ("inline-test", 1, 26) ["Two imports are both qualified 'base': linked-art/base and linked-art/base.", "(import linked-art/base as another-name)"] []
                                                                 "(import linked-art/base) (import linked-art/base) (document g (:r 1))")
    , ("two modules with one last part",           importsFailAt "SYN0000" ("inline-test", 1, 19) ["Two imports are both qualified 'people': a/people and b/people."] [peopleA, peopleB]
                                                                 "(import a/people) (import b/people) (document g (:r 1))")

      -- Writing an export
    , ("a second export",                          importsFailAt "SYN0000" ("inline-test", 1, 12) ["A module has one export", "Perhaps join them into one: (export f g)"] []
                                                                 "(export f) (export h) (define/procedure f () 1) (define/procedure h () 2) (document g (:r 1))")
    , ("an empty export",                          importsFailAt "SYN0000" ("inline-test", 1, 1) ["An export names at least one function"] []
                                                                 "(export) (document g (:r 1))")
    , ("an export of a value",                     importsFailAt "SYN0000" ("inline-test", 1, 9) ["An export names the module's functions"] []
                                                                 "(export 1) (document g (:r 1))")
    , ("an export of nothing defined",             importsFailAt "SYN0000" ("inline-test", 1, 9) ["The module exports 'nope', but defines no function by that name", "A module exports its own functions only"] []
                                                                 "(export nope) (document g (:r 1))")
    , ("an export of a near name",                 importsFailAt "SYN0000" ("inline-test", 1, 9) ["The module exports 'mien'", "Perhaps you meant 'mine'"] []
                                                                 "(export mien) (define/procedure mine () 1) (document g (:r 1))")
    , ("an export of a graph",                     importsFailAt "SYN0000" ("inline-test", 1, 9) ["The module exports 'g', but defines no function by that name"] []
                                                                 "(export g) (document g (:r 1))")
    , ("a function exported twice",                importsFailAt "SYN0000" ("inline-test", 1, 11) ["The function 'f' is exported twice", "Perhaps remove one of them"] []
                                                                 "(export f f) (define/procedure f () 1) (document g (:r 1))")

      -- A '/' qualifies an imported name, and nothing else
    , ("a defn named with a /",                    importsFailAt "SYN0000" ("inline-test", 1, 1) ["The function 'std/inc' has a '/' in its name", "such as 'std-inc'"] []
                                                                 "(define/procedure std/inc (n) n) (document g (:r 1))")
    , ("a let binding named with a /",             importsFailAt "SYN0000" ("inline-test", 1, 19) ["The name 'std/x' has a '/' in it", "Perhaps use '-' instead"] []
                                                                 "(document g (let ($std/x 1) (:r 1)))")
    , ("a parameter named with a /",               importsFailAt "SYN0000" ("inline-test", 1, 1) ["The parameter 'a/b' has a '/' in it", "Perhaps use '-' instead"] []
                                                                 "(define/procedure f (a/b) 1) (document g (:r (f 1)))")
    , ("a fn's parameter named with a /",          importsFailAt "SYN0000" ("inline-test", 1, 18) ["The parameter 'a/b' has a '/' in it"] []
                                                                 "(document g (:r ((fn (a/b) 1) 1)))")
    , ("a pattern's hole named with a /",          importsFailAt "SYN0000" ("inline-test", 1, 1) ["The parameter 'a/b' has a '/' in it"] []
                                                                 "(define/procedure f ((?a/b)) 1) (document g (:r 1))")

      -- Finding a module
    , ("a module that does not exist",             importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"nope\"", "The bundled modules are in the folders aat, linked-art, ouro and std, and importing a folder, as import aat, lists its modules."] []
                                                                 "(import nope) (document g (:r 1))")
    , ("a module near a bundled one",              importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"linked_art/bsae\"", "Perhaps you meant 'linked_art/base'"] []
                                                                 "(import linked-art/bsae) (document g (:r 1))")
    , ("a folder of bundled modules is not one",   importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"linked_art\"", "'linked_art' is a folder of modules, not a module: perhaps import linked_art/base", "Its modules are: linked_art/actor, linked_art/base, linked_art/digital, linked_art/exhibition, linked_art/object, linked_art/provenance, linked_art/time, linked_art/vocab."] []
                                                                 "(import linked-art) (document g (:r 1))")
    , ("std is reserved beyond its modules",       importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"std/nope\""] [("std/nope", "(export f)\n(define/procedure f () 1)")]
                                                                 "(import std/nope) (document g (:r 1))")
    , ("a missing module, imported second",        importsFailAt "SCP0006" ("inline-test", 1, 26) ["missingModule = \"nope\""] []
                                                                 "(import linked-art/base) (import nope) (document g (:r 1))")
    , ("a missing module, inside a module",        importsFailAt "SCP0006" ("needy.ouro", 2, 1) ["missingModule = \"nope\""] [("needy", "(export f)\n(import nope)\n(define/procedure f () 1)")]
                                                                 "(import needy) (document g (:r 1))")

      -- Cycles
    , ("a module importing itself",                importsFailAt "SCP0009" ("a.ouro", 1, 1) ["cyclePath = [\"a\",\"a\"]", "Modules cannot import each other in a circle", "Imports go one way"] [("a", "(import a)\n(export f)\n(define/procedure f () 1)")]
                                                                 "(import a) (document g (:r (a/f)))")
    , ("two modules importing each other",         importsFailAt "SCP0009" ("b.ouro", 1, 1) ["cyclePath = [\"a\",\"b\",\"a\"]", "Perhaps move what they share into a module of its own"] [("a", "(import b)\n(export f)\n(define/procedure f () 1)"), ("b", "(import a)\n(export f)\n(define/procedure f () 2)")]
                                                                 "(import a) (document g (:r (a/f)))")
    , ("three modules in a circle",                importsFailAt "SCP0009" ("c.ouro", 2, 1) ["cyclePath = [\"a\",\"b\",\"c\",\"a\"]"] [("a", "(import b)\n(export f)\n(define/procedure f () 1)"), ("b", "(import c)\n(export f)\n(define/procedure f () 2)"), ("c", "(export f)\n(import a)\n(define/procedure f () 3)")]
                                                                 "(import a) (document g (:r (a/f)))")

      -- Errors inside a module are reported at their own line and column. An unterminated
      -- string is reported where the input ends, not at its opening quote: pinned as it is
    , ("a lexical error inside a module",          importsFailAt "SYN0000" ("unterminated.ouro", 2, 24) ["This string is never closed"] [("unterminated", "(export f)\n(define/procedure f () \"open)")]
                                                                 "(import unterminated) (document g (:r 1))")
    , ("a parse error inside a module",            importsFailAt "SYN0000" ("unparsed.ouro", 2, 20) ["Expected argument list"] [unparsed]
                                                                 "(import unparsed) (document g (:r 1))")
    , ("a bad export inside a module",             importsFailAt "SYN0000" ("misexported.ouro", 1, 9) ["The module exports 'g'"] [("misexported", "(export g)\n(define/procedure f () 1)")]
                                                                 "(import misexported) (document g (:r 1))")
    , ("an error in an imported function's body",  importsFailAt "SCP0003" ("broken-body.ouro", 2, 34) ["attemptedIndex = 5"] [("broken-body", "(export bad)\n(define/procedure bad () (get () 5))")]
                                                                 "(import broken-body) (document g (:r (broken-body/bad)))")

      -- Qualified names
    , ("a bundled module that is not imported",    importsFailAt "SCP0007" ("inline-test", 1, 14) ["qualifierName = \"base\"", "perhaps add import linked_art/base at the top of the file"] []
                                                                 "(document g (base/name \"A\"))")
    , ("a qualifier near an import",               importsFailAt "SCP0007" ("inline-test", 1, 39) ["qualifierName = \"basee\"", "Perhaps you meant 'base'"] []
                                                                 "(import linked-art/base) (document g (basee/name \"A\"))")
    , ("a qualifier in a file with no imports",    importsFailAt "SCP0007" ("inline-test", 1, 14) ["qualifierName = \"other\"", "This file imports nothing"] []
                                                                 "(document g (other/f 1))")
    , ("a qualifier far from every import",        importsFailAt "SCP0007" ("inline-test", 1, 39) ["qualifierName = \"zzz\"", "This file imports: base."] []
                                                                 "(import linked-art/base) (document g (zzz/f 1))")
    , ("a name the module does not export",        importsFailAt "SCP0008" ("inline-test", 1, 39) ["unexportedName = \"nam\"", "exports: aat, core, description, identifier,", "Perhaps you meant 'name'"] []
                                                                 "(import linked-art/base) (document g (base/nam \"A\"))")
    , ("a name not exported, inside a module",     importsFailAt "SCP0008" ("uses.ouro", 3, 25) ["unexportedName = \"nope\""] [("uses", "(import linked-art/base)\n(export f)\n(define/procedure f () (base/nope))")]
                                                                 "(import uses) (document g (:r (uses/f)))")
    , ("a qualifier unknown inside a module",      importsFailAt "SCP0007" ("uses.ouro", 2, 25) ["qualifierName = \"base\"", "perhaps add import linked_art/base"] [("uses", "(export f)\n(define/procedure f () (base/name \"A\"))")]
                                                                 "(import uses) (document g (:r (uses/f)))")

      -- A failed import stops the compile: nothing after it is evaluated, so nothing echoes it
    , ("a missing module is the only error",       importsFailTimes 1 [] "(import nope) (document g (:a (nope/f) :b (base/name 1 2)))")
    , ("as is a broken module",                    importsFailTimes 1 [unparsed] "(import unparsed) (document g (:a (unparsed/f) :b (get () 5)))")

      -- Warnings inside a module are reported in its file
    , ("a warning inside a module",                importsWarnIn "badly-named.ouro" "The procedure 'badName' is not named in kebab-case" [("badly-named", "(export badName)\n(define/procedure badName () 1)")]
                                                                 "(import badly-named) (document g (:r (badly-named/badName)))")

      -- A module says where it was looked for, and std/… is always the bundled module
    , ("a missing module says where it looked",    importsFailAt "SCP0006" ("inline-test", 1, 1) ["Looked for nope.ouro.", "The bundled modules are in the folders aat, linked-art, ouro and std, and importing a folder, as import aat, lists its modules."] []
                                                                 "(import nope) (document g (:r 1))")
    , ("a project's linked-art/base is not imported",     importsToJSON [mineStd] "(import linked-art/base) (document g (base/aat \"1\" \"A\"))"
                                                                          "{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}")
    , ("nor a std/ module only the project has",   importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"std/nope\""] [("std/nope", "(export f)\n(define/procedure f () 1)")]
                                                                 "(import std/nope) (document g (:r 1))")
    ]

    where
    peopleA  = ("a/people", "(export f)\n(define/procedure f () 1)")
    peopleB  = ("b/people", "(export f)\n(define/procedure f () 2)")
    unparsed = ("unparsed", "(export f)\n(define/procedure f)")
    mineStd  = ("linked-art/base", "(export core)\n(define/procedure core (a b c) \"mine\")")


-- Where a diagnostic is shown: in the file it was reported in, with that file's line. The
-- command line once showed every diagnostic in the file compiled, so an error inside an
-- imported module was printed with the wrong file's name and the wrong line.
sourceFrames :: Group
sourceFrames = Group "Modules: each diagnostic is shown in its own file"
    [ ("an error in a module, in that module",     frameOfError [brokenBody] "(import broken-body) (document g (:r (broken-body/bad)))"
                                                                (SourceFrame "broken-body.ouro" 2 34 "(define/procedure bad () (get () 5))"))
    , ("an error in the file, in the file",        frameOfError [] "(document g\n  (:r (get () 5)))"
                                                                (SourceFrame "inline-test" 2 15 "  (:r (get () 5)))"))
    , ("a cycle, in the module that closes it",    frameOfError [("a", "(import b)\n(export f)\n(define/procedure f () 1)"), ("b", "(export f)\n(import a)\n(define/procedure f () 2)")] "(import a) (document g (:r (a/f)))"
                                                                (SourceFrame "b.ouro" 2 1 "(import a)"))
    , ("a warning in a module, in that module",    frameOfWarning [("badly-named", "(export badName)\n(define/procedure badName () 1)")] "(import badly-named) (document g (:r (badly-named/badName)))"
                                                                  (SourceFrame "badly-named.ouro" 2 1 "(define/procedure badName () 1)"))
    , ("a bundled module's line, from the compiler", withTests 1 . property $ do
                                                       -- core's line is found, not written, so reformatting base.ouro keeps the test
                                                       source <- maybe (fail "linked-art/base is not bundled") pure (bundledFile "lib/linked-art/base.ouro")
                                                       line   <- maybe (fail "linked-art/base has no core") (pure . (+ 1)) (findIndex ("(define/procedure core " `T.isPrefixOf`) (T.lines source))
                                                       sourceFrame bundledFile (at "lib/linked-art/base.ouro" line 1) === SourceFrame "lib/linked-art/base.ouro" line 1 "(define/procedure core ⊢ record (<id ⊢ uri> <type ⊢ text> <label ⊢ text>)")
    , ("a line past the end is empty",             withTests 1 . property $
                                                       sourceFrame (const (Just "one line")) (at "f.ouro" 3 1) === SourceFrame "f.ouro" 3 1 "")
    , ("an unknown file is empty",                 withTests 1 . property $
                                                       sourceFrame (const Nothing) (at "f.ouro" 1 1) === SourceFrame "f.ouro" 1 1 "")
    ]

    where
    brokenBody = ("broken-body", "(export bad)\n(define/procedure bad () (get () 5))")

    at file line column = SourcePos file (mkPos line) (mkPos column)

    -- The frame of the program's first error, with the sources of the program and its modules
    frameOfError modules src expected = withTests 1 . property $
        case compileWithModules modules src of
            CompilationFailure _ (err :| _) -> sourceFrame (sourcesOf modules src) (errPos err) === expected
            compiled                        -> annotate (describe compiled) >> failure

    frameOfWarning modules src expected = withTests 1 . property $
        case compileWithModules modules src of
            CompilationSuccess (OuroWarning pos _ : _) _ -> sourceFrame (sourcesOf modules src) pos === expected
            compiled                                     -> annotate (describe compiled) >> failure

    sourcesOf modules src file
        | file == "inline-test" = Just src
        | otherwise             = lookup file [ (T.unpack path <> ".ouro", source) | (path, source) <- modules ]
