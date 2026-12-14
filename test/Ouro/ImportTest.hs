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
                                                compileUsingML, defaultOptions,
                                                sourceFrame, toJSON)
import           Data.Ouro.Lisp.Eval.Builtins  (primitiveRegistry)
import           Data.Ouro.Lisp.Module.Bundled (bundled)
import           Data.Ouro.Lisp.Module.Loader  (LoadEnv (..), Lookup (..),
                                                Resolved (..), bundledRead, bundledRoots,
                                                fromSources, hostLoader,
                                                movedModules, readMLSource)
import           Data.Ouro.Lisp.Module.Prim    (primModules)
import qualified Data.Set                      as Set
import qualified Data.Ouro.Lisp.Module.Types   as M
import           Data.Ouro.ML.Parser           (parseModule)
import qualified Data.Text                     as T
import qualified Data.Text.Lazy                as TL
import           Hedgehog
import           System.Directory              (doesDirectoryExist,
                                                listDirectory)
import           Text.Megaparsec               (SourcePos (..), initialPos, mkPos)
import qualified Utils                         as Lisp
import           MLUtils                       (compileG, compileWithModules,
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
    [ ("a primitive is its built-in",              compilesToJSON "import ouro/prim/number\nlet g : Document =\n  a = number/(-) 3 1\n  b = number/(/) 6 2\n  c = number/max [ 1 | 5 | 2 ]\n"
                                                                  "{\"a\": 2, \"b\": 3, \"c\": 5}")
    , ("an alias qualifies a primitive module",    compilesToJSON "import ouro/prim/number as n\nlet g : Document =\n  a = n/gt 2 1\n"
                                                                  "{\"a\": true}")
    , ("and the built-in is still in scope",       compilesToJSON "import ouro/prim/number\nlet g : Document =\n  a = 3 - 1\n  b = number/(-) 3 1\n"
                                                                  "{\"a\": 2, \"b\": 2}")
    , ("a primitive takes its built-in's arguments", importsFailWith ["IncorrectArity", "nameOfFunc = \"number/gt\"", "expectNoArgs = 2", "gt takes two operands"] []
                                                                  "import ouro/prim/number\nlet g : Document =\n  a = number/gt 1\n")
    , ("and its signature, the built-in named",    failsWith "role = ArgumentOf (Primitive \"gt\") 1"
                                                                  "import ouro/prim/number as n\nlet g : Document =\n  a = n/gt \"a\" 1\n")
    , ("a module exports only its primitives",     importsFailWith ["NotExported", "exports: ( * ), (-), (/), geq, gt, leq, lt, max, min."] []
                                                                  "import ouro/prim/number\nlet g : Document =\n  a = number/(+) 1 2\n")
    , ("what takes more than one kind is legacy's", withTests 1 . property $
                                                   [ path | (path, names) <- Map.toList primModules, any (`elem` ["+", "len", "contains"]) (Map.elems names) ] === ["ouro/prim/legacy"])
    , ("a primitive module that does not exist",   importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"ouro/prim/nope\""] []
                                                                  "import ouro/prim/nope\nlet g : Document =\n  r = 1\n")
    , ("ouro/prim is a folder of modules",         importsFailAt "SCP0006" ("inline-test", 1, 1) ["'ouro/prim' is a folder of modules, not a module", "Its modules are: ouro/prim/array, ouro/prim/boolean, ouro/prim/legacy, ouro/prim/number, ouro/prim/record, ouro/prim/text, ouro/prim/value."] []
                                                                  "import ouro/prim\nlet g : Document =\n  r = 1\n")
    , ("a project's module never stands in for one", importsToJSON [("ouro/prim/number", "export gt\nlet gt a b = \"mine\"\n")]
                                                                  "import ouro/prim/number\nlet g : Document =\n  a = number/gt 2 1\n"
                                                                  "{\"a\": true}")
    , ("++ joins two texts, imported or not",      compilesToJSON "import ouro/prim/text\nlet g : Document =\n  a = \"Ma\" ++ \"net\"\n  b = text/(++) \"Mo\" \"net\"\n"
                                                                  "{\"a\": \"Manet\", \"b\": \"Monet\"}")
    , ("and texts only",                           failsWith "role = ArgumentOf (Primitive \"++\") 2" "let g : Document =\n  a = \"a\" ++ 1\n")
    , ("text's length counts code points",         compilesToJSON "import ouro/prim/text\nlet g : Document =\n  a = text/length \"Manet\"\n  b = text/length \"é\"\n  c = text/length \"\"\n"
                                                                  "{\"a\": 5, \"b\": 2, \"c\": 0}")
    , ("and takes a text only",                    failsWith "role = ArgumentOf (Primitive \"text/length\") 1" "import ouro/prim/text\nlet g : Document =\n  a = text/length [ 1 ]\n")
    , ("text's contains looks for a part",         compilesToJSON "import ouro/prim/text\nlet g : Document =\n  a = text/contains \"Amsterdam\" \"dam\"\n  b = text/contains \"Amsterdam\" \"Dam\"\n"
                                                                  "{\"a\": true, \"b\": false}")
    , ("and an array's for an element",            compilesToJSON "import ouro/prim/array\nlet g : Document =\n  a = array/contains [ 1 | 2 ] 2\n  b = array/length [ 1 | 2 | 3 ]\n"
                                                                  "{\"a\": true, \"b\": 3}")
    , ("array's contains takes an array only",     failsWith "role = ArgumentOf (Primitive \"array/contains\") 1" "import ouro/prim/array\nlet g : Document =\n  a = array/contains \"Amsterdam\" \"dam\"\n")
    , ("an array of data, comparing as eq does",    failsWith "expectedRefinement = \"Array Data\"" "import ouro/prim/array\nlet g : Document =\n  a = array/contains [ 1 | not ] 1\n")
    , ("array's join, of two arrays",              compilesToJSON "import ouro/prim/array\nlet g : Document =\n  a = array/join [ 1 ] [ \"a\" ]\n"
                                                                  "{\"a\": [1, \"a\"]}")
    , ("and arrays only",                          failsWith "role = ArgumentOf (Primitive \"array/join\") 2" "import ouro/prim/array\nlet g : Document =\n  a = array/join [ 1 ] \"b\"\n")
    , ("record's eq-unordered, pairs in any order", compilesToJSON "import ouro/prim/record\nlet g : Document =\n  a = record/eq_unordered (a = 1 b = 2) (b = 2 a = 1)\n  b = record/eq_unordered (a = 1) (a = 2)\n"
                                                                  "{\"a\": true, \"b\": false}")
    , ("the records inside too, an array's in order", compilesToJSON "import ouro/prim/record\nlet g : Document =\n  a = record/eq_unordered (r = (c = 1 d = 2)) (r = (d = 2 c = 1))\n  b = record/eq_unordered (r = [ 1 | 2 ]) (r = [ 2 | 1 ])\n"
                                                                  "{\"a\": true, \"b\": false}")
    , ("and records only",                         failsWith "role = ArgumentOf (Primitive \"record/eq-unordered\") 1" "import ouro/prim/record\nlet g : Document =\n  a = record/eq_unordered [ 1 ] (a = 1)\n")
    , ("the empty record is one value, eq and eq-unordered to itself", compilesToJSON "import ouro/prim/record\nlet g : Document =\n  a = (empty :: Record) == (empty :: Record)\n  b = record/eq_unordered (empty :: Record) (empty :: Record)\n  c = record/eq_unordered (empty :: Record) (a = 1)\n  d = empty :: Record\n"
                                                                  "{\"a\": true, \"b\": true, \"c\": false, \"d\": {}}")
    , ("the empty array is one value, whether written or left by an operation", compilesToJSON "import ouro/prim/array\nlet g : Document =\n  a = [ ] == filter [ 1 ] (fn x => false)\n  b = [ ] == array/setminus [ 1 ] [ 1 ]\n  c = [ ]\n"
                                                                  "{\"a\": true, \"b\": true, \"c\": []}")
    , ("an empty record as a context is an empty context", compilesToJSON "let g : Document =\n  @context = empty :: Record\n  a        = 1\n"
                                                                  "{\"@context\": {}, \"a\": 1}")
    , ("the two empties, never eq",                compilesToJSON "let g : Document =\n  a = empty :: Record\n  b = [ ]\n  c = (empty :: Record) == [ ]\n"
                                                                  "{\"a\": {}, \"b\": [], \"c\": false}")
    , ("each in its own kind, never the other's",  compilesToJSON "let g : Document =\n  a = (empty :: Record) ∈ Record\n  b = (empty :: Record) ∈ Array\n  c = [ ] ∈ Array\n  d = [ ] ∈ Record\n"
                                                                  "{\"a\": true, \"b\": false, \"c\": true, \"d\": false}")
    , ("record/adjoin adds each value to its key's, as adjoin does", compilesToJSON "import std/record\nlet g : Document =\n  a = record/adjoin (k = 1 l = 2) (k = 3 m = 4)\n  b = record/adjoin (k = 1) (k = 2) == record/adjoin (k = 1) (k = 2)\n"
                                                                  "{\"a\": {\"k\": [1, 3], \"l\": 2, \"m\": [4]}, \"b\": true}")
    , ("record/adjoin takes records alone",        failsWith "expectedRefinement = \"Data \\8745 Record\", actualRefinement = \"Array\""
                                                             "import std/record\nlet g : Document =\n  a = record/adjoin [ 1 ] (k = 2)\n")
    , ("record/distinct drops a record whose pairs differ only in order", compilesToJSON "import std/record\nlet g : Document =\n  a = record/distinct [ (a = 1 b = 2) | (c = 3) | (b = 2 a = 1) ]\n"
                                                                  "{\"a\": [{\"a\": 1, \"b\": 2}, {\"c\": 3}]}")
    , ("where array/distinct keeps both",          compilesToJSON "import std/array\nlet g : Document =\n  a = array/distinct [ (a = 1 b = 2) | (b = 2 a = 1) ]\n"
                                                                  "{\"a\": [{\"a\": 1, \"b\": 2}, {\"b\": 2, \"a\": 1}]}")
    , ("the records inside them too",              compilesToJSON "import std/record\nimport std/array\nlet g : Document =\n  a = array/length (record/distinct [ (r = (c = 1 d = 2)) | (r = (d = 2 c = 1)) ])\n"
                                                                  "{\"a\": 1}")
    , ("record/union, the first array's first",    compilesToJSON "import std/record\nlet g : Document =\n  a = record/union [ (a = 1) | (b = 2) ] [ (b = 2) | (c = 3) ]\n"
                                                                  "{\"a\": [{\"a\": 1}, {\"b\": 2}, {\"c\": 3}]}")
    , ("arrays of records only",                   failsWith "role = ArgumentOf (Primitive \"record/distinct\") 1" "import std/record\nlet g : Document =\n  a = record/distinct [ (a = 1) | 2 ]\n")
    , ("std/record offers it",                     compilesToJSON "import std/record\nlet g : Document =\n  a = record/eq_unordered (a = 1 b = 2) (b = 2 a = 1)\n"
                                                                  "{\"a\": true}")
    , ("a kind's own built-in is never in scope",  failsWith "UnknownQualifier" "let g : Document =\n  a = text/length \"a\"\n")
    , ("the rest of text's are its built-ins",     compilesToJSON "import ouro/prim/text\nlet g : Document =\n  a = text/upper_case \"a\"\n  b = text/split \"a, b\" \", \"\n"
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
    , ("eq, neq, not and to-string have theirs",   compilesToJSON "import ouro/prim/value\nimport ouro/prim/boolean\nimport ouro/prim/text\nlet g : Document =\n  a = value/eq 1 1\n  b = value/neq 1 1\n  c = boolean/not true\n  d = text/to_string 2\n"
                                                                  "{\"a\": true, \"b\": false, \"c\": false, \"d\": \"2\"}")
    , ("legacy holds what takes more than one kind", compilesToJSON "import ouro/prim/legacy\nlet g : Document =\n  a = legacy/(+) 1 2\n  b = legacy/len \"ab\"\n"
                                                                  "{\"a\": 3, \"b\": 2}")

      -- ouro/prelude is what is in scope without an import, and a module as any other
    , ("ouro/prelude is imported as any module",   compilesToJSON "import ouro/prelude\nlet g : Document =\n  a = prelude/(-) 3 1\n  b = prelude/(++) \"a\" \"b\"\n  c = prelude/eq 1 1\n"
                                                                  "{\"a\": 2, \"b\": \"ab\", \"c\": true}")
    , ("and offers no more than its exports",      failsWith "unexportedName = \"days\"" "import ouro/prelude\nlet g : Document =\n  a = prelude/days 1\n")
    ]


-- A module re-exports an import's function by naming it as it calls it, qualified, and offers
-- it by the part after the qualifier: the same function, closing over its own module
reexports :: Group
reexports = Group "Modules: re-exports"
    [ ("a primitive, re-exported",                 importsToJSON [helpers, numbers] "import numbers\nlet g : Document =\n  a = numbers/(-) 5 2\n  b = numbers/max [ 1 | 9 ]\n"
                                                                  "{\"a\": 3, \"b\": 9}")
    , ("a function, re-exported, beside its own",  importsToJSON [helpers, numbers] "import numbers\nlet g : Document =\n  a = numbers/greet \"Ann\"\n  b = numbers/double 4\n"
                                                                  "{\"a\": \"Hello, Ann\", \"b\": 8}")
    , ("closing over its own module",              importsToJSON [helpers, numbers] "import numbers\nlet salutation = \"Bye, \"\nlet g : Document =\n  a = numbers/greet \"Ann\"\n"
                                                                  "{\"a\": \"Hello, Ann\"}")
    , ("a re-export, re-exported",                 importsToJSON [helpers, numbers, top] "import top\nlet g : Document =\n  a = top/(-) 10 1\n  b = top/greet \"Bo\"\n"
                                                                  "{\"a\": 9, \"b\": \"Hello, Bo\"}")
    , ("its arguments are its function's",         importsFailWith ["IncorrectArity", "nameOfFunc = \"numbers/(-)\"", "expectNoArgs = 2"] [helpers, numbers]
                                                                  "import numbers\nlet g : Document =\n  a = numbers/(-) 1\n")
    , ("and a function's, through re-exports",     importsFailWith ["IncorrectArity", "nameOfFunc = \"greet\"", "expectNoArgs = 1", "It is called (greet who)."] [helpers, numbers, top]
                                                                  "import top\nlet g : Document =\n  a = top/greet 1 2\n")
    , ("the module's exports list it",             importsFailWith ["NotExported", "exports: (-), double, greet, max."] [helpers, numbers]
                                                                  "import numbers\nlet g : Document =\n  a = numbers/nope 1\n")
    , ("an import's name it does not re-export is not its own", importsFailWith ["NotExported", "unexportedName = \"( * )\""] [helpers, numbers]
                                                                  "import numbers\nlet g : Document =\n  a = numbers/( * ) 1 2\n")
    , ("a qualifier naming no import",             importsFailAt "SCP0007" ("bad.ouro", 1, 8) ["qualifierName = \"nope\""] [("bad", "export nope/x\n")]
                                                                  "import bad\nlet g : Document =\n  r = 1\n")
    , ("a name the import does not export",        importsFailAt "SCP0008" ("bad.ouro", 2, 8) ["unexportedName = \"plus\"", "exports: ( * ), (-), (/), geq, gt, leq, lt, max, min."]
                                                                  [("bad", "import ouro/prim/number\nexport number/plus\n")]
                                                                  "import bad\nlet g : Document =\n  r = 1\n")
    , ("two exports offering one name",            importsFailAt "SYN0000" ("bad.ouro", 3, 8) ["'number/-' and '-' are both exported as '-'.", "perhaps wrap one"]
                                                                  [("bad", "import ouro/prim/number\nexport number/(-)\n       (-)\nlet (-) a = a\n")]
                                                                  "import bad\nlet g : Document =\n  r = 1\n")
    , ("one re-export written twice",              importsFailAt "SYN0000" ("bad.ouro", 3, 8) ["The function 'number/-' is exported twice."]
                                                                  [("bad", "import ouro/prim/number\nexport number/(-)\n       number/(-)\n")]
                                                                  "import bad\nlet g : Document =\n  r = 1\n")
    ]
    where
    helpers = ("helpers", "export greet\nlet salutation = \"Hello, \"\nlet greet (who : Text) = salutation + who\n")
    numbers = ("numbers", "import ouro/prim/number\nimport helpers\nexport number/(-)\n       number/max\n       helpers/greet\n       double\nlet double x = number/( * ) x 2\n")
    top     = ("top", "import numbers\nexport numbers/(-)\n       numbers/greet\n")


-- std holds a module for each kind, written in Ouro: ouro/prim's operations, re-exported, and
-- those written in Ouro on them
stdModules :: Group
stdModules = Group "Modules: std, each kind's operations"
    [ ("std/text re-exports text's primitives",    compilesToJSON "import std/text\nlet g : Document =\n  a = text/length \"Manet\"\n  b = text/upper_case \"a\"\n  c = text/contains \"Amsterdam\" \"dam\"\n"
                                                                  "{\"a\": 5, \"b\": \"A\", \"c\": true}")
    , ("std/array re-exports array's",             compilesToJSON "import std/array\nlet g : Document =\n  a = array/length [ 1 | 2 ]\n  b = array/join [ 1 ] [ 2 ]\n"
                                                                  "{\"a\": 2, \"b\": [1, 2]}")
    , ("std/text exports these",                   failsWith "exports: contains, ends_with, join_with, length, lower_case, pad_start, replace_all, slice, split, starts_with, trim, upper_case."
                                                             "import std/text\nlet g : Document =\n  a = text/nope \"a\"\n")
    , ("but not ++, always in scope",              failsWith "unexportedName = \"(++)\"" "import std/text\nlet g : Document =\n  a = text/(++) \"a\" \"b\"\n")
    , ("std/array exports these",                  failsWith "exports: contains, distinct, intersect, intersections, join, length, setminus, size, subset, union, unions, zip."
                                                             "import std/array\nlet g : Document =\n  a = array/nope 1\n")
    , ("a re-export takes its primitive's arguments", failsWith "expectNoArgs = 1" "import std/text\nlet g : Document =\n  a = text/length \"a\" \"b\"\n")
    , ("join-with joins texts with a separator",   compilesToJSON "import std/text\nlet g : Document =\n  a = text/join_with [ \"a\" | \"b\" | \"c\" ] \", \"\n"
                                                                  "{\"a\": \"a, b, c\"}")
    , ("one text, with nothing to join",           compilesToJSON "import std/text\nlet g : Document =\n  a = text/join_with [ \"a\" ] \", \"\n"
                                                                  "{\"a\": \"a\"}")
    , ("none, an empty text",                      compilesToJSON "import std/text\nlet g : Document =\n  a = text/join_with [ ] \", \"\n"
                                                                  "{\"a\": \"\"}")
    , ("an empty text is joined as any",           compilesToJSON "import std/text\nlet g : Document =\n  a = text/join_with [ \"\" | \"b\" ] \"-\"\n"
                                                                  "{\"a\": \"-b\"}")
    , ("join-with takes texts",                    failsWith "actualRefinement = \"an array whose element 2 is Number\"" "import std/text\nlet g : Document =\n  a = text/join_with [ \"a\" | 1 ] \", \"\n")
    , ("and a text to join with",                  failsWith "role = ArgumentOf (Defined \"join-with\") 2" "import std/text\nlet g : Document =\n  a = text/join_with [ \"a\" ] 1\n")
    , ("join-with is called with both",            failsWith "It is called (join-with texts sep)." "import std/text\nlet g : Document =\n  a = text/join_with [ \"a\" ]\n")
    , ("a kind's name suggests std's module",      failsWith "perhaps add import std/text at the top of the file" "let g : Document =\n  a = text/length \"a\"\n")
    , ("a project's std/text never stands in for it", importsToJSON [("std/text", "export join_with\nlet join_with a b = \"mine\"\n")]
                                                                  "import std/text\nlet g : Document =\n  a = text/join_with [ \"a\" | \"b\" ] \"-\"\n"
                                                                  "{\"a\": \"a-b\"}")

      -- The built-ins that became their kind's still work, warned of with std's name for each
    , ("a text's built-in is now text's",          warnsWith "'upper-case' is now written 'text/upper-case'" "let g : Document =\n  a = upper_case \"a\"\n")
    , ("an array's, array's",                      warnsWith "'distinct' is now written 'array/distinct'" "let g : Document =\n  a = distinct [ 1 | 1 ]\n")
    , ("but ∪ in a type is no built-in",           warnsWithout "'union' is now written" "let g : Document =\n  a = 1 ∈ Number ∪ Text\n  b = \"a\" :: Number ∪ Text\n")
    , ("len, which took either, names both",       warnsWith "'len' is now written 'text/length or array/length'" "let g : Document =\n  a = len \"a\"\n")
    , ("and contains",                             warnsWith "'contains' is now written 'text/contains or array/contains'" "let g : Document =\n  a = contains \"ab\" \"a\"\n")
    , ("join is text/join-with",                   warnsWith "'join' is now written 'text/join-with'" "let g : Document =\n  a = join [ \"a\" ] \",\"\n")
    , ("a name passed as a value too",             warnsWith "'upper-case' is now written 'text/upper-case'" "let g : Document =\n  a = map [ \"a\" ] upper_case\n")
    , ("inside a procedure",                       warnsWith "'trim' is now written 'text/trim'" "let f s = trim s\nlet g : Document =\n  a = f \" a \"\n")
    , ("+ of a text is ++",                        warnsWith "'+ of texts' is now written '++'" "let g : Document =\n  a = \"a\" + \"b\"\n")
    , ("+ of numbers is not",                      warnsWithout "'(+ text text)'" "let g : Document =\n  a = 1 + 2\n")
    , ("nor is std's name",                        compilesWithoutWarnings "import std/text\nlet g : Document =\n  a = text/upper_case \"a\"\n  b = text/length \"a\"\n")
    , ("nor is ++",                                compilesWithoutWarnings "let g : Document =\n  a = \"a\" ++ \"b\"\n")
    ]


-- A project's prelude, in ouro/prelude's place: its names are in scope unqualified in the
-- project's modules and the file compiled, its own written in Ouro and closing over its module.
-- The prelude, every module it reaches, the bundled modules and a module the host keeps from
-- it see ouro/prelude; the compiler's own names are in scope beside any prelude.
housePreludes :: Group
housePreludes = Group "Modules: a project's own prelude"
    [ ("its own function, unqualified",            housedToJSON "let g : Document =\n  a = greet \"Ann\"\n"
                                                                "{\"a\": \"Hello, Ann\"}")
    , ("closing over its own module",              housedToJSON "let salutation = \"Bye, \"\nlet g : Document =\n  a = greet \"Ann\"\n"
                                                                "{\"a\": \"Hello, Ann\"}")
    , ("and the names it passes on",               housedToJSON "let g : Document =\n  a = 3 - 1\n  b = 1 == 1\n"
                                                                "{\"a\": 2, \"b\": true}")
    , ("its arity, checked as written",            housedFails ["IncorrectArity", "It is called (greet who)."] "let g : Document =\n  a = greet 1 2\n")
    , ("a name it does not pass on is unbound",    housedFails ["ScopeError", "variableName = \"( * )\""] "let g : Document =\n  a = 2 * 3\n")
    , ("and named as ouro/prelude's",              housedFails ["it is ouro/prelude's, and this project's prelude, house, does not pass it on", "Perhaps add prelude/( * ) to house's exports"]
                                                               "let g : Document =\n  a = 2 * 3\n")
    , ("a name of neither is unbound as ever",     housedFails ["'nope' is not bound here: no binding of a where or a let"] "let g : Document =\n  a = nope 1\n")
    , ("a function named after its name warns",    housedWarns "The procedure 'greet' replaces house's 'greet'" "let greet x = x\nlet g : Document =\n  a = greet 1\n")
    , ("but not after one it leaves out",          housedQuiet "let max x = x\nlet g : Document =\n  a = max 1\n")
    , ("nor in a module it imports, for its own",  housedQuiet "let g : Document =\n  a = double 1\n")
    , ("the compiler's own names warn as ever",    warnsWith "The procedure 'days' replaces the built-in 'days'" "let days x = x\nlet g : Document =\n  a = days 1\n")
    , ("the compiler's own are in scope beside it", housedToJSON "let g : Document =\n  a = days 1\n"
                                                                "{\"a\": \"P1D\"}")
    , ("a project's module sees it",               housedToJSON "import people\nlet g : Document =\n  a = people/hi\n"
                                                                "{\"a\": \"Hello, Bo\"}")
    , ("a module it imports sees ouro/prelude",    housedToJSON "let g : Document =\n  a = double 4\n"
                                                                "{\"a\": 8}")
    , ("so does a module the host keeps from it",  housedToJSON "import outside\nlet g : Document =\n  a = outside/triple 2\n"
                                                                "{\"a\": 6}")
    , ("and a bundled module, joining with ++",    housedToJSON "import linked_art/base\nlet g : Document =\n  a = base/aat \"1\" \"A\"\n"
                                                                "{\"a\": {\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}}")
    , ("which the prelude does not pass on",       housedFails ["ScopeError", "variableName = \"(++)\""] "let g : Document =\n  a = \"a\" ++ \"b\"\n")
    , ("a prelude that does not exist",            withTests 1 . property $
                                                   case housedWith "nope" "let g : Document =\n  a = 1\n" of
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

    housedWith prelude src = runIdentity (compileUsingML loader "inline-test" "g" src)
        where
        loader = (fromSources sources) { projectPrelude = Just (initialPos "package.ouro", prelude), seesProjectPrelude = (/= "outside")
                                       , readHostSource = readMLSource }

    sources = Map.fromList
        [ ("house",   "import ouro/prelude\nimport helpers\nexport prelude/(-)\n       prelude/eq\n       greet\n       helpers/double\n"
                      <> "let salutation = \"Hello, \"\nlet greet (who : Text) = salutation ++ who\n")
        , ("helpers", "export double\nlet double n = n * 2\n")
        , ("people",  "export hi\nlet hi = greet \"Bo\"\n")
        , ("outside", "export triple\nlet triple n = n * 3\n")
        ]


-- A module imports others with (import path), and is qualified by the path's last segment
-- or an alias; it exports functions with one (export f g). Both come first in a file.
-- linked-art is bundled with the compiler, and holds Linked Art's own patterns.
imports :: Group
imports = Group "Modules: import, export and the bundled libraries"
    [ ("linked-art's aat builds a Type",           compilesToJSON "import linked_art/base\nlet g : Document =\n  base/aat \"1\" \"A\"\n"
                                                                  "{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}")
    , ("linked-art's name builds a Name",          compilesToJSON "import linked_art/base\nlet g : Document =\n  identified_by = [ base/name (type = \"T\") \"A\" ]\n"
                                                                  "{\"identified_by\": [{\"type\": \"Name\", \"classified_as\": [{\"type\": \"T\"}], \"content\": \"A\"}]}")
    , ("an alias qualifies the module",            compilesToJSON "import linked_art/base as la\nlet g : Document =\n  la/aat \"1\" \"A\"\n"
                                                                  "{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}")
    , ("linked-art compiles without warnings",     compilesWithoutWarnings "import linked_art/base\nlet g : Document =\n  base/aat \"1\" \"A\"\n")
    , ("a local function and an import's apart",   compilesToJSON "import linked_art/base\nlet aat x = \"mine\"\nlet g : Document =\n  a = aat 1\n  b = base/aat \"1\" \"A\"\n"
                                                                  "{\"a\": \"mine\", \"b\": {\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}}")
    , ("every bundled module is under a reserved root", withTests 1 . property $
                                                   [ name | name <- Map.keys bundled, T.takeWhile (/= '/') name `notElem` bundledRoots ] === [])
    , ("and the roots are reserved before they hold one", withTests 1 . property $
                                                   bundledRoots === Set.fromList ["ouro", "std", "linked-art", "aat"])
    , ("/ and /= are not qualified names",         compilesToJSON "let g : Document =\n  a = 6 / 3\n  b = 1 != 2\n"
                                                                  "{\"a\": 2, \"b\": true}")

      -- Finding modules and names
    , ("the module must exist",                    failsWith "missingModule = \"nope\""
                                                             "import nope\nlet g : Document =\n  r = 1\n")
    , ("every missing module is reported",         everyMissingModule)
    , ("a qualifier must be imported",             failsWith "perhaps add import linked_art/base"
                                                             "let g : Document =\n  base/name \"A\"\n")
    , ("an unknown qualifier suggests one",        failsWith "Perhaps you meant 'base'"
                                                             "import linked_art/base\nlet g : Document =\n  basee/name \"A\"\n")
    , ("a name must be exported",                  failsWith "unexportedName = \"nope\""
                                                             "import linked_art/base\nlet g : Document =\n  base/nope 1\n")

      -- Writing imports and exports
    , ("imports come first",                       failsWith "Imports and exports come first"
                                                             "let f = 1\nimport linked_art/base\nlet g : Document =\n  r = 1\n")
    , ("two imports need two qualifiers",          failsWith "Perhaps name one with as"
                                                             "import linked_art/base\nimport linked_art/base\nlet g : Document =\n  r = 1\n")
    , ("an alias is one name",                     Lisp.failsWith "has a '/' in it"
                                                             "(import linked-art/base as a/b) (document g (:r 1))")
    , ("no import is qualified defn",              failsWith "would be qualified 'defn', which begins the keywords defn/const and defn/property"
                                                             "import lib/defn\nlet g : Document =\n  r = 1\n")
    , ("nor is one qualified define",              failsWith "would be qualified 'define', which begins the keywords define/procedure, define/refinement and define/constant"
                                                             "import lib/define\nlet g : Document =\n  r = 1\n")
    , ("as defn is a retired keyword",             Lisp.failsWith "defn is now define/procedure"
                                                             "(import linked-art/base as defn) (document g (:r 1))")
    , ("and as define is no definition",           Lisp.failsWith "'define' is not a definition"
                                                             "(import linked-art/base as define) (document g (:r 1))")
    , ("an export names a defn of the module",     failsWith "defines no function by that name"
                                                             "export nope\nlet g : Document =\n  r = 1\n")
    , ("and suggests a close one",                 failsWith "Perhaps you meant 'mine'"
                                                             "export mien\nlet mine = 1\nlet g : Document =\n  r = 1\n")
    , ("a module has one export",                  failsWith "A module has one export"
                                                             "export f\nexport h\nlet f = 1\nlet h = 2\nlet g : Document =\n  r = 1\n")
    , ("an export names a function once",          failsWith "exported twice"
                                                             "export f\n       f\nlet f = 1\nlet g : Document =\n  r = 1\n")
    , ("an export names at least one",             Lisp.failsWith "An export names at least one function"
                                                             "(export) (document g (:r 1))")

      -- A '/' qualifies an imported name, so no other name has one
    , ("a defn's name has no /",                   failsWith "has a '/' in its name"
                                                             "let std/inc n = n + 1\nlet g : Document =\n  r = std/inc 1\n")
    , ("nor a let binding's",                      failsWith "has a '/' in it"
                                                             "let g : Document =\n  r = 1\n  where std/x = 1\n")

      -- Linked Art's patterns were std's, and are linked-art's: an old path is the same module,
      -- warned of with the path to write, until it is an error
    , ("an old std path is warned of",             warnsWith "'std/base' is now written 'linked-art/base'"
                                                             "import std/base\nlet g : Document =\n  base/aat \"1\" \"A\"\n")
    , ("and compiles as the new one does",         withTests 1 . property $ sameAsMoved ("std/base", "linked-art/base") === True)
    , ("for every one of std's old modules",       withTests 1 . property $
                                                   [ old | (old, new) <- Map.toList movedModules, not (sameAsMoved (old, new)) ] === [])
    , ("each warned of once",                      importsWarnTimes 1 "is now written 'linked-art/time'" []
                                                             "import std/time\nlet g : Document =\n  r = time/year \"1881\"\n")
    ]

    where
    -- An old path compiles to the same document as its new one, with one warning more, naming it
    sameAsMoved (old, new) = case (compileG (program old), compileG (program new)) of
        (CompilationSuccess oldWarnings oldAst, CompilationSuccess newWarnings newAst)
            -> oldAst == newAst && length oldWarnings == length newWarnings + 1
        _failed
            -> False

    program path = "import " <> T.replace "-" "_" path <> "\nlet g : Document =\n  r = 1\n"


-- Imports are independent, so two missing modules are both reported
everyMissingModule :: Property
everyMissingModule = withTests 1 . property $
    case compileG "import nope\nimport nada\nlet g : Document =\n  r = 1\n" of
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
      ("an imported function uses its own helper", importsToJSON [helpers] "import helpers\nlet g : Document =\n  r = helpers/greet \"Ann\"\n"
                                                                          "{\"r\": \"Hello, Ann\"}")
    , ("not the importer's of the same name",      importsToJSON [helpers] "import helpers\nlet salutation = \"Bye, \"\nlet g : Document =\n  a = helpers/greet \"Ann\"\n  b = salutation\n"
                                                                          "{\"a\": \"Hello, Ann\", \"b\": \"Bye, \"}")
    , ("an exported property is asked with its qualifier", importsToJSON [people] "import people\nlet g : Document =\n  a = (_label = \"A\") ∈ people/Titled\n  b = (x = 1) ∈ people/Titled\n"
                                                                          "{\"a\": true, \"b\": false}")
    , ("and never called, imported or not",        importsFailWith ["'people/Titled' is a refinement, a set of values, and never called."] [people]
                                                                          "import people\nlet g : Document =\n  a = people/titled (_label = \"A\")\n")
    , ("it types a parameter, checked at the call", importsFailWith ["expectedRefinement = \"Titled\""] [people]
                                                                          "import people\nlet f (r : people/Titled) =\n  doc \"d\"\n  r\nlet g : Document =\n  a = f (x = 1)\n")
    , ("and passes a value in it",                 importsToJSON [people] "import people\nlet f (r : people/Titled) =\n  doc \"d\"\n  r\nlet g : Document =\n  a = f (_label = \"A\")\n"
                                                                          "{\"a\": {\"_label\": \"A\"}}")
    , ("asserted too",                             importsFailWith ["expectedRefinement = \"Titled\""] [people]
                                                                          "import people\nlet g : Document =\n  a = (x = 1) :: people/Titled\n")
    , ("an import's procedure is no refinement",   importsFailWith ["is a function, not a refinement"] [people, helpers]
                                                                          "import people\nimport helpers\nlet g : Document =\n  a = 1 ∈ helpers/Greet\n")
    , ("a module's own imports resolve in it",     importsToJSON [lower, middle] "import middle\nlet g : Document =\n  r = middle/call \"hi\"\n"
                                                                                "{\"r\": \"hi!\"}")
    , ("imports are not passed on to importers",   importsFailWith ["qualifierName = \"lower\""] [lower, middle]
                                                                   "import middle\nlet g : Document =\n  r = lower/shout \"hi\"\n")
    , ("nor an importer's imports to a module",    importsFailIn "unaware.ouro" ["qualifierName = \"lower\""] [lower, unaware]
                                                                   "import lower\nimport unaware\nlet g : Document =\n  r = unaware/call \"hi\"\n")
    , ("one path, a module of each importer's own", hostKeys)

      -- Privacy
    , ("an unexported helper is private",          importsFailWith ["unexportedName = \"salutation\""] [helpers]
                                                                   "import helpers\nlet g : Document =\n  r = helpers/salutation\n")
    , ("a module's graphs are never imported",     importsFailWith ["unexportedName = \"secret\""] [withGraph]
                                                                   "import with_graph\nlet g : Document =\n  r = with_graph/secret\n")
    , ("a module with no export offers nothing",   importsFailWith ["unexportedName = \"f\""] [("quiet", "let f = 1\n")]
                                                                   "import quiet\nlet g : Document =\n  r = quiet/f\n")

      -- The graph of imports
    , ("a module under two names",                 importsToJSON [helpers] "import helpers\nimport helpers as h\nlet g : Document =\n  a = helpers/greet \"A\"\n  b = h/greet \"B\"\n"
                                                                          "{\"a\": \"Hello, A\", \"b\": \"Hello, B\"}")
    , ("a qualifier is the path's last part",      importsToJSON [("catalogue/people", "export person\nlet person n = \"Person: \" + n\n")]
                                                                 "import catalogue/people\nlet g : Document =\n  r = people/person \"A\"\n"
                                                                 "{\"r\": \"Person: A\"}")
    , ("two last parts the same need as",          importsFailWith ["Perhaps name one with as"] [peopleA, peopleB]
                                                                   "import a/people\nimport b/people\nlet g : Document =\n  r = 1\n")
    , ("and with as they are apart",               importsToJSON [peopleA, peopleB]
                                                                 "import a/people\nimport b/people as others\nlet g : Document =\n  a = people/f\n  b = others/f\n"
                                                                 "{\"a\": 1, \"b\": 2}")
    , ("a diamond shares its base",                importsToJSON [base, left, right] "import left\nimport right\nlet g : Document =\n  r = left/f + right/f\n"
                                                                                     "{\"r\": 32}")
    , ("a module imported twice is loaded once",   importsWarnTimes 1 "badName" [badlyNamed, usesBadly "one", usesBadly "two"]
                                                                    "import one\nimport two\nlet g : Document =\n  r = one/f + two/f\n")

      -- Cycles: imports go one way
    , ("a module cannot import itself",            importsFailWith ["cyclePath = [\"a\",\"a\"]"] [("a", "import a\nexport f\nlet f = 1\n")]
                                                                   "import a\nlet g : Document =\n  r = a/f\n")
    , ("nor two each other",                       importsFailIn "b.ouro" ["cyclePath = [\"a\",\"b\",\"a\"]"]
                                                                   [("a", "import b\nexport f\nlet f = 1\n"), ("b", "import a\nexport f\nlet f = 2\n")]
                                                                   "import a\nlet g : Document =\n  r = a/f\n")
    , ("nor three in a circle",                    importsFailWith ["cyclePath = [\"a\",\"b\",\"c\",\"a\"]"]
                                                                   [("a", "import b\nexport f\nlet f = 1\n"), ("b", "import c\nexport f\nlet f = 2\n"), ("c", "import a\nexport f\nlet f = 3\n")]
                                                                   "import a\nlet g : Document =\n  r = a/f\n")

      -- Imported functions are values like any other
    , ("an imported function as a value",          compilesToJSON "import linked_art/base\nlet g : Document =\n  f \"1\" \"A\"\n  where f = base/aat\n"
                                                                  "{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}")
    , ("with a hole",                              Lisp.compilesToJSON "(import linked-art/base) (document g (:r (map (\"1\" \"2\") (base/aat ? \"A\"))))"
                                                                  "{\"r\": [{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}, {\"id\": \"http://vocab.getty.edu/aat/2\", \"type\": \"Type\", \"_label\": \"A\"}]}")
    , ("passed to map",                            compilesToJSON "import linked_art/base\nlet g : Document =\n  r = len (map [ \"A\" | \"B\" ] base/description)\n"
                                                                  "{\"r\": 2}")
    , ("as a step of ->",                          importsToJSON [helpers] "import helpers\nlet g : Document =\n  r = \"Ann\" |> helpers/greet\n"
                                                                          "{\"r\": \"Hello, Ann\"}")
    , ("in a case condition",                      importsToJSON [("checks", "export big\nlet big n = n > 10\n")]
                                                                 "import checks\nlet g : Document =\n  r = 20\n        | When (checks/Big 20) = \"big\"\n        | otherwise = \"small\"\n"
                                                                 "{\"r\": \"big\"}")
    , ("a wrong number of arguments",              failsWith "nameOfFunc = \"aat\""
                                                             "import linked_art/base\nlet g : Document =\n  base/aat 1 2 3\n")
    , ("a bad argument is blamed at the call",     importsFailIn "inline-test" ["expectedRefinement = \"Line\""] []
                                                                   "import linked_art/base\nlet g : Document =\n  base/aat 5 \"A\"\n")
    , ("an error in its body is in its module",    importsFailIn "broken-body.ouro" ["Index"] [("broken-body", "export bad\nlet bad = get [ ] 5\n")]
                                                                   "import broken_body\nlet g : Document =\n  r = broken_body/bad\n")

      -- Errors and warnings inside an imported module are reported, in its file
    , ("a lexical error in a module",              importsFailIn "unterminated.ouro" ["LexicalError"] [("unterminated", "(export f)\n(define/procedure f () \"open)")]
                                                                   "import unterminated\nlet g : Document =\n  r = 1\n")
    , ("a parse error in a module",                importsFailIn "unparsed.ouro" ["LexicalError"] [unparsed]
                                                                   "import unparsed\nlet g : Document =\n  r = 1\n")
    , ("a bad export in a module",                 importsFailIn "misexported.ouro" ["defines no function by that name"] [("misexported", "export g\nlet f = 1\n")]
                                                                   "import misexported\nlet g : Document =\n  r = 1\n")
    , ("a missing import in a module",             importsFailIn "needy.ouro" ["missingModule = \"nope\""] [("needy", "import nope\nexport f\nlet f = 1\n")]
                                                                   "import needy\nlet g : Document =\n  r = 1\n")
    , ("every missing import in a module",         importsFailWithEach ["\"nope\"", "\"nada\""] [("needy", "import nope\nimport nada\nexport f\nlet f = 1\n")]
                                                                       "import needy\nlet g : Document =\n  r = 1\n")
    , ("a missing module and a broken one",        Lisp.importsFailWithEach ["missingModule = \"nope\"", "Expected argument list"] [unparsed]
                                                                       "(import nope) (import unparsed) (document g (:r 1))")
    , ("a module's warnings reach the importer",   importsWarnTimes 1 "The procedure 'badName' is not named in kebab-case" [badlyNamed]
                                                                    "import badly_named\nlet g : Document =\n  r = badly_named/badName\n")

      -- Names
    , ("a binding named like a qualifier",         compilesToJSON "import linked_art/base\nlet g : Document =\n  a = base\n  b = base/aat \"1\" \"A\"\n  where base = 1\n"
                                                                  "{\"a\": 1, \"b\": {\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}}")
    , ("a parameter's name has no /",              Lisp.failsWith "The parameter 'a/b' has a '/' in it"
                                                             "(define/procedure f (a/b) 1) (document g (:r (f 1)))")
    , ("nor a fn's",                               failsWith "The parameter 'a/b' has a '/' in it"
                                                             "let g : Document =\n  r = [ (fn a/b => 1) | 1 ]\n")

      -- Writing imports and exports
    , ("an import names a module",                 Lisp.failsWith "An import is written (import path) or (import path as name)"
                                                             "(import) (document g (:r 1))")
    , ("as needs a name after it",                 Lisp.failsWith "An import is written (import path) or (import path as name)"
                                                             "(import linked-art/base as) (document g (:r 1))")
    , ("an import names one module",               Lisp.failsWith "An import is written (import path) or (import path as name)"
                                                             "(import linked-art/base extra) (document g (:r 1))")
    , ("a path has no empty part",                 Lisp.failsWith "has an empty part"
                                                             "(import a//b) (document g (:r 1))")
    , ("an export names functions",                Lisp.failsWith "An export names the module's functions"
                                                             "(export 1) (document g (:r 1))")
    , ("an export may come before imports",        compilesToJSON "export f\nimport linked_art/base\nlet f = 1\nlet g : Document =\n  r = f\n"
                                                                  "{\"r\": 1}")

      -- The bundled std
    , ("linked-art/base exports exactly its patterns",    failsWith "exports: aat, core, description, identifier, language, name, nationality, occupation, shape, statement, statement_kind, style, tgn, ulan, work_type."
                                                             "import linked_art/base\nlet g : Document =\n  base/nope 1\n")
    , ("every bundled function is documented",     stdIsDocumented)
    , ("bundled modules are named with /",        bundledNamesUseSlash)
    , ("every file in lib/ is bundled",            bundledMatchesLib)
    ]

    where
    helpers     = ("helpers", "export greet\nlet salutation = \"Hello, \"\nlet greet n = salutation + n\n")
    people      = ("people", "export Titled\nrefinement Titled =\n  <r ∈ Record : r ∈ Has _label>\n")
    lower       = ("lower", "export shout\nlet shout s = s + \"!\"\n")
    middle      = ("middle", "import lower\nexport call\nlet call s = lower/shout s\n")
    unaware     = ("unaware", "export call\nlet call s = lower/shout s\n")
    withGraph   = ("with-graph", "export f\nlet f = 1\nlet secret : Document =\n  x = 1\n")
    peopleA     = ("a/people", "export f\nlet f = 1\n")
    peopleB     = ("b/people", "export f\nlet f = 2\n")
    base        = ("base", "export one\nlet one = 1\n")
    left        = ("left", "import base\nexport f\nlet f = base/one + 10\n")
    right       = ("right", "import base\nexport f\nlet f = base/one + 20\n")
    badlyNamed  = ("badly-named", "export badName\nlet badName = 1\n")
    usesBadly n = (n, "import badly_named\nexport f\nlet f = badly_named/badName\n")
    unparsed    = ("unparsed", "(export f)\n(define/procedure f)")


-- The host keys each module: here a library's imports are its own, as a vendored library's
-- are, so lib/m's (import helpers) is lib/helpers, and the file's is helpers
hostKeys :: Property
hostKeys = withTests 1 . property $
    case runIdentity (compileUsingML host { readHostSource = readMLSource } "inline-test" "g" "import lib/m\nimport helpers\nlet g : Document =\n  a = m/f\n  b = helpers/v\n") of
        CompilationSuccess _ ast -> T.filter (not . isSpace) (TL.toStrict (toJSON defaultOptions ast)) === "{\"a\":1,\"b\":2}"
        failed                   -> annotate (describe failed) >> failure
    where
    sources = Map.fromList
        [ ("lib/m",       "import helpers\nexport f\nlet f = helpers/v\n")
        , ("lib/helpers", "export v\nlet v = 1\n")
        , ("helpers",     "export v\nlet v = 2\n")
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
        case parseModule file source of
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
      ("an import after a definition",             importsFailAt "SYN0000" ("inline-test", 2, 1) ["Imports and exports come first", "Perhaps move it to the top of the file"] []
                                                                 "let f = 1\nimport linked_art/base\nlet g : Document =\n  r = 1\n")
    , ("an export after a graph",                  importsFailAt "SYN0000" ("inline-test", 3, 1) ["Imports and exports come first"] []
                                                                 "let g : Document =\n  r = 1\nexport f\nlet f = 1\n")

      -- Writing an import
    , ("an import with no module",                 Lisp.importsFailAt "SYN0000" ("inline-test", 1, 8) ["An import is written (import path) or (import path as name)"] []
                                                                 "(import) (document g (:r 1))")
    , ("an import with as and no name",            Lisp.importsFailAt "SYN0000" ("inline-test", 1, 25) ["An import is written (import path) or (import path as name)"] []
                                                                 "(import linked-art/base as) (document g (:r 1))")
    , ("an import of two modules",                 Lisp.importsFailAt "SYN0000" ("inline-test", 1, 25) ["An import is written (import path) or (import path as name)"] []
                                                                 "(import linked-art/base extra) (document g (:r 1))")
    , ("a path with an empty part inside",         Lisp.importsFailAt "SYN0000" ("inline-test", 1, 1) ["The module path 'a//b' has an empty part", "names joined by '/'"] []
                                                                 "(import a//b) (document g (:r 1))")
    , ("a path ending in /",                       Lisp.importsFailAt "SYN0000" ("inline-test", 1, 1) ["The module path 'a/' has an empty part"] []
                                                                 "(import a/) (document g (:r 1))")
    , ("a path starting with /",                   Lisp.importsFailAt "SYN0000" ("inline-test", 1, 1) ["The module path '/a' has an empty part"] []
                                                                 "(import /a) (document g (:r 1))")
    , ("a path is written with /, never \\",       Lisp.importsFailAt "SYN0000" ("inline-test", 1, 12) ["Unexpected token"] []
                                                                 "(import std\\base) (document g (:r 1))")
    , ("an alias with a /",                        Lisp.importsFailAt "SYN0000" ("inline-test", 1, 28) ["The import's name 'a/b' has a '/' in it", "so it is one name"] []
                                                                 "(import linked-art/base as a/b) (document g (:r 1))")
    , ("one module imported twice",                importsFailAt "SYN0000" ("inline-test", 2, 1) ["Two imports are both qualified 'base': linked-art/base and linked-art/base.", "import linked_art/base as another_name."] []
                                                                 "import linked_art/base\nimport linked_art/base\nlet g : Document =\n  r = 1\n")
    , ("two modules with one last part",           importsFailAt "SYN0000" ("inline-test", 2, 1) ["Two imports are both qualified 'people': a/people and b/people."] [peopleA, peopleB]
                                                                 "import a/people\nimport b/people\nlet g : Document =\n  r = 1\n")

      -- Writing an export
    , ("a second export",                          importsFailAt "SYN0000" ("inline-test", 2, 1) ["A module has one export", "Perhaps join them into one: (export f g)"] []
                                                                 "export f\nexport h\nlet f = 1\nlet h = 2\nlet g : Document =\n  r = 1\n")
    , ("an empty export",                          Lisp.importsFailAt "SYN0000" ("inline-test", 1, 1) ["An export names at least one function"] []
                                                                 "(export) (document g (:r 1))")
    , ("an export of a value",                     Lisp.importsFailAt "SYN0000" ("inline-test", 1, 9) ["An export names the module's functions"] []
                                                                 "(export 1) (document g (:r 1))")
    , ("an export of nothing defined",             importsFailAt "SYN0000" ("inline-test", 1, 8) ["The module exports 'nope', but defines no function by that name", "A module exports its own functions only"] []
                                                                 "export nope\nlet g : Document =\n  r = 1\n")
    , ("an export of a near name",                 importsFailAt "SYN0000" ("inline-test", 1, 8) ["The module exports 'mien'", "Perhaps you meant 'mine'"] []
                                                                 "export mien\nlet mine = 1\nlet g : Document =\n  r = 1\n")
    , ("an export of a graph",                     importsFailAt "SYN0000" ("inline-test", 1, 8) ["The module exports 'g', but defines no function by that name"] []
                                                                 "export g\nlet g : Document =\n  r = 1\n")
    , ("a function exported twice",                importsFailAt "SYN0000" ("inline-test", 2, 8) ["The function 'f' is exported twice", "Perhaps remove one of them"] []
                                                                 "export f\n       f\nlet f = 1\nlet g : Document =\n  r = 1\n")

      -- A '/' qualifies an imported name, and nothing else
    , ("a defn named with a /",                    importsFailAt "SYN0000" ("inline-test", 1, 1) ["The function 'std/inc' has a '/' in its name", "such as 'std-inc'"] []
                                                                 "let std/inc n = n\nlet g : Document =\n  r = 1\n")
    , ("a let binding named with a /",             importsFailAt "SYN0000" ("inline-test", 3, 9) ["The name 'std/x' has a '/' in it", "Perhaps use '-' instead"] []
                                                                 "let g : Document =\n  r = 1\n  where std/x = 1\n")
    , ("a parameter named with a /",               Lisp.importsFailAt "SYN0000" ("inline-test", 1, 1) ["The parameter 'a/b' has a '/' in it", "Perhaps use '-' instead"] []
                                                                 "(define/procedure f (a/b) 1) (document g (:r (f 1)))")
    , ("a fn's parameter named with a /",          importsFailAt "SYN0000" ("inline-test", 2, 10) ["The parameter 'a/b' has a '/' in it"] []
                                                                 "let g : Document =\n  r = [ (fn a/b => 1) | 1 ]\n")
    , ("a pattern's hole named with a /",          Lisp.importsFailAt "SYN0000" ("inline-test", 1, 1) ["The parameter 'a/b' has a '/' in it"] []
                                                                 "(define/procedure f ((?a/b)) 1) (document g (:r 1))")

      -- Finding a module
    , ("a module that does not exist",             importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"nope\"", "The bundled modules are in the folders aat, linked-art, ouro and std, and importing a folder, as import aat, lists its modules."] []
                                                                 "import nope\nlet g : Document =\n  r = 1\n")
    , ("a module near a bundled one",              importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"linked_art/bsae\"", "Perhaps you meant 'linked_art/base'"] []
                                                                 "import linked_art/bsae\nlet g : Document =\n  r = 1\n")
    , ("a folder of bundled modules is not one",   importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"std\"", "'std' is a folder of modules, not a module: perhaps import std/array", "Its modules are: std/array, std/record, std/text."] []
                                                                 "import std\nlet g : Document =\n  r = 1\n")
    , ("std is reserved beyond its modules",       importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"std/nope\""] [("std/nope", "export f\nlet f = 1\n")]
                                                                 "import std/nope\nlet g : Document =\n  r = 1\n")
    , ("a missing module, imported second",        importsFailAt "SCP0006" ("inline-test", 2, 1) ["missingModule = \"nope\""] []
                                                                 "import linked_art/base\nimport nope\nlet g : Document =\n  r = 1\n")
    , ("a missing module, inside a module",        importsFailAt "SCP0006" ("needy.ouro", 2, 1) ["missingModule = \"nope\""] [("needy", "export f\nimport nope\nlet f = 1\n")]
                                                                 "import needy\nlet g : Document =\n  r = 1\n")

      -- Cycles
    , ("a module importing itself",                importsFailAt "SCP0009" ("a.ouro", 1, 1) ["cyclePath = [\"a\",\"a\"]", "Modules cannot import each other in a circle", "Imports go one way"] [("a", "import a\nexport f\nlet f = 1\n")]
                                                                 "import a\nlet g : Document =\n  r = a/f\n")
    , ("two modules importing each other",         importsFailAt "SCP0009" ("b.ouro", 1, 1) ["cyclePath = [\"a\",\"b\",\"a\"]", "Perhaps move what they share into a module of its own"] [("a", "import b\nexport f\nlet f = 1\n"), ("b", "import a\nexport f\nlet f = 2\n")]
                                                                 "import a\nlet g : Document =\n  r = a/f\n")
    , ("three modules in a circle",                importsFailAt "SCP0009" ("c.ouro", 2, 1) ["cyclePath = [\"a\",\"b\",\"c\",\"a\"]"] [("a", "import b\nexport f\nlet f = 1\n"), ("b", "import c\nexport f\nlet f = 2\n"), ("c", "export f\nimport a\nlet f = 3\n")]
                                                                 "import a\nlet g : Document =\n  r = a/f\n")

      -- Errors inside a module are reported at their own line and column. An unterminated
      -- string is reported where the input ends, not at its opening quote: pinned as it is
    , ("a lexical error inside a module",          Lisp.importsFailAt "SYN0000" ("unterminated.ouro", 2, 24) ["This string is never closed"] [("unterminated", "(export f)\n(define/procedure f () \"open)")]
                                                                 "(import unterminated) (document g (:r 1))")
    , ("a parse error inside a module",            Lisp.importsFailAt "SYN0000" ("unparsed.ouro", 2, 20) ["Expected argument list"] [unparsed]
                                                                 "(import unparsed) (document g (:r 1))")
    , ("a bad export inside a module",             importsFailAt "SYN0000" ("misexported.ouro", 1, 8) ["The module exports 'g'"] [("misexported", "export g\nlet f = 1\n")]
                                                                 "import misexported\nlet g : Document =\n  r = 1\n")
    , ("an error in an imported function's body",  importsFailAt "SCP0003" ("broken-body.ouro", 2, 19) ["attemptedIndex = 5"] [("broken-body", "export bad\nlet bad = get [ ] 5\n")]
                                                                 "import broken_body\nlet g : Document =\n  r = broken_body/bad\n")

      -- Qualified names
    , ("a bundled module that is not imported",    importsFailAt "SCP0007" ("inline-test", 2, 3) ["qualifierName = \"base\"", "perhaps add import linked_art/base at the top of the file"] []
                                                                 "let g : Document =\n  base/name \"A\"\n")
    , ("a qualifier near an import",               importsFailAt "SCP0007" ("inline-test", 3, 3) ["qualifierName = \"basee\"", "Perhaps you meant 'base'"] []
                                                                 "import linked_art/base\nlet g : Document =\n  basee/name \"A\"\n")
    , ("a qualifier in a file with no imports",    importsFailAt "SCP0007" ("inline-test", 2, 3) ["qualifierName = \"other\"", "This file imports nothing"] []
                                                                 "let g : Document =\n  other/f 1\n")
    , ("a qualifier far from every import",        importsFailAt "SCP0007" ("inline-test", 3, 3) ["qualifierName = \"zzz\"", "This file imports: base."] []
                                                                 "import linked_art/base\nlet g : Document =\n  zzz/f 1\n")
    , ("a name the module does not export",        importsFailAt "SCP0008" ("inline-test", 3, 3) ["unexportedName = \"nam\"", "exports: aat, core, description, identifier,", "Perhaps you meant 'name'"] []
                                                                 "import linked_art/base\nlet g : Document =\n  base/nam \"A\"\n")
    , ("a name not exported, inside a module",     importsFailAt "SCP0008" ("uses.ouro", 3, 9) ["unexportedName = \"nope\""] [("uses", "import linked_art/base\nexport f\nlet f = base/nope\n")]
                                                                 "import uses\nlet g : Document =\n  r = uses/f\n")
    , ("a qualifier unknown inside a module",      importsFailAt "SCP0007" ("uses.ouro", 2, 9) ["qualifierName = \"base\"", "perhaps add import linked_art/base"] [("uses", "export f\nlet f = base/name \"A\"\n")]
                                                                 "import uses\nlet g : Document =\n  r = uses/f\n")

      -- A failed import stops the compile: nothing after it is evaluated, so nothing echoes it
    , ("a missing module is the only error",       importsFailTimes 1 [] "import nope\nlet g : Document =\n  a = nope/f\n  b = base/name 1 2\n")
    , ("as is a broken module",                    importsFailTimes 1 [unparsed] "import unparsed\nlet g : Document =\n  a = unparsed/f\n  b = get [ ] 5\n")

      -- Warnings inside a module are reported in its file
    , ("a warning inside a module",                importsWarnIn "badly-named.ouro" "The procedure 'badName' is not named in kebab-case" [("badly-named", "export badName\nlet badName = 1\n")]
                                                                 "import badly_named\nlet g : Document =\n  r = badly_named/badName\n")

      -- A module says where it was looked for, and std/… is always the bundled module
    , ("a missing module says where it looked",    importsFailAt "SCP0006" ("inline-test", 1, 1) ["Looked for nope.ouro.", "The bundled modules are in the folders aat, linked-art, ouro and std, and importing a folder, as import aat, lists its modules."] []
                                                                 "import nope\nlet g : Document =\n  r = 1\n")
    , ("a project's linked-art/base is not imported",     importsToJSON [mineStd] "import linked_art/base\nlet g : Document =\n  base/aat \"1\" \"A\"\n"
                                                                          "{\"id\": \"http://vocab.getty.edu/aat/1\", \"type\": \"Type\", \"_label\": \"A\"}")
    , ("nor a std/ module only the project has",   importsFailAt "SCP0006" ("inline-test", 1, 1) ["missingModule = \"std/nope\""] [("std/nope", "export f\nlet f = 1\n")]
                                                                 "import std/nope\nlet g : Document =\n  r = 1\n")
    ]

    where
    peopleA  = ("a/people", "export f\nlet f = 1\n")
    peopleB  = ("b/people", "export f\nlet f = 2\n")
    unparsed = ("unparsed", "(export f)\n(define/procedure f)")
    mineStd  = ("linked-art/base", "export core\nlet core a b c = \"mine\"\n")


-- Where a diagnostic is shown: in the file it was reported in, with that file's line. The
-- command line once showed every diagnostic in the file compiled, so an error inside an
-- imported module was printed with the wrong file's name and the wrong line.
sourceFrames :: Group
sourceFrames = Group "Modules: each diagnostic is shown in its own file"
    [ ("an error in a module, in that module",     frameOfError [brokenBody] "import broken_body\nlet g : Document =\n  r = broken_body/bad\n"
                                                                (SourceFrame "broken-body.ouro" 2 19 "let bad = get [ ] 5"))
    , ("an error in the file, in the file",        frameOfError [] "let g : Document =\n  r = get [ ] 5\n"
                                                                (SourceFrame "inline-test" 2 15 "  r = get [ ] 5"))
    , ("a cycle, in the module that closes it",    frameOfError [("a", "import b\nexport f\nlet f = 1\n"), ("b", "export f\nimport a\nlet f = 2\n")] "import a\nlet g : Document =\n  r = a/f\n"
                                                                (SourceFrame "b.ouro" 2 1 "import a"))
    , ("a warning in a module, in that module",    frameOfWarning [("badly-named", "export badName\nlet badName = 1\n")] "import badly_named\nlet g : Document =\n  r = badly_named/badName\n"
                                                                  (SourceFrame "badly-named.ouro" 2 1 "let badName = 1"))
    , ("a bundled module's line, from the compiler", withTests 1 . property $ do
                                                       -- core's line is found, not written, so reformatting base.ouro keeps the test
                                                       source <- maybe (fail "linked_art/base is not bundled") pure (bundledFile "lib/linked_art/base.ouro")
                                                       line   <- maybe (fail "linked_art/base has no core") (pure . (+ 1)) (findIndex ("let core " `T.isPrefixOf`) (T.lines source))
                                                       sourceFrame bundledFile (at "lib/linked_art/base.ouro" line 1) === SourceFrame "lib/linked_art/base.ouro" line 1 "let core (id : Uri) (type : Line) (label : Line) : Record =")
    , ("a line past the end is empty",             withTests 1 . property $
                                                       sourceFrame (const (Just "one line")) (at "f.ouro" 3 1) === SourceFrame "f.ouro" 3 1 "")
    , ("an unknown file is empty",                 withTests 1 . property $
                                                       sourceFrame (const Nothing) (at "f.ouro" 1 1) === SourceFrame "f.ouro" 1 1 "")
    ]

    where
    brokenBody = ("broken-body", "export bad\nlet bad = get [ ] 5\n")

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
