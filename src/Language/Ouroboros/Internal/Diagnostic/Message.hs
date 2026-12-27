{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs              #-}

{-|
Description : Every error's and warning's message: its title, its explanation and its fix
Stability   : internal
-}
module Language.Ouroboros.Internal.Diagnostic.Message where

import           Data.Data                                    (Proxy (..))
import           Data.List                                    (sortOn)
import           Data.Maybe                                   (fromMaybe)
import qualified Data.Set                                     as Set
import           Data.Text                                    (Text)
import qualified Data.Text                                    as T
import           GHC.Generics                                 (C1, D1, Generic (from), M1 (..), Rep, type (:+:) (..))
import           Language.Ouroboros.Internal.Base.Utils       (rankBySimilarity)
import           Language.Ouroboros.Internal.Core.Error       (BuildError (..), ErrorContext (..), InternalError (..),
                                                               LinterWarning (..), PathError (..), ScopeError (..),
                                                               SemanticWarning (..), SyntaxError (..), TypeError (..),
                                                               VocabularyWarning (..), WarningContext (..))
import           Language.Ouroboros.Internal.Core.Names       (typeName, valueName)
import           Language.Ouroboros.Internal.Core.Requirement (Failure (..))
import           Language.Ouroboros.Internal.Core.Type        (renderType)
import qualified Language.Ouroboros.Internal.Core.Type        as R
import qualified Language.Ouroboros.Internal.Core.Value       as L
import           Language.Ouroboros.Internal.Types.Builtin    (builtInRefinements, refinementOf, refinementTree)
import           Language.Ouroboros.Internal.Types.Lattice    (builtInsOnly, simplify)
import           Text.Megaparsec                              (SourcePos, sourceColumn, sourceLine, sourceName, unPos)
import           Text.Printf                                  (printf)


-- Append an educational explanation block to any underlying error context.
withBlurb :: Text -> ErrorContext -> ErrorContext
withBlurb blurb innerContext = AnnotatedContext blurb innerContext


--- Builders for the Error Types ---

-- Syntax Errors
lexicalError :: Text -> ErrorContext
lexicalError lexeme = Syntax $ LexicalError { rawLexeme = lexeme }


unbalancedDelimiter :: Text -> Text -> ErrorContext
unbalancedDelimiter expected actual = Syntax $ UnbalancedDelimiter
    { expectedDelim = expected
    , actualDelim   = actual
    }


malformedUnitArgument :: Text -> Text -> ErrorContext
malformedUnitArgument unit shape = Syntax $ MalformedUnitArgument
    { activeUnit     = unit
    , foundNodeShape = shape
    }


targetMismatch :: Text -> Text -> ErrorContext
targetMismatch expected actual = Syntax $ TargetMismatchAttr
    { expected   = expected
    , actualAttr = actual
    }


inexhaustiveCase :: Text -> Int -> ErrorContext
inexhaustiveCase fallthrough attempts = Syntax $ InexhaustiveCase
    { unmatchedTarget = fallthrough
    , parsedBranches  = attempts
    }


malformedCaseBranch :: ErrorContext
malformedCaseBranch = Syntax $ MalformedCaseBranch


malformedPattern :: ErrorContext
malformedPattern = Syntax $ MalformedPattern


malformedContext :: Text -> ErrorContext
malformedContext = Syntax . MalformedContext


-- A key with no value, and what follows it instead: another key, or the end of its form
missingAttributeValue :: Text -> Text -> ErrorContext
missingAttributeValue key next =
    withBlurb ( "The key '" <> key <> "' has no value: it is followed by " <> next <> ". An attribute pair is a key and its value, "
             <> "key = value. Perhaps a value is missing, or the key should be removed."
              )
              (Syntax (MissingAttributeValue { valuelessKey = key, followedBy = next }))


missingOtherwise :: ErrorContext
missingOtherwise = Syntax $ MissingOtherwiseFallback


invalidFunctionName :: Text -> ErrorContext
invalidFunctionName = Syntax . InvalidFunctionName


-- Type Errors
typeMismatch :: Text -> Text -> ErrorContext
typeMismatch expected actual = Typing $ TypeMismatch
    { expectedType = expected
    , actualType   = actual
    }

-- A value without the built-in refinement a built-in needs of its operand
-- The expected kind a word, boolean, is a type's name, and written as ML writes it, Boolean; a
-- description, a whole number of days, is prose and kept
refinementMismatch :: Text -> Text -> ErrorContext
refinementMismatch expected actual = Typing $ RefinementMismatch
    { expectedRefinement = case T.any (== ' ') expected of
                               True  -> expected
                               False -> typeName expected
    , actualRefinement   = actual
    }

-- A value outside a requirement, a signature's or an assertion's: the failure as data, its two
-- texts read off it, the type as simply as the built-ins allow
requirementFailed :: Failure -> ErrorContext
requirementFailed outside = Typing $ RefinementFailed
    { expectedRefinement = renderType (simplify builtInsOnly (required outside))
    , actualRefinement   = given outside
    , failure            = outside
    }


-- Path Violations
missingPathKey :: Text -> [Text] -> ErrorContext
missingPathKey key keys = Path $ MissingPathKey
    { missingKey    = key
    , availableKeys = keys
    }


-- Scope Violations. A name in a scope error is a value's, and written as ML writes one.
unboundIdentifier :: Text -> ErrorContext
unboundIdentifier var = Scope $ ScopeError { variableName = valueName var }


-- A name nothing binds where it is written, with the nearest of the names that are in scope
-- there, if one is near. An old name says what it is now instead: list, the Array
-- constructor (gap 55), and = and /=, eq and neq's. A module that defines its own list binds
-- it, so this is never said of that list.
-- A name ouro/prelude puts in scope that the project's own prelude does not pass on
notInPrelude :: Text -> Text -> ErrorContext
notInPrelude name prelude =
    withBlurb ( "'" <> valueName name <> "' is not bound here: it is ouro/prelude's, and this project's prelude, "
             <> valueName prelude <> ", does not pass it on.\n\nPerhaps add prelude/" <> valueName name <> " to "
             <> valueName prelude <> "'s exports, if it is meant to."
              )
              (unboundIdentifier name)


-- A name that is a key of a record around it says so: a record's pairs are data, and name nothing.
unboundName :: Text -> Bool -> [Text] -> ErrorContext
unboundName name aKey inScope =
    withBlurb ( "'" <> valueName name <> "' is not bound here: no parameter, let or where around it, "
             <> "function of this module or built-in has that name." <> suggestion
              )
              (unboundIdentifier name)
    where
    suggestion = case (aKey, lookup name renamed, rankBySimilarity name inScope) of
                     (True, _, _)
                         -> "\n\n'" <> valueName name <> "' is a key of a record around it, and a record's pairs are data: "
                            <> "a pair never names another. Perhaps bind the value once, with where, and write it in each "
                            <> "pair that needs it."
                     (False, Just example, _)
                         -> "\n\n'" <> valueName name <> "' is now " <> example <> "."
                     (False, _, (bestMatch, score) : _) | score <= 3
                         -> "\n\nPerhaps you meant: '" <> valueName bestMatch <> "'?"
                     _noneNear
                         -> ""

    renamed = [ ("list", "an array: [ 1 | 2 | 3 ]")
              , ("=",    "'==': a == b")
              , ("/=",   "'!=': a != b") ]
           -- The reads retired at 0.10.0.0: a type names a record's part where the record is asked
           <> [ ("get",    "a binder in the type that asks the record for its key: f (r : Record k -> ?v ..) = v")
              , ("get-or", "a case with otherwise, r | Record k -> ?v .. = v | otherwise = fallback, or image") ]
           -- The old spellings of a shift, errors since 0.10.0.0: the direction is the operation's
           <> [ ("shift", "shift/forward or shift/backward, a date then a duration: shift/forward d (days 1)")
              , ("thru",  "shift/forward_through or shift/backward_through: shift/forward_through d (days 1)") ]
           -- The Lisp's variadic forms, read by their syntax until 0.10.0.0
           <> [ ("adjoin", "record/adjoin r (k = v) for a record, from std/record, "
                           <> "or array/union xs [ … ] for an array, from std/array")
              , ("inlay",  "include r, a record's pairs first in a record being built") ]
           -- The text and array operations the prelude held until 0.10.0.0, each its kind's
           <> [ ("len",      "text/length or array/length, from std/text and std/array: import std/text, import std/array")
              , ("contains", "text/contains or array/contains, from std/text and std/array: import std/text, import std/array")
              , ("join",     "text/join_with, from std/text: import std/text") ]
           <> [ (op, valueName ("text/" <> op) <> ", from std/text: import std/text")
              | op <- ["split", "upper-case", "lower-case", "trim", "starts-with", "ends-with", "slice", "pad-start", "replace-all"] ]
           <> [ (op, valueName ("array/" <> op) <> ", from std/array: import std/array")
              | op <- ["zip", "distinct", "union", "intersect", "setminus", "subset", "unions", "intersections"] ]


-- A refinement's name that names no refinement: with the nearest of the module's refinements and
-- the built-in names, if one is near. An imported refinement, people/titled, is not yet read.
unknownRefinement :: Text -> [Text] -> ErrorContext
unknownRefinement name refinements =
    withBlurb ( "No refinement of this module, and no built-in refinement, is named '" <> typeName name <> "'. "
             <> "A refinement is defined with refinement " <> typeName name <> " = …, its type or a set-builder, "
             <> "<r ∈ Record : …>; an imported one is named with its module's qualifier, people/Titled."
             <> suggestion
              )
              (lexicalError ("Unknown refinement: " <> typeName name))
    where
    -- The built-in names, longest first: on a tie the earlier name is suggested, so the short
    -- names come last, and str is string, not data or uri. Ranked as the compiler keeps them,
    -- shown as ML writes them.
    suggestion = case (name, rankBySimilarity name (refinements <> sortOn (negate . T.length) builtInNames)) of
                     -- string, text's old name, an error since 0.10.0.0
                     ("string", _)                            -> "\n\nString is Text's old name: write Text."
                     (_, (bestMatch, score) : _) | score <= 3 -> "\n\nPerhaps you meant: '" <> typeName bestMatch <> "'?"
                     _noneNear                                -> ""


-- A refinement's name that names a function of the procedure kind: only a refinement is asserted
notARefinement :: Text -> ErrorContext
notARefinement name =
    withBlurb ("Perhaps call it, " <> valueName name <> " x, or define it as a refinement: refinement " <> typeName name <> " = ….")
              (lexicalError ("'" <> typeName name <> "' is a function, not a refinement, so it cannot be asserted."))


-- A where's binding named as a binding of a where around it: no binding shadows another, so a
-- name means one thing wherever it is read
shadowedByWhere :: Text -> ErrorContext
shadowedByWhere name =
    withBlurb ( "A where's bindings and the wheres inside them bind each name once, so a name means one thing "
             <> "wherever it is read. Perhaps name it otherwise, or use the binding around it." )
              (lexicalError ("'" <> valueName name <> "' is bound by the where around it too."))


cyclicDependency :: Text -> ErrorContext
cyclicDependency var = Scope $ CyclicDependencyError { variableName = valueName var }


incorrectArity :: Text -> Int -> Int -> ErrorContext
incorrectArity name argNo actNo = Scope $ IncorrectArity
    { nameOfFunc   = valueName name
    , expectNoArgs = argNo
    , actualNoArgs = actNo
    }

-- A refinement written in a type with too few or too many arguments: named as a type, and
-- counted as a type gives them, its subject never among them
refinementArity :: Text -> Int -> Int -> ErrorContext
refinementArity name argNo actNo = withBlurb
    ("A refinement in a type is given all but its subject, which is the value the type is asked of: "
     <> "Vector Number 3, Gt 1600.")
    (Scope (IncorrectArity { nameOfFunc = typeName name, expectNoArgs = argNo, actualNoArgs = actNo }))


-- A function that reaches itself by its name without going down into a value each time round:
-- the circle of functions, from the one called back to it
recursiveCall :: [Text] -> ErrorContext
recursiveCall written =
    withBlurb ( "'" <> T.concat (take 1 circle) <> "' calls itself" <> through <> ", and might never finish. "
             <> "Recursion must go down into a value: each time round, some call passes on a part of one of its "
             <> "parameters, such as one of its keys' values, a hole of its pattern, or an element of it, through map. "
             <> "A number counting down is not a part."
              )
              (typeMismatch "a terminating function call" "a recursive function call")
    where
    circle  = map valueName written
    through = case circle of
                  [_, _]  -> ""
                  _longer -> ", through " <> T.intercalate " → " circle

indexOutOfBounds :: Text -> Text -> Int -> Int -> ErrorContext
indexOutOfBounds = \cb tOft att act -> Scope $ IndexOutOfBoundsError (valueName cb) tOft att act


nonExistentGraph :: Text -> Text -> ErrorContext
nonExistentGraph = \trgt sug -> Scope $ NonExistentGraph trgt sug


-- An (import path) of a module that cannot be found, given the files looked for and the
-- bundled modules' names
moduleNotFound :: Text -> [FilePath] -> [Text] -> ErrorContext
moduleNotFound path searched bundledNames =
    withBlurb (looked <> hint) (Scope (ModuleNotFound { missingModule = valueName path }))
    where
    looked = case searched of
                 []    -> ""
                 files -> "Looked for " <> T.intercalate ", " (map T.pack files) <> ". "

    -- A folder of bundled modules, such as linked-art, is not a module itself: name its modules,
    -- suggesting its base module, which the others build on, when it has one
    hint = case folder of
               first : _ -> "'" <> valueName path <> "' is a folder of modules, not a module: perhaps import "
                         <> valueName (suggested first) <> ". " <> "Its modules are: "
                         <> T.intercalate ", " (map valueName folder) <> "."
               []        -> "The bundled modules are in the folders " <> andList (map valueName roots)
                         <> ", and importing a folder, as import " <> T.concat (take 1 (map valueName roots))
                         <> ", lists its modules." <> closest path bundledNames

    folder = filter ((path <> "/") `T.isPrefixOf`) bundledNames

    -- The folders the bundled modules are in, linked-art and aat, each once: listing every module
    -- would bury the message
    roots = Set.toList (Set.fromList [ T.takeWhile (/= '/') name | name <- bundledNames ])

    andList = \case
        []    -> ""
        [one] -> one
        names -> T.intercalate ", " (init names) <> " and " <> last names

    suggested first
        | (path <> "/base") `elem` folder = path <> "/base"
        | otherwise                       = first


-- A module whose file exists but cannot be read: its file, and why
moduleUnreadable :: Text -> Text -> Text -> ErrorContext
moduleUnreadable path file reason =
    withBlurb reason (Scope (ModuleUnreadable { unreadableModule = path, unreadableFile = file, unreadableReason = reason }))


-- A qualified name whose qualifier names no import, given the file's qualifiers and the
-- bundled modules' names
unknownQualifier :: Text -> [Text] -> [Text] -> ErrorContext
unknownQualifier qualifier known bundledNames =
    withBlurb blurb (Scope (UnknownQualifier { qualifierName = valueName qualifier }))
    where
    blurb
        | not (T.null (closest qualifier known))
            = "A qualified name, module/function, names a function of an imported module." <> closest qualifier known
        | Just path <- bundledWith qualifier
            = "A qualified name needs its module imported: perhaps add import " <> valueName path <> " at the top of the file."
        | null known
            = "A qualified name, module/function, names a function of a module imported at the top of the file with import …. This file imports nothing."
        | otherwise
            = "A qualified name, module/function, names a function of an imported module. This file imports: "
              <> T.intercalate ", " (map valueName known) <> "."

    -- The bundled module this qualifier would name, std/base for base
    bundledWith q = case filter ((== q) . T.takeWhileEnd (/= '/')) bundledNames of
                        path : _ -> Just path
                        []       -> Nothing


-- A qualified name the module does not export, given what it does export
notExported :: Text -> Text -> [Text] -> ErrorContext
notExported qualifier name exportNames =
    withBlurb ( "The module imported as '" <> valueName qualifier <> "' exports: "
             <> T.intercalate ", " (map valueName exportNames) <> "." <> closest name exportNames )
              (Scope (NotExported { fromQualifier  = valueName qualifier
                                  , unexportedName = valueName name
                                  , exportedNames  = map valueName exportNames }))


-- Modules that import each other in a circle: the path of imports, ending where it began
importCycle :: [Text] -> ErrorContext
importCycle path =
    withBlurb ( "Modules cannot import each other in a circle: " <> T.intercalate " → " (map valueName path) <> ". Imports go one way, "
             <> "so a module is checked before the modules that import it. Perhaps move what they share into a module of its own, which each imports."
              )
              (Scope (ImportCycle { cyclePath = map valueName path }))


-- A module found in more than one source root: its name as ML writes it, its files as they are
ambiguousModule :: Text -> [Text] -> ErrorContext
ambiguousModule path files =
    withBlurb ( "The module '" <> valueName path <> "' is in more than one source root: " <> T.intercalate " and " files <> ". "
             <> "A module's name must name one file: perhaps rename or move one of them."
              )
              (Scope (AmbiguousModule { ambiguousPath = valueName path, ambiguousFiles = files }))

-- Two files naming one module as ML spells it, a hyphen in a file's name read as _: test-ml.ouro
-- and test_ml.ouro, both the module test_ml
moduleSpeltTwice :: Text -> [Text] -> ErrorContext
moduleSpeltTwice path files =
    withBlurb ( "The files " <> T.intercalate " and " files <> " both name the module '" <> valueName path <> "', a hyphen in "
             <> "a file's name read as _. A module's name must name one file: perhaps rename one of them."
              )
              (Scope (AmbiguousModule { ambiguousPath = valueName path, ambiguousFiles = files }))


-- Build errors: package.ouro and the modules under its :sources

-- The settings package.ouro can have, in the order they are listed
buildSettings :: [Text]
buildSettings = ["sources", "outputs", "documents", "ouro", "prelude"]


-- The names package.ouro cannot define, kept for later versions of it
reservedPackageNames :: [Text]
reservedPackageNames = ["inputs", "build", "exports"]


-- A setting of package.ouro that is not one of its schema's
unknownBuildSetting :: Text -> ErrorContext
unknownBuildSetting setting =
    withBlurb ( "package.ouro's settings are " <> T.intercalate ", " buildSettings <> "."
             <> closest setting buildSettings
              )
              (Build (UnknownBuildSetting { unknownSetting = setting }))


-- A setting of the schema that this version of Ouro does not act on
unsupportedBuildSetting :: Text -> ErrorContext
unsupportedBuildSetting setting =
    withBlurb ( ":" <> setting <> " is a setting of package.ouro, but this version of Ouro does not act on it yet. "
             <> explanation
              )
              (Build (UnsupportedBuildSetting { unsupportedSetting = setting }))
    where
    explanation = case setting of
                      "documents" -> "Until it does, every document of every module is built: perhaps remove it."
                      _other    -> "Perhaps remove it."


-- The folder of :sources that does not exist, as written and as it was looked for
missingSourceFolder :: Text -> Text -> ErrorContext
missingSourceFolder folder looked =
    withBlurb ( "The source folder '" <> folder <> "' does not exist: looked for " <> looked <> ". "
             <> "package.ouro's sources is a folder beside it, such as \"src\"."
              )
              (Build (MissingSourceFolder { sourceFolder = folder }))


-- A declaration package.ouro cannot hold, such as "a document"
notPackageData :: Text -> ErrorContext
notPackageData declaration =
    withBlurb ( "package.ouro holds one document, let package : Document = …, and nothing else, so it cannot have "
             <> declaration <> ". Perhaps move it into a module under sources."
              )
              (Build (NotPackageData { packageDeclaration = declaration }))


-- package.ouro without a document named package: the name of what it defines instead, if any,
-- package itself when it is written as no document
noPackageFunction :: Maybe Text -> ErrorContext
noPackageFunction found =
    withBlurb ( "package.ouro holds one document, named package, as in let package : Document = (sources = \"src\")."
             <> instead
              )
              (Build (NoPackageFunction { foundFunction = shown }))
    where
    shown   = valueName <$> found
    instead = case shown of
                  Nothing
                      -> " An empty package.ouro is an error: perhaps delete it, since a project needs none."
                  Just "package"
                      -> " Its package is not typed Document: perhaps write let package : Document = …."
                  Just name
                      -> " Its definition is named '" <> name <> "': perhaps rename it to package."


-- A package that takes parameters, how many
packageParameters :: Int -> ErrorContext
packageParameters count =
    withBlurb "The package is a document and takes no parameters: its settings are a value, as in let package : Document = (sources = \"src\")."
              (Build (PackageParameters { parameterCount = count }))


-- A module under :sources whose path starts with a bundled folder, such as std/base
reservedModule :: Text -> ErrorContext
reservedModule name =
    withBlurb ( "The module '" <> name <> "' is under sources, but " <> root <> " is the folder of the modules bundled with Ouro, "
             <> "so import " <> valueName name <> " always means the bundled one. Perhaps rename the " <> renamed
              )
              (Build (ReservedModule { reservedPath = name }))
    where
    -- Its path and folder as they are on disk; the import as ML writes it
    root    = T.takeWhile (/= '/') name
    renamed = case root == name of
                  True  -> "file."
                  False -> "folder."


-- A function of package.ouro with a name kept for later versions of it
reservedPackageName :: Text -> ErrorContext
reservedPackageName name =
    withBlurb ( "'" <> name <> "' is reserved for a later version of package.ouro: "
             <> "the names inputs, build and exports cannot be defined in it."
              )
              (Build (ReservedPackageName { reservedName = name }))


-- A folder of vendor/ named after a bundled folder, such as vendor/std
reservedCollection :: Text -> ErrorContext
reservedCollection name =
    withBlurb ( "vendor/" <> name <> " cannot be a collection: " <> name <> " is the folder of the modules bundled with Ouro, "
             <> "so import " <> valueName name <> "/… always means the bundled one. Perhaps rename the folder."
              )
              (Build (ReservedCollection { reservedFolder = name }))


-- A vendored library with a vendor/ folder of its own
nestedVendor :: Text -> ErrorContext
nestedVendor name =
    withBlurb ( "vendor/" <> name <> " has a vendor/ folder of its own: vendoring is flat, so a library's dependencies "
             <> "are vendored beside it, in vendor/. Perhaps move its folders up."
              )
              (Build (NestedVendor { nestedCollection = name }))


-- A collection's name that is also a top-level folder or module of a source root, as written
collectionOverlap :: Text -> Text -> ErrorContext
collectionOverlap name folder =
    withBlurb ( name <> " is a collection, vendor/" <> name <> ", and a module or folder of " <> folder
             <> ", so import " <> valueName name <> "/… could mean either. Perhaps rename one of them."
              )
              (Build (CollectionOverlap { overlapName = name, overlapFolder = folder }))


-- An import spelt in another case than its file: as written, and as the file spells it
importCase :: Text -> Text -> ErrorContext
importCase written spelt =
    withBlurb ( "The module is spelt " <> spelt <> ": perhaps write import " <> valueName spelt <> ". "
             <> "A file system that ignores case finds it as written, but one that does not, such as Linux's, would not."
              )
              (Build (ImportCase { writtenImport = written, fileImport = spelt }))


-- An :ouro newer than this compiler: as written, and this compiler's version
newerOuro :: Text -> Text -> ErrorContext
newerOuro needed have =
    withBlurb ( "The project needs Ouro " <> needed <> ", and this is Ouro " <> have <> ". Perhaps update Ouro, "
             <> "or lower ouro, the setting, if the project builds with this version."
              )
              (Build (NewerOuro { neededOuro = needed, compilerOuro = have }))


-- An :ouro that is not a version
invalidVersion :: Text -> ErrorContext
invalidVersion written =
    withBlurb ( "The package setting ouro is the version of Ouro the project needs, numbers apart by dots, as \"0.5\"."
              )
              (Build (InvalidVersion { writtenVersion = written }))


-- A document chosen by :documents or -t whose module the project does not have, with the project's
-- modules to suggest the closest of
unknownModule :: Text -> Text -> [Text] -> ErrorContext
unknownModule selection name modules =
    withBlurb ( "The project has no module " <> valueName name <> ", so it has no document " <> valueName selection <> "."
             <> closest name modules
              )
              (Build (UnknownModule { unknownSelection = selection }))


-- A document chosen by :documents or -t not written module/document
graphSelectionForm :: Text -> ErrorContext
graphSelectionForm written =
    withBlurb ( "A document is chosen by its module and its name, as people/person for the document person of the module people."
              )
              (Build (GraphSelectionForm { writtenSelection = written }))


-- A document built whose name cannot be a file name on every system
graphFileName :: Text -> Text -> ErrorContext
graphFileName name problem =
    withBlurb ( "A document is written to a file named after it, " <> name <> ".json, so its name must be a file name on every system: "
             <> "it cannot hold a slash or a backslash, nor any of < > : \" | ? *, nor be a name Windows keeps for a device, con, prn, aux, nul, com1 to com9 or lpt1 to lpt9, in any case."
              )
              (Build (GraphFileName { fileNameGraph = name, fileNameProblem = problem }))


-- Documents of one module named apart only by case
graphNameCase :: Text -> Text -> ErrorContext
graphNameCase name other =
    withBlurb ( "Where file names ignore case, as on Windows and macOS, " <> name <> ".json and " <> other <> ".json are one file, so one document would be written over the other. "
             <> "Name them apart by more than case."
              )
              (Build (GraphNameCase { caseGraph = name, caseOther = other }))


-- " Perhaps you meant 'x'." for the closest candidate, when one is close enough
closest :: Text -> [Text] -> Text
closest target candidates =
    case rankBySimilarity target candidates of
        (candidate, score) : _ | score <= 2 -> " Perhaps you meant '" <> valueName candidate <> "'."
        _noneClose                          -> ""


-- Internal Violations
internalValueLeak :: Text -> ErrorContext
internalValueLeak block = Internal $ ErasureValueLeakError { blockName = block }

astCorruption :: Text -> Text -> ErrorContext
astCorruption active found = Internal $ ASTCorruptionError
    { activeSymbol  = active
    , foundASTShape = found
    }


--- Generic Error Code Generation ---

-- Automatically generates a zero-padded, 0-indexed error string
-- directly from the structural position inside the AST record domain.
smartErrorCode :: ErrorContext -> Text
smartErrorCode = \case
                  Syntax          sub     -> "SYN" <> renderIndex sub
                  Typing          sub     -> "TYP" <> renderIndex sub
                  Path            sub     -> "PTH" <> renderIndex sub
                  Scope           sub     -> "SCP" <> renderIndex sub
                  Internal        sub     -> "INT" <> renderIndex sub
                  Build           sub     -> "BLD" <> renderIndex sub
                  AnnotatedContext _  ctx -> smartErrorCode ctx

    where
    renderIndex :: (Generic a, GConstructorIndex (Rep a)) => a -> Text
    renderIndex val = T.pack $ printf "%04d" (gIndex (from val))


--- Generic Constructor Indexing Machinery ---
class GConstructorIndex f where
    gIndex :: f a -> Int

instance (GConstructorIndex a, GConstructorCount a, GConstructorIndex b) => GConstructorIndex (a :+: b) where
    gIndex (L1 x) = gIndex x
    gIndex (R1 x) = gIndex x + constructorCount (Proxy :: Proxy a)

instance GConstructorIndex (C1 c a) where
    gIndex _ = 0

instance GConstructorIndex a => GConstructorIndex (D1 c a) where
    gIndex (M1 x) = gIndex x


class GConstructorCount f where
    constructorCount :: proxy f -> Int

instance (GConstructorCount a, GConstructorCount b) => GConstructorCount (a :+: b) where
    constructorCount _ = constructorCount (Proxy :: Proxy a) + constructorCount (Proxy :: Proxy b)

instance GConstructorCount (C1 c a) where
    constructorCount _ = 1


--- Diagnostics Messages ---

-- Type Error: a value that is not data where data is needed, drawn in the tree of built-in
-- refinements, data required and the value's kind given, then what it is, if its kind is not enough
typeMismatchBlurb :: L.Expr -> Text
typeMismatchBlurb value =
    T.intercalate "\n\n" (filter (not . T.null) [fromMaybe "" (refinementTree R.RData value), T.strip (typeMismatchHint value)])

-- What a value outside a built-in refinement is, where its kind alone does not say: one with no
-- built-in refinement, or a function, which perhaps was meant to be called
typeMismatchHint :: L.Expr -> Text
typeMismatchHint value =
    case refinementOf value of
           refinement
               | refinement `elem` map typeName builtInNames -> ""
               | otherwise                     -> " This value is " <> refinement <> ", which has no built-in refinement."
    <> maybe "" (\call -> " This value is a function: perhaps call it, " <> call <> ".") (L.callOf value)


-- The built-in refinements a value can have, by the names messages give them, read off the tree
builtInNames :: [Text]
builtInNames = map R.renderRefinement builtInRefinements


-- An operator given operands it does not take: its rule, and for a number joined to a string,
-- how to write it
binaryOpMismatchBlurb :: Text -> L.Expr -> L.Expr -> Text
binaryOpMismatchBlurb op a b = case op of
    "+" -> "+ adds two numbers. Texts join with ++, arrays with array/join, and a date moves by a duration with shift/forward."
           <> numberWithText
    "++" -> "++ joins two texts." <> numberAndText
    _   -> op <> " takes two numbers."
    where
    numberAndText = case (refinementOf a, refinementOf b) of
        ("Number", _) -> " Perhaps make the number a text first, to_string n."
        (_, "Number") -> " Perhaps make the number a text first, to_string n."
        _otherKinds   -> ""

    numberWithText = case (refinementOf a, refinementOf b) of
        ("Number", "Text") -> " Perhaps make the number a text and join them, to_string n ++ s."
        ("Text", "Number") -> " Perhaps make the number a text and join them, s ++ to_string n."
        _otherKinds        -> ""


inexhaustiveCaseBlurb :: Int -> Text
inexhaustiveCaseBlurb attempts =
    let covered = "A case gives a value for every subject it is given, so a subject no branch takes is an error."
        remedy  = "\n\nPerhaps end the case with | otherwise = …, what it gives for the rest."
    in case attempts of
        0 -> covered
          <> "\n\nThe case has no branches."
          <> remedy

        1 -> covered
          <> "\n\nIts one branch did not take the subject."
          <> remedy

        n -> covered
          <> "\n\nNone of its " <> T.pack (show n) <> " branches took the subject."
          <> remedy


missingOtherwiseBlurb :: Text
missingOtherwiseBlurb =
    "A case ends with | otherwise = …, so that no subject is left without a value and nothing is dropped silently."
    <> "\n\nPerhaps end it with | otherwise = …, what it gives for the rest."



--- Builder for Linter Warnings ---
-- Create a lint warning for a form with a new name, the old one and the new
deprecatedSyntax :: Text -> Text -> WarningContext
deprecatedSyntax feature newName = Lint $ DeprecatedSyntax
    { structuralFeature = feature
    , replacement       = newName
    }

-- Create a lint warning for a function result that is one value in parentheses
parenthesisedResult :: Text -> Text -> WarningContext
parenthesisedResult owner val = Lint $ ParenthesisedResult
    { resultOwner = valueName owner
    , resultValue = val
    }

-- Create a warning for a function that replaces a built-in: a refinement's name as a type's, any
-- other as a value's
shadowedBuiltin :: Text -> Text -> Maybe Text -> WarningContext
shadowedBuiltin kind name prelude = Lint $ ShadowedBuiltin
    { shadowingKind = kind
    , shadowedName  = case kind of
                          "refinement" -> typeName name
                          _otherKind   -> valueName name
    , shadowedFrom  = valueName <$> prelude
    }

-- Create a warning for a function or document name that is not snake_case
notSnakeCase :: Text -> Text -> Text -> WarningContext
notSnakeCase kind name suggested = Lint $ NotSnakeCase
    { declarationKind = kind
    , declarationName = name
    , suggestedName   = suggested
    }

-- Create a warning for a define/procedure of no parameters, which is a constant
procedureOfNoParameters :: Text -> WarningContext
procedureOfNoParameters name = Lint $ ProcedureOfNoParameters { constantName = valueName name }

-- Create a warning for a refinement without a doc, the rule its failures show
undocumentedRefinement :: Text -> WarningContext
undocumentedRefinement name = Lint $ UndocumentedRefinement { undocumentedName = typeName name }

-- Create a warning for (record), a record type with no keys, which is the type record
emptyRecordType :: WarningContext
emptyRecordType = Lint EmptyRecordType

-- Create a warning for """text""", which Ouro reads as three strings
tripleQuotedString :: WarningContext
tripleQuotedString = Lint TripleQuotedString

-- Create a warning for a refinement whose subject is declared over value, which says nothing
refinementOverValue :: Text -> WarningContext
refinementOverValue = Lint . RefinementOverValue . typeName

-- Create a warning for a refinement whose body is true, which adds nothing to its signature
bodyOfTrue :: Text -> WarningContext
bodyOfTrue = Lint . BodyOfTrue . typeName

-- Create a warning for a refinement whose body is a type, which it can be written as
bodyIsAType :: Text -> Text -> WarningContext
bodyIsAType name written = Lint (BodyIsAType (typeName name) written)

-- Create a warning for a type that holds no value
emptyType :: Text -> WarningContext
emptyType = Lint . EmptyType

-- Create a warning for a case branch that is never taken, and why
unreachableBranch :: Text -> WarningContext
unreachableBranch = Lint . UnreachableBranch

-- Create a warning for a parameter, a result or an assertion typed by a boolean value
booleanInSignature :: Text -> WarningContext
booleanInSignature = Lint . BooleanInSignature

-- Create a warning for a case head crossing an earlier one, and what they share
crossingHeads :: Text -> Text -> WarningContext
crossingHeads earlier shared = Lint (CrossingHeads earlier shared)

-- A type required of a value, a parameter's, a result's or an assertion's, that holds no value
emptyTypeRequired :: Text -> Text -> ErrorContext
emptyTypeRequired written requiredAs =
    withBlurb ( "No value is in " <> written <> ": kinds that share no value, such as Number and Text, two different "
             <> "values, or a key whose type holds nothing, are met in it. As " <> requiredAs <> ", it is required of "
             <> "a value, and none can be given. An empty type is the lattice's bottom, and may be named, refinement "
             <> "Nothing = …, or asked, x ∈ T, answering false, but never required.\n\n"
             <> "Perhaps ∪ was meant, a value in either of them, where ∩ asks for a value in both."
              )
              (Typing (EmptyTypeRequired written requiredAs))

-- A case branch whose result shares no value with the type the case states it gives
branchOutside :: Text -> Text -> ErrorContext
branchOutside given stated =
    withBlurb ( "This branch gives " <> given <> ", which shares no value with " <> stated <> ", the type the case is "
             <> "stated to give, its own or its function's result: it would fail whenever it is taken, and it is "
             <> "refused whether or not it ever is.\n\n"
             <> "Perhaps the branch is wrong, or the stated type is too narrow."
              )
              (Typing (BranchOutside given stated))

-- Create a warning for a case whose branches give more than one kind, its result unstated
unstatedResult :: Text -> WarningContext
unstatedResult = Lint . UnstatedResult

-- Create a warning for a refinement named as a type variable is, a or a1
refinementNamedAsVariable :: Text -> WarningContext
refinementNamedAsVariable = Lint . RefinementNamedAsVariable . typeName

-- Create a warning for a type variable in a function's parameters and not in its result
conservesNothing :: Text -> Text -> WarningContext
conservesNothing variable function = Lint (ConservesNothing variable (valueName function))

-- Create a compile-time elided property assignment semantic warning
elidedPropertyAssign :: Text -> Text -> WarningContext
elidedPropertyAssign key construct = Semantic $ ElidedPropertyAssign
    { propertyKey     = key
    , elidedConstruct = construct
    }

-- Create an unmapped model or schema type vocabulary warning
unboundTypeReference :: Text -> Text -> WarningContext
unboundTypeReference typeId ctx = Vocab $ UnboundTypeReference
    { typeIdentifier    = typeId
    , structuralContext = ctx
    }

-- Automatically generates a zero-padded, 0-indexed warning string
-- directly using existing GConstructorIndex machinery
smartWarningCode :: WarningContext -> Text
smartWarningCode wrapper = "WRN" <> case wrapper of
    Lint     sub -> renderIndex sub
    Semantic sub -> renderIndex sub
    Vocab    sub -> renderIndex sub
    where
    renderIndex :: (Generic a, GConstructorIndex (Rep a)) => a -> Text
    renderIndex val = T.pack $ printf "%04d" (gIndex (from val))


formatSmartLiteral :: Text -> Text
formatSmartLiteral t
    | "\"" `T.isPrefixOf` t = t
    | otherwise             = "\"" <> t <> "\""


--- Warnings Messages ---
warningBlurb :: WarningContext -> Text
warningBlurb = \case
    Lint (UnanchoredLiteral sibling val)
        -> "Ouro evaluates floating values inside array and record layers as unanchored literals. "
        <> "Because this value is positioned directly next to " <> sibling <> ", it has no semantic binding key "
        <> "and will be completely erased from properties at compile time.\n\n"
        <> "Perhaps assign it to a property attribute key (e.g., :label " <> formatSmartLiteral val <> "), if it is intended to be saved."

    Lint (DeprecatedSyntax feature newName)
        -> "'" <> feature <> "' still works, as '" <> newName <> "' does, and will be an error in a later version.\n\n"
        <> "Perhaps write '" <> newName <> "' in its place."

    Lint (ParenthesisedResult _ val)
        -> "A function's result is one expression, and parentheses around values make an array: "
        <> "(" <> val <> ") is [" <> val <> "].\n\n"
        <> "Perhaps remove the parentheses: " <> val <> ", if a single value is intended."

    Lint (ShadowedBuiltin kind name Nothing)
        -> "A function named after a built-in replaces it throughout the module: in calls, in case heads and under "
        <> "any operator it is also written as.\n\n"
        <> "Perhaps choose another name for the " <> kind <> ", unless replacing '" <> name <> "' is intended."

    Lint (ShadowedBuiltin kind name (Just prelude))
        -> "A function named after a name the module's prelude, " <> prelude <> ", puts in scope replaces it throughout "
        <> "the module: in calls, in case heads and under any operator it is also written as.\n\n"
        <> "Perhaps choose another name for the " <> kind <> ", unless replacing '" <> name <> "' is intended."

    Lint (NotSnakeCase _ _ suggested)
        -> "Values are named in snake_case: lowercase words joined by '_'. "
        <> "Keys may be named as their data needs.\n\n"
        <> "Perhaps rename it '" <> valueName suggested <> "'."

    Lint (ShadowedBundledModule name file)
        -> "A module of the project with the name of a bundled module is imported in its place: " <> file <> " replaces the bundled '" <> valueName name <> "'.\n\n"
        <> "Perhaps rename the file, unless replacing the bundled module is intended."

    Lint (ProcedureOfNoParameters name)
        -> "A function of no parameters is a constant: named as a value it is its result, worked out once per document, "
        <> "whichever keyword defines it.\n\n"
        <> "Perhaps define it as one: let " <> name <> " = value."

    Lint (UndocumentedRefinement name)
        -> "A refinement's doc is the rule it asserts: a value that fails it is reported with the doc as the rule it broke, "
        <> "as in '" <> name <> ": Has a label.'. Without one, a failure can only name the refinement.\n\n"
        <> "Perhaps write one, the first line of its body: doc \"...\"."

    Lint EmptyRecordType
        -> "A record type lists the keys a record must have, each with its type. With none it requires nothing, "
        <> "so it is every record, which Record already says.\n\n"
        <> "Perhaps write Record."

    Lint TripleQuotedString
        -> "Ouro has no triple-quoted strings: \"\"\"Spring\"\"\" is read as three strings, \"\", \"Spring\" and \"\", "
        <> "which an array keeps without complaint.\n\n"
        <> "Perhaps write long text with prose: (prose | …), each line beginning with a bar, its ')' on a line of its own."

    Lint (RefinementOverValue name)
        -> "Every value is in Value, so a refinement declared over it says nothing about its subject: its body decides "
        <> "everything, and nothing in its signature tells a reader what " <> name <> " is about. That is allowed, "
        <> "for a refinement that decides across kinds, but a narrower domain says more.\n\n"
        <> "Perhaps write the kinds it is about: refinement " <> name <> " = <x ∈ Data : …>, or <r ∈ Record : …>."

    Lint (BodyOfTrue name)
        -> "A refinement whose body holds of every value in its domain, true, or a type the domain already lies "
        <> "within, adds nothing to its signature, which says everything. A refinement written as a type alone is "
        <> "that type, its doc the rule.\n\n"
        <> "Perhaps leave the body out, its domain alone: refinement " <> name <> " = …."

    Lint (EmptyType written)
        -> "No value is in " <> written <> ": kinds that share no value, such as Number and Text, two different "
        <> "values, or a key whose type holds nothing, are met in it. A value asserted to be in it always fails, "
        <> "and one asked always answers false; required of a value, as a parameter's, a result's or an assertion's "
        <> "type, it is an error.\n\n"
        <> "Perhaps ∪ was meant, a value in either of them, where ∩ asks for a value in both."

    Lint (UnreachableBranch because)
        -> "A case takes the first branch whose question its subject answers, so this branch is never taken: "
        <> because <> ".\n\n"
        <> "Perhaps remove it, or move it before the branch that takes its values."

    Lint (BooleanInSignature written)
        -> "A value typed " <> written <> " can only be that one boolean: a parameter fixed so is a constant in "
        <> "disguise, and the flag hides what it stands for. A boolean is a value like any other in a case's head "
        <> "or a record type; in a signature or an assertion it says least.\n\n"
        <> "Perhaps state it with a refinement or a classification, and keep boolean for the type of the flag."

    Lint (CrossingHeads earlier shared)
        -> "This head and an earlier one, " <> earlier <> ", share values, and neither lies within the other: a "
        <> "value in " <> shared <> " takes the earlier branch, which nothing on the page says. Heads are disjoint, "
        <> "or nested, the narrower first.\n\n"
        <> "Perhaps write " <> shared <> " first, if it is a case of its own, or a difference, if it is not."

    Lint (ResultOutside given stated)
        -> "This branch gives " <> given <> ", which shares no value with " <> stated <> ", the type the case is "
        <> "stated to give: it fails whenever the branch is taken. Retired: an error since 0.10.0.0.\n\n"
        <> "Perhaps the branch is wrong, or the stated type is too narrow."

    Lint (UnstatedResult kinds)
        -> "This case gives " <> kinds <> ", and nothing states what it gives: the model has not said what the "
        <> "value holds, and nothing after it can rely on it.\n\n"
        <> "Perhaps state it as the function's result type, : T, or assert it around the case, (x | … ) :: T; "
        <> "a union if more than one kind is meant."

    Lint (RefinementNamedAsVariable name)
        -> "A letter, lowercase or Greek, alone or followed by digits, subscripts, _ and ', a, α, a1, α₂, b', "
        <> "is a type variable where nothing of its "
        <> "name is bound. A refinement comes first where a type names it, so in this module '" <> name <> "' is "
        <> "never a variable: a parameter written (x : " <> name <> ") asks the refinement.\n\n"
        <> "Perhaps name the refinement with a word."

    Lint (ConservesNothing variable function)
        -> "A type variable says a result keeps what the arguments share. '" <> variable <> "' is in no result of '"
        <> function <> "', so it is conserved into nothing and reads as Value where it is checked: it says no more "
        <> "than Value would. A refinement's result is never written, so a variable in its signature is always one.\n\n"
        <> "Perhaps write Value, or the type meant; or name '" <> variable <> "' in the result, if it keeps it."

    Lint (BodyIsAType name written)
        -> "A body that only asks types of its subject, joined by and, or and not, is itself a type, which the "
        <> "refinement can be: a refinement written as a type alone is that type, and a failure is then reported "
        <> "with the trail down to the part that failed.\n\n"
        <> "Perhaps write it as its type, refinement " <> name <> " = " <> written <> ", the body left out."

    Semantic (ElidedPropertyAssign key construct)
        -> "The expression assigned to the property attribute '" <> key <> "' evaluates exclusively to a compile-time '"
        <> construct <> "' block. Because elided control structures leave zero footprint in final binary payloads, "
        <> "this entire attribute pair will vanish from the compiled JSON-LD document context entirely."

    Vocab (UnboundTypeReference typeId ctx)
        -> "The active validation profile cannot resolve the declaration type reference '" <> typeId <> "' "
        <> "within " <> ctx <> ". The compiler will allow compilation to complete as a flexible schema extension, "
        <> "but the output attribute pair might fail automated Linked-Art semantic shape checks down the pipeline."


--- Warning Context Diagnostic Summaries ---
warningSummary :: WarningContext -> Text
warningSummary = \case
    Lint (UnanchoredLiteral _ val)      -> "Unanchored primitive literal " <> val <> " detected"
    Lint (DeprecatedSyntax feature new) -> "'" <> feature <> "' is now written '" <> new <> "'"
    Lint (ParenthesisedResult owner _)  -> "The result of '" <> owner <> "' is an array of one value"
    Lint (ShadowedBuiltin kind name Nothing)  -> "The " <> kind <> " '" <> name <> "' replaces the built-in '" <> name <> "'"
    Lint (ShadowedBuiltin kind name (Just p)) -> "The " <> kind <> " '" <> name <> "' replaces " <> p <> "'s '" <> name <> "'"
    Lint (NotSnakeCase kind name _)     -> "The " <> kind <> " '" <> name <> "' is not named in snake_case"
    Lint (ShadowedBundledModule name _) -> "The project's module '" <> valueName name <> "' replaces the bundled '" <> valueName name <> "'"
    Lint (ProcedureOfNoParameters name) -> "The procedure '" <> name <> "' takes no parameters, so it is a constant"
    Lint (UndocumentedRefinement name)  -> "The refinement '" <> name <> "' has no doc"
    Lint EmptyRecordType                -> "(record) is the type record"
    Lint TripleQuotedString             -> "Ouro has no triple-quoted strings"
    Lint (RefinementOverValue name)     -> "The refinement '" <> name <> "' is declared over Value, which says nothing"
    Lint (BodyOfTrue name)              -> "The body of the refinement '" <> name <> "' adds nothing to its signature"
    Lint (BodyIsAType name _)           -> "The body of the refinement '" <> name <> "' is a type"
    Lint (EmptyType written)            -> "The type " <> written <> " holds no value"
    Lint (UnreachableBranch _)          -> "This branch is never taken"
    Lint (BooleanInSignature written)   -> "A boolean, " <> written <> ", is the whole of a type"
    Lint (CrossingHeads earlier _)      -> "This head crosses an earlier one, " <> earlier
    Lint (ResultOutside given stated)   -> "This branch gives " <> given <> ", outside " <> stated
    Lint (UnstatedResult kinds)         -> "This case gives " <> kinds <> ", stated nowhere"
    Lint (RefinementNamedAsVariable n)  -> "The refinement '" <> n <> "' takes a type variable's name"
    Lint (ConservesNothing v f)         -> "The type variable '" <> v <> "' of '" <> f <> "' is in no result"
    Semantic (ElidedPropertyAssign k _) -> "Property assignment '" <> k <> "' binds to an elided value"
    Vocab (UnboundTypeReference t _)    -> "Unbound schema type reference '" <> t <> "'"


-- Where a diagnostic is shown: the file it was reported in, its line and column, and the
-- text of that line. The file is the one the position names, which is not always the file
-- compiled: an error inside an imported module is shown in that module, with its line.
data SourceFrame = SourceFrame
    { frameFile   :: FilePath
    , frameLine   :: Int
    , frameColumn :: Int
    , frameText   :: Text
    } deriving (Show, Eq)

sourceFrame :: (FilePath -> Maybe Text) -> SourcePos -> SourceFrame
sourceFrame sourceOf pos = SourceFrame file line (unPos (sourceColumn pos)) text
    where
    file = sourceName pos
    line = unPos (sourceLine pos)
    text = case drop (line - 1) . T.lines <$> sourceOf file of
               Just (found : _) -> found
               _noSuchLine      -> ""
