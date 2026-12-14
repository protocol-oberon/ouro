{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

module Data.Ouro
  -- * Core Compilation Pipeline
( compile
, compileML
, compileUsing
, compileUsingML
, compileWith
, evaluateGraph
, CompilationResult(..)
, PrinterOptions(..)
, Ser.toJSON
, defaultOptions
, validate

-- * Decoding source files, and the bundled modules' sources
, bundledFile
, decodeSource

-- * Core Execution Error Types
, BuildError(..)
, ErrorContext(..)
, InternalError(..)
, OuroError(..)
, PathError(..)
, ScopeError(..)
, SyntaxError(..)
, TypeError(..)
, smartErrorCode
, SourceFrame(..)
, sourceFrame

-- * Warning Subsystems
, LinterWarning(..)
, OuroWarning(..)
, SemanticWarning(..)
, VocabularyWarning(..)
, WarningContext(..)
, smartWarningCode
, warningBlurb
, warningSummary
) where

import           Control.Monad.Validate      (refute, runValidateT)
import           Control.Monad.Writer        (runWriterT, tell)
import           Data.Containers.ListUtils   (nubOrd)
import           Data.Foldable               (traverse_)
import           Data.Function               ((&))
import           Data.Functor.Identity       (runIdentity)
import           Data.List                   (sortOn)
import           Data.List.NonEmpty          (NonEmpty (..))
import qualified Data.List.NonEmpty          as NE
import qualified Data.Map                    as Map
import           Data.Maybe                  (fromMaybe)
import           Data.Ouro.Error.Diagnostics (SourceFrame (..), nonExistentGraph,
                                              smartErrorCode,
                                              smartWarningCode, sourceFrame,
                                              typeMismatch,
                                              warningBlurb, warningSummary,
                                              withBlurb)
import qualified Data.Ouro.Error.Linter      as LN
import           Data.Ouro.Error.Types       (BuildError (..), ErrorContext (..),
                                              InternalError (..),
                                              LinterWarning (..),
                                              OuroError (..), OuroWarning (..),
                                              PathError (..), ScopeError (..),
                                              SemanticWarning (..),
                                              SyntaxError (..), TypeError (..),
                                              VocabularyWarning (..),
                                              WarningContext (..))
import           Data.Ouro.Internal.Compiler (CompilerT)
import qualified Data.Ouro.Internal.Expr     as I
import qualified Data.Ouro.Internal.Kinds    as JLD
import           Data.Ouro.Internal.Source   (decodeSource)
import           Data.Ouro.Internal.Utils    (rankBySimilarity)
import qualified Data.Ouro.Json.Parser       as JP
import           Data.Ouro.Json.Serializer   (PrinterOptions (..),
                                              defaultOptions)
import qualified Data.Ouro.Json.Serializer   as Ser
import           Data.Ouro.Lisp.Analysis     (analyseModule)
import qualified Data.Ouro.Lisp.Canon        as Canon
import qualified Data.Ouro.Lisp.Eval.Engine  as EN
import           Data.Ouro.Lisp.Eval.Types   (Expr (..), freeze)
import qualified Data.Ouro.Lisp.Eval.Types   as L
import qualified Data.Ouro.Lisp.Lexer        as LX
import           Data.Ouro.Lisp.Analysis.Forms (BlockTarget (..), bindableAttr, determineBlockTarget)
import qualified Data.Ouro.Lisp.Surface      as S
import           Data.Ouro.Lisp.Module.Bundled (bundledFile)
import           Data.Ouro.Lisp.Module.Loader (LoadEnv, fromSources,
                                              loadImports, loadPrelude,
                                              runLoader)
import           Data.Ouro.Lisp.Module.Types (Declaration (..),
                                              HigherExpression (..), Module,
                                              acceptedCalls, graphRegistry)
import qualified Data.Ouro.Lisp.Parser       as LP
import qualified Data.Ouro.ML.Parser         as MLP
import           Data.Ouro.ML.Fixity         (builtinFixities, coherent, groupModule)
import qualified Data.Ouro.Refinement        as R
import           Data.Text                   (Text)
import qualified Data.Text                   as T
import qualified Data.Text.Lazy              as TL
import           Lens.Micro.Platform         ((.~), (^.))
import qualified Text.Megaparsec             as M
import           Text.Megaparsec             (errorBundlePretty)


data CompilationResult
    = CompilationSuccess [OuroWarning] (I.Expr   'JLD.Primitive)
    | CompilationFailure [OuroWarning] (NonEmpty OuroError)


compile :: String -> String -> Text -> CompilationResult
compile = compileWith Map.empty


-- Compiles a file that can import the given modules, sources in memory by path, as well as
-- the bundled ones. Nothing is read from disk, so it is pure: the test suite's fake files.
compileWith :: Map.Map Text Text -> String -> String -> Text -> CompilationResult
compileWith sources filename trgt content = runIdentity (compileUsing (fromSources sources) filename trgt content)


-- Compiles a file written in ML Ouro, its imports read as ever: the bundled modules are ML
compileML :: String -> String -> Text -> CompilationResult
compileML filename trgt content = runIdentity (compileSurface ML (fromSources Map.empty) filename trgt content)


-- Compiles a file written in ML Ouro whose imports are read through the given loader, as a
-- project's on disk are
compileUsingML :: forall m. Monad m => LoadEnv m -> String -> String -> Text -> m CompilationResult
compileUsingML = compileSurface ML


-- The syntax a file is written in: either is read into the same surface tree
data Surface = Lisp | ML


-- Compiles a file whose imports are read through the given loader: from memory, or from disk
compileUsing :: forall m. Monad m => LoadEnv m -> String -> String -> Text -> m CompilationResult
compileUsing = compileSurface Lisp


compileSurface :: forall m. Monad m => Surface -> LoadEnv m -> String -> String -> Text -> m CompilationResult
compileSurface surface loader filename trgt content = compilationResult <$> runWriterT (runValidateT compile')
    where
    -- Passes 1 to 3: the file read into its module, and linted as it is read
    readRoot :: CompilerT m Module
    readRoot = case surface of
        Lisp -> do
                -- Pass 1: Lexical Tokenization
                tokens <- case LX.tokenize filename  content of
                              Left  lexErr -> refute $ pure lexErr
                              Right tkns   -> return tkns

                -- Pass 2: Linting
                tell $ LN.lintTokens tokens

                -- Pass 3: Synatic Parsing
                case LP.parseModule tokens of
                    Left  parseErr  -> refute $ pure parseErr
                    Right moduleEnv -> return moduleEnv

        ML   -> either (refute . pure) pure (MLP.parseModule filename content)

    compile' :: CompilerT m (I.Expr 'JLD.Primitive)
    compile' = do
               parsedModule <- readRoot

               -- Pass 3.0: Load its prelude and the modules it imports, each linked into its own
               -- root frame, read through the loader, from memory or from disk. First, Canon never
               -- changing what a module imports, so that its operators' order is known.
               (prelude, imported) <- runLoader loader ((,) <$> loadPrelude <*> loadImports parsedModule)

               -- Pass 3.1: Its operator chains grouped by the order in scope, the built-ins', its
               -- prelude's and imports', and its own, each declared once (see 'Fixity')
               let inScope = builtinFixities <> concatMap L.importedFixities (prelude : Map.elems imported)
               either (refute . pure) pure (coherent inScope parsedModule)
               ouroModule <- either (refute . pure) pure (groupModule inScope parsedModule)

               -- Pass 3.2: Linting the parsed functions and graphs
               tell $ LN.lintModule ouroModule

               -- Pass 3.3: Desugar all ASTs, running Canon's passes in order (see 'Canon.passes')
               let desugaredModule = Canon.canonicalModule ouroModule

               -- Pass 3.3.1: Linting the types it writes, assertions in expressions among them
               tell $ LN.lintTypes desugaredModule
               tell $ LN.lintPrelude (Just prelude) desugaredModule

               -- Pass 3.3: Static analysis: every function and graph checked as written, before
               -- any is evaluated. Its errors end the compile, as the parser's do; the calls it
               -- accepted, which may call a function already being called, stay with the module.
               let (problems, accepted) = analyseModule (Just prelude) imported desugaredModule
                   analysedModule       = desugaredModule & acceptedCalls .~ accepted
               traverse_ refute (NE.nonEmpty problems)

               -- Pass 3.4: Find target graph
               graph <- case Map.lookup (T.pack trgt) (desugaredModule ^. graphRegistry) of
                            Just    g -> return g
                            Nothing
                                -> do
                                   let keys = Map.keys (desugaredModule ^. graphRegistry)
                                   case rankBySimilarity (T.pack trgt) keys of
                                       ((bestMatch, _) : _)
                                           -> let _graphSuggestion@(Graph pos _ _) = (desugaredModule ^. graphRegistry) Map.! bestMatch
                                              in nonExistentGraph (T.pack trgt) bestMatch
                                                 & OuroError pos
                                                 & pure
                                                 & refute

                                       []  -> Scope (NoCompilationTarget (T.pack filename))
                                              & OuroError (M.initialPos filename)
                                              & pure
                                              & refute
               -- Pass 4: Evaluation
               either refute (pure . freeze) (evaluateGraph (Just prelude) imported analysedModule graph)

    compilationResult :: (Either(NonEmpty OuroError) (I.Expr 'JLD.Primitive), [OuroWarning]) -> CompilationResult
    compilationResult = \case
                         (Right ast, warnings) -> CompilationSuccess warnings ast
                         (Left errs, warnings) -> CompilationFailure warnings errs


-- A graph of a module, evaluated with its prelude and the modules it imports: its value, which
-- has a JSON form, or every error left in it
evaluateGraph :: Maybe L.Imported -> Map.Map Text L.Imported -> Module -> HigherExpression 'GraphExpr -> Either (NonEmpty OuroError) L.Expr
evaluateGraph prelude imported ouroModule (Graph gPos _ gAst) =
    let (evalTree, bindingErrors) = EN.evaluate prelude imported ouroModule gAst
    in maybe (Right evalTree) Left (validateAST gPos (writtenAt gAst) bindingErrors evalTree)


-- Where a document writes each value it writes as a literal: the key paths of its records and
-- the indexes of its arrays, reached through the body of a let, each to the position of the
-- value there
writtenAt :: S.Expr -> Map.Map Text M.SourcePos
writtenAt = go ""
    where
    go path = \case
        S.Form _ [S.Symbol _ name, _bindings, body]
            | S.formName name == "let"
            -> go path body
        S.Form _ items
            | TargetList <- determineBlockTarget items
            -> Map.unions [ Map.insert here (S.exprPos item) (go here item)
                          | (i, item) <- zip [0 :: Int ..] items
                          , let here = path <> "[" <> T.pack (show i) <> "]" ]
        S.Form _ items
            -> Map.unions [ Map.insert here (S.exprPos valExpr) (go here valExpr)
                          | Just (key, _, valExpr) <- map bindableAttr items
                          , let here = joinedKey path key ]
        _notWritten
            -> Map.empty


-- A key path one key deeper: k, or a.k
joinedKey :: Text -> Text -> Text
joinedKey path key = case T.null path of
    True  -> key
    False -> path <> "." <> key


-- Errors in the graph's value, plus those found in bindings the output never used.
-- An error in a binding that is also in the output is reported once.
validateAST :: M.SourcePos -> Map.Map Text M.SourcePos -> [OuroError] -> L.Expr -> Maybe (NonEmpty OuroError)
validateAST gPos written bindingErrors root =
    NE.nonEmpty (sortOn errPos . nubOrd $ validateAST' gPos written "" root <> bindingErrors)

-- Walks the evaluated L.Expr tree to extract any embedded dynamic EvalErrors.
-- Accepts exactly the nodes 'freeze' can serialise; anything else becomes an error with the key
-- path to the offending value, reported where the document writes it: at the value itself, or
-- at the nearest key above it the document writes, or at the document, when none is written.
-- Errors are returned in traversal (source) order, so the stable sort in
-- 'validateAST' keeps errors that share a position in the order they were written.
validateAST' :: M.SourcePos -> Map.Map Text M.SourcePos -> Text -> L.Expr -> [OuroError]
validateAST' gPos written path valueGraph = case valueGraph of
                              EvalError err            -> [err]
                              -- Deeply traverse structural record attribute value branches
                              Record             pairs -> concat [ walk (keyPath k) v | (k, v) <- pairs ]
                              Array     elements       -> concat (zipWith (walk . indexPath) [0 :: Int ..] elements)
                              -- JSON has no representation for Infinity or NaN
                              Primitive (I.Number n)
                                  | isInfinite n || isNaN n
                                                       -> typeMismatch "a finite Number" (case isNaN n of True -> "NaN"; False -> "Infinity")
                                                          & withBlurb ( "The value at " <> location <> " is not a finite number, which JSON cannot represent."
                                                                     <> "\n\nPerhaps an arithmetic expression overflowed, or a numeric literal is too large."
                                                                      )
                                                          & OuroError writtenHere
                                                          & pure
                              Primitive _              -> []
                              -- Compile-time only values (functions, schemas...) have no JSON form
                              unserialisable           -> typeMismatch
                                                              "data"
                                                              (L.humanReadableType unserialisable)
                                                          & withBlurb (unserialisableBlurb location unserialisable)
                                                          & OuroError writtenHere
                                                          & pure
    where
    walk        = validateAST' gPos written
    keyPath     = joinedKey path
    indexPath i = path <> "[" <> T.pack (show i) <> "]"

    -- The position of the value, or of the nearest key above it the document writes, each key
    -- path's parent the path less its last key or index
    writtenHere = case [ pos | above <- takeWhile (not . T.null) (iterate up path)
                             , Just pos <- [Map.lookup above written] ] of
                      pos : _ -> pos
                      []      -> gPos

    up = T.dropEnd 1 . T.dropWhileEnd (`notElem` (".[" :: String))
    location    = case T.null path of
                      True  -> "the root of the document"
                      False -> "'" <> path <> "'"


-- Explains why a compile-time only value cannot be written to the JSON output: a function is
-- drawn in the tree of built-in refinements, data required and its kind given
unserialisableBlurb :: Text -> L.Expr -> Text
unserialisableBlurb location = \case
    f@PrimitiveOp {}      -> functionHint f
    f@FunctionClosure {}  -> functionHint f
    _compileTimeOnly      -> "The value at " <> location <> " only exists during compilation and has no JSON representation."
    where
    functionHint f = T.intercalate "\n\n" (filter (not . T.null)
                         [ "The value at " <> location <> " is a function, not data."
                         , fromMaybe "" (R.refinementTree R.RData f)
                         , maybe "Perhaps call it with its arguments." (\call -> "Perhaps call it: " <> call <> ".") (L.callOf f) ])



validate :: String -> Text -> PrinterOptions -> Either String TL.Text
validate filename input opts = case JP.go filename input of
                                   Left  err  -> Left (errorBundlePretty err)
                                   Right expr -> Right (Ser.toJSON opts expr)
