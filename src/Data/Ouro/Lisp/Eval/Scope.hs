{-# LANGUAGE GADTs #-}

module Data.Ouro.Lisp.Eval.Scope where

import           Control.Monad.Reader         (local)
import           Control.Monad.State.Strict   (gets, modify)
import qualified Data.IntMap.Strict           as IntMap
import           Data.Function                ((&))
import qualified Data.Map                     as Map
import           Data.Ouro.Error.Diagnostics  (astCorruption, cyclicDependency,
                                               notExported, unboundName,
                                               unknownQualifier, withBlurb)
import           Data.Ouro.Error.Types        (OuroError (..))
import           Data.Ouro.Lisp.Analysis.Forms (FrameEntry (..))
import           Data.Ouro.Lisp.Eval.Builtins (primitiveRegistry)
import           Data.Ouro.Lisp.Eval.Prelude  (PreludeEntry (..), defaultPrelude)
import           Data.Ouro.Lisp.Eval.Types    (Binding (..), Env (..), EvalM,
                                               allEnvKeys)
import qualified Data.Ouro.Lisp.Eval.Types    as L
import           Data.Ouro.Lisp.Module.Bundled (bundledPaths)
import qualified Data.Ouro.Lisp.Module.Types  as M
import qualified Data.Ouro.Lisp.Surface       as S
import qualified Data.Set                     as Set
import           Data.Text                    (Text)
import           Lens.Micro                   ((%~), (.~), (^.))
import           Text.Megaparsec              (SourcePos)


-- allocFrame.
--
-- Allocates one unforced promise per entry and builds the frame that binds their
-- names. Every promise closes over that same frame, so the bindings can refer to
-- each other in any order (Scheme's letrec), but a binding never sees itself: inside
-- its own expression, its name refers to the enclosing scope, so (:id id) outputs the
-- 'id' around the record. Lookups see the first entry for each name. Returns the frame
-- and the entries' addresses, in entry order.
allocFrame :: (Map.Map Text Binding -> Env) -> [FrameEntry] -> EvalM (Env, [L.Addr])
allocFrame mkFrame entries =
    allocate mkFrame [ (entryKey e, entryPos e, entryExpr e, L.Unforced) | e <- entries ]


-- Binds already-evaluated values (from a case pattern) in a new frame
allocValues :: (Map.Map Text Binding -> Env) -> SourcePos -> [(Text, L.Expr)] -> EvalM Env
allocValues mkFrame pos bindings =
    fst <$> allocate mkFrame [ (name, pos, S.Hole pos ("?" <> name), L.Forced value) | (name, value) <- bindings ]


-- Its cost does not grow with the store: the next address is one past the highest, which
-- an IntMap finds without counting its entries, and each promise is inserted on its own,
-- where a union would rebuild the whole store.
allocate :: (Map.Map Text Binding -> Env) -> [(Text, SourcePos, S.Expr, L.PromiseState)] -> EvalM (Env, [L.Addr])
allocate mkFrame entries = do
    base <- gets (maybe 0 ((+ 1) . fst) . IntMap.lookupMax . (^. L.promises))
    let addrs  = take (length entries) [base ..]
        names  = Map.fromListWith (\_later first -> first)
                     [ (name, Promised addr) | ((name, _, _, _), addr) <- zip entries addrs ]
        frame  = mkFrame names

        -- A binding's own expression is evaluated without its name in scope. Only a
        -- name this frame binds to this very promise is hidden: an argument's promise
        -- closes over the caller's frame, where the same name is a different binding.
        ownEnv name addr =
            case Map.lookup name (frame ^. L.localScope) of
                Just (Promised bound) | bound == addr -> frame & L.localScope %~ Map.delete name
                _otherBinding                         -> frame

    modify $ L.promises %~ \store -> foldl' (\m (addr, promise) -> IntMap.insert addr promise m) store
        [ (addr, L.Promise (ownEnv name addr) expr name pos st) | ((name, pos, expr, st), addr) <- zip entries addrs ]
    pure (frame, addrs)


-- force.
--
-- Evaluates a promise at most once, in the environment it was written in, and caches
-- the result. Reaching a promise that is still being evaluated means the binding
-- depends on itself.
force :: (S.Expr -> EvalM L.Expr) -> SourcePos -> L.Addr -> EvalM L.Expr
force evaluator refPos addr = do
    promise <- gets ((IntMap.! addr) . (^. L.promises))
    case promise ^. L.promiseState of
        L.Forced value -> pure value
        L.Forcing      -> pure (cyclicLookup refPos (promise ^. L.promiseName))
        L.Unforced     -> do
                          setState L.Forcing
                          value <- local (const (promise ^. L.promiseEnv)) (evaluator (promise ^. L.promiseExpr))
                          setState (L.Forced value)
                          pure value
    where
    setState st = modify (L.promises %~ IntMap.adjust (L.promiseState .~ st) addr)


cyclicLookup :: SourcePos -> Text -> L.Expr
cyclicLookup pos name =
    cyclicDependency name
    & withBlurb ( "An infinite lookup loop was detected. The identifier '" <> name
               <> "' directly or indirectly references itself during evaluation." )
    & OuroError pos
    & L.EvalError


-- Whether a binding around this point has the name: one of the frames', outward, or a
-- function of the module, at the root. A built-in is not a binding.
boundIn :: Text -> Env -> Bool
boundIn name env =
    Map.member name (env ^. L.localScope)
    || Map.member name (env ^. L.functionRegistry)
    || maybe False (boundIn name) (env ^. L.parentEnv)


-- lookupVar.
--
-- Resolves a name by walking outward through the frames, then function definitions,
-- then builtins. Every binding is a promise, forced in the environment it was written in.
-- A qualified name, base/core, is an imported function, and skips the frames: no binding
-- can have a '/'.
lookupVar
  :: (S.Expr -> EvalM L.Expr)
  -> SourcePos
  -> Text
  -> Env
  -> EvalM L.Expr
lookupVar evaluator pos name env
    | Just (qualifier, unqualified) <- M.splitQualified name
        = lookupQualified evaluator pos qualifier unqualified env
    | otherwise
        = case Map.lookup name (env ^. L.localScope) of
              Just (Promised addr)
                  -> force evaluator pos addr

              Nothing
                  -> lookupFunction evaluator pos name env


-- An imported function, qualifier/name. The qualifier names an import of the module being
-- evaluated, and the name one of that module's exports, which is found in the module's own
-- root frame, so that the function closes over its own module, never the importer.
lookupQualified
    :: (S.Expr -> EvalM L.Expr)
    -> SourcePos
    -> Text
    -> Text
    -> Env
    -> EvalM L.Expr
lookupQualified evaluator pos qualifier name env =
    case Map.lookup qualifier (env ^. L.moduleImports) of
        Nothing
            -> unknownQualifier qualifier (Map.keys (env ^. L.moduleImports)) bundledPaths
               & OuroError pos
               & L.EvalError
               & pure

        -- Found in the module that defines it, through any re-exports: a primitive is the
        -- built-in implementing it
        Just imported
            | Just (home, original) <- L.definedIn imported name
            , Just builtin          <- Map.lookup original (L.importedNatives home)
                -> case Map.lookup builtin primitiveRegistry of
                       Just handler -> pure (L.PrimitiveOp handler)
                       Nothing      -> astCorruption name ("The primitive names no built-in: " <> builtin <> ".")
                                       & OuroError pos
                                       & L.EvalError
                                       & pure

            | Just (home, original) <- L.definedIn imported name
                -> lookupFunction evaluator pos original (L.importedRoot home)
            | otherwise
                -> notExported qualifier name (Set.toList (L.importedExports imported))
                   & OuroError pos
                   & L.EvalError
                   & pure


-- Resolves structural function blueprints at the CURRENT scope level, then steps up.
lookupFunction
    :: (S.Expr -> EvalM L.Expr)
    -> SourcePos
    -> Text
    -> Env
    -> EvalM L.Expr
lookupFunction evaluator pos name env =
    case Map.lookup name (env ^. L.functionRegistry) of
        -- The closure is this frame: the one the function is defined in
        Just (M.SomeFunction (M.Function kind tPos _ _ tArgs result (S.Form _ bodyExprs)))
            -> pure $ L.FunctionClosure env (M.declarationOf kind) (name, tPos) tArgs result bodyExprs

        Just _ -> astCorruption name "Corrupted function registry entry."
                  & OuroError pos
                  & L.EvalError
                  & pure

        -- SCHEME SCOPING If not in local functions, look into parent env
        Nothing -> case env ^. L.parentEnv of
                       Just pEnv -> lookupVar evaluator pos name pEnv
                       -- If no parent exists, we are at the root. Fall back to Builtins.
                       Nothing   -> lookupBuiltin pos name env


-- A name the prelude puts in scope, else the final unbound error
lookupBuiltin
    :: SourcePos
    -> Text
    -> Env
    -> EvalM L.Expr
lookupBuiltin pos name env =
    case L.PrimitiveOp . entryHandler <$> Map.lookup name defaultPrelude of
        Just nativeOp -> pure nativeOp
        Nothing       -> unboundName name (Set.toList (allEnvKeys env))
                         & OuroError pos
                         & L.EvalError
                         & pure
