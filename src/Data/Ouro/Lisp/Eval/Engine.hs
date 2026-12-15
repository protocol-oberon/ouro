{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds      #-}
{-# LANGUAGE GADTs          #-}

module Data.Ouro.Lisp.Eval.Engine where

import           Control.Applicative            ((<|>))
import           Control.Monad                  (foldM, unless)
import           Data.List                      (zip4)
import           Control.Monad.Reader           (MonadReader (..), runReader)
import           Control.Monad.State.Strict     (gets, modify)
import qualified Data.IntMap.Strict             as IntMap
import           Data.Function                  ((&))
import           Data.Functor                   ((<&>))
import qualified Data.Map                       as Map
import           Data.Maybe                     (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set                       as Set
import           Data.Ouro.Error.Diagnostics    (astCorruption, incorrectArity,
                                                 indexOutOfBounds,
                                                 inexhaustiveCase,
                                                 inexhaustiveCaseBlurb,
                                                 lexicalError,
                                                 malformedCaseBranch,
                                                 missingOtherwise,
                                                 missingOtherwiseBlurb,
                                                 missingPathKey, notARefinement,
                                                 refinementMismatch, targetMismatch,
                                                 typeMismatch,
                                                 unbalancedDelimiter,
                                                 unknownRefinement, withBlurb)
import           Data.Ouro.Error.Types          (ErrorContext, OuroError (..))
import qualified Data.Ouro.Internal.Expr        as I
import           Data.Ouro.Lisp.Analysis.Forms  (BlockTarget (..),
                                                 determineBlockTarget,
                                                 hasValidOtherwise,
                                                 isSubjectHole, letBindings,
                                                 param, shadowsForm)
import           Data.Ouro.Lisp.Eval.Builtins   (distinctValues, handleEquality, primitiveRegistry)
import           Data.Ouro.Lisp.Eval.Pattern    (matchPattern)
import           Data.Ouro.Lisp.Eval.Signatures (Signature (..), builtinSignatures)
import           Data.Ouro.Lisp.Eval.Scope      (allocFrame, allocValues, boundIn,
                                                 force, lookupVar)
import           Data.Ouro.Lisp.Eval.Structural (alreadyAField, compileArray,
                                                 compileRecord, evalFunction)
import           Data.Ouro.Lisp.Eval.Types      (Env (..), EvalM, Expr (..),
                                                 humanReadableType)
import qualified Data.Ouro.Lisp.Eval.Types      as L
import           Data.Ouro.Lisp.Function        (checkParams, isFunctionKeyword,
                                                 misplacedBinding,
                                                 removedAttrForm,
                                                 removedLocalDefn, removedNth,
                                                 specialForms, strayHole)
import           Data.Ouro.Lisp.Module.Types    (Module)
import qualified Data.Ouro.Lisp.Module.Types    as M
import qualified Data.Ouro.Lisp.Surface         as S
import           Data.Ouro.ML.Spelling          (typeName, valueName)
import           Data.Ouro.Refinement           (Evaluator (..), Role (..),
                                                 boundHere, checkRefinement, isOutside,
                                                 refinementOf)
import qualified Data.Ouro.Refinement           as R
import           Data.Text                      (Text)
import qualified Data.Text                      as T
import qualified Data.Vector                    as V
import           Lens.Micro.Platform            ((%~), (.~), (^.))
import           Text.Megaparsec                (SourcePos)


-- High-level engine entry point.
-- Evaluates the graph, then forces every promise its output never needed (unused
-- let bindings and arguments), so that errors in them are reported too. Returns the
-- graph's value, with its errors embedded, and the errors found in those bindings.
-- The graph is evaluated in its module's root frame, with its prelude and the modules it imports.
evaluate :: Maybe L.Imported -> Map.Map Text L.Imported -> Module -> S.Expr -> (L.Expr, [OuroError])
evaluate prelude imported moduleEnv rootExpr = L.runEvalM (L.defaultEnv prelude imported moduleEnv) $ do
    graph <- evalExpr rootExpr
    forceRemaining
    promises <- gets (IntMap.elems . (^. L.promises))
    pure (graph, concat [ L.errorsIn value | L.Forced value <- map (^. L.promiseState) promises ])

    where
    -- Forcing a promise can allocate new ones (e.g. a call's arguments), so repeat until none are left
    forceRemaining :: EvalM ()
    forceRemaining = do
        unforced <- gets (IntMap.toList . IntMap.filter isUnforced . (^. L.promises))
        unless (null unforced) $ do
            mapM_ (\(addr, promise) -> force evalExpr (promise ^. L.promisePos) addr) unforced
            forceRemaining

    isUnforced promise = case promise ^. L.promiseState of
                             L.Unforced -> True
                             _forced    -> False


-- constant.
--
-- The value of a function of no parameters, named as a value. One that closes over its
-- module's root frame alone, as every definition does, is evaluated the first time it is named in
-- an evaluation, and that value is every later use's: nothing it can see varies, so it
-- cannot differ. A fn of no parameters written inside a function closes over a frame that
-- each call of that function binds afresh, so it is evaluated each time it is named.
constant :: Env -> SourcePos -> L.FunctionId -> Maybe (SourcePos, R.Type) -> [S.Expr] -> EvalM L.Expr
constant closureEnv pos fnId resultType bodyExprs =
    case closureEnv ^. L.parentEnv of
        Just _  -> call
        Nothing -> gets (Map.lookup fnId . (^. L.constants)) >>= \case
                       Just value -> pure value
                       Nothing    -> do
                                     value <- call
                                     modify (L.constants %~ Map.insert fnId value)
                                     pure value
    where
    call = evalFunction evalExpr closureEnv pos pos fnId [] resultType bodyExprs []


-- evalExpr.
--
-- The core structural evaluation engine driving the Lisp interpreter's AST transformation pass.
-- Operates as a deep recursive semantic walker that lowers untyped surface syntax trees into typed runtime values.
--
-- This function serves as the central orchestration hub for execution semantics, handling variable lookups,
-- lexical block creation, type assertions, and functional application. It maps each surface language construct
-- to its exact operational behavior while dynamically tracking scoping constraints:
--
--   * Literal Normalization: Translates raw, un-indexed syntax leaf tokens directly into their matching
--     type-safe internal GADT representations, mapping primitives (Strings, Numbers, Booleans) and empty collections.
--   * Type Assertion Redirection: Hands asserted nodes to 'checkRefinement', which checks the value
--     to preserve clean separation between AST routing layers and deep textual serialization checks.
--   * Intercepting Special Forms: Catches explicit keyword structures (like contextual schemas or metadata lookups)
--     to compute lazy properties or isolated navigation coordinates before evaluation loops spin up.
--   * Function Application Mechanics: Delegates composite call structures down to the 'applyFunction' handler,
--     resolving operational heads into native platform hooks and forcing left-to-right argument processing.
evalExpr :: S.Expr -> EvalM L.Expr
evalExpr expr = do
    env <- ask
    case expr of
        S.Literal _ (S.Str txt) -> pure $ Primitive (I.String txt)
        S.Literal _ (S.Num val) -> pure $ Primitive (I.Number val)
        S.Literal _ (S.Bool b)  -> pure $ Primitive (I.Boolean b)
        S.Literal _ S.EmptyArr  -> pure $ Array []
        S.Literal _ S.EmptyRec  -> pure $ Record []

        -- An operator chain is grouped before Canon, so none reaches the engine
        S.Chain pos _ _
            -> lexicalError "This operator chain was never grouped, which is the compiler's fault, not the program's."
               & OuroError pos
               & EvalError
               & pure

        -- A refinement on its own, with nothing to check, is the subject-less form of
        -- (∈ text), which only a case branch head fills in
        S.Asserted pos _ (S.Hole _ "%subject")
            -> lexicalError "A refinement on its own has nothing to check: it is asserted of a value, x :: Text, or asked, x ∈ Text."
               & withBlurb "Heading a case branch, the type alone asks it of the case's subject: | Text = \"a text\"."
               & OuroError pos
               & EvalError
               & pure

        S.Asserted typePos ty payload -> assertType Assertion typePos ty payload

        -- A signature's requirement, on an argument or a result, checked in its role
        S.Required typePos ty role payload -> assertType role typePos ty payload

        -- A type given as a value, asks Number: the refinement, its names read here, as a type
        -- a refinement is given is (see 'argumentValue'); a name bound to an error is that error
        S.TypeValue typePos ty -> either id TypeValue <$> boundHere evaluator typePos ty
        -- A name of a function of no parameters, written as a value, is its result: Ouro has no
        -- effects, so the function cannot be told from its value. It is called as (name) is,
        -- so arity, signatures, blame and the recursion check apply, and a definition's value is kept
        -- (see constant). At the head of a call a name is the function itself (see applyFunction)
        S.Symbol pos name          -> lookupVar evalExpr pos name env >>= \case
                                          FunctionClosure closureEnv _ fnId [] resultType bodyExprs
                                              -> constant closureEnv pos fnId resultType bodyExprs
                                          value
                                              -> pure value

        -- Holes left by 'Canon.placeholders': outside a call's arguments and case patterns
        S.Hole   pos hole          -> pure (EvalError (strayHole hole pos))

        -- A special form's name that a binding around the form has is the binding's: as in
        -- Scheme, a binding shadows a special form, so the form is an ordinary call of it
        S.Form pos items
            | shadowsForm (`boundIn` env) items
            -> applyFunction pos items

        --- INTERCEPT SPECIAL FORMS ---
        -- The removed (attr key value) form: an attribute pair is written ':key value'
        S.Form pos (S.Symbol _ "attr" : _)
            -> pure (EvalError (removedAttrForm pos))

        -- 'get' walks the evaluated value, so it works through functions, inlays and case
        S.Form _ (S.Symbol _ "get" : rootTarget : pathExpressions)
            -> case validatePath pathExpressions of
                   Left  err  -> pure (EvalError err)
                   Right keys -> (`getPath` keys) <$> evalExpr rootTarget

        -- (has record key ...): whether the path reaches a value. A missing key or an index
        -- past the end is false; anything else that stops the walk is reported as get reports it.
        S.Form _ (S.Symbol _ "has" : rootTarget : pathExpressions@(_ : _))
            -> case validatePath pathExpressions of
                   Left  err  -> pure (EvalError err)
                   Right keys -> (\root -> case findPath root keys of
                                               Nothing                -> Primitive (I.Boolean False)
                                               Just err@(EvalError _) -> err
                                               Just _found            -> Primitive (I.Boolean True))
                                 <$> evalExpr rootTarget

        -- (get-or record default key ...): the value at the path, or the default when a record
        -- on the way has no such key or an Array no such index. The record comes first, as in
        -- every path form, and the default before the path, whose end it would otherwise blur.
        -- The default is evaluated only when it is used.
        S.Form _ (S.Symbol _ "get-or" : rootTarget : defaultExpr : pathExpressions@(_ : _))
            -> case validatePath pathExpressions of
                   Left  err  -> pure (EvalError err)
                   Right keys -> evalExpr rootTarget >>= \root -> case findPath root keys of
                                     Nothing    -> evalExpr defaultExpr
                                     Just value -> pure value

        S.Form pos (S.Symbol _ "has" : _)
            -> lexicalError "has is written (has record key ...): a Record, then the path of keys to look for."
               & withBlurb "Perhaps write (has book ntp46), which is true when the Record has an attribute ntp46."
               & OuroError pos
               & EvalError
               & pure

        S.Form pos (S.Symbol _ "get-or" : _)
            -> lexicalError "get-or is written (get-or record default key ...): a Record, the value to use when a key is missing, then the path of keys."
               & withBlurb "Perhaps write (get-or book () ntp46), which is the Record's ntp46, or () when it has none."
               & OuroError pos
               & EvalError
               & pure

        -- (image record key ...): the values a path reaches, read as a set, as JSON-LD
        -- reads a property's values. It goes through Arrays, a missing key adds nothing,
        -- and the result has no repeats, kept in the order they are reached.
        S.Form pos (S.Symbol _ "image" : rootTarget : pathExpressions@(_ : _))
            -> case validatePath pathExpressions of
                   Left  err  -> pure (EvalError err)
                   Right keys -> evalExpr rootTarget >>= \root -> case imageOf root keys of
                                     Left  err    -> pure err
                                     Right values -> runReader (distinctValues pos "image" values) <$> ask

        S.Form pos (S.Symbol _ "image" : _)
            -> lexicalError "image is written (image record key ...): a Record, or an Array of them, then the path of keys to follow."
               & withBlurb "Perhaps write (image book part classified_as), every classification of every part."
               & OuroError pos
               & EvalError
               & pure

        -- (array a b): an Array of its values, each evaluated
        S.Form _ (S.Symbol _ "array" : items)            -> Array <$> mapM evalExpr items

        -- (make record item ...) and (make array element ...): a record or an array of what
        -- follows, whatever its shape, as a literal of that kind is built. So a record of inlays
        -- alone, which its shape reads as an array, can be written (gap 14). The kind is a name
        -- in a type position, never evaluated.
        S.Form pos (S.Symbol _ "make" : S.Symbol _ kind : items)
            | kind == "record" -> compileRecord (\currentEnv e -> local (const currentEnv) (evalExpr e)) env items
            | kind == "array"  -> compileArray  (\currentEnv e -> local (const currentEnv) (evalExpr e)) env pos items
        S.Form pos (S.Symbol _ "make" : _)
            -> lexicalError "make makes a record or an array: (make record :k v), (make array x y)."
               & withBlurb "Its first operand is the kind, written by its name; (make array) is [] and (make record) is {}."
               & OuroError pos
               & EvalError
               & pure

        -- (map array f): calls f on each element. The Array comes first, as every form takes
        -- what it works on, so '->' threads through it. Each call is an ordinary call, written
        -- in a frame that binds the function and the element to names that cannot be
        -- written in Ouro, so arity, signatures and the recursion check apply as usual.
        S.Form pos [S.Symbol _ "map", arrExpr, fnExpr]
            -> do
               arrVal <- evalExpr arrExpr
               fnVal  <- evalExpr fnExpr
               case (arrVal, fnVal) of
                   (EvalError err, _) -> pure (EvalError err)
                   (_, EvalError err) -> pure (EvalError err)

                   (_, f)
                       | not (callable f)
                       -> typeMismatch "a function to map with" (humanReadableType f)
                          & withBlurb "map calls a function on each element of an Array: map xs f, e.g. map [1 2 3] (fn n => n + 1)."
                          & OuroError (S.exprPos fnExpr)
                          & EvalError
                          & pure

                   (arr, f)
                       | Just elems <- L.asArray arr
                       -> Array <$> mapM (callOnElement pos fnExpr arrExpr f) elems

                   (arr, _)
                       -> typeMismatch "an Array to map over" (humanReadableType arr)
                          & withBlurb "map calls a function on each element of an Array: map [1 2 3] f."
                          & OuroError (S.exprPos arrExpr)
                          & EvalError
                          & pure

        S.Form pos (S.Symbol _ "map" : _)
            -> lexicalError "map is written map xs f: the Array, then a function to call on each element."
               & withBlurb "Perhaps write map [1 2 3] (fn n => n + 1), or map xs f with a function f."
               & OuroError pos
               & EvalError
               & pure

        -- (exists array f), (forall array f), (omits array f), (filter array f): f is called
        -- on each element, as map calls it, and must answer with a Boolean. The Array is the
        -- domain, written first as in ∀x ∈ xs. f(x). exists, forall and omits stop at the
        -- element that decides the answer, as or and and stop at an operand; omits is exists
        -- the other way round.
        S.Form pos [S.Symbol _ form, arrExpr, fnExpr]
            | form `elem` ["exists", "forall", "omits", "filter"]
            -> do
               arrVal <- evalExpr arrExpr
               fnVal  <- evalExpr fnExpr
               case (arrVal, fnVal) of
                   (EvalError err, _) -> pure (EvalError err)
                   (_, EvalError err) -> pure (EvalError err)

                   (_, f)
                       | not (callable f)
                       -> typeMismatch ("a function for " <> form <> " to call") (humanReadableType f)
                          & withBlurb (predicateUsage form)
                          & OuroError (S.exprPos fnExpr)
                          & EvalError
                          & pure

                   (arr, f)
                       | Just elems <- L.asArray arr
                       -> let answer element = predicateVerdict form (S.exprPos arrExpr)
                                               <$> callOnElement pos fnExpr arrExpr f element
                          in case form of
                                 "exists" -> decideOn True  answer elems
                                 "forall" -> decideOn False answer elems
                                 "omits"  -> negateAnswer <$> decideOn True answer elems
                                 _filter  -> keepWhere answer elems

                   (arr, _)
                       -> typeMismatch ("an Array for " <> form <> " to go through") (humanReadableType arr)
                          & withBlurb (predicateUsage form)
                          & OuroError (S.exprPos arrExpr)
                          & EvalError
                          & pure

        S.Form pos (S.Symbol _ form : _)
            | form `elem` ["exists", "forall", "omits", "filter"]
            -> lexicalError (form <> " is written (" <> form <> " array f): the Array, then a function that answers true or false for each element.")
               & withBlurb (predicateUsage form)
               & OuroError pos
               & EvalError
               & pure

        -- (all array) and (any array), ⋀ and ⋁: whether every element of an Array of Booleans
        -- is true, or one is. An array written in place is a chain of cases by now (see
        -- 'connectives'), so what reaches here is an Array given another way, evaluated
        -- whole; it is read in order, and stops at the element that decides the answer.
        S.Form _ [S.Symbol _ form, arrExpr]
            | form `elem` ["all", "any"]
            -> evalExpr arrExpr >>= \case
                   err@(EvalError _) -> pure err
                   arr
                       | Just elems <- L.asArray arr
                       -> let answer = \case
                                  Primitive (I.Boolean b) -> pure (Right b)
                                  other                   -> refinementMismatch "boolean" (refinementOf other)
                                                             & withBlurb (form <> " reads an Array of Booleans: each element must be true or false.")
                                                             & OuroError (S.exprPos arrExpr)
                                                             & EvalError
                                                             & Left
                                                             & pure
                          in decideOn (form == "any") answer elems
                   other
                       -> typeMismatch ("an Array of Booleans for " <> form <> " to read") (humanReadableType other)
                          & withBlurb (connectiveUsage form)
                          & OuroError (S.exprPos arrExpr)
                          & EvalError
                          & pure

        S.Form pos (S.Symbol _ form : _)
            | form `elem` ["all", "any"]
            -> lexicalError (form <> " is written (" <> form <> " array): one Array of Booleans.")
               & withBlurb (connectiveUsage form)
               & OuroError pos
               & EvalError
               & pure

        -- (and a b) and (or a b) take two operands, as every built-in takes a fixed number; a
        -- written one is a chain of cases by now (see 'connectives'), so what reaches here has
        -- another number of them. Many conditions are an Array: (all (a b c)).
        S.Form pos (S.Symbol _ form : operands)
            | form `elem` ["and", "or"]
            -> lexicalError (form <> " takes two operands, (" <> form <> " a b), and was given " <> T.pack (show (length operands)) <> ".")
               & withBlurb (connectiveUsage (case form of { "and" -> "all"; _or -> "any" }))
               & OuroError pos
               & EvalError
               & pure

        -- (fold array init f): f called on the running value and each element in turn, from
        -- init, a left fold: (fold (1 2 3) 0 f) is (f (f (f 0 1) 2) 3), and (fold () init f)
        -- is init. The Array comes first, as every form takes what it works on, then the data,
        -- then the function. Each call is an ordinary call, as map makes one, so arity,
        -- signatures and the recursion check apply. An error stops the fold, as its value.
        S.Form pos [S.Symbol _ "fold", arrExpr, initExpr, fnExpr]
            -> do
               arrVal  <- evalExpr arrExpr
               initVal <- evalExpr initExpr
               fnVal   <- evalExpr fnExpr
               case (arrVal, initVal, fnVal) of
                   (EvalError err, _, _) -> pure (EvalError err)
                   (_, EvalError err, _) -> pure (EvalError err)
                   (_, _, EvalError err) -> pure (EvalError err)

                   (_, _, f)
                       | not (callable f)
                       -> typeMismatch "a function to fold with" (humanReadableType f)
                          & withBlurb foldUsage
                          & OuroError (S.exprPos fnExpr)
                          & EvalError
                          & pure

                   (arr, start, f)
                       | Just elems <- L.asArray arr
                       -> let step running = \case
                                  []             -> pure running
                                  element : rest -> callOnPair pos fnExpr initExpr arrExpr f running element >>= \case
                                                        err@(EvalError _) -> pure err
                                                        next              -> step next rest
                          in step start elems

                   (arr, _, _)
                       -> typeMismatch "an Array to fold" (humanReadableType arr)
                          & withBlurb foldUsage
                          & OuroError (S.exprPos arrExpr)
                          & EvalError
                          & pure

        S.Form pos (S.Symbol _ "fold" : _)
            -> lexicalError "fold is written fold xs init f: the Array, the value to start from, then a function of the running value and an element."
               & withBlurb foldUsage
               & OuroError pos
               & EvalError
               & pure

        -- (%apply f x): a '->' step that is itself a function, such as a placeholder, called
        -- with the value threaded into it. A form headed by a fn is an array, so the function is
        -- bound to a name that cannot be written in Ouro, and the call is an ordinary one:
        -- arity, signatures and the recursion check apply as they do anywhere else.
        S.Form pos [S.Symbol _ "%apply", fnExpr, argExpr]
            -> evalExpr fnExpr >>= \case
                   EvalError err -> pure (EvalError err)
                   f             -> do
                                    frame <- allocValues (\names -> env
                                                                  & L.localScope       .~ names
                                                                  & L.functionRegistry .~ Map.empty
                                                                  & L.parentEnv        .~ Just env)
                                                         pos
                                                         [("%apply-fn", f)]
                                    local (const frame) $
                                        applyFunction pos [S.Symbol (S.exprPos fnExpr) "%apply-fn", argExpr]

        -- '->', 'with' and 'adjoin' are rewritten before evaluation, so what reaches here has no value
        S.Form pos [S.Symbol _ "->"]
            -> lexicalError "-> is written (-> value step ...): a value, then the steps it is threaded through."
               & withBlurb "Each step receives the value before it as its first argument: (-> (base) (with :_label \"Name\") (f arg))."
               & OuroError pos
               & EvalError
               & pure

        S.Form pos [S.Symbol _ "with"]
            -> lexicalError "with is written (with value :key value ...): a value, then what to write over it."
               & withBlurb "Written attribute pairs win over the value's own, as in an inlay: (with (base) :_label \"Name\")."
               & OuroError pos
               & EvalError
               & pure

        S.Form pos [S.Symbol _ "adjoin"]
            -> lexicalError "adjoin is written (adjoin value :key value ...): a value, then what to add to it."
               & withBlurb "Each value is added to its key's values unless it is already there: (adjoin (base) :classified_as (painting))."
               & OuroError pos
               & EvalError
               & pure

        -- (let ($name expr ...) expr): private bindings, in any order, around one result
        S.Form pos (S.Symbol _ (S.formName -> "let") : rest)
            -> case rest of
                   [S.Form _ bindings, body]
                       -> case letBindings bindings of
                              Left  err     -> pure (EvalError err)
                              Right entries -> do
                                               (frame, _) <- allocFrame (\names -> env
                                                                                   & L.localScope       .~ names
                                                                                   & L.functionRegistry .~ Map.empty
                                                                                   & L.parentEnv        .~ Just env)
                                                                        entries
                                               local (const frame) (evalExpr body)
                   _malformed
                       -> lexicalError "A let is written (let ($name value ...) expr), with exactly one result expression."
                          & withBlurb "Perhaps wrap several values in parentheses to make an Array or a Record."
                          & OuroError pos
                          & EvalError
                          & pure

        -- (when cond) is the head of a case branch; anywhere else it is misplaced
        S.Form pos (S.Symbol _ "when" : _)
            -> lexicalError "when is written as the head of a case branch, with one condition: ((when cond) result)."
               & withBlurb "Perhaps write (case x ((when (has x key)) \"yes\") (otherwise \"no\"))."
               & OuroError pos
               & EvalError
               & pure

        -- <x ∈ p>: whether x is in the refinement p, as a Boolean, the value first, as
        -- <x ⊢ p> states it. Only the refinement's check failing is false: an
        -- error in x, or a refinement that is not one, stays an error. The refinement, written
        -- last, has nothing after it, so it is read as a refinement on its own.
        S.Form _ [S.Symbol _ (S.asks -> True), subject, S.Asserted typePos ty (S.Hole _ "%subject")]
            | not (isSubjectHole subject)
            -> (errorWithin <$> evalExpr subject) >>= \case
                   err@(EvalError _) -> pure err
                   value             -> checkRefinement evaluator Asked ty typePos typePos value >>= \case
                                            EvalError (OuroError _ ctx) | isOutside ctx            -> pure (Primitive (I.Boolean False))
                                            err@(EvalError _)                                    -> pure err
                                            _hasIt                                               -> pure (Primitive (I.Boolean True))

        -- An assert or in that 'Canon.Typing' did not read: its refinement is not a name, or it
        -- has the wrong number of operands
        S.Form pos (S.Symbol _ "assert" : _)
            -> lexicalError "⊢ is written (⊢ value refinement), or <value ⊢ refinement>, the refinement by its name."
               & withBlurb "Perhaps write <x ⊢ text>, or <r ⊢ titled> for a refinement of the module."
               & OuroError pos
               & EvalError
               & pure

        S.Form pos (S.Symbol _ "in" : _)
            -> lexicalError "∈ is written (∈ value refinement), or <value ∈ refinement>, the refinement by its name."
               & withBlurb "Perhaps write <x ∈ text>, or titled alone heading a case branch: (titled result)."
               & OuroError pos
               & EvalError
               & pure

        S.Form pos (S.Symbol _ (S.formName -> "satisfies") : _)
            -> lexicalError "satisfies is now ∈: (∈ value refinement), <x ∈ text>, or, heading a case branch, the type alone."
               & withBlurb "Perhaps write <x ∈ text>, or (case x (text \"a text\") (otherwise \"other\"))."
               & OuroError pos
               & EvalError
               & pure

        S.Form pos (S.Symbol _ keyword : _)
            | isFunctionKeyword keyword
            -> pure (EvalError (removedLocalDefn pos))

        -- A private binding belongs in a let
        S.Form pos [S.Symbol _ "%binder", S.Literal _ (S.Str name)]
            -> pure (EvalError (misplacedBinding name pos))

        -- (fn (args) expr): an anonymous function, closed over the scope it is written in.
        -- A return type is read as an assertion on the parameter list: (fn ⊢ number (n) expr).
        S.Form pos [S.Symbol _ (S.formName -> "fn"), S.Form _ params, body]
            | Just typed <- traverse param (zip [1 ..] params)
            -> pure (either EvalError (const (FunctionClosure env M.Procedure ("fn", pos) typed Nothing [body])) (checkParams pos typed))

        S.Form pos [S.Symbol _ (S.formName -> "fn"), S.Asserted tPos ty (S.Form _ params), body]
            | Just typed <- traverse param (zip [1 ..] params)
            -> pure (either EvalError (const (FunctionClosure env M.Procedure ("fn", pos) typed (Just (tPos, ty)) [body])) (checkParams pos typed))

        S.Form pos (S.Symbol _ (S.formName -> "fn") : _)
            -> lexicalError "A fn is written (fn (args) expr): argument names or patterns, each with an optional type, then exactly one result expression."
               & withBlurb "A signature's types are refinements: (fn ⊢ number (<n ⊢ number>) (* n 2))."
               & OuroError pos
               & EvalError
               & pure

        -- An attribute pair, ':key value', read by the parser as (%attr "key" value), is part of
        -- a record and no value of its own: a record is built from its written pairs, and insert
        -- and replace-at read the pair they place as written. One anywhere else is refused.
        S.Form pos [S.Symbol _ "%attr", S.Literal _ (S.Str name), _]
            -> lexicalError ("The attribute pair ':" <> name <> "' stands outside a record.")
               & withBlurb "An attribute pair is part of a record, never a value of its own: write it inside one, (:key value)."
               & OuroError pos
               & EvalError
               & pure



        S.Form _ (S.Symbol pos (S.formName -> "case") : target : patterns)
            -> case (hasValidOtherwise patterns) of
                   True -> evalExpr target >>= \case
                               EvalError err   -> pure $ EvalError err
                               resolvedTarget  -> evaluateGuards evalExpr env pos   resolvedTarget 0 patterns

                   False -> missingOtherwise
                            & withBlurb missingOtherwiseBlurb
                            & OuroError pos
                            & EvalError
                            & pure

        -- The removed (nth index array) form: an index is written in get's path
        S.Form pos (S.Symbol _ "nth" : _)
            -> pure (EvalError (removedNth pos))

        -- (insert coll i x) and (replace-at coll i x): the collection first, as get takes it
        S.Form _ [S.Symbol _ opName, structExpr, posExpr, payloadExpr]
            | opName `elem` ["insert", "replace-at"]
            -> do
               structVal  <- evalExpr structExpr
               posVal     <- evalExpr posExpr
               -- A record's new attribute pair is read as written, its value evaluated: a pair is
               -- no value of its own. Anything else is the value placed.
               payload    <- case payloadExpr of
                                 S.Form _ [S.Symbol _ "%attr", S.Literal _ (S.Str key), valueExpr]
                                     -> Left . (key,) <$> evalExpr valueExpr
                                 _value
                                     -> Right <$> evalExpr payloadExpr
               let payloadVal  = either snd id payload
                   payloadKind = either (const "an attribute pair") humanReadableType payload

               case (posVal, payloadVal, structVal) of
                   -- Error Propagation, in the order the arguments are written
                   (_, _, EvalError e) -> pure $ EvalError e
                   (EvalError e, _, _) -> pure $ EvalError e
                   (_, EvalError e, _) -> pure $ EvalError e

                   -- An index is an integer, required as a signature's argument is: a fractional
                   -- one is never floored
                   (Primitive (I.Number i), _, _)
                        | i /= fromIntegral (floor i :: Int)
                       -> checkRefinement evaluator (ArgumentOf (R.Primitive opName) 2) (R.Named R.RInteger)
                                          (S.exprPos posExpr) (S.exprPos posExpr) posVal

                   -- Array manipulation: any value can be an element, but a ':key value'
                   -- attribute pair belongs in a record
                   (Primitive (I.Number i), _, target)
                        | Just elems <- L.asArray target
                        , Right element <- payload
                       -> let len     = length elems
                              idx     = case i < 0 of
                                            True  -> len + (floor i)
                                            False -> floor i
                              isValid = case opName == "insert" of
                                            True  -> idx >= 0 && idx <= len
                                            False -> idx >= 0 && idx < len

                          in case isValid of
                                 False -> indexOutOfBounds opName "Array" (floor i) len
                                          & OuroError (S.exprPos structExpr)
                                          & EvalError
                                          & pure
                                 True  -> let (before, after) = splitAt idx elems
                                              actualAfter = case opName == "replace-at" of
                                                                True  -> drop 1 after
                                                                False -> after
                                          in pure $ Array (before <> [element] <> actualAfter)

                   -- Record manipulation
                   (Primitive (I.Number i), _, Record kvs)
                        | Left (key, value) <- payload
                       -> let len = length kvs
                              idx = case i < 0 of
                                        True  -> len + (floor i :: Int)
                                        False -> floor i

                              isValid = case opName == "insert" of
                                            True  -> idx >= 0 && idx <= len
                                            False -> idx >= 0 && idx < len

                          in case isValid of
                                 False -> indexOutOfBounds opName "Record" (floor i) len
                                              & OuroError (S.exprPos structExpr)
                                              & EvalError
                                              & pure
                                 True  -> let (before, after) = splitAt idx kvs
                                              actualAfter = case opName == "replace-at" of
                                                                True  -> drop 1 after
                                                                False -> after
                                              -- The attribute pairs the new one is placed among: a key can appear once
                                              others      = before <> actualAfter
                                          in case lookup key others of
                                                 Just _  -> pure $ EvalError (alreadyAField key (S.exprPos payloadExpr))
                                                 Nothing -> pure $ Record (before <> [(key, value)] <> actualAfter)

                   -- Type Errors
                   (Primitive (I.Number _), _, _)
                       -> typeMismatch
                              "a datatype for insertion matching the target data structure"
                              (payloadKind <> " and " <> humanReadableType structVal)
                          & OuroError (S.exprPos payloadExpr)
                          & EvalError
                          & pure

                   (_, _, _)
                       -> typeMismatch
                              "an expression which evaluates into a Number"
                              (humanReadableType posVal)
                          & OuroError (S.exprPos posExpr)
                          & EvalError
                          & pure

        S.Form pos allItems
            -> let wrappedEvaluator currentEnv expr' = local (const currentEnv) (evalExpr expr')
               in case determineBlockTarget allItems of
                      TargetRecord      -> compileRecord wrappedEvaluator env allItems
                      TargetList        -> compileArray  wrappedEvaluator env pos allItems
                      TargetFunctionApp -> applyFunction pos allItems


-- assertType.
--
-- Checks a value against a type, as a signature or an assertion such as <x ⊢ text> names
-- it, written at the position given, in the role it is required in: an argument, a result or
-- an assertion. The value passes on as itself, never converted.
--
-- A value holding an error anywhere, at a key or an element however deep, is that error, as a
-- value that is one is: it is not yet a value, so no type is asked or asserted of it. Read once,
-- where a check begins, never at each of its parts.
errorWithin :: L.Expr -> L.Expr
errorWithin value = case L.errorsIn value of
    err : _ -> EvalError err
    []      -> value

assertType :: Role -> SourcePos -> R.Type -> S.Expr -> EvalM L.Expr
assertType role typePos ty payload = do
    -- The value is the caller's, so it sees none of the parameters its type may name
    evaluatedVal <- errorWithin <$> local (\here -> here & L.signatureScope .~ Map.empty & L.signatureFrames .~ Nothing)
                                              (evalExpr payload)
    case evaluatedVal of
        err@(EvalError _) -> pure err
        _notError         -> local whereWritten
                                   (checkRefinement evaluator role ty typePos (S.exprPos payload) evaluatedVal)
                             >>= local outsideSignature . conserving payload ty
    where
    outsideSignature here = here & L.signatureScope .~ Map.empty & L.signatureFrames .~ Nothing

    -- An argument's type is read where its signature is written: its names are the signature's,
    -- the arguments before it, then the frames around the function and its module; the calls
    -- being made kept, as the recursion check reads them
    whereWritten here = case here ^. L.signatureFrames of
        Just written -> written & L.signatureScope .~ (here ^. L.signatureScope)
                                & L.callStack      .~ (here ^. L.callStack)
        Nothing      -> here


-- A failure on a value a conserving call gave, explained. The call is the one written in the
-- checked expression, or in the let binding it names; its callee's declared result is read
-- against the type asserted, a = Year from a against Year. Each argument a read variable
-- reaches is then asked of its parameter's type, the reading put in place: one outside is the
-- argument's fault; none, the body's. Run only on the failure path, the arguments evaluated
-- again, which evaluation being pure is safe; anything unread explains nothing.
conserving :: S.Expr -> R.Type -> L.Expr -> EvalM L.Expr
conserving payload asserted checked = case checked of
    EvalError (OuroError _ ctx) | Just _ <- R.failureIn ctx
        -> calledIn payload >>= \case
               Just (callee, args, callEnv) -> do
                   explained <- local (const callEnv) (explain callee args)
                   pure (maybe checked (`R.withConservation` checked) explained)
               Nothing -> pure checked
    _notAFailure
        -> pure checked
    where
    explain callee args = do
        env <- ask
        case declaredOf env callee of
            Just (params, result, isVariable, erase)
                | length params == length args
                , Just readings <- R.variablesRead isVariable (domainIn env) result asserted
                -> do
                   faults <- sequence [ fault readings erase parameter arg | (parameter, arg) <- zip params args ]
                   let reading = T.intercalate ", " (map R.renderType (Map.elems readings))
                   pure $ Just $ case [ what | Just what <- faults ] of
                       what : _ -> valueName callee <> " keeps what its arguments share, and " <> what <> " is not " <> reading
                       []       -> valueName callee <> " keeps what its arguments share; they are " <> reading
                                <> ", so its result should be too"
            _unexplained
                -> pure Nothing

    -- An argument a read variable reaches, asked of its parameter's type with the reading put in
    -- place: outside, what of it is at fault, an element where the variable is an element's type
    fault readings erase (name, Just ty) arg
        | any (`Map.member` readings) (R.definedNames ty)
        = do
          value <- errorWithin <$> evalExpr arg
          let required = erase (R.substitute readings ty)
          checkRefinement evaluator Asked required (S.exprPos arg) (S.exprPos arg) value <&> \case
              EvalError (OuroError _ ctx) | isOutside ctx -> Just (part ty <> writtenAs name arg)
              _inItOrBroken                               -> Nothing
    fault _ _ _ _
        = pure Nothing

    part = \case
        R.ArrayOf _  -> "an element of "
        _notAnArray  -> ""

    writtenAs name = \case
        S.Symbol _ written -> valueName written
        _computed          -> "its argument '" <> valueName name <> "'"

-- The call a checked expression is, or the one the let binding it names is, with the
-- environment its arguments are evaluated in
calledIn :: S.Expr -> EvalM (Maybe (Text, [S.Expr], Env))
calledIn = \case
    S.Form _ (S.Symbol _ callee : args@(_ : _)) -> ask <&> \env -> Just (callee, args, env)
    S.Symbol _ name                             -> do
        env <- ask
        case boundAt name env of
            Just addr -> gets (IntMap.lookup addr . (^. L.promises)) <&> \case
                Just promise | S.Form _ (S.Symbol _ callee : args@(_ : _)) <- promise ^. L.promiseExpr
                    -> Just (callee, args, promise ^. L.promiseEnv)
                _notACall
                    -> Nothing
            Nothing   -> pure Nothing
    _notACall                                   -> pure Nothing
    where
    boundAt name env = case Map.lookup name (env ^. L.localScope) of
        Just (L.Promised addr) -> Just addr
        Nothing                -> env ^. L.parentEnv >>= boundAt name

-- A callee's declared parameters and result, what a variable of them is, and how its types are
-- read at a boundary: a module's procedure, its variables the names like one that are none of
-- its parameters; or a built-in, every such name one, erased once the readings are in place
declaredOf :: Env -> Text -> Maybe ([(Text, Maybe R.Type)], R.Type, Text -> Bool, R.Type -> R.Type)
declaredOf env callee = case findFunction callee env of
    Just (_, M.SomeFunction (M.Function M.ProcedureKind _ _ _ params (Just (_, result)) _))
        -> let names = map S.paramName params
           in Just ( [ (S.paramName p, snd <$> S.paramType p) | p <- params ], result
                   , \v -> R.isTypeVariable v && v `notElem` names, id )
    _notAProcedure
        -> case Map.lookup callee builtinSignatures <|> Map.lookup (T.takeWhileEnd (/= '/') callee) builtinSignatures of
               Just signature -> Just ( [ (n, Just t) | (n, t) <- signatureParams signature ], signatureResult signature
                                      , R.isTypeVariable, R.eraseVariables )
               Nothing        -> Nothing

-- A refinement's domain, given its arguments, where the call is: for reading a variable
-- through a refinement's signature
domainIn :: Env -> Text -> [R.Type] -> Maybe R.Type
domainIn env name given = case findFunction name env of
    Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ _ (S.Param _ (Just (_, ty)) _ : arguments) _ _))
        -> R.instantiate (map S.paramName arguments) ty given
    _notARefinement
        -> Nothing


-- What the checker is given of the evaluator (Refinement.Check's Evaluator): a defined
-- refinement's domain, the type it asks, if that is all its body does, and running it
evaluator :: Evaluator
evaluator = Evaluator
    { domainOf    = refinementDomain
    , askedTypeOf = refinementAskedType
    , runDefined  = runRefinement
    , runRelation = relationCalled
    , outsideSlot = argumentOutside
    , definedAt   = refinementDefined
    , boundValue  = nameBound
    }


-- A built-in relation called on its subject and the values a type gives it, for the checker:
-- the subject is already in its domain, and the values are written, so its handler is called
-- directly
relationCalled :: SourcePos -> Text -> [L.Expr] -> EvalM L.Expr
relationCalled pos name args = case Map.lookup name primitiveRegistry of
    Just handler -> runReader (handler pos args) <$> ask
    Nothing      -> pure (EvalError (OuroError pos (unknownRefinement name [])))


-- The type a refinement defined in Ouro asks of its subject, when its body is that question and
-- nothing else, <x ∈ T> of its first parameter, as Canon leaves it, where T is written, and the
-- refinement's doc; Nothing for any other body, or a name that names no refinement. A refinement
-- with no body is its domain, so it asks its subject's type: it unfolds to its signature. A type
-- naming the subject, <r ∈ r>, is no type outside the body, where nothing binds the subject: the
-- refinement is run instead.
refinementAskedType :: Text -> [R.Type] -> EvalM (Maybe (SourcePos, R.Type, Maybe Text))
refinementAskedType name given = do
    env <- ask
    case findFunction name env of
        Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ doc params@(subject : _) _ (S.Form _ [])))
            | Just (typePos, ty) <- S.paramType subject
            , Just asked <- appliedTo params given ty
            -> pure (Just (typePos, asked, doc))

        Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ doc params@(subject : _) _
                    (S.Form _ [S.Form _ [S.Symbol _ (S.asks -> True), S.Symbol _ asked, S.Asserted typePos ty (S.Hole _ "%subject")]])))
            | asked == S.paramName subject
            , asked `notElem` R.definedNames ty
            , Just askedGiven <- appliedTo params given ty
            -> pure (Just (typePos, askedGiven, doc))

        _otherwise
            -> pure Nothing


-- The type a refinement defined in Ouro declares its subject with, its first parameter's, and
-- where it is written; Nothing for a subject declared without one, or a name that names no
-- refinement, which running it reports. A refinement with no body has none apart from the type
-- it asks, its domain, which is checked as the refinement itself, in the role it is required in.
refinementDomain :: Text -> [R.Type] -> EvalM (Maybe (SourcePos, R.Type))
refinementDomain name given = do
    env <- ask
    case findFunction name env of
        Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ _ _ _ (S.Form _ [])))
            -> pure Nothing

        Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ _ params@(subject : _) _ _))
            -> pure $ do
                   (typePos, ty) <- S.paramType subject
                   (,) typePos <$> appliedTo params given ty

        _otherwise
            -> pure Nothing


-- A type written in a refinement's parameters, with the arguments it is given put in place by
-- the names its parameters after the subject have; Nothing given more or fewer than it takes
appliedTo :: [S.Param] -> [R.Type] -> R.Type -> Maybe R.Type
appliedTo params given ty = R.instantiate (map S.paramName (drop 1 params)) ty given


-- Whether a name names a refinement defined in Ouro, where a type is checked
refinementDefined :: Text -> EvalM Bool
refinementDefined name = do
    env <- ask
    pure $ case findFunction name env of
        Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ _ _ _ _)) -> True
        _notARefinement                                                   -> False


-- What a name is bound to where a type is checked: in an argument's type, a parameter before
-- it, and never a name of the caller's; otherwise a frame's binding, outward, forced, or a
-- constant of the module, its value, as (size n) and (gt cutoff) read it. A refinement's name,
-- or any function's but a constant's, is bound to nothing here: a type names it.
nameBound :: SourcePos -> Text -> EvalM (Maybe L.Expr)
nameBound pos name = do
    env <- ask
    case inSignature env <|> inFrames env of
        Just addr
            -> Just <$> force evalExpr pos addr

        Nothing
            -> case (findFunction name env, M.splitQualified name) of
                   (Just (_, M.SomeFunction (M.Function M.ProcedureKind _ _ _ [] _ _)), _)
                       -> Just <$> evalExpr (S.Symbol pos name)
                   -- A name an import gives, people/titled: its value as the import gives it, a
                   -- refinement asked where it is defined
                   (Nothing, Just _)
                       -> Just <$> evalExpr (S.Symbol pos name)
                   _notAConstant
                       -> pure Nothing
    where
    inSignature env = case Map.lookup name (env ^. L.signatureScope) of
        Just (L.Promised addr) -> Just addr
        Nothing                -> Nothing

    inFrames env = case Map.lookup name (env ^. L.localScope) of
        Just (L.Promised addr) -> Just addr
        Nothing                -> env ^. L.parentEnv >>= inFrames


-- Runs a refinement defined in Ouro, titled, on a value, for the checker: its answer, true or
-- false, with its doc. It is found by the frames around the assertion, as a function is, but
-- never among their bindings, since nothing bound by a let or a parameter is a refinement. An
-- error inside the refinement is given back as the error. It is called where its assertion is
-- written, as the analysis found the call, so a refinement asserting itself on a part of its
-- value is accepted. The analysis reports a name that names no refinement, so the errors here
-- are not reached from a compile.
--
-- Given arguments, (vector number 3), each is bound as its parameter, a refinement argument as
-- the type given and a data argument as its singleton's value, and checked against its type as
-- any argument is. Every parameter's type has them put in place first: a parameter's type is
-- checked where the call is written, which never binds the refinement's own names.
runRefinement :: SourcePos -> Text -> [R.Type] -> L.Expr -> EvalM (Either L.Expr (Bool, Maybe Text))
runRefinement typePos name given v = do
    env <- ask
    case findFunction name env of
        Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ _ params _ _))
            | length (drop 1 params) /= length given
            -> incorrectArity name (length params) (1 + length given)
               & OuroError typePos
               & EvalError
               & Left
               & pure

        -- Given itself while it is being asked, it is asked of itself again: its answer depends
        -- on itself, and the question never goes down into a value
        Just (_, M.SomeFunction (M.Function M.RefinementKind fnPos _ _ _ _ _))
            | Set.member (name, fnPos) (env ^. L.callStack)
            , givenItself (name, fnPos) v
            -> askedOfItself name
               & OuroError typePos
               & EvalError
               & Left
               & pure

        Just (fnEnv, M.SomeFunction (M.Function M.RefinementKind fnPos _ doc params result (S.Form _ bodyExprs)))
            -> do
               -- The refinement, the value and its arguments are bound under names that cannot
               -- be written in Ouro, and the refinement is called as any function is, so
               -- arity, its signature and the recursion check apply
               let arguments = [ ("%argument-" <> T.pack (show i), argumentValue parameter ty)
                               | (i, parameter, ty) <- zip3 [1 :: Int ..] (drop 1 params) given ]
                   closure   = FunctionClosure fnEnv M.Refinement (name, fnPos)
                                               (map (typeGivenIn params) params) result bodyExprs
               frame  <- allocValues (\names -> env
                                              & L.localScope       .~ names
                                              & L.functionRegistry .~ Map.empty
                                              & L.parentEnv        .~ Just env)
                                     typePos
                                     ([("%refinement", closure), ("%refinement-value", v)] <> arguments)
               answer <- local (const frame) $
                             applyFunction typePos (map (S.Symbol typePos)
                                                        ("%refinement" : "%refinement-value" : map fst arguments))
               pure $ case answer of
                   Primitive (I.Boolean held) -> Right (held, doc)
                   -- Its body is checked as a boolean, so anything else is an error
                   other                      -> Left other

        Just (_, M.SomeFunction (M.Function M.ProcedureKind _ _ _ _ _ _))
            -> notARefinement name
               & OuroError typePos
               & EvalError
               & Left
               & pure

        Just _
            -> astCorruption name "Corrupted function registry entry."
               & OuroError typePos
               & EvalError
               & Left
               & pure

        Nothing
            -> unknownRefinement name []
               & OuroError typePos
               & EvalError
               & Left
               & pure

    where
    -- A parameter whose type has the arguments put in place
    typeGivenIn params parameter =
        parameter { S.paramType = fmap (\(at, ty) -> (at, fromMaybe ty (appliedTo params given ty)))
                                       (S.paramType parameter) }


-- An argument a type gives a refinement, as the value its parameter is bound to: a refinement
-- argument the type given; a data argument its singleton's value. Anything else in a data slot
-- is a type, which its parameter's check refuses.
argumentValue :: S.Param -> R.Type -> L.Expr
argumentValue parameter ty = case (S.paramType parameter, ty) of
    (Just (_, R.Named R.RRefinement), _) -> TypeValue ty
    (_, R.Is written)                    -> R.singletonValue written
    _notAValue                           -> TypeValue ty


-- Whether a refinement is given itself: a closure of the same name and definition
givenItself :: L.FunctionId -> L.Expr -> Bool
givenItself fnId = \case
    FunctionClosure _ _ given _ _ _ -> given == fnId
    _notAFunction                   -> False

-- A refinement asked of itself by its own body: whether it holds depends on whether it holds.
-- Its body may deny it, Russell's refinement, which no answer satisfies, or affirm it, which
-- either would; neither is decided, so it is refused as a call that never goes down.
askedOfItself :: Text -> ErrorContext
askedOfItself name =
    typeMismatch "a terminating function call" "a refinement asked of itself"
    & withBlurb ( "Whether '" <> typeName name <> "' holds of '" <> typeName name <> "' is asked again by its own body, so the answer "
               <> "depends on itself. Where the body denies it, as Russell's refinement does, neither answer is "
               <> "consistent. A refinement asking its subject of itself answers for every refinement but itself." )


-- The first argument a type gives a refinement defined in Ouro outside its parameter's type, the
-- arguments put in place in it, as its error, through a step naming the argument, so that a
-- question asking the refinement is never answered false for it. Nothing when each is in its slot.
argumentOutside :: SourcePos -> Text -> [R.Type] -> EvalM (Maybe L.Expr)
argumentOutside typePos name given = do
    env <- ask
    case findFunction name env of
        Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ _ params@(_subject : arguments) _ _))
            | length arguments == length given
            -> firstOutside [ (i, parameter, ty, at, slot)
                            | (i, parameter, ty) <- zip3 [1 ..] arguments given
                            , Just (at, written) <- [S.paramType parameter]
                            , let slot = fromMaybe written (appliedTo params given written) ]

        _noArguments
            -> pure Nothing

    where
    firstOutside = \case
        []
            -> pure Nothing

        (i, parameter, ty, at, slot) : rest
            -> checkRefinement evaluator (ArgumentOf (R.Defined name) (i + 1)) slot at typePos
                                   (argumentValue parameter ty)
               >>= \case
                   err@(EvalError _) -> pure (Just (R.throughStep given' err))
                   _inItsSlot        -> firstOutside rest
            where
            given' = R.Step typePos (R.Given name (i + 1)) (R.Applied name given)


-- applyFunction.
--
-- Unpacks evaluated argument vectors and triggers platform-native executors.
-- Operates entirely within the evaluator monad (EvalM).
applyFunction :: SourcePos -> [S.Expr] -> EvalM L.Expr
applyFunction pos exprs =
    case exprs of
        (operatorExpr : argumentExprs)
            -> do
               -- A name at the head is the function itself, never a constant's value, so
               -- (c) calls a function of no parameters rather than its result
               resolvedOp   <- case operatorExpr of
                                   S.Symbol namePos name -> ask >>= lookupVar evalExpr namePos name
                                   _notAName             -> evalExpr operatorExpr

               -- A constant given arguments is its value called with them: let add_one = fn n => …
               -- is the function let add_one n = … is, as in mathematics, its name standing for it
               called <- case resolvedOp of
                             FunctionClosure closureEnv _ name [] resultType bodyExprs
                                 | not (null argumentExprs)
                                 -> constant closureEnv (S.exprPos operatorExpr) name resultType bodyExprs
                             other
                                 -> pure other

               case called of
                   FunctionClosure closureEnv _ name params resultType bodyExprs
                       -> evalFunction evalExpr closureEnv pos (S.exprPos operatorExpr) name params resultType bodyExprs argumentExprs

                   PrimitiveOp name nativeFunc
                       -> do
                          evaledArgs  <- mapM evalExpr argumentExprs
                          checkedArgs <- primitiveArguments name (S.exprPos operatorExpr) argumentExprs evaledArgs
                          env         <- ask
                          -- An argument refused by the signature, or an error, is the call's
                          -- result: the built-in is never run on it
                          pure $ case [ err | err@(EvalError _) <- checkedArgs ] of
                              err : _ -> err
                              []      -> runReader (nativeFunc pos checkedArgs) env

                   err@(EvalError _) -> pure err
                   otherVal          -> let what = case operatorExpr of
                                                       S.Symbol _ name -> "'" <> name <> "'"
                                                       _notAName       -> "This expression"
                                            -- A binding named after a special form shadows it, so the call is of the binding
                                            shadowedForm = case operatorExpr of
                                                S.Symbol _ name
                                                    | name `elem` specialForms
                                                    -> "\n\n'" <> name <> "' is also a special form, which a binding of the same name shadows, as in Scheme, "
                                                    <> "so (" <> name <> " ...) here calls the binding. Perhaps rename the binding to use the form."
                                                _notAForm
                                                    -> ""
                                        in typeMismatch "a function to call" (humanReadableType otherVal)
                                           & withBlurb ( what <> " is " <> humanReadableType otherVal <> ", not a function, so it cannot be called."
                                                      <> "\n\nFunctions and values share one namespace: a value with the same name as a function shadows it."
                                                      <> shadowedForm
                                                       )
                                           & OuroError pos
                                           & EvalError
                                           & pure

        [] -> unbalancedDelimiter "an active form operator symbol" "Empty Brackets"
              & withBlurb ( "Empty structural framing brackets are invalid executable values in Ouro. "
                         <> "An execution group must contain at least a primary invocation symbol or operator key."
                          )
              & OuroError pos
              & EvalError
              & pure


evaluateGuards
    :: (S.Expr -> EvalM L.Expr)
    -> Env
    -> SourcePos
    -> L.Expr
    -> Int
    -> [S.Expr]
    -> EvalM L.Expr
evaluateGuards eval env pos target attempts0 branches0 = walk [] attempts0 branches0
    where
    walk facts attempts branches =
     case branches of
        [] -> inexhaustiveCase "Case statement fell through" attempts
              & withBlurb (inexhaustiveCaseBlurb attempts)
              & OuroError pos
              & EvalError
              & pure

        -- Deconstruct the next branch form
        (S.Form _ [pattern, body] : rest)
            -> do
               let next answered = walk answered (attempts + 1) rest

               -- Catch the otherwise reserved keyword
               case pattern of
                   S.Symbol _ "otherwise" -> eval body

                   -- A branch asking a type of the target, ((∈ <_label ↦ ?l>) l), (person …): in
                   -- it takes the branch, the parts its binders name bound around its body;
                   -- outside it tries the next. What the earlier heads answered may decide it
                   -- without asking: false skips it, true takes it, unless it has binders to bind
                   S.Form _ [S.Symbol _ "%when", S.Form _ [S.Symbol _ (S.asks -> True), _subject, S.Asserted typePos ty (S.Hole _ "%subject")]]
                        -> case decided facts ty of
                               Just False -> next facts
                               Just True | null (R.binderNames ty) -> eval body
                               _undecided -> checkRefinement evaluator Asked ty typePos typePos target >>= \case
                                   EvalError (OuroError _ ctx) | isOutside ctx -> next ((ty, False) : facts)
                                   err@(EvalError _) -> pure err
                                   _inIt             -> boundAround (S.exprPos pattern) (R.bindersOf ty target) body

                   -- A condition, written by the desugarer from (when cond) or a guard: true
                   -- takes the branch, false tries the next, and anything else is an error
                   S.Form _ [S.Symbol _ "%when", cond]
                        -> eval cond >>= \case
                               Primitive (I.Boolean True)  -> eval body
                               Primitive (I.Boolean False) -> next facts
                               err@(EvalError _)           -> pure err
                               other                       -> refinementMismatch "boolean" (refinementOf other)
                                                              & withBlurb "A case condition answers true or false: ((when cond) result), or a comparison such as ((< 10) result)."
                                                              & OuroError (S.exprPos cond)
                                                              & EvalError
                                                              & pure

                   -- Destructuring: a record form, or a form containing '?' holes
                   _ | S.isPatternForm pattern
                       -> do
                          matchRes <- matchPattern eval pattern target
                          case matchRes of
                              Left  err              -> pure $ EvalError err
                              Right (Left _mismatch) -> next facts
                              Right (Right bindings) -> boundAround (S.exprPos pattern) bindings body

                   -- If just a literal is passed in we can default to eq
                   S.Literal lpos _
                       -> do
                          literal <- eval pattern
                          case literalMatch env lpos target literal of
                              err@(EvalError _)          -> pure err
                              Primitive (I.Boolean True) -> eval body
                              _nextCase                  -> next facts


                   invalidPattern
                       -> inexhaustiveCase "Guard condition operator missing from internal builtin registry." attempts
                          & OuroError (S.exprPos invalidPattern)
                          & EvalError
                          & pure

        (_malformed : _)
            -> malformedCaseBranch
               & OuroError pos
               & EvalError
               & pure

    -- Whether what the earlier heads answered decides a head without asking it: in A, and A
    -- within it, true; in A, and A meeting it in nothing, false; not in A, and it within A,
    -- false. Refinements are pure and the target does not change, so an answer once given
    -- holds; only true and false are kept, never an error.
    decided facts ty = listToMaybe (mapMaybe (fromFact ty) facts)

    fromFact ty (a, held) = case held of
        True  | R.within known a ty                    -> Just True
              | R.holdsNothing known (R.Inter a ty)    -> Just False
        False | R.within known ty a                    -> Just False
        _undecided                                     -> Nothing

    -- What the lattice knows here: the built-ins, values written checked as values are, and the
    -- domain each refinement in scope declares
    known = R.builtInsOnly
        { R.singletonIn    = R.singletonInBuiltIn
        , R.declaredDomain = domainOf'
        }

    domainOf' name given = case findFunction name env of
        Just (_, M.SomeFunction (M.Function M.RefinementKind _ _ _ params@(subject : _) _ _))
            -> S.paramType subject >>= appliedTo params given . snd
        _notARefinement
            -> Nothing

    -- A branch's body, with the names its pattern's holes or its refinement's binders give
    -- bound, as already-evaluated promises, in a new frame around it
    boundAround at bindings body = do
        scope <- ask
        frame <- allocValues (\names -> scope
                                        & L.localScope       .~ names
                                        & L.functionRegistry .~ Map.empty
                                        & L.parentEnv        .~ Just scope)
                             at
                             bindings
        local (const frame) (eval body)


-- The function a name defines, unqualified, and the frame it is defined in: found in the
-- frames around the evaluation, as lookupFunction finds one, but never among their
-- bindings
findFunction :: Text -> Env -> Maybe (Env, M.SomeFunction)
findFunction name env =
    case Map.lookup name (env ^. L.functionRegistry) of
        Just fn -> Just (env, fn)
        Nothing -> env ^. L.parentEnv >>= findFunction name


-- A literal branch compares the target with its literal, as eq compares them. It is part of
-- case's meaning, so it calls eq's implementation itself, never the eq a prelude puts in scope
literalMatch :: Env -> SourcePos -> L.Expr -> L.Expr -> L.Expr
literalMatch env pos target literal = runReader (handleEquality pos [target, literal]) env


-- One step of a path: a key into a Record, or an index into an Array
data PathStep
    = Key   Text
    | Index Int


-- validatePath.
--
-- Checks that every path component after the 'get' target is a bare symbol or a whole
-- number, and returns the steps with their positions. A colon-prefixed attribute, a
-- fraction, a hole or any other form is rejected with a hint. A hole reaches here as the
-- name the placeholders pass gave it, which cannot be written: '%1' for '?', and '?k' for '?k'.
validatePath :: [S.Expr] -> Either OuroError [(PathStep, SourcePos)]
validatePath = traverse $ \case
    S.Symbol holePos k
        | isHoleName k
        -> holeInPath holePos

    S.Asserted holePos _ (S.Symbol _ k)
        | isHoleName k
        -> holeInPath holePos

    S.Symbol keyPos k
        -> Right (Key k, keyPos)

    S.Literal indexPos (S.Num n)
        | n == fromIntegral (floor n :: Int)
        -> Right (Index (floor n), indexPos)

        | otherwise
        -> targetMismatch "a whole number to index an Array with" (T.pack (show n))
           & withBlurb "An index in a path counts the elements of an Array: (get r part 0) is the first part."
           & OuroError indexPos
           & Left

    S.Form aPos (S.Symbol _ "%attr" : S.Literal _ (S.Str rawAttr) : _)
        -> targetMismatch "a lookup Symbol path component" (":" <> rawAttr)
           & withBlurb ( "The 'get' path operator expects bare lookup symbols (e.g., properties) "
                      <> "to walk into the value's records. You provided a colon-prefixed attribute identifier.\n\n"
                      <> "Perhaps remove the leading colon operator from '" <> ":" <> rawAttr <> "' to "
                      <> "transition the token from a property key to an active navigation handle."
                       )
           & OuroError aPos
           & Left

    badNode
        -> targetMismatch "a lookup Symbol property identifier" "a structural node form"
           & withBlurb ( "Path navigation parameters following the target node must evaluate "
                      <> "strictly to atomic path components. Compound S-Expression trees, properties, "
                      <> "and loose primitive values cannot be read as horizontal layout lookup slots."
                       )
           & OuroError (S.exprPos badNode)
           & Left

    where
    isHoleName k = any (`T.isPrefixOf` k) ["%", "?"]

    -- Paths are written, so a hole cannot stand for a step: that would make a key or an
    -- index computed, which Ouro never allows
    holeInPath pos =
        lexicalError "A path is written: a hole cannot stand for a key or an index."
        & withBlurb ( "A hole can stand for the target: (get ? 0) is a function that takes the first element. "
                   <> "Keys and indexes are always written, so a path never depends on the values it is given."
                    )
        & OuroError pos
        & Left


-- getPath.
--
-- Walks a path through an evaluated value: a key into a Record, an index into an Array.
-- Only a Record's attribute pairs can be reached by key, and an Array's elements by index.
getPath :: L.Expr -> [(PathStep, SourcePos)] -> L.Expr
getPath value = \case
    [] -> value

    (step, stepPos) : rest
        -> case (step, value) of
               (_, EvalError err)                -> EvalError err
               (Key key, Record pairs)           -> lookupKey key stepPos (map fst pairs) (lookup key pairs) rest
               (Key key, notARecord)             -> typeMismatch ("a Record to look up '" <> key <> "' in") (humanReadableType notARecord)
                                                    & withBlurb (keyBlurb key notARecord)
                                                    & OuroError stepPos
                                                    & EvalError
               (Index i, other)
                   | Just xs <- L.asArray other  -> case elementAt i xs of
                                                        Just x  -> getPath x rest
                                                        Nothing -> indexOutOfBounds "get" "Array" i (length xs)
                                                                   & OuroError stepPos
                                                                   & EvalError
               (Index i, notAnArray)             -> typeMismatch ("an Array to take element " <> T.pack (show i) <> " of") (humanReadableType notAnArray)
                                                    & withBlurb "An index in a path counts the elements of an Array. A Record's attribute pairs are reached by their keys."
                                                    & OuroError stepPos
                                                    & EvalError

    where
    keyBlurb key = \case
        Array _              -> arrayBlurb key
        _notAnArray         -> "Only the attribute pairs of a Record can be reached by key, and the elements of an Array by index."

    arrayBlurb key = "An Array's elements are reached by index: write one before '" <> key <> "', as in (get r part 0 " <> key <> "), "
                  <> "or read '" <> key <> "' from every element with image."

    lookupKey key keyPos available found rest =
        case found of
            Just attrValue -> getPath attrValue rest
            Nothing         -> missingPathKey key available
                               & withBlurb ("The Record has no attribute '" <> key <> "'.")
                               & OuroError keyPos
                               & EvalError


-- The value at a path, or Nothing when a record on the way has no such key or an Array no
-- such index. Anything else that stops the walk, an error or a value of the wrong kind, is
-- the value 'get' would give, so that has and get-or report it as get does.
findPath :: L.Expr -> [(PathStep, SourcePos)] -> Maybe L.Expr
findPath value = \case
    []                      -> Just value
    path@((step, _) : rest) -> case (step, value) of
        (Key key, Record pairs)          -> lookup key pairs >>= (`findPath` rest)
        (Index i, other)
            | Just xs <- L.asArray other -> elementAt i xs >>= (`findPath` rest)
        _stopped                         -> Just (getPath value path)


-- The element at an index, counting from the end when it is negative
elementAt :: Int -> [a] -> Maybe a
elementAt i xs = V.fromList xs V.!? (case i < 0 of True -> length xs + i; False -> i)


-- imageOf.
--
-- The values a path reaches, read as JSON-LD reads a property's values: an Array is its
-- elements and any other value is one value. Each key is followed from every value reached
-- so far, and a Record without the key adds nothing. A value on the way that is not a
-- Record is an error, as it is for get, and so is the first error reached. A set has no
-- positions, so an index is an error too.
imageOf :: L.Expr -> [(PathStep, SourcePos)] -> Either L.Expr [L.Expr]
imageOf root = foldM step (valuesOf root)
    where
    step reached = \case
        (Key key, keyPos)  -> concat <$> traverse (follow key keyPos) reached
        (Index _, indexPos) -> typeMismatch "a key to follow" "an index"
                               & withBlurb "image reads a path as a set of values, and a set has no positions. To take one element, use get: (get r part 0)."
                               & OuroError indexPos
                               & EvalError
                               & Left

    follow key keyPos = \case
        err@(EvalError _)    -> Left err
        Record pairs         -> Right (maybe [] valuesOf (lookup key pairs))
        notARecord           -> typeMismatch ("a Record to follow '" <> key <> "' from") (humanReadableType notARecord)
                                & withBlurb ( "image follows keys through Records, and through the elements of an Array. "
                                           <> "A value on the way that is neither has no attribute pairs to follow, "
                                           <> "and an Array inside an Array is not one of a property's values."
                                            )
                                & OuroError keyPos
                                & EvalError
                                & Left

    valuesOf value = fromMaybe [value] (L.asArray value)


-- A value map, exists, forall, omits and filter can call on each element
callable :: L.Expr -> Bool
callable = \case
    FunctionClosure {} -> True
    PrimitiveOp {}     -> True
    _notAFunction      -> False


-- A built-in's arguments, each checked against its parameter's type as an Ouro function's
-- typed arguments are, the caller blamed and the built-in named; one outside its type is the
-- failure, which the built-in passes on as it does any error. With the wrong number of them
-- they go unchecked, for the built-in to report the arity, as do those of a built-in Ouro
-- cannot write, which has no signature. A built-in's signature is the compiler's, so its names
-- are read nowhere in the program: none is bound, a relation is the built-in one, and a type
-- variable, (array (∩ data a)), is a variable whatever the program names a, erased as it is
-- checked, value at the boundary, so a failure says (array data).
primitiveArguments :: Text -> SourcePos -> [S.Expr] -> [L.Expr] -> EvalM [L.Expr]
primitiveArguments name at argumentExprs values =
    case Map.lookup name builtinSignatures of
        Just signature
            | length (signatureParams signature) == length values
            -- A value holding an error is that error, as a function's argument is (see 'errorWithin'),
            -- never a type failure in its place
            -> sequence [ checkRefinement builtInSide (ArgumentOf (R.Primitive name) i) (R.eraseVariables ty) at
                                          (S.exprPos argumentExpr) (errorWithin value)
                        | (i, (_, ty), argumentExpr, value) <- zip4 [1 ..] (signatureParams signature) argumentExprs values ]

        _unchecked
            -> pure values
    where
    builtInSide = evaluator { boundValue = \_ _ -> pure Nothing, definedAt = \_ -> pure False }


-- Calls a function on one element of an Array, for map, exists, forall, omits and filter. The call
-- is an ordinary one, made in a frame that binds the function and the element to names
-- that cannot be written in Ouro, so arity, signatures and the recursion check apply as
-- they do anywhere else. An element has no position of its own, so it is reported at the
-- Array.
callOnElement :: SourcePos -> S.Expr -> S.Expr -> L.Expr -> L.Expr -> EvalM L.Expr
callOnElement pos fnExpr arrExpr f element = do
    env   <- ask
    frame <- allocValues (\names -> env
                                  & L.localScope       .~ names
                                  & L.functionRegistry .~ Map.empty
                                  & L.parentEnv        .~ Just env)
                         pos
                         [("%map-fn", f), ("%map-element", element)]
    local (const frame) $
        applyFunction pos [S.Symbol (S.exprPos fnExpr) "%map-fn", S.Symbol (S.exprPos arrExpr) "%map-element"]


-- The answer of one call of exists', forall's, omits' or filter's function: a Boolean, or the
-- value to stop with, an error reported at the Array
predicateVerdict :: Text -> SourcePos -> L.Expr -> Either L.Expr Bool
predicateVerdict form arrPos = \case
    Primitive (I.Boolean b) -> Right b
    err@(EvalError _)       -> Left err
    other                   -> refinementMismatch "boolean" (refinementOf other)
                               & withBlurb (form <> "'s function must answer true or false for each element.")
                               & OuroError arrPos
                               & EvalError
                               & Left


-- exists, forall and omits: stop at the first element whose answer is the deciding one
decideOn :: Bool -> (L.Expr -> EvalM (Either L.Expr Bool)) -> [L.Expr] -> EvalM L.Expr
decideOn deciding answer = \case
    []             -> pure (Primitive (I.Boolean (not deciding)))
    element : rest -> answer element >>= \case
                          Left stop                -> pure stop
                          Right b | b == deciding  -> pure (Primitive (I.Boolean deciding))
                                  | otherwise      -> decideOn deciding answer rest


-- omits: the answer exists gives, the other way round. An error it stopped at is kept as
-- it is.
negateAnswer :: L.Expr -> L.Expr
negateAnswer = \case
    Primitive (I.Boolean b) -> Primitive (I.Boolean (not b))
    stop                    -> stop


-- filter: the elements whose answer is true, in order
keepWhere :: (L.Expr -> EvalM (Either L.Expr Bool)) -> [L.Expr] -> EvalM L.Expr
keepWhere answer = go []
    where
    go kept = \case
        []             -> pure (Array (reverse kept))
        element : rest -> answer element >>= \case
                              Left stop   -> pure stop
                              Right True  -> go (element : kept) rest
                              Right False -> go kept rest


predicateUsage :: Text -> Text
predicateUsage form =
    form <> " calls a function that answers true or false on each element of an Array: "
    <> form <> " xs f, e.g. " <> form <> " [1 2 3] (fn x => x > 1)."

-- all and any, the n-ary and and or, over one Array of Booleans
connectiveUsage :: Text -> Text
connectiveUsage form =
    form <> " [a | b | c] is true when " <> (case form of { "all" -> "every condition is"; _any -> "one condition is" })
    <> "; written in place, it stops at the one that decides, as and and or do."

foldUsage :: Text
foldUsage = "fold calls a function on the running value and each element in turn: fold [1 2 3] 0 (+) is 6."


-- One call of fold's function, on the running value and an element, made as callOnElement
-- makes map's: in a frame that binds them to names that cannot be written in Ouro
callOnPair :: SourcePos -> S.Expr -> S.Expr -> S.Expr -> L.Expr -> L.Expr -> L.Expr -> EvalM L.Expr
callOnPair pos fnExpr initExpr arrExpr f running element = do
    env   <- ask
    frame <- allocValues (\names -> env
                                  & L.localScope       .~ names
                                  & L.functionRegistry .~ Map.empty
                                  & L.parentEnv        .~ Just env)
                         pos
                         [("%fold-fn", f), ("%fold-running", running), ("%fold-element", element)]
    local (const frame) $
        applyFunction pos [ S.Symbol (S.exprPos fnExpr) "%fold-fn"
                          , S.Symbol (S.exprPos initExpr) "%fold-running"
                          , S.Symbol (S.exprPos arrExpr) "%fold-element" ]
