module Data.Ouro.Lisp.Function
( bindingWithoutValue
, callee
, checkFunctionName
, checkParams
, duplicateFunction
, functionBody
, functionDoc
, graphBody
, isFunctionKeyword
, keyInLet
, misplacedBinding
, misplacedDoc
, patternParam
, refinementParams
, refinementResult
, untypedArguments
, removedAttrForm
, removedContextForm
, removedLocalDefn
, removedNth
, requiredArgument
, requiredResult
, specialForms
, strayHole
) where

import           Data.Foldable                    (traverse_)
import           Data.Function                    ((&))
import           Data.Maybe                       (isJust, listToMaybe, mapMaybe)
import           Data.Ouro.Error.Diagnostics      (invalidFunctionName, lexicalError,
                                                   withBlurb)
import           Data.Ouro.Error.Types            (OuroError (..))
import           Data.Ouro.Lisp.Module.Types      (splitQualified)
import qualified Data.Ouro.Lisp.Surface           as S
import           Data.Ouro.ML.Spelling            (typeName, valueName)
import           Data.Ouro.Refinement.Requirement (Callee (..), Role (..))
import qualified Data.Ouro.Refinement.Type        as R
import           Data.Text                        (Text)
import qualified Data.Text                        as T
import           Text.Megaparsec                  (SourcePos)


-- Signatures.
--
-- A function's types are written in its header: ⊢ and a type between the name and the
-- parameters for the result, and a binder for a parameter:
--
--   (define/procedure node ⊢ record (<id ⊢ uri> type) (:id id :type type))
--   (fn ⊢ number (n) (* n 2))
--
-- A signature is a declaration, kept with the function, and each of its types is a
-- requirement, checked when the function is called in the role it has there: each argument
-- as that argument of the function, where the call is written, so a mismatch is reported at
-- the argument, and the result as the function's result. It checks a value just as the same
-- type would anywhere else, and converts to a URI or a Date in the same way. Nothing is
-- inferred: an untyped parameter or result is not checked.
requiredArgument :: Callee -> Int -> S.Param -> S.Expr -> S.Expr
requiredArgument owner index param arg =
    maybe arg (\(pos, ty) -> S.Required pos ty (ArgumentOf owner index) arg) (S.paramType param)

requiredResult :: Callee -> Maybe (SourcePos, R.Type) -> S.Expr -> S.Expr
requiredResult owner result body =
    maybe body (\(pos, ty) -> S.Required pos ty (ResultOf owner) body) result

-- A function as its signature's requirements name it: a fn by what it is, any other by its name
callee :: Text -> Callee
callee = \case
    "fn" -> Lambda
    name -> Defined name


-- Destructuring parameters.
--
-- A parameter can be a pattern, written as a case pattern is. It takes one argument, which
-- is matched against the pattern when the function is called, and the pattern's holes are
-- bound around the body:
--
--   (fn ((?slug ?label)) (person slug label))
--   (define/procedure label-of ((:_label ?l)) l)
--
-- The parameter itself is named by its position, '%arg1', '%arg2', ..., which cannot be
-- written in Ouro, so its argument is only reached through the holes.
patternParam :: Int -> Maybe (SourcePos, R.Type) -> S.Expr -> S.Param
patternParam index ty pattern = S.Param ("%arg" <> T.pack (show index)) ty (Just pattern)


-- checkParams.
--
-- A pattern parameter must bind something, so it is a Record pattern or holds a '?' hole.
-- Each name a function binds, as a parameter or as a hole in a parameter's pattern, is
-- bound once, and has no '/', which qualifies an imported name. Checked when a function is
-- defined.
checkParams :: SourcePos -> [S.Param] -> Either OuroError ()
checkParams pos params = do
    traverse_ checkPattern [ pattern | Just pattern <- map S.paramPattern params ]
    case filter (isJust . splitQualified) (concatMap bound params) of
        name : _ -> lexicalError ("The parameter '" <> valueName name <> "' has a '/' in it.")
                    & withBlurb "A '/' qualifies an imported name, as in base/core, so a parameter cannot have one. Perhaps use '-' instead."
                    & OuroError pos
                    & Left
        []       -> Right ()
    case repeated (concatMap bound params) of
        Just name -> lexicalError ("The parameter '" <> valueName name <> "' is bound more than once.")
                     & withBlurb "Each parameter, and each hole in a parameter's pattern, names a different value. Perhaps rename one of them."
                     & OuroError pos
                     & Left
        Nothing   -> Right ()
    case [ (tPos, name) | S.Param _ (Just (tPos, ty)) _ <- params, name <- R.strayBinders ty ] of
        (tPos, name) : _ -> lexicalError ("The binder ?" <> name <> " names no one value.")
                            & withBlurb ( "A binder names a part found where its type holds: at a maplet's key or position, "
                                       <> "<label ↦ ?l>. Under ∪ either side may be the one that holds, under (array p) every "
                                       <> "element is one, and the right of ∖ never holds, so a binder there names nothing." )
                            & OuroError tPos
                            & Left
        []               -> Right ()

    where
    checkPattern pattern
        | S.isPatternForm pattern
            = Right ()
        | otherwise
            = lexicalError "A parameter in parentheses is a pattern, but this one binds nothing."
              & withBlurb "A pattern names the parts of its argument with holes: (fn ((?a ?b)) ...) for an Array, (fn ((:key ?k)) ...) for a Record."
              & OuroError (S.exprPos pattern)
              & Left

    bound param = maybe [S.paramName param] holeNames (S.paramPattern param)
                  <> foldMap (R.binderNames . snd) (S.paramType param)

    -- The names a pattern's holes bind: '?' binds nothing, '?name' and '?..name' bind 'name'
    holeNames = \case
        S.Hole _ hole      -> [ name | let name = T.dropWhile (`elem` ['?', '.']) hole, not (T.null name) ]
        S.Form _ elems     -> concatMap holeNames elems
        S.Asserted _ _ inner -> holeNames inner
        _leaf              -> []

    repeated = go []
        where
        go seen = \case
            name : rest | name `elem` seen -> Just name
                        | otherwise        -> go (name : seen) rest
            []                             -> Nothing


-- functionBody.
--
-- A function's body is exactly one expression, written as it would be anywhere else;
-- its value is the function's result. Private values are bound around it with 'let':
--
--   (define/procedure getty () "http://vocab.getty.edu/aat/")  ; a literal
--   (define/procedure person (who) (let ($t "Person")           ; a record
--                                    (:type t :_label who)))
--
-- Checked when a function is defined, so a malformed function is reported even if it
-- is never called.
functionBody :: Text -> SourcePos -> [S.Expr] -> Either OuroError S.Expr
functionBody name pos body
    -- A ':key value' (or ':context') at the root of the body is a spliced record
    | splicedAttr : _ <- filter isSplicedAttr body
        = lexicalError ("The function '" <> name <> "' has a ':key value' attribute pair directly in its body.")
          & withBlurb ( "A function's body is one result expression, written as it would be anywhere else. "
                     <> "Perhaps wrap the record in parentheses: (define/procedure " <> name <> " (args) (:key value ...))."
                      )
          & OuroError (S.exprPos splicedAttr)
          & Left

    | returnForm : _ <- filter isReturn body
        = lexicalError "'return' is no longer needed: a function's body is its result."
          & withBlurb "Perhaps write the value directly, e.g. (define/procedure id (x) x) instead of (define/procedure id (x) (return x))."
          & OuroError (S.exprPos returnForm)
          & Left

    | defnForm : _ <- filter isLocalFunction body
        = Left (removedLocalDefn (S.exprPos defnForm))

    | otherwise
        = case body of
              [result]
                  -> Right result

              []
                  -> lexicalError ("The function '" <> valueName name <> "' has no result expression.")
                     & withBlurb "A function's body is exactly one expression: its result."
                     & OuroError pos
                     & Left

              _result : extra : _
                  -> lexicalError ("The function '" <> valueName name <> "' has more than one result expression.")
                     & withBlurb "A function returns one value. Perhaps wrap the values in parentheses to return an Array: (1 2) instead of 1 2."
                     & OuroError (S.exprPos extra)
                     & Left

    where
    isSplicedAttr = \case
                      S.Form _ (S.Symbol _ "%attr"   : _) -> True
                      S.Form _ (S.Symbol _ "context" : _) -> True
                      _notAField                          -> False

    isReturn = isHeadedBy "return"

    isLocalFunction = \case
                       S.Form _ (S.Symbol _ keyword : _) -> isFunctionKeyword keyword
                       _notAFunction                     -> False


-- functionDoc.
--
-- A function is documented with a (doc "text") among the direct elements of its body,
-- before or after its result:
--
--   (define/procedure place ⊢ record (<slug ⊢ string> <label ⊢ string>)
--     (doc "A Linked Art Place, identified under /place/.")
--     (base/core (example (+ "place/" slug)) "Place" label))
--
-- It is taken out of the body and kept with the function, and is never evaluated.
-- A function has at most one, and it holds a single string. A (doc ...) inside the
-- result is misplaced, and is reported here, when the file is parsed, so that it is
-- found even in a function that is never called.
functionDoc :: Text -> [S.Expr] -> Either OuroError (Maybe Text, [S.Expr])
functionDoc name body = do
    doc <- case filter (isHeadedBy "doc") body of
               []
                   -> Right Nothing

               [S.Form _ [_, S.Literal _ (S.Str text)]]
                   -> Right (Just text)

               [malformed]
                   -> lexicalError ("The documentation of '" <> valueName name <> "' is not a single string.")
                      & withBlurb "A function is documented with one string: (doc \"what the function does\")."
                      & OuroError (S.exprPos malformed)
                      & Left

               _first : extra : _
                   -> lexicalError ("The function '" <> valueName name <> "' is documented more than once.")
                      & withBlurb "A function has one (doc \"...\"). Perhaps join the texts into one string."
                      & OuroError (S.exprPos extra)
                      & Left

    let results = filter (not . isHeadedBy "doc") body
    case mapMaybe nestedDoc results of
        docPos : _ -> Left (misplacedDoc docPos)
        []         -> Right (doc, results)


-- The position of the first (doc ...) anywhere inside an expression. The walk is over
-- the tree as it was written, before desugaring, since where a doc may stand is a
-- question about how the code is written.
nestedDoc :: S.Expr -> Maybe SourcePos
nestedDoc = \case
    S.Form pos (S.Symbol _ "doc" : _) -> Just pos
    S.Form _ items                    -> listToMaybe (mapMaybe nestedDoc items)
    S.Asserted _ _ inner              -> nestedDoc inner
    _leaf                             -> Nothing


-- graphBody.
--
-- A graph is one expression, usually a Record: (graph name (:key value ...)).
graphBody :: Text -> SourcePos -> [S.Expr] -> Either OuroError S.Expr
graphBody name pos = \case
    [S.Form _ (S.Symbol _ "%attr" : _)]
        -> spliced
    [result]
        | Just docPos <- nestedDoc result
        -> Left (misplacedDoc docPos)
        | otherwise
        -> Right result
    []
        -> lexicalError ("The document '" <> valueName name <> "' has no expression.")
           & withBlurb "A document is one expression, usually a Record: (document name (:key value ...))."
           & OuroError pos
           & Left
    _spliced
        -> spliced
    where
    spliced = lexicalError ("The document '" <> valueName name <> "' must be one expression.")
              & withBlurb ( "Perhaps wrap its attribute pairs in parentheses: (document " <> name <> " (:key value ...)). "
                         <> "Private values are bound around it with let: (document " <> name <> " (let ($name value) (:key value ...)))."
                          )
              & OuroError pos
              & Left


-- '(attr key value)' was removed: an attribute pair is written ':key value', and a key is
-- never computed, since JSON-LD's keys are vocabulary terms
removedAttrForm :: SourcePos -> OuroError
removedAttrForm pos =
    lexicalError "The (attr key value) form has been removed."
    & withBlurb ( "An attribute pair is written :key value, as in (:_label \"Proust\"), and insert takes one the same way: "
               <> "(insert record 0 :_label \"Proust\"). A key can no longer be computed from a value."
                )
    & OuroError pos


-- '(nth index coll)' was replaced by indexes in get's path: an index is written, never
-- computed, and indexes only Arrays, since a Record's attribute pairs have no order in JSON-LD
removedNth :: SourcePos -> OuroError
removedNth pos =
    lexicalError "The (nth index array) form has been replaced by get."
    & withBlurb ( "An index is written in get's path: (get xs 0) is the first element, (get xs -1) the last, "
               <> "and (get p classified_as 0 _label) reaches through an Array. "
               <> "A Record's attribute pairs are reached by key, never by position."
                )
    & OuroError pos


-- '(context (...))' was replaced by ':context value': a record's context is an ordinary
-- value, written as JSON-LD writes it
removedContextForm :: SourcePos -> OuroError
removedContextForm pos =
    lexicalError "The (context (...)) form has been replaced by ':context value'."
    & withBlurb ( "A record's context is written as JSON-LD writes it: a remote context, (:context \"https://...\" ...); "
               <> "a local context, (:context (:@vocab \"https://...\") ...); "
               <> "or several, in order, (:context (\"https://...\" (:term \"https://...\")) ...)."
                )
    & OuroError pos


-- A (doc "...") documents a named function, so it belongs among the direct elements of
-- a definition's body: never inside its result, in a fn or in a graph
misplacedDoc :: SourcePos -> OuroError
misplacedDoc pos =
    lexicalError "'doc' belongs directly in the body of a definition."
    & withBlurb "Document a function with (doc \"...\") beside its result: (define/procedure name (args) (doc \"...\") expr)."
    & OuroError pos


-- ':' marks a key in the output, so it does not belong in a let, whose bindings are
-- never output. A private binding is written '$name value'.
keyInLet :: Text -> SourcePos -> OuroError
keyInLet name pos =
    lexicalError ("':" <> name <> "' marks a key in the output, but a let's bindings are never output.")
    & withBlurb ( "A let binds private values with '$': (let ($" <> name <> " value ...) expr). "
               <> "To output the value, write ':" <> name <> " value' in a record."
                )
    & OuroError pos


-- '$' only defines a private binding, in a let. Written anywhere else it is usually a
-- reference with a sigil it does not need, or a binding outside its let.
misplacedBinding :: Text -> SourcePos -> OuroError
misplacedBinding name pos =
    lexicalError ("'$" <> name <> "' is a private binding, which can only be written in a let.")
    & withBlurb ( "To refer to a binding, write its name without '$': " <> name <> ". "
               <> "To output a value, write ':" <> name <> " value' in a record; "
               <> "to bind one, write (let ($" <> name <> " value) expr)."
                )
    & OuroError pos


-- A '$name' in a let with no value after it
bindingWithoutValue :: Text -> SourcePos -> OuroError
bindingWithoutValue name pos =
    lexicalError ("'$" <> name <> "' has no value.")
    & withBlurb ("A let binds each name to the value written after it: (let ($" <> name <> " value ...) expr).")
    & OuroError pos


-- A definition only names a top-level function; a local function is a let-bound 'fn'
removedLocalDefn :: SourcePos -> OuroError
removedLocalDefn pos =
    lexicalError "A definition can only appear at the top level of a file."
    & withBlurb "Write a local function with fn, bound by let: (let ($name (fn (args) body)) expr)."
    & OuroError pos


-- A '?' hole is a placeholder among a call's arguments, or a value in a pattern (of a case
-- branch or a parameter). A rest hole only matches the rest of an Array or Record, so it
-- belongs in a pattern.
strayHole :: Text -> SourcePos -> OuroError
strayHole hole pos
    | T.isPrefixOf "?.." hole
        = lexicalError ("'" <> hole <> "' matches the rest of an Array or Record, so it can only be written in a pattern.")
          & withBlurb "Perhaps write it in a case branch, (case value ((?head ?..rest) rest) (otherwise ())), or a parameter, (fn ((?head ?..rest)) rest)."
          & OuroError pos
    | otherwise
        = lexicalError ("'" <> hole <> "' is a hole, which can only be written as an argument of a call or in a pattern.")
          & withBlurb "A call with holes is a function of them: (+ ? 1) is (fn (n) (+ n 1))."
          & OuroError pos


-- The keywords that define a named function, so that a local one can be reported
isFunctionKeyword :: Text -> Bool
isFunctionKeyword = (`elem` ["define/procedure", "define/refinement", "define/constant"])


-- Function names are plain symbols, in one namespace with values. A trailing '!'
-- is allowed but not required. A function can take a special form's name, and shadows the
-- form in its module, as a definition does in Scheme; but not the name of a form read by its
-- syntax before any name is bound, which it could never be called by (see 'readBySyntax').
checkFunctionName :: Text -> SourcePos -> Either OuroError ()
checkFunctionName name pos
    | Just (qualifier, unqualified) <- splitQualified name
        = lexicalError ("The function '" <> name <> "' has a '/' in its name.")
          & withBlurb ( "A '/' qualifies an imported name: " <> name <> " is '" <> unqualified <> "' from the module imported as '"
                     <> qualifier <> "'. Perhaps name the function without the '/', such as '" <> qualifier <> "-" <> unqualified <> "'."
                      )
          & OuroError pos
          & Left
    | name `elem` readBySyntax
        = invalidFunctionName name
          & withBlurb ("'" <> name <> "' is read by its syntax before any name is bound, so a function named after it could never be called by it. Perhaps choose another name.")
          & OuroError pos
          & Left
    | otherwise
        = Right ()


-- The forms read by their syntax before any name is bound: the declarations, a module's
-- definitions, a function's doc, and the forms Canon rewrites (and, or, ->, with, adjoin, thru,
-- and assert and in, whose refinement is a name in a type position), and make, whose kind is
-- one. A function may be named document, ML writing a document as let x : Document.
-- A binding of one of their names is never called by them.
readBySyntax :: [Text]
readBySyntax = ["define/procedure", "define/refinement", "define/constant", "graph", "doc", "->", "adjoin", "and", "or", "thru", "with", "assert", "in", "make"]


-- A function can be defined once in each scope
duplicateFunction :: Text -> SourcePos -> OuroError
duplicateFunction name pos =
    lexicalError ("The function '" <> valueName name <> "' is defined more than once in the same scope.")
    & withBlurb "Perhaps rename one of the definitions, or remove the one you no longer need."
    & OuroError pos


-- Forms the evaluator recognises by their head symbol, unless a binding around them has the
-- name, which shadows the form, as in Scheme (see 'Analysis.Forms.shadowsForm')
specialForms :: [Text]
specialForms = [ "->", "adjoin", "all", "and", "any", "array", "assert", "attr", "case", "define/constant", "define/procedure", "define/refinement", "doc"
               , "exists", "filter", "fn", "fold", "forall", "get", "get-or", "graph", "has", "image", "in", "inlay", "insert"
               , "let", "make", "map", "nth", "omits", "or", "replace-at", "satisfies", "thru", "when", "with" ]


isHeadedBy :: Text -> S.Expr -> Bool
isHeadedBy keyword = \case
                      S.Form _ (S.Symbol _ head' : _) -> head' == keyword
                      _otherExpr                      -> False


-- A refinement always answers true or false: its return type is boolean, and is never
-- written. One written is an error where it is.
refinementResult :: SourcePos -> Maybe (SourcePos, R.Type) -> Either OuroError (Maybe (SourcePos, R.Type))
refinementResult pos = \case
    Nothing           -> Right $ Just (pos, R.Named R.RBoolean)
    Just (typePos, _) -> lexicalError "A refinement always answers true or false, so it has no return type."
                         & withBlurb "Write (define/refinement titled (<r ⊢ record>) ...): its result is checked as boolean."
                         & OuroError typePos
                         & Left


-- A refinement's body that opens with a list of bare names, (kind): its arguments, most likely,
-- written without the types every argument has, so the parser read them as its body
untypedArguments :: Text -> SourcePos -> [Text] -> Either OuroError a
untypedArguments name pos written =
    lexicalError ("The refinement '" <> typeName name <> "' has more than one result expression.")
    & withBlurb ( "If (" <> T.unwords written <> ") are its arguments, each needs a type, written after the "
               <> "subject: (" <> T.unwords [ "<" <> a <> " ⊢ text>" | a <- written ] <> ")." )
    & OuroError pos
    & Left


-- A refinement is about one value, its subject, which it is given with a type, never a function:
-- (define/refinement titled <r ⊢ record> ...). Its arguments, written after it, are each typed,
-- data or a refinement, never a procedure, so the refinement stays first-order; and named, a
-- pattern's parts being read in the body. A parameter has no position of its own, so one without
-- a type is reported at the refinement. The parser has refused a refinement with no subject. No
-- type of its signature names its subject, which it says before the subject is given.
refinementParams :: Text -> SourcePos -> [S.Param] -> Either OuroError ()
refinementParams name pos = \case
    subject : arguments -> traverse_ (namesNoSubject (S.paramName subject)) (subject : arguments)
                           >> subjectOf subject
                           >> traverse_ argumentOf arguments
    []                  -> Right ()

    where
    -- A pattern subject's name cannot be written in Ouro, so no type names it
    namesNoSubject subject = \case
        S.Param _ (Just (typePos, ty)) _
            | subject `elem` R.definedNames ty
            -> lexicalError ( "The subject '" <> valueName subject <> "' of the refinement '" <> typeName name
                           <> "' is named in its own signature." )
               & withBlurb ( "A signature says what the subject is before it is given, so its types never name it. "
                          <> "A refinement given a refinement may ask it of itself in its body: <"
                          <> subject <> " ∈ " <> subject <> ">." )
               & OuroError typePos
               & Left
        _namesItNot
            -> Right ()

    subjectOf = \case
        S.Param _ (Just (typePos, R.Named R.RFunction)) _
            -> lexicalError "A refinement's subject cannot be function, which names procedures and refinements together."
               & withBlurb ( "Give it the kind of value it is about: refinement Titled = <r ∈ Record : …>, "
                          <> "or Procedure or Refinement." )
               & OuroError typePos
               & Left
        S.Param _ (Just _) _
            -> Right ()

        -- A pattern's name cannot be written in Ouro, so it is not named
        S.Param _ Nothing (Just _)
            -> lexicalError ("The pattern parameter of the refinement '" <> typeName name <> "' has no type.")
               & withBlurb "Type the pattern in its binder: (define/refinement pair (<(?a ?b) ⊢ array>) ...)."
               & OuroError pos
               & Left
        S.Param param Nothing Nothing
            -> lexicalError ("The parameter '" <> valueName param <> "' of the refinement '" <> typeName name <> "' has no type.")
               & withBlurb ( "Every parameter of a refinement has one, so the refinement is checked on data: "
                          <> "a binder such as <" <> param <> " ⊢ record>." )
               & OuroError pos
               & Left

    -- A procedure or any function as an argument is refused before a typed argument is accepted,
    -- both being typed; a pattern, typed or not, is refused as such
    argumentOf = \case
        S.Param _ (Just (typePos, R.Named kind)) _
            | kind `elem` [R.RFunction, R.RProcedure]
            -> lexicalError ( "An argument of the refinement '" <> typeName name <> "' is data or a refinement, never "
                           <> R.renderRefinement kind <> "." )
               & withBlurb "A refinement stays first-order: give it a value, or a refinement as <p ⊢ refinement>."
               & OuroError typePos
               & Left
        S.Param _ _ (Just _)
            -> lexicalError ("An argument of the refinement '" <> typeName name <> "' is named, never a pattern.")
               & withBlurb "Name it, and read its parts in the refinement's body."
               & OuroError pos
               & Left
        S.Param param Nothing Nothing
            -> lexicalError ("The argument '" <> valueName param <> "' of the refinement '" <> typeName name <> "' has no type.")
               & withBlurb ("Every argument of a refinement has one: a binder such as <" <> param <> " ⊢ text>.")
               & OuroError pos
               & Left
        S.Param _ (Just _) Nothing
            -> Right ()
