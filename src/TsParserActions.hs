module TsParserActions where

-- *******************
-- *                 *
-- * project imports *
-- *                 *
-- *******************
-- NOTE: `Ast` is imported qualified on purpose. With `-Wall -Werror` (see
-- dhscanner.cabal), `-Wname-shadowing` is fatal, so an unqualified
-- `import Ast` would leak every record-field accessor from dhscanner.ast
-- (`callee`, `args`, `filename`, `location`, `stmtBlockContent`, ...) into
-- scope as a bare identifier. A helper parameter or `let`/`where` binding
-- that happens to share one of those names would then fail the build. By
-- importing qualified, the only way to name an Ast field is `Ast.<field>`,
-- which means local bindings can use any short names freely.
import qualified Ast
import Location
import qualified Token
import qualified Common

-- *******************
-- *                 *
-- * general imports *
-- *                 *
-- *******************
import Data.Maybe ( fromMaybe, catMaybes, mapMaybe, maybeToList, isNothing )
-- `foldl'` was moved from Data.List into Prelude in base-4.20 (GHC 9.10+),
-- so under GHC 9.14.1 the explicit import is flagged by -Wunused-imports
-- and, since the parsers service also runs with -Werror, it fails the
-- build. Dropped from the import list here; the reference elsewhere in
-- this module resolves to the Prelude re-export with identical semantics.
import Data.List ( map, stripPrefix, isPrefixOf, find, reverse )
import qualified System.FilePath.Posix
import qualified Data.Map

-- ********
-- *      *
-- * root *
-- *      *
-- ********
root :: [Ast.Stmt] -> Ast.Root
root rootStmts = Ast.Root {
    Ast.filename = "",
    Ast.stmts = instrumentedNativeTypes ++ rootStmts
}

-- ***********
-- *         *
-- * stmt if *
-- *         *
-- ***********
stmtIf :: Location -> Ast.Exp -> [Ast.Stmt] -> Maybe [Ast.Stmt] -> Ast.Stmt
stmtIf loc cond body elsePart = Ast.StmtIf $ Ast.StmtIfContent {
    Ast.stmtIfCond = cond,
    Ast.stmtIfBody = body,
    Ast.stmtElseBody = fromMaybe [] elsePart,
    Ast.stmtIfLocation = loc
}

-- ************
-- *          *
-- * stmt try *
-- *          *
-- ************
stmtTry :: Location -> [Ast.Stmt] -> [Ast.Stmt] -> Ast.Stmt
stmtTry loc tryBody catchBody = Ast.StmtTry $ Ast.StmtTryContent {
    Ast.stmtTryPart = tryBody,
    Ast.stmtCatchPart = catchBody,
    Ast.stmtTryLocation = loc
}

-- ************
-- *          *
-- * exp call *
-- *          *
-- ************
expCall :: Location -> Ast.Exp -> [Ast.Exp] -> Ast.Exp
expCall loc funcExp callArgs = Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = funcExp,
    Ast.args = callArgs,
    Ast.expCallLocation = loc
}

-- *****************
-- *               *
-- * stmt function *
-- *               *
-- *****************
stmtFunc :: Location -> Token.Named -> [Ast.Param] -> Maybe [Ast.Stmt] -> Ast.Stmt
stmtFunc loc fname params body = Ast.StmtFunc $ Ast.StmtFuncContent {
    Ast.stmtFuncReturnType = Just (varify (Token.Named "any" loc)),
    Ast.stmtFuncName = Token.FuncName fname,
    Ast.stmtFuncParams = params,
    Ast.stmtFuncBody = ensureCallableBodyEndsWithReturn loc (fromMaybe [] body),
    Ast.stmtFuncAnnotations = [],
    Ast.stmtFuncLocation = loc
}

-- ********************
-- *                  *
-- * parameter chunk *
-- *                  *
-- ********************
-- Lowering for the trivial Parameter(Identifier ..., type_hint?, default?)
-- shape used by `parameterChunk_1` in TsParser.y. Returns a singleton
-- [Ast.Param] so the surrounding `parameters` rule can `concat` per-slot
-- lists from a comma-separated `parameterChunk` sequence.
--
-- The doubly-wrapped `Maybe (Maybe Token.Named)` reflects the grammar
-- exactly: outer `Maybe` is `optional(type_hint)`, inner `Maybe` is
-- `type`'s own `Maybe Token.Named` (most type alternatives carry no name
-- and return `Nothing`). Only `Just (Just t)` has a usable nominal type.
parameterChunk1 :: Token.Named -> Maybe (Maybe Token.Named) -> [Ast.Param]
parameterChunk1 name maybeTypeHint = [Ast.Param {
    Ast.paramName = Token.ParamName name,
    Ast.paramNominalType = case maybeTypeHint of { Just (Just t) -> Just (varify t); _ -> Nothing },
    Ast.paramSerialIdx = 156,
    Ast.paramAnnotations = []
}]

-- | `@Body() dto: T` : the parameter's decorators are its annotations
-- ( with whether it is a parameter property : `private` / `protected` /
-- `readonly` / `public` reach the grammar as a keyword modifier, see
-- the front )
parameterChunk1'' :: Maybe [Maybe Ast.Exp] -> Token.Named -> Maybe (Maybe Token.Named) -> (Bool, [Ast.Param])
parameterChunk1'' mods name maybeTypeHint = (isProperty, [ p { Ast.paramAnnotations = decorators mods } | p <- parameterChunk1 name maybeTypeHint ])
    where isProperty = any isNothing (fromMaybe [] mods)

-- ***************
-- *             *
-- * stmt decvar *
-- *             *
-- ***************
varify :: Token.Named -> Ast.Var
varify = Ast.VarSimple . Ast.VarSimpleContent . Token.VarName

-- Lifts varify all the way to Ast.Exp. Use this whenever a rule needs a
-- bare-name expression -- e.g. an instrumented callee like
-- `<dhscanner-instrumentation>[kv]` (see `instrumentationCall`) -- instead
-- of repeating the four-layer wrapper inline.
expvarify :: Token.Named -> Ast.Exp
expvarify = Ast.ExpVar . Ast.ExpVarContent . varify

assignify :: [Ast.Var] -> Ast.Exp -> [Ast.Stmt]
assignify vars e = Data.List.map (\v -> Ast.StmtAssign (Ast.StmtAssignContent v e)) vars

normalizeVardec :: Token.VarName -> Ast.Exp -> Ast.Stmt
normalizeVardec v (Ast.ExpLambda lambda) = Ast.StmtFunc $ Ast.StmtFuncContent {
    Ast.stmtFuncReturnType = Just (varify (Token.Named "any" (Token.getVarNameLocation v))),
    Ast.stmtFuncName = Token.FuncName (Token.getVarNameToken v),
    Ast.stmtFuncParams = Ast.expLambdaParams lambda,
    Ast.stmtFuncBody = Ast.expLambdaBody lambda,
    Ast.stmtFuncAnnotations = [],
    Ast.stmtFuncLocation = Ast.expLambdaLocation lambda
}
normalizeVardec v initValue = Ast.StmtVardec $ Ast.StmtVardecContent {
    Ast.stmtVardecName = v,
    Ast.stmtVardecNominalType = Just (varify (Token.Named "any" (Token.getVarNameLocation v))),
    Ast.stmtVardecInitValue = Just initValue,
    Ast.stmtVardecLocation = Token.getVarNameLocation v
}

-- Consolidated `stmtDecvar` — the init expression is now optional
-- (`optional(decvarInit)` in the grammar), so the grammar's two old
-- alternatives are a single production. Dispatch internally:
--   single-name LHS + init  -> normalizeVardec (Ast.StmtFunc if init is a
--                              lambda, otherwise Ast.StmtVardec)
--   single-name LHS, no init -> Ast.StmtVardec with init=Nothing
--   multi-name LHS  + init   -> Ast.StmtBlock of per-name Ast.StmtAssigns
--   multi-name LHS, no init  -> empty Ast.StmtBlock (the names are declared
--                               at the destructure level but we have no
--                               initializer to thread into them)
stmtDecvar :: Location -> [Ast.Var] -> Maybe Ast.Exp -> Ast.Stmt
stmtDecvar _   [Ast.VarSimple (Ast.VarSimpleContent v)] (Just initExp) = normalizeVardec v initExp
stmtDecvar loc vars                                     (Just initExp) = Ast.StmtBlock $ Ast.StmtBlockContent (assignify vars initExp) loc
stmtDecvar _   [Ast.VarSimple (Ast.VarSimpleContent v)] Nothing        = Ast.StmtVardec $ Ast.StmtVardecContent {
    Ast.stmtVardecName = v,
    Ast.stmtVardecNominalType = Just (varify (Token.Named "any" (Token.getVarNameLocation v))),
    Ast.stmtVardecInitValue = Nothing,
    Ast.stmtVardecLocation = Token.getVarNameLocation v
}
stmtDecvar loc _                                        Nothing        = Ast.StmtBlock $ Ast.StmtBlockContent {
    Ast.stmtBlockContent = [],
    Ast.stmtBlockLocation = loc
}

-- Aggregate lowering for comma-separated VariableDeclaration items inside a
-- single VariableDeclarationList. Preserves prior single-declaration shape
-- and produces an Ast.StmtBlock for multiple declarations.
stmtDecvarList :: Location -> [([Ast.Var], Maybe Ast.Exp)] -> Ast.Stmt
stmtDecvarList loc us = case us of
    [u] -> buildStmtFromUnit loc u
    _   -> Ast.StmtBlock $ Ast.StmtBlockContent {
        Ast.stmtBlockContent = flattenStmts (mapUnits loc us),
        Ast.stmtBlockLocation = loc
    }

buildStmtFromUnit :: Location -> ([Ast.Var], Maybe Ast.Exp) -> Ast.Stmt
buildStmtFromUnit loc unit = case unit of
    (vars, maybeInit) -> stmtDecvar loc vars maybeInit

mapUnits :: Location -> [([Ast.Var], Maybe Ast.Exp)] -> [Ast.Stmt]
mapUnits loc us = Data.List.map (buildStmtFromUnit loc) us

toListFromStmt :: Ast.Stmt -> [Ast.Stmt]
toListFromStmt s = case s of
    Ast.StmtBlock b -> Ast.stmtBlockContent b
    _               -> [s]

flattenStmts :: [Ast.Stmt] -> [Ast.Stmt]
flattenStmts stmtsTag = concat (Data.List.map toListFromStmt stmtsTag)

-- *************
-- *           *
-- * exp binop *
-- *           *
-- *************
--
-- Three smart-constructor variants delegate to a shared record-build
-- helper ( `mkExpBinop` ) so the operator field is the only difference
-- between them. `expBinop` keeps the legacy `Ast.PLUS` hardcode as the
-- catch-all for every non-equality binary operator ; the two new
-- variants ( `expBinopEq` / `expBinopNeq` ) are dispatched from
-- `TsParser.y::expBinop`'s dedicated equality-token alternatives and
-- preserve the equality / inequality distinction in the AST.
--
-- Strict-vs-loose polarity ( `==` vs `===` , `!=` vs `!==` ) is
-- deliberately NOT preserved -- `dhscanner.ast` only carries `Ast.EQ`
-- / `Ast.NEQ`. Downstream consumers that ever need the distinction
-- can leaf-add strict-flavoured constructors to `Ast.Operator` and
-- route them here without disturbing existing callers.
expBinop :: Location -> Ast.Exp -> Ast.Exp -> Ast.Exp
expBinop = mkExpBinop Ast.PLUS

expBinopEq :: Location -> Ast.Exp -> Ast.Exp -> Ast.Exp
expBinopEq = mkExpBinop Ast.EQ

expBinopNeq :: Location -> Ast.Exp -> Ast.Exp -> Ast.Exp
expBinopNeq = mkExpBinop Ast.NEQ

mkExpBinop :: Ast.Operator -> Location -> Ast.Exp -> Ast.Exp -> Ast.Exp
mkExpBinop op loc left right = Ast.ExpBinop $ Ast.ExpBinopContent {
    Ast.expBinopLeft = left,
    Ast.expBinopRight = right,
    Ast.expBinopOperator = op,
    Ast.expBinopLocation = loc
}

-- ************
-- *          *
-- * exp bool *
-- *          *
-- ************
expBool :: Bool -> Location -> Ast.Exp
expBool value loc = Ast.ExpBool $ Ast.ExpBoolContent $ Token.ConstBool {
    Token.constBoolValue = value,
    Token.constBoolLocation = loc
}

-- ***************
-- *             *
-- * stmt return *
-- *             *
-- ***************
stmtReturn :: Location -> Maybe Ast.Exp -> Ast.Stmt
stmtReturn loc value = Ast.StmtReturn $ Ast.StmtReturnContent {
    Ast.stmtReturnValue = value,
    Ast.stmtReturnLocation = loc
}

-- *****************************************
-- *                                       *
-- * ensure callable body ends with return *
-- *                                       *
-- *****************************************
-- Callable bodies that don't already end with an explicit `StmtReturn`
-- get a synthetic `return null` appended so downstream analyses can
-- rely on the "body ends with StmtReturn" postcondition uniformly.
--
-- Because this insertion is invisible in the source, it can inflate
-- source-level stmt counters ( in particular the
-- `kb_callable_source_body_length/2` fact emitted by kbgen ) by one.
-- To keep FULL PROVENANCE we prepend a sentinel marker call --
-- `<dhscanner-instrumentation>[fallthrough_return_null]()` -- right
-- before the synthetic return, so downstream consumers can detect
-- ( and subtract ) parser-inserted trailers when they need source
-- fidelity, without losing the "body ends with StmtReturn" invariant
-- that shape recognizers already depend on.
--
-- Concretely, every callable that would previously have received one
-- extra stmt now receives two ( marker + return ), and the marker is
-- discoverable via the same `<dhscanner-instrumentation>[<tag>]`
-- convention as `dictify` / `kv` / `throw` / `ternary_*` / `fstring`
-- / `typeof` / `jsx`.
ensureCallableBodyEndsWithReturn :: Location -> [Ast.Stmt] -> [Ast.Stmt]
ensureCallableBodyEndsWithReturn loc body = ensureCallableBodyEndsWithReturn' loc body (lastStmt body)

ensureCallableBodyEndsWithReturn' :: Location -> [Ast.Stmt] -> Maybe Ast.Stmt -> [Ast.Stmt]
ensureCallableBodyEndsWithReturn' _   body (Just (Ast.StmtReturn _)) = body
ensureCallableBodyEndsWithReturn' loc body _ = body ++ [fallthroughReturnNullMarker loc, returnNull loc]

returnNull :: Location -> Ast.Stmt
returnNull loc = stmtReturn loc (Just (expNull loc))

-- Sentinel emitted immediately before every synthetic `return null` that
-- `ensureCallableBodyEndsWithReturn'` inserts. Rendered as a call whose
-- callee is `<dhscanner-instrumentation>[fallthrough_return_null]` -- the
-- same convention every other parser-inserted marker uses ( `dictify`,
-- `kv`, `throw`, `ternary_*`, `fstring`, `typeof`, `jsx`, ...), so the
-- marker is discoverable from any layer that already understands the
-- `<dhscanner-instrumentation>[<tag>]` naming scheme ( codegen, kbgen,
-- queryengine's utils.pl , SARIF post-processing, ... ).
--
-- Zero args on purpose : the marker's meaning is entirely carried by its
-- callee name -- no operand information is needed to identify the
-- following stmt as a parser-inserted trailer.
fallthroughReturnNullMarker :: Location -> Ast.Stmt
fallthroughReturnNullMarker loc = Ast.StmtExp (instrumentationCall "fallthrough_return_null" loc [])

lastStmt :: [Ast.Stmt] -> Maybe Ast.Stmt
lastStmt = foldl' (const Just) Nothing

-- **************
-- *            *
-- * stmt throw *
-- *            *
-- **************
stmtThrow :: Location -> Ast.Exp -> Ast.Stmt
stmtThrow loc thrownExp = Ast.StmtExp $ instrumentationCall "throw" loc [thrownExp]

-- **************
-- *            *
-- * stmt break *
-- *            *
-- **************
stmtBreak :: Location -> Ast.Stmt
stmtBreak loc = Ast.StmtBreak $ Ast.StmtBreakContent { Ast.stmtBreakLocation = loc }

-- ***************
-- *             *
-- * stmt continue *
-- *             *
-- ***************
stmtContinue :: Location -> Ast.Stmt
stmtContinue loc = Ast.StmtContinue $ Ast.StmtContinueContent { Ast.stmtContinueLocation = loc }

-- **************
-- *            *
-- * stmt while *
-- *            *
-- **************
stmtWhile :: Location -> Ast.Exp -> [Ast.Stmt] -> Ast.Stmt
stmtWhile loc cond body = Ast.StmtWhile $ Ast.StmtWhileContent {
    Ast.stmtWhileCond = cond,
    Ast.stmtWhileBody = body,
    Ast.stmtWhileLocation = loc
}

-- | `for ( const x of xs ) body` / `for ( const k in o ) body` : a loop on
-- `xs` whose body first binds its variables to `xs` itself ( an element is
-- the collection, field insensitive like every other read )
stmtForEach :: Location -> [Ast.Var] -> Ast.Exp -> [Ast.Stmt] -> Ast.Stmt
stmtForEach loc vars iterable body = stmtWhile loc iterable (assignify vars iterable ++ body)

-- **************
-- *            *
-- * stmt class *
-- *            *
-- **************
stmtClass :: Token.Named -> Maybe [Maybe Token.Named] -> [Maybe Ast.Stmt] -> Ast.Stmt
stmtClass name maybeSupers bodyStmts = Ast.StmtClass $ Ast.StmtClassContent {
    Ast.stmtClassName = Token.ClassName name,
    Ast.stmtClassSupers = collectSupers maybeSupers,
    Ast.stmtClassDataMembers = Ast.DataMembers Data.Map.empty,
    Ast.stmtClassMethods = stmtsToMethods bodyStmts
}

-- | a class with its modifiers ( `@Controller( .. )` ) : the decorators
-- become the hosting class annotations of every method, like java
-- and every method is hosted by the class ( its name and supers ), like
-- java. The fields come from property declarations and from constructor
-- parameter properties ( see 'stmtConstructor'' ).
stmtClass' :: Maybe [Maybe Ast.Exp] -> Token.Named -> Maybe [Maybe Token.Named] -> [Ast.Stmt] -> Ast.Stmt
stmtClass' mods name maybeSupers bodyStmts = case stmtClass name maybeSupers (Data.List.map Just bodyStmts) of
    Ast.StmtClass c -> Ast.StmtClass c {
        Ast.stmtClassDataMembers = Ast.DataMembers (Data.Map.fromList [ (Ast.dataMemberName d, d) | d <- fields ]),
        Ast.stmtClassMethods = Ast.Methods (Data.Map.map (hosted c) (Ast.actualMethods (Ast.stmtClassMethods c)))
    }
    other -> other
    where
        fields = [ dataMember v | Ast.StmtVardec v <- bodyStmts ]
        hosted c m = m {
            Ast.hostingClassName = Ast.stmtClassName c,
            Ast.hostingClassSupers = Ast.stmtClassSupers c,
            Ast.hostingClassAnnotations = decorators mods
        }

-- | a class field, from its declaration ( see 'stmtProperty' )
dataMember :: Ast.StmtVardecContent -> Ast.DataMember
dataMember v = Ast.DataMember {
    Ast.dataMemberName = Token.MemberName (Token.getVarNameToken (Ast.stmtVardecName v)),
    Ast.dataMemberNominalType = Ast.stmtVardecNominalType v,
    Ast.dataMemberInitValue = Ast.stmtVardecInitValue v,
    Ast.dataMemberAnnotations = []
}

-- | `x: T = v` in a class body : a declaration of the field `x` ( 'stmtClass''
-- collects it ), typed by its type hint or its initial value
stmtProperty :: Token.Named -> Maybe (Maybe Token.Named) -> Maybe Ast.Exp -> Ast.Stmt
stmtProperty name maybeTypeHint initValue = Ast.StmtVardec $ Ast.StmtVardecContent {
    Ast.stmtVardecName = Token.VarName name,
    Ast.stmtVardecNominalType = case maybeTypeHint of { Just (Just t) -> Just (varify t); _ -> Nothing },
    Ast.stmtVardecInitValue = initValue,
    Ast.stmtVardecLocation = Token.location name
}

-- | a constructor, and a field declaration for each of its parameter
-- properties ( `constructor( private svc: Svc )` declares the field `svc` )
stmtConstructor' :: Location -> [ (Bool, [Ast.Param]) ] -> Maybe [Ast.Stmt] -> [Ast.Stmt]
stmtConstructor' loc chunks maybeBody = maybeToList (stmtConstructor loc (concatMap snd chunks) maybeBody) ++ fields
    where
        fields = [ parameterProperty p | (True, ps) <- chunks, p <- ps ]
        parameterProperty p = Ast.StmtVardec $ Ast.StmtVardecContent {
            Ast.stmtVardecName = Token.VarName (Token.getParamNameToken (Ast.paramName p)),
            Ast.stmtVardecNominalType = Ast.paramNominalType p,
            Ast.stmtVardecInitValue = Nothing,
            Ast.stmtVardecLocation = Token.location (Token.getParamNameToken (Ast.paramName p))
        }

-- | `@Param() { id, name }: Dto` : each name the pattern binds is a param,
-- with the parameter's decorators ( nestjs reads the decorated object's
-- fields, so the bound names are the user inputs )
bindingPatternParams :: Maybe [Maybe Ast.Exp] -> [Ast.Var] -> [Ast.Param]
bindingPatternParams mods vars = [ p { Ast.paramAnnotations = decorators mods } | v <- vars, name <- boundName v, p <- parameterChunk1 name Nothing ]

boundName :: Ast.Var -> [Token.Named]
boundName (Ast.VarSimple (Ast.VarSimpleContent v)) = [ Token.getVarNameToken v ]
boundName _ = []

-- | an assignment to an expression : `(query as any) = v` assigns the
-- variable inside ; any other target ( `[a, b] = [b, a]` ) keeps both
-- sides as `<dhscanner-instrumentation>[assign]( target, value )`
assignTo :: Location -> Ast.Exp -> Ast.Exp -> Ast.Stmt
assignTo _ (Ast.ExpVar (Ast.ExpVarContent v)) value = stmtAssign v value
assignTo loc target value = Ast.StmtExp (instrumentationCall "assign" loc [target, value])

-- | the decorators of a modifiers list ( `public`, `static`, `default` carry none )
decorators :: Maybe [Maybe Ast.Exp] -> [Ast.Exp]
decorators = catMaybes . fromMaybe []

-- | `@Post( '/x' )` is a call ; a bare `@Exclude` is a call without args,
-- so codegen lowers both like a java annotation
decorator :: Location -> Ast.Exp -> Ast.Exp
decorator _ e@(Ast.ExpCall _) = e
decorator loc e = Ast.ExpCall $ Ast.ExpCallContent { Ast.callee = e, Ast.args = [], Ast.expCallLocation = loc }

stmtsToMethods :: [Maybe Ast.Stmt] -> Ast.Methods
stmtsToMethods maybeStmts = Ast.Methods $ Data.Map.fromList
    (Data.List.map methodKV (mapMaybe extractMethod (catMaybes maybeStmts)))

extractMethod :: Ast.Stmt -> Maybe Ast.StmtMethodContent
extractMethod stmt = case stmt of
    Ast.StmtMethod m -> Just m
    _                -> Nothing

methodKV :: Ast.StmtMethodContent -> (Token.MethodName, Ast.StmtMethodContent)
methodKV m = (Ast.stmtMethodName m, m)

collectSupers :: Maybe [Maybe Token.Named] -> [Token.SuperName]
collectSupers maybeTs = case maybeTs of
    Nothing -> []
    Just ts -> Data.List.map Token.SuperName (catMaybes ts)

-- ***************
-- *             *
-- * stmt method *
-- *             *
-- ***************
-- `hostingClassName` is a placeholder here -- methods are parsed bottom-up
-- so the enclosing class's name isn't known at this point. The natural
-- follow-up is for `Actions.stmtClass` to walk its body list and inject the
-- real class name into each `Ast.StmtMethod`.
stmtMethod :: Location -> Token.Named -> [Ast.Param] -> Maybe (Maybe Token.Named) -> Maybe [Ast.Stmt] -> Maybe Ast.Stmt
stmtMethod loc name params maybeReturnType maybeBody = Just $ Ast.StmtMethod $ Ast.StmtMethodContent {
    Ast.stmtMethodReturnType = methodReturnType loc maybeReturnType,
    Ast.stmtMethodName = Token.MethodName name,
    Ast.stmtMethodParams = params,
    Ast.stmtMethodBody = ensureCallableBodyEndsWithReturn loc (fromMaybe [] maybeBody),
    Ast.stmtMethodAnnotations = [],
    Ast.stmtMethodLocation = loc,
    Ast.hostingClassName = Token.ClassName (Token.Named "" loc),
    Ast.hostingClassSupers = [],
    Ast.hostingClassAnnotations = []
}

-- | a method with its modifiers : the decorators are its annotations
stmtMethod' :: Maybe [Maybe Ast.Exp] -> Location -> Token.Named -> [Ast.Param] -> Maybe (Maybe Token.Named) -> Maybe [Ast.Stmt] -> Maybe Ast.Stmt
stmtMethod' mods loc name params maybeReturnType maybeBody = case stmtMethod loc name params maybeReturnType maybeBody of
    Just (Ast.StmtMethod m) -> Just (Ast.StmtMethod m { Ast.stmtMethodAnnotations = decorators mods })
    other -> other

methodReturnType :: Location -> Maybe (Maybe Token.Named) -> Maybe Ast.Var
methodReturnType loc maybeReturnType = case maybeReturnType of
    Nothing       -> Just (varify (Token.Named "any" loc))
    Just Nothing  -> Just (varify (Token.Named "any" loc))
    Just (Just t) -> Just (varify t)

stmtConstructor :: Location -> [Ast.Param] -> Maybe [Ast.Stmt] -> Maybe Ast.Stmt
stmtConstructor loc params maybeBody = stmtMethod loc (Token.Named "constructor" loc) params Nothing maybeBody

-- *************
-- *           *
-- * stmt enum *
-- *           *
-- *************
-- A TS `enum Foo { A, B, C }` has no direct dhscanner counterpart, so we
-- model it as an `Ast.StmtClass` whose data members are the enum cases and
-- whose methods set is empty. Init values are dropped for now; can be wired
-- through `enumInitializer` later.
enumDataMember :: Token.Named -> Ast.DataMember
enumDataMember name = Ast.DataMember {
    Ast.dataMemberName = Token.MemberName name,
    Ast.dataMemberNominalType = Nothing,
    Ast.dataMemberInitValue = Nothing,
    Ast.dataMemberAnnotations = []
}

stmtEnum :: Token.Named -> [Ast.DataMember] -> Ast.Stmt
stmtEnum name members = Ast.StmtClass $ Ast.StmtClassContent {
    Ast.stmtClassName = Token.ClassName name,
    Ast.stmtClassSupers = [],
    Ast.stmtClassDataMembers = Ast.DataMembers $ Data.Map.fromList
        [ (Ast.dataMemberName m, m) | m <- members ],
    Ast.stmtClassMethods = Ast.Methods Data.Map.empty
}

-- ******************
-- *                *
-- * exp arrow func *
-- *                *
-- ******************
-- Arrow function bodies get the same fall-through normalization as
-- `stmtFunc`, `stmtMethod`, and `expFunctionExpression` : if the last
-- top-level stmt is not already an Ast.StmtReturn, append a synthetic
-- `return null` whose location coincides with the callable's header --
-- see `ensureCallableBodyEndsWithReturn`.
--
-- Note about arrow expression bodies :
--   TypeScript arrow forms come in two shapes -- block body `() => { ... }`
--   and expression body `x => x + 1`. In the current grammar
--   ( `TsParser.y::lambdaBody` ) the expression form lowers to
--   `[ Ast.StmtExp e ]` -- an unreturned side-effect statement. This
--   pre-dates the fall-through instrumentation and is a separate concern
--   ( `x => x + 1` is not semantically a side-effect ; its value IS the
--   arrow's return ). Wiring fall-through here is safe for both shapes :
--     - block body : the normal case ; guard-shaped callables now emit
--                    `kb_callable_returns_value( F, F )` for downstream
--                    shape recognisers ( see queryengine `utils.pl` ).
--     - expression body : gets a two-stmt trailer appended after the
--                    unreturned expression stmt -- first a marker
--                    `<dhscanner-instrumentation>[fallthrough_return_null]()`
--                    call ( see `fallthroughReturnNullMarker` ), then the
--                    synthetic `return null`. The marker preserves full
--                    provenance : any consumer that needs source-level
--                    stmt counts ( eg. the `kb_callable_source_body_length/2`
--                    fact backing `utils_hoc_dict_handler_unwrap` in
--                    queryengine's utils.pl ) can subtract the trailer by
--                    detecting the marker, without the parser having to
--                    special-case expression-body arrows here.
expArrowFunction :: Location -> [Ast.Param] -> [Ast.Stmt] -> Ast.Exp
expArrowFunction loc params body = Ast.ExpLambda $ Ast.ExpLambdaContent {
    Ast.expLambdaParams = params,
    Ast.expLambdaBody = ensureCallableBodyEndsWithReturn loc body,
    Ast.expLambdaLocation = loc
}

-- ******************
-- *                *
-- * exp func expr  *
-- *                *
-- ******************
expFunctionExpression :: Location -> [Ast.Param] -> [Ast.Stmt] -> Ast.Exp
expFunctionExpression loc params body = Ast.ExpLambda $ Ast.ExpLambdaContent {
    Ast.expLambdaParams = params,
    Ast.expLambdaBody = ensureCallableBodyEndsWithReturn loc body,
    Ast.expLambdaLocation = loc
}

-- ***************
-- *             *
-- * stmt assign *
-- *             *
-- ***************
stmtAssign :: Ast.Var -> Ast.Exp -> Ast.Stmt
stmtAssign lhs rhs = Ast.StmtAssign $ Ast.StmtAssignContent {
    Ast.stmtAssignLhs = lhs,
    Ast.stmtAssignRhs = rhs
}

-- ************
-- *          *
-- * exp null *
-- *          *
-- ************
expNull :: Location -> Ast.Exp
expNull loc = Ast.ExpNull $ Ast.ExpNullContent {
    Ast.expNullValue = Token.ConstNull {
        Token.constNullLocation = loc
    }
}

-- *************
-- *           *
-- * var field *
-- *           *
-- *************
varField :: Location -> Ast.Exp -> Token.Named -> Ast.Var
varField loc lhs name = Ast.VarField $ Ast.VarFieldContent {
    Ast.varFieldLhs = lhs,
    Ast.varFieldName = Token.FieldName name,
    Ast.varFieldLocation = loc
}

-- *****************
-- *               *
-- * var subscript *
-- *               *
-- *****************
varSubscript :: Location -> Ast.Exp -> Ast.Exp -> Ast.Var
varSubscript loc lhs idx = Ast.VarSubscript $ Ast.VarSubscriptContent {
    Ast.varSubscriptLhs = lhs,
    Ast.varSubscriptIdx = idx,
    Ast.varSubscriptLocation = loc
}

-- **********************
-- *                    *
-- * instrumentation    *
-- * (shared lowering   *
-- *  for native nodes  *
-- *  that have no 1:1  *
-- *  dhscanner shape)  *
-- *                    *
-- **********************
instrumentationCall :: String -> Location -> [Ast.Exp] -> Ast.Exp
instrumentationCall tag loc callArgs = Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = expvarify (Token.Named ("<dhscanner-instrumentation>[" ++ tag ++ "]") loc),
    Ast.args = callArgs,
    Ast.expCallLocation = loc
}

-- **************
-- *            *
-- * exp delete *
-- *            *
-- **************
expDelete :: Location -> Ast.Exp -> Ast.Exp
expDelete loc _operand = instrumentationCall "delete" loc []

-- ***********
-- *         *
-- * exp new *
-- *         *
-- ***********
expNew :: Location -> Maybe Token.Named -> Maybe [Ast.Exp] -> Ast.Exp
expNew loc maybeType maybeArgs = Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = Ast.ExpVar $ Ast.ExpVarContent $ Ast.VarSimple $ Ast.VarSimpleContent $ Token.VarName $ Token.Named {
        Token.content = case maybeType of { Just t -> Token.content t; _ -> "nondet" },
        Token.location = loc
    },
    Ast.args = fromMaybe [] maybeArgs,
    Ast.expCallLocation = loc
}

-- NewExpression with an expression/var callee (e.g., new google.auth.OAuth2(...))
expNewCalleeVar :: Location -> Ast.Var -> Maybe [Ast.Exp] -> Ast.Exp
expNewCalleeVar loc v maybeArgs = Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = Ast.ExpVar $ Ast.ExpVarContent v,
    Ast.args = fromMaybe [] maybeArgs,
    Ast.expCallLocation = loc
}

-- **************
-- *            *
-- * exp typeof *
-- *            *
-- **************
expTypeof :: Location -> Ast.Exp -> Ast.Exp
expTypeof loc _operand = instrumentationCall "typeof" loc []

-- ***************
-- *             *
-- * const str   *
-- *             *
-- ***************
-- Wrap a raw string payload (already unquoted) as an `Ast.ExpStr`. Used
-- by the template-literal productions (`templateHead` / `templateMiddle`
-- / `lastTemplateToken` / `FirstTemplateToken`) so the constant string
-- fragments of an fstring flow through the AST as first-class ExpStr
-- expressions -- the same shape as any other string literal. Consumers
-- can then discriminate constant fstring segments from dynamic ones by
-- the Exp constructor itself (ExpStr = const, everything else = dynamic)
-- without needing a side-channel tag.
constStrExp :: Location -> String -> Ast.Exp
constStrExp loc s = Ast.ExpStr $ Ast.ExpStrContent $ Token.ConstStr
    {
        Token.constStrValue = s,
        Token.constStrLocation = loc
    }

-- ***********
-- *         *
-- * fstring *
-- *         *
-- ***********
-- Lower a TypeScript template literal to a
-- `<dhscanner-instrumentation>[fstring]` call (routed through the
-- shared `instrumentationCall` helper, same convention as every other
-- instrumented Ast.ExpCall in this module) whose args interleave the
-- constant string segments (as `ExpStr`) with the interpolated
-- expressions, in source order:
--
--     `${a}foo${b}bar`
--         =>  <dhscanner-instrumentation>[fstring](
--                 ExpStr(""), a, ExpStr("foo"), b, ExpStr("bar"))
--
-- The invariant is straightforward: args at even indices (0, 2, 4, ...)
-- are the constant segments; args at odd indices (1, 3, 5, ...) are the
-- interpolated expressions. Constant segments -- including the very
-- first one, which may be `ExpStr("")` when the template starts with
-- `${...}` -- are always present so the interleaving is regular.
--
-- The list-of-lists shape for `spans` is dictated by the grammar: each
-- `template_span` returns [interpolatedExp, literalSuffixExpStr], and
-- `commalistof(template_span)` produces the outer list. `concat` flattens.
fstring :: Location -> Ast.Exp -> [[Ast.Exp]] -> Ast.Exp
fstring loc headExp spans = instrumentationCall "fstring" loc (headExp : concat spans)

-- ************************
-- *                      *
-- * exp tagged template  *
-- *                      *
-- ************************
-- Tagged template literals (`tag`...`` / ``tag<T>`...${x}...` ``) lower to
-- a direct `Ast.ExpCall` whose callee is the tag expression and whose
-- args are the (optional) interpolated template body. Treating the tag
-- as a real call target is deliberate: it lets downstream analyses track
-- `prisma.$queryRaw`, `` sql`...` ``, etc. as first-class call sites for
-- data-flow (and e.g. SQL-sink recognition). The template body itself
-- already arrives through the `fstring` production as a single
-- `<dhscanner-instrumentation>[fstring]` Ast.Exp when interpolation is
-- present, so passing it as a positional arg composes cleanly with the
-- existing fstring plumbing; the pre-cooked plain-string body (the
-- `FirstTemplateToken(STR)` variant with no interpolation) and the
-- tag-side type-argument list are intentionally dropped because they
-- add no new data-flow edges a downstream pass could consume.
expTaggedTemplate :: Location -> Ast.Var -> [Ast.Exp] -> Ast.Exp
expTaggedTemplate loc tag callArgs = Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = Ast.ExpVar $ Ast.ExpVarContent tag,
    Ast.args = callArgs,
    Ast.expCallLocation = loc
}

-- ***************
-- *             *
-- * exp ternary *
-- *             *
-- ***************
-- Lowered as a `<dhscanner-instrumentation>[ternary]` call whose three
-- args are themselves `<dhscanner-instrumentation>[ternary_cond]` /
-- `[ternary_then]` / `[ternary_else]` wrappers, one per operand. The
-- explicit per-branch tag lets a downstream consumer pattern-match
-- branches by callee name instead of by positional index -- important
-- because nested ternaries would otherwise flatten into an ambiguous
-- three-args-at-each-level tree.
expTernary :: Location -> Ast.Exp -> Ast.Exp -> Ast.Exp -> Ast.Exp
expTernary loc cond thenExp elseExp = instrumentationCall "ternary" loc [
        instrumentationCall "ternary_cond" loc [cond],
        instrumentationCall "ternary_then" loc [thenExp],
        instrumentationCall "ternary_else" loc [elseExp]
    ]

-- ************
-- *          *
-- * property *
-- *          *
-- ************
-- Object-literal `key: value` (or `[expr]: value`) assignments. Lowered as
-- a standard Ast.ExpCall instrumentation tagged `[kv]`, so the callee is
-- `<dhscanner-instrumentation>[kv]` -- same convention as every other
-- instrumented Ast.ExpCall in this module (see `instrumentationCall`).
property :: Location -> Ast.Exp -> Ast.Exp -> Ast.Exp
property loc keyExp valueExp = instrumentationCall "kv" loc [keyExp, valueExp]

shorthandProperty :: Location -> Token.Named -> Ast.Exp
shorthandProperty loc name = property loc key (expvarify name)
    where key = Ast.ExpStr $ Ast.ExpStrContent $ Token.ConstStr (Token.content name) (Token.location name)

-- *****************
-- *               *
-- * jsx selection *
-- *               *
-- *****************
chooseFirstJust :: [Maybe Ast.Exp] -> Maybe Ast.Exp
chooseFirstJust xs = case xs of
    [] -> Nothing
    (y:ys) -> case y of
        Just e  -> Just e
        Nothing -> chooseFirstJust ys

jsxChoose :: Location -> [Maybe Ast.Exp] -> Ast.Exp
jsxChoose loc maybes = case chooseFirstJust maybes of
    Just e  -> e
    Nothing -> instrumentationCall "jsx" loc []

-- ***************
-- *             *
-- * stmt import *
-- *             *
-- ***************
normalizeImportPath :: String -> String
normalizeImportPath i = case Data.List.stripPrefix "./" i of { Just p -> p; _ -> i }

resolvePathAlias :: [ Common.PathMapping ] -> String -> String
resolvePathAlias [] imported = imported
resolvePathAlias (m:rest) imported =
    case Data.List.stripPrefix (Common.path_mapping_from m) imported of
        Just suffix -> (Common.path_mapping_to m) ++ suffix
        Nothing -> resolvePathAlias rest imported

-- | the repo file a module path stands for, if any : an extensionless path
--   ( `x` -> `x.ts` , `x.tsx` , `x/index.ts` , `x/index.tsx` ), or the
--   path an esm import spells with the emitted extension ( `x.js` -> `x.ts` ,
--   `x.tsx` ; `x.jsx` -> `x.tsx` ; `x.mjs` -> `x.mts` ; nodenext / node16 )
knownFilename :: [ String ] -> String -> Maybe String
knownFilename filenames imported = Data.List.find (`elem` filenames) (candidates ++ emitted)
    where
        candidates = [ imported ++ ext | ext <- [ ".ts", ".tsx", "/index.ts", "/index.tsx" ] ]
        emitted = [ stem ++ ext | (js, exts) <- emittedExtensions, Just stem <- [ stripSuffix js imported ], ext <- exts ]

-- | the extension tsc emits, and the sources it emits it from
emittedExtensions :: [ (String, [ String ]) ]
emittedExtensions = [ (".js", [ ".ts", ".tsx" ]), (".jsx", [ ".tsx" ]), (".mjs", [ ".mts" ]), (".cjs", [ ".cts" ]) ]

stripSuffix :: String -> String -> Maybe String
stripSuffix suffix s = Data.List.reverse <$> Data.List.stripPrefix (Data.List.reverse suffix) (Data.List.reverse s)

-- | `./x` and `../x` are relative to the importing file's directory :
--   `a/b/c.ts` importing `../d/e` means `a/d/e` ( repo relative , like filenames )
relativeTo :: FilePath -> String -> String
relativeTo importer imported = System.FilePath.Posix.joinPath (collapse [] parts)
    where
        parts = System.FilePath.Posix.splitDirectories (System.FilePath.Posix.takeDirectory importer) ++ System.FilePath.Posix.splitDirectories imported
        collapse acc [] = Data.List.reverse acc
        collapse acc ("." : rest) = collapse acc rest
        collapse (a : acc) (".." : rest) | a /= ".." = collapse acc rest
        collapse acc (p : rest) = collapse (p : acc) rest

isRelativeImport :: String -> Bool
isRelativeImport i = "./" `isPrefixOf` i || "../" `isPrefixOf` i

resolveImportSource :: Common.AdditionalRepoInfo -> FilePath -> String -> Ast.ImportSource
resolveImportSource repoInfo importer imported = let
    knownFilenames = Common.filenames repoInfo
    resolved = case isRelativeImport imported of
        True -> relativeTo importer imported
        False -> resolvePathAlias (Common.path_mappings repoInfo) imported
    in case knownFilename knownFilenames resolved of
        Just f -> Ast.ImportLocal (Ast.ImportLocalFile f)
        Nothing -> Ast.ImportThirdParty (Ast.ImportThirdPartyContent (normalizeImportPath imported))

-- | One name an import clause binds : `{ x }` ( named ) or `x` ( default ).
data ImportBinding = ImportNamed Token.Named | ImportDefault Token.Named

-- | A 1st party default import is normalized to the form it stands for :
--
--     import x from './f'   ==>   import { default as x } from './f'
--
-- so the binding names the file's `default` export, whatever local name
-- the importer picked. A 3rd party default import keeps the local name
-- as its specific ( `import express from 'express'` -> `express.Router` ).
importify' :: Common.AdditionalRepoInfo -> Token.ConstStr -> ImportBinding -> Ast.Stmt
importify' repoInfo importSource binding = let
    name = case binding of { ImportDefault n -> n; ImportNamed n -> n }
    importer = Location.filename (Token.location name)
    src = resolveImportSource repoInfo importer (Token.constStrValue importSource)
    (specific, alias) = case (binding, src) of
        (ImportDefault n, Ast.ImportLocal _) -> ("default", Just (Ast.ImportAlias (Token.content n)))
        (ImportDefault n, _) -> (Token.content n, Nothing)
        (ImportNamed n, _) -> (Token.content n, Nothing)
    in Ast.StmtImport $ Ast.StmtImportContent {
        Ast.stmtImportSource = src,
        Ast.stmtImportSpecific = Just (Ast.ImportSpecific specific),
        Ast.stmtImportAlias = alias,
        Ast.stmtImportLocation = Token.location name
    }

importify :: Common.AdditionalRepoInfo -> Token.ConstStr -> [ ImportBinding ] -> [ Ast.Stmt ]
importify repoInfo = Data.List.map . (importify' repoInfo)

stmtImport :: Common.AdditionalRepoInfo -> Location -> Maybe [ImportBinding] -> Token.ConstStr -> Ast.Stmt
stmtImport repoInfo loc maybeImports importSource = Ast.StmtBlock $ Ast.StmtBlockContent {
    Ast.stmtBlockContent = importify repoInfo importSource (fromMaybe [] maybeImports),
    Ast.stmtBlockLocation = loc
}

-- **************
-- *            *
-- * stmt export*
-- *            *
-- **************
stmtExport :: Location -> Ast.Stmt
stmtExport loc = Ast.StmtBlock $ Ast.StmtBlockContent {
    Ast.stmtBlockContent = [],
    Ast.stmtBlockLocation = loc
}

-- **************
-- *            *
-- * stmt type alias *
-- *            *
-- **************
stmtTypeAlias :: Location -> Ast.Stmt
stmtTypeAlias loc = Ast.StmtBlock $ Ast.StmtBlockContent {
    Ast.stmtBlockContent = [],
    Ast.stmtBlockLocation = loc
}

-- **********************
-- *                    *
-- * instrument nodejs  *
-- * types              *
-- *                    *
-- **********************
-- Several JS/TS built-ins (Request, Response, URL, ...) are globals in
-- Node.js and modern browsers, so user code uses them (as types or as
-- constructors) with no explicit `import` statement. Downstream analysis
-- needs a stable FQN for those references, so at parse time we prepend
-- synthetic imports to every file -- the effect is as if the source began
-- with
--
--     import { Request, Response, URL } from 'nodejs'
--
-- The origin marker for these injected nodes is `syntheticLocation` (below).
instrumentNodejsRequestType :: Ast.Stmt
instrumentNodejsRequestType = Ast.StmtImport $ Ast.StmtImportContent {
    Ast.stmtImportSource = Ast.ImportThirdParty (Ast.ImportThirdPartyContent "nodejs"),
    Ast.stmtImportSpecific = Just (Ast.ImportSpecific "Request"),
    Ast.stmtImportAlias = Nothing,
    Ast.stmtImportLocation = syntheticLocation
}

instrumentNodejsResponseType :: Ast.Stmt
instrumentNodejsResponseType = Ast.StmtImport $ Ast.StmtImportContent {
    Ast.stmtImportSource = Ast.ImportThirdParty (Ast.ImportThirdPartyContent "nodejs"),
    Ast.stmtImportSpecific = Just (Ast.ImportSpecific "Response"),
    Ast.stmtImportAlias = Nothing,
    Ast.stmtImportLocation = syntheticLocation
}

-- The WHATWG `URL` constructor (`new URL(input, base?)`) is a global in
-- Node.js 10+ and in every modern browser, so TS/JS code uses it with
-- no explicit `import`. Injecting a synthetic import here pins the FQN
-- `nodejs.URL` for downstream analysis, which lets `kb_call_resolved`
-- ground every `new URL(...)` call site under a single stable name
-- (mirrors the existing Request / Response treatment). The Prolog-side
-- consumer is `utils_url_flows_to_return_value/3` in `utils.pl`.
instrumentNodejsURLType :: Ast.Stmt
instrumentNodejsURLType = Ast.StmtImport $ Ast.StmtImportContent {
    Ast.stmtImportSource = Ast.ImportThirdParty (Ast.ImportThirdPartyContent "nodejs"),
    Ast.stmtImportSpecific = Just (Ast.ImportSpecific "URL"),
    Ast.stmtImportAlias = Nothing,
    Ast.stmtImportLocation = syntheticLocation
}

-- The WHATWG `fetch` function is a global in Node.js 18+ and in every
-- modern browser, so TS/JS code uses it with no explicit `import`.
-- Injecting a synthetic import here pins the FQN `nodejs.fetch` for
-- downstream analysis, which lets `kb_call_resolved` ground every bare
-- `fetch(url, ...)` call site under a single stable name (mirrors the
-- existing Request / Response / URL treatment). The Prolog-side
-- consumer is `sinks_ssrf_nodejs_fetch/1` in
-- `predicates/sinks/ssrf/nodejs/native.pl` (the first SSRF sink wired
-- up for the OWASP-IL 2026 Slack-callback demo endpoint ; see the CI
-- step `assert GET /slack/callback reaches the SSRF fetch sink` in
-- `.github/workflows/tests.yaml` for the end-to-end regression).
--
-- Note : an explicit `import fetch from "node-fetch"` resolves to the
-- distinct FQN `node-fetch.fetch` (handled by the regular 3rd-party
-- import pipeline, no instrumentation needed). The synthetic import
-- here covers ONLY the bare-global case.
instrumentNodejsFetchFn :: Ast.Stmt
instrumentNodejsFetchFn = Ast.StmtImport $ Ast.StmtImportContent {
    Ast.stmtImportSource = Ast.ImportThirdParty (Ast.ImportThirdPartyContent "nodejs"),
    Ast.stmtImportSpecific = Just (Ast.ImportSpecific "fetch"),
    Ast.stmtImportAlias = Nothing,
    Ast.stmtImportLocation = syntheticLocation
}

instrumentedNativeTypes :: [Ast.Stmt]
instrumentedNativeTypes = [
    instrumentNodejsRequestType,
    instrumentNodejsResponseType,
    instrumentNodejsURLType,
    instrumentNodejsFetchFn
  ]

-- **********************
-- *                    *
-- * synthetic location *
-- *                    *
-- **********************
-- Real lexer-emitted locations are 1-based (see Location.hs), so line/col 0
-- is a clean "not from source" marker for parser-injected nodes -- keeps
-- them distinguishable in the KB from any real, source-anchored node.
syntheticLocation :: Location
syntheticLocation = Location {
    filename  = "",
    lineStart = 0,
    lineEnd   = 0,
    colStart  = 0,
    colEnd    = 0
}
