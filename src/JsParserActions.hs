module JsParserActions where

-- *******************
-- *                 *
-- * project imports *
-- *                 *
-- *******************
-- `Ast` is imported qualified on purpose, like in `CsParserActions.hs` :
-- with `-Wall -Werror`, an unqualified import leaks every record-field
-- accessor of dhscanner.ast into scope, and a local binding that shares
-- one of those names fails the build on `-Wname-shadowing`.
import qualified Ast
import qualified Token
import Location
import qualified Common
import qualified TsParserActions

-- *******************
-- *                 *
-- * general imports *
-- *                 *
-- *******************
import Data.Maybe ( fromMaybe )
import Data.List ( isPrefixOf, find )
import qualified Data.Set
import Text.Read ( readMaybe )

-- ******************************************************************
-- * The smart constructors behind `JsParser.y` : every NEW         *
-- * production whose action builds dhscanner AST calls exactly one *
-- * of these. The native AST is ESTree JSON in esprima's shape     *
-- * ( dhscanner.service.fronts/js ). The older productions still   *
-- * build their records inline ; they move here as they are       *
-- * touched.                                                       *
-- ******************************************************************

-- *********
-- *       *
-- * names *
-- *       *
-- *********
named :: Location -> String -> Token.Named
named loc name = Token.Named { Token.content = name, Token.location = loc }

varSimple :: Token.Named -> Ast.Var
varSimple = Ast.VarSimple . Ast.VarSimpleContent . Token.VarName

-- ***************
-- *             *
-- * expressions *
-- *             *
-- ***************
expVar :: Ast.Var -> Ast.Exp
expVar = Ast.ExpVar . Ast.ExpVarContent

expvarify :: Token.Named -> Ast.Exp
expvarify = expVar . varSimple

intFieldName :: Ast.Exp -> Token.Named
intFieldName parsedExp = case parsedExp of
    Ast.ExpInt content -> named (Token.constIntLocation (Ast.expIntValue content)) (show (Token.constIntValue (Ast.expIntValue content)))
    _ -> named (Location "<unknown>" 0 0 0 0) "<computed>"

call :: Location -> Ast.Exp -> [ Ast.Exp ] -> Ast.Exp
call loc callee callArgs = Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = callee,
    Ast.args = callArgs,
    Ast.expCallLocation = loc
}

-- | the standard instrumented call : callee `<dhscanner-instrumentation>[<tag>]`
instrumentationCall :: String -> Location -> [ Ast.Exp ] -> Ast.Exp
instrumentationCall tag loc callArgs = call loc (expvarify (named loc ("<dhscanner-instrumentation>[" ++ tag ++ "]"))) callArgs

-- **************
-- *            *
-- * statements *
-- *            *
-- **************
stmtExp :: Ast.Exp -> Ast.Stmt
stmtExp = Ast.StmtExp

stmtBlock :: Location -> [ Ast.Stmt ] -> Ast.Stmt
stmtBlock loc stmts' = Ast.StmtBlock $ Ast.StmtBlockContent {
    Ast.stmtBlockContent = stmts',
    Ast.stmtBlockLocation = loc
}

-- *********
-- *       *
-- * class *
-- *       *
-- *********
-- | a class expression ( `module.exports = class X { .. }` ) : an
-- instrumented `class` call whose single arg is a lambda over the class
-- body, so the methods stay reachable as functions.
expClass :: Location -> Ast.Stmt -> Ast.Exp
expClass loc body = instrumentationCall "class" loc [ Ast.ExpLambda $ Ast.ExpLambdaContent {
    Ast.expLambdaParams = [],
    Ast.expLambdaBody = [ body ],
    Ast.expLambdaLocation = loc
} ]

-- *********
-- *       *
-- * regex *
-- *       *
-- *********
-- | a regex literal ( `/^\\/ghost/` ) : an instrumented `regex` call on its
-- pattern, as a string
expRegex :: Location -> String -> Ast.Exp
expRegex loc pattern = instrumentationCall "regex" loc [ Ast.ExpStr $ Ast.ExpStrContent (Token.ConstStr pattern loc) ]

-- ***********************
-- *                     *
-- * break / continue    *
-- *                     *
-- ***********************
stmtBreak :: Location -> Ast.Stmt
stmtBreak loc = Ast.StmtBreak (Ast.StmtBreakContent loc)

-- | dhscanner.ast has no continue : an instrumented `continue` call
stmtContinue :: Location -> Ast.Stmt
stmtContinue loc = stmtExp (instrumentationCall "continue" loc [])

-- **********
-- *        *
-- * params *
-- *        *
-- **********
-- | a rest param ( `...args` ) : a plain param of its name
paramRest :: Token.Named -> Ast.Param
paramRest name = Ast.Param {
    Ast.paramName = Token.ParamName name,
    Ast.paramNominalType = Nothing,
    Ast.paramSerialIdx = 0,
    Ast.paramAnnotations = []
}

-- **********
-- *        *
-- * switch *
-- *        *
-- **********
-- | a case : its test ( none for `default` ) as an expression statement,
-- then its statements
switchCase :: Maybe Ast.Exp -> [ Ast.Stmt ] -> [ Ast.Stmt ]
switchCase Nothing body = body
switchCase (Just test) body = stmtExp test : body

-- | dhscanner.ast has no switch : a block of the discriminant, then every
-- case in order ( like the C# lowering )
stmtSwitch :: Location -> Ast.Exp -> [ [ Ast.Stmt ] ] -> Ast.Stmt
stmtSwitch loc discriminant cases' = stmtBlock loc (stmtExp discriminant : concat cases')

-- **********
-- *        *
-- * floats *
-- *        *
-- **********
-- | dhscanner.ast has no floats : the integral part, like the C# lowering
expFloat :: Location -> String -> Ast.Exp
expFloat loc value = Ast.ExpInt $ Ast.ExpIntContent (Token.ConstInt (truncateFloat value) loc)

truncateFloat :: String -> Int
truncateFloat value = truncate (fromMaybe 0 (readMaybe value) :: Double)

-- ***************
-- *             *
-- * assignments *
-- *             *
-- ***************
-- | `x = y` used as an expression ( `return x = y` )
expAssign :: Location -> Ast.Var -> Ast.Exp -> Ast.Exp
expAssign loc lhs rhs = Ast.ExpAssign $ Ast.ExpAssignContent {
    Ast.expAssignLhs = lhs,
    Ast.expAssignRhs = rhs,
    Ast.expAssignLocation = loc
}

objectPatternAssignLhs :: Location -> Ast.Var
objectPatternAssignLhs loc = varSimple (named loc "<object-pattern>")

metaProperty :: Location -> Token.Named -> Token.Named -> Ast.Exp
metaProperty loc metaName propertyName = instrumentationCall "metaproperty" loc [ expvarify metaName, expvarify propertyName ]

-- ***********************
-- *                     *
-- * object literal keys *
-- *                     *
-- ***********************
-- | an object literal property, like the TypeScript lowering :
--
--   * a method ( `query(frame) { .. }` ) is its lambda, its name prepended
--     as param 0 ( `lambdame'` ) , so `frame` is param 1 ;
--   * a keyed value ( `getZip: storage.getZip` , `'a-b': x` , `{ readBackup }` )
--     is `<dhscanner-instrumentation>[kv]( key, value )` , the key a string ;
--   * a computed or numeric key keeps the bare value.
objectProperty :: Location -> Maybe Token.Named -> Bool -> Ast.Exp -> Ast.Exp
objectProperty _ (Just name) True (Ast.ExpLambda lambda) = Ast.ExpLambda $ lambda {
    Ast.expLambdaParams = methodNameParam name : Ast.expLambdaParams lambda
}
objectProperty loc (Just name) _ value = instrumentationCall "kv" loc [ keyStr name, value ]
objectProperty _ Nothing _ value = value

keyStr :: Token.Named -> Ast.Exp
keyStr name = Ast.ExpStr $ Ast.ExpStrContent (Token.ConstStr (Token.content name) (Token.location name))

namedOfConstStr :: Token.ConstStr -> Token.Named
namedOfConstStr str = Token.Named { Token.content = Token.constStrValue str, Token.location = Token.constStrLocation str }

methodNameParam :: Token.Named -> Ast.Param
methodNameParam name = Ast.Param {
    Ast.paramName = Token.ParamName name,
    Ast.paramNominalType = Nothing,
    Ast.paramSerialIdx = 174,
    Ast.paramAnnotations = []
}

-- ********************
-- *                  *
-- * local requires   *
-- *                  *
-- ********************
-- | `const x = require( './f' )` / `require( '../d/f' )` : a module of the
-- repo is a 1st party import ( `Ast.ImportLocalFile` ) , so calls through
-- `x` reach the file's functions. The path is relative to the requiring
-- file ( like the TypeScript imports, `TsParserActions.relativeTo` ) and
-- names the first repo file of `f`, `f.js`, `f.cjs`, `f.mjs`, `f.ts`,
-- `f/index.js`, `f/index.ts`. Anything else stays 3rd party.
withLocalRequires :: Common.AdditionalRepoInfo -> Ast.Root -> Ast.Root
withLocalRequires repoInfo root = root {
    Ast.stmts = map (localRequire (Data.Set.fromList (Common.filenames repoInfo))) (Ast.stmts root)
}

localRequire :: Data.Set.Set String -> Ast.Stmt -> Ast.Stmt
localRequire known (Ast.StmtImport content) = Ast.StmtImport content {
    Ast.stmtImportSource = resolveRequire known (Location.filename (Ast.stmtImportLocation content)) (Ast.stmtImportSource content)
}
localRequire known (Ast.StmtBlock block) = Ast.StmtBlock block {
    Ast.stmtBlockContent = map (localRequire known) (Ast.stmtBlockContent block)
}
localRequire _ stmt = stmt

resolveRequire :: Data.Set.Set String -> FilePath -> Ast.ImportSource -> Ast.ImportSource
resolveRequire known importer (Ast.ImportThirdParty (Ast.ImportThirdPartyContent required))
    | isRelativeRequire required = case find (`Data.Set.member` known) (requireCandidates (TsParserActions.relativeTo importer required)) of
        Just file -> Ast.ImportLocal (Ast.ImportLocalFile file)
        Nothing -> Ast.ImportThirdParty (Ast.ImportThirdPartyContent required)
resolveRequire _ _ source = source

isRelativeRequire :: String -> Bool
isRelativeRequire required = "./" `isPrefixOf` required || "../" `isPrefixOf` required

requireCandidates :: String -> [ String ]
requireCandidates resolved = [ resolved ++ ext | ext <- [ "", ".js", ".cjs", ".mjs", ".ts", "/index.js", "/index.ts" ] ]

-- ******************
-- *                *
-- * module.exports *
-- *                *
-- ******************
-- | `module.exports = X` ( a statement of the module's top level ) is
-- `<dhscanner-instrumentation>[module_exports]( X )` : the value the module
-- gives a `require` of it. Nothing reads `module.exports` back, so no data
-- flow goes missing ; a rule finds the exported value by the call.
withModuleExports :: Ast.Root -> Ast.Root
withModuleExports root = root { Ast.stmts = map moduleExports (Ast.stmts root) }

moduleExports :: Ast.Stmt -> Ast.Stmt
moduleExports stmt@(Ast.StmtAssign assign) = case Ast.stmtAssignLhs assign of
    Ast.VarField field | isModuleExports field -> stmtExp (instrumentationCall "module_exports" (Ast.varFieldLocation field) [ Ast.stmtAssignRhs assign ])
    _ -> stmt
moduleExports (Ast.StmtBlock block) = Ast.StmtBlock block {
    Ast.stmtBlockContent = map moduleExports (Ast.stmtBlockContent block)
}
moduleExports stmt = stmt

isModuleExports :: Ast.VarFieldContent -> Bool
isModuleExports field = case (Ast.varFieldLhs field, Ast.varFieldName field) of
    (Ast.ExpVar (Ast.ExpVarContent (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName m)))), Token.FieldName e) ->
        Token.content m == "module" && Token.content e == "exports"
    _ -> False
