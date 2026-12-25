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

-- *******************
-- *                 *
-- * general imports *
-- *                 *
-- *******************
import Data.Maybe ( fromMaybe )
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
-- | the value of an object literal property. A method ( `query(frame) { .. }` )
-- keeps its name as param 0 of its lambda, like the TypeScript lowering
-- ( `lambdame'` ), so `frame` is param 1 and a rule can tell `query` from
-- `permissions`. Other values are kept as they are.
objectProperty :: Maybe Token.Named -> Bool -> Ast.Exp -> Ast.Exp
objectProperty (Just name) True (Ast.ExpLambda lambda) = Ast.ExpLambda $ lambda {
    Ast.expLambdaParams = methodNameParam name : Ast.expLambdaParams lambda
}
objectProperty _ _ value = value

methodNameParam :: Token.Named -> Ast.Param
methodNameParam name = Ast.Param {
    Ast.paramName = Token.ParamName name,
    Ast.paramNominalType = Nothing,
    Ast.paramSerialIdx = 174,
    Ast.paramAnnotations = []
}
