{
{-# OPTIONS -Werror=missing-fields #-}

module GoParser( parseProgram ) where

-- *******************
-- *                 *
-- * project imports *
-- *                 *
-- *******************
import Ast
import GoLexer
import Location
import qualified Token
import qualified Common

-- *******************
-- *                 *
-- * general imports *
-- *                 *
-- *******************
import Data.Maybe
import Data.Either
import Data.List ( map, isInfixOf, isPrefixOf )
import Data.Char ( isDigit )
import Data.List.Split ( splitOn )
import Data.Map ( toList, fromList, empty, Map, filter, union )

}

-- ***********************
-- *                     *
-- * API function: parse *
-- *                     *
-- ***********************
%name parse

-- *************
-- *           *
-- * tokentype *
-- *           *
-- *************
%tokentype { AlexTokenTag }

-- *********
-- *       *
-- * monad *
-- *       *
-- *********
%monad { Alex }

-- *********
-- *       *
-- * lexer *
-- *       *
-- *********
%lexer { lexwrap } { AlexTokenTag TokenEOF _ _ }

-- ***************************************************
-- * Call this function when an error is encountered *
-- ***************************************************
%error { parseError }

-- no shift/reduce or reduce/reduce conflicts, ever
%expect 0

%token 

-- ***************
-- *             *
-- * parentheses *
-- *             *
-- ***************

'(' { AlexTokenTag AlexRawToken_LPAREN _ _ }
')' { AlexTokenTag AlexRawToken_RPAREN _ _ }
'[' { AlexTokenTag AlexRawToken_LBRACK _ _ }
']' { AlexTokenTag AlexRawToken_RBRACK _ _ }
'{' { AlexTokenTag AlexRawToken_LBRACE _ _ }
'}' { AlexTokenTag AlexRawToken_RBRACE _ _ }

-- ***************
-- *             *
-- * punctuation *
-- *             *
-- ***************

':' { AlexTokenTag AlexRawToken_COLON _ _ }
',' { AlexTokenTag AlexRawToken_COMMA _ _ }
'.' { AlexTokenTag AlexRawToken_DOT   _ _ }
'=' { AlexTokenTag AlexRawToken_EQ    _ _ }

-- *************
-- *           *
-- * operators *
-- *           *
-- *************

'-'  { AlexTokenTag AlexRawToken_MINUS _ _ }
'*'  { AlexTokenTag AlexRawToken_TIMES _ _ }
OTHER_OP { AlexTokenTag AlexRawToken_OTHER_OP _ _ }
'+'  { AlexTokenTag AlexRawToken_OP_PLUS _ _ }
'@'  { AlexTokenTag AlexRawToken_AT _ _ }
'&'  { AlexTokenTag AlexRawToken_ampersand _ _ }
':=' { AlexTokenTag AlexRawToken_OP_ASSIGN _ _ }
'!=' { AlexTokenTag AlexRawToken_OP_NEQ _ _ }
'!'  { AlexTokenTag AlexRawToken_OP_BANG _ _ }
'&&' { AlexTokenTag AlexRawToken_OP_AND _ _ }
'++' { AlexTokenTag AlexRawToken_OP_PLUSPLUS _ _ }
'||' { AlexTokenTag AlexRawToken_OP_OR _ _ }
'|'  { AlexTokenTag AlexRawToken_OP_BITWISE_OR _ _ }
'>=' { AlexTokenTag AlexRawToken_OP_GEQ _ _ }
'<=' { AlexTokenTag AlexRawToken_OP_LEQ _ _ }
'==' { AlexTokenTag AlexRawToken_OP_EQEQ _ _ }
'>' { AlexTokenTag AlexRawToken_OP_GT _ _ }
'<-' { AlexTokenTag AlexRawToken_OP_LARROW _ _ }
'+=' { AlexTokenTag AlexRawToken_OP_PLUSEQ _ _ }

-- ************
-- *          *
-- * keywords *
-- *          *
-- ************

'*ast.File' { AlexTokenTag AlexRawToken_astFile _ _ }
'Doc' { AlexTokenTag AlexRawToken_Doc _ _ }
'nil' { AlexTokenTag AlexRawToken_nil _ _ }
'Package' { AlexTokenTag AlexRawToken_Package _ _ }
'Name' { AlexTokenTag AlexRawToken_Name _ _ }
'*ast.Ident' { AlexTokenTag AlexRawToken_astIdent _ _ }
'NamePos' { AlexTokenTag AlexRawToken_NamePos _ _ }
'Obj' { AlexTokenTag AlexRawToken_Obj _ _ }
'Decls' { AlexTokenTag AlexRawToken_Decls _ _ }
'ast.Decl' { AlexTokenTag AlexRawToken_astDecl _ _ }
'*ast.GenDecl' { AlexTokenTag AlexRawToken_astGenDecl _ _ }
'TokPos' { AlexTokenTag AlexRawToken_TokPos _ _ }
'Tok' { AlexTokenTag AlexRawToken_Tok _ _ }
'Lparen' { AlexTokenTag AlexRawToken_Lparen _ _ }
'Specs' { AlexTokenTag AlexRawToken_Specs _ _ }
'ast.Spec' { AlexTokenTag AlexRawToken_astSpec _ _ }
'len' { AlexTokenTag AlexRawToken_len _ _ }
'import' { AlexTokenTag AlexRawToken_import _ _ }
'*ast.ImportSpec' { AlexTokenTag AlexRawToken_astImportSpec _ _ }
'*ast.BasicLit' { AlexTokenTag AlexRawToken_astBasicLit _ _ }
'ValuePos' { AlexTokenTag AlexRawToken_ValuePos _ _ }
'Kind' { AlexTokenTag AlexRawToken_Kind _ _ }
'Value' { AlexTokenTag AlexRawToken_Value _ _ }
'Path' { AlexTokenTag AlexRawToken_Path _ _ }
'Comment' { AlexTokenTag AlexRawToken_Comment _ _ }
'EndPos' { AlexTokenTag AlexRawToken_EndPos _ _ }
'STRING' { AlexTokenTag AlexRawToken_STRING _ _ }
'Rparen' { AlexTokenTag AlexRawToken_Rparen _ _ }
'var' { AlexTokenTag AlexRawToken_var _ _ }
'Names' { AlexTokenTag AlexRawToken_Names _ _ }
'Values' { AlexTokenTag AlexRawToken_Values _ _ }
'ast.Expr' { AlexTokenTag AlexRawToken_astExpr _ _ }
'*ast.ValueSpec' { AlexTokenTag AlexRawToken_astValueSpec _ _ }
'Types' { AlexTokenTag AlexRawToken_Types _ _ }
'Type' { AlexTokenTag AlexRawToken_Type _ _ }
'Decl' { AlexTokenTag AlexRawToken_Decl _ _ }
'Data' { AlexTokenTag AlexRawToken_Data _ _ }
'obj' { AlexTokenTag AlexRawToken_obj _ _ }
'*ast.Object' { AlexTokenTag AlexRawToken_astObject _ _ }
'*ast.CallExpr' { AlexTokenTag AlexRawToken_astCallExpr _ _ }
'Fun' { AlexTokenTag AlexRawToken_Fun _ _ }
'Args' { AlexTokenTag AlexRawToken_Args _ _ }
'Ellipsis' { AlexTokenTag AlexRawToken_Ellipsis _ _ }
'*ast.IndexExpr' { AlexTokenTag AlexRawToken_astIndexExpr _ _ }
'X' { AlexTokenTag AlexRawToken_X _ _ }
'Lbrack' { AlexTokenTag AlexRawToken_Lbrack _ _ }
'Rbrack' { AlexTokenTag AlexRawToken_Rbrack _ _ }
'Index' { AlexTokenTag AlexRawToken_Index _ _ }
'*ast.SelectorExpr' { AlexTokenTag AlexRawToken_astSelectorExpr _ _ }
'Sel' { AlexTokenTag AlexRawToken_Sel _ _ }
'Y' { AlexTokenTag AlexRawToken_Y _ _ }
'Op' { AlexTokenTag AlexRawToken_Op _ _ }
'OpPos' { AlexTokenTag AlexRawToken_OpPos _ _ }
'*ast.BinaryExpr' { AlexTokenTag AlexRawToken_astBinaryExpr _ _ }
'INT' { AlexTokenTag AlexRawToken_KW_INT _ _ }
'type' { AlexTokenTag AlexRawToken_type _ _ }
'*ast.Field' { AlexTokenTag AlexRawToken_astField _ _ }
'Tag' { AlexTokenTag AlexRawToken_Tag _ _ }
'*ast.FieldList' { AlexTokenTag AlexRawToken_astFieldList _ _ }
'Opening' { AlexTokenTag AlexRawToken_Opening _ _ }
'List' { AlexTokenTag AlexRawToken_List _ _ }
'Closing' { AlexTokenTag AlexRawToken_Closing _ _ }
'*ast.StructType' { AlexTokenTag AlexRawToken_astStructType _ _ }
'Struct' { AlexTokenTag AlexRawToken_Struct _ _ }
'Fields' { AlexTokenTag AlexRawToken_Fields _ _ }
'Incomplete' { AlexTokenTag AlexRawToken_Incomplete _ _ }
'false' { AlexTokenTag AlexRawToken_false _ _ }
'*ast.TypeSpec' { AlexTokenTag AlexRawToken_astTypeSpec _ _ }
'TypeParams' { AlexTokenTag AlexRawToken_TypeParams _ _ }
'Assign' { AlexTokenTag AlexRawToken_Assign _ _ }
'*ast.FuncType' { AlexTokenTag AlexRawToken_astFuncType _ _ }
'Func' { AlexTokenTag AlexRawToken_Func _ _ }
'Params' { AlexTokenTag AlexRawToken_Params _ _ }
'Results' { AlexTokenTag AlexRawToken_Results _ _ }
'*ast.BlockStmt' { AlexTokenTag AlexRawToken_astBlockStmt _ _ }
'Lbrace' { AlexTokenTag AlexRawToken_Lbrace _ _ }
'Rbrace' { AlexTokenTag AlexRawToken_Rbrace _ _ }
'*ast.FuncDecl' { AlexTokenTag AlexRawToken_astFuncDecl _ _ }
'Recv' { AlexTokenTag AlexRawToken_Recv _ _ }
'Body' { AlexTokenTag AlexRawToken_Body _ _ }
'func' { AlexTokenTag AlexRawToken_func _ _ }
'Star' { AlexTokenTag AlexRawToken_Star _ _ }
'*ast.StarExpr' { AlexTokenTag AlexRawToken_astStarExpr _ _ }
'ast.Stmt' { AlexTokenTag AlexRawToken_astStmt _ _ }
'*ast.DeclStmt' { AlexTokenTag AlexRawToken_astDeclStmt _ _ }
'If' { AlexTokenTag AlexRawToken_If _ _ }
'Init' { AlexTokenTag AlexRawToken_Init _ _ }
'Cond' { AlexTokenTag AlexRawToken_Cond _ _ }
'Else' { AlexTokenTag AlexRawToken_Else _ _ }
'*ast.IfStmt' { AlexTokenTag AlexRawToken_astIfStmt _ _ }
'Lhs' { AlexTokenTag AlexRawToken_Lhs _ _ }
'Rhs' { AlexTokenTag AlexRawToken_Rhs _ _ }
'*ast.AssignStmt' { AlexTokenTag AlexRawToken_astAssignStmt _ _ }
'*ast.UnaryExpr' { AlexTokenTag AlexRawToken_astUnaryExpr _ _ }
'*ast.ExprStmt' { AlexTokenTag AlexRawToken_astExprStmt _ _ }
'*ast.ReturnStmt' { AlexTokenTag AlexRawToken_astReturnStmt _ _ }
'Return' { AlexTokenTag AlexRawToken_Return _ _ }
'Key' { AlexTokenTag AlexRawToken_Key _ _ }
'Colon' { AlexTokenTag AlexRawToken_Colon _ _ }
'Elts' { AlexTokenTag AlexRawToken_Elts _ _ }
'*ast.KeyValueExpr' { AlexTokenTag AlexRawToken_astKeyValueExpr _ _ }
'*ast.CompositeLit' { AlexTokenTag AlexRawToken_astCompositeLit _ _ }
'*ast.TypeAssertExpr' { AlexTokenTag AlexRawToken_astTypeAssertExpr _ _ }
'FileStart' { AlexTokenTag AlexRawToken_FileStart _ _ }
'FileEnd' { AlexTokenTag AlexRawToken_FileEnd _ _ }
'Scope' { AlexTokenTag AlexRawToken_Scope _ _ }
'Imports' { AlexTokenTag AlexRawToken_Imports _ _ }
'Unresolved' { AlexTokenTag AlexRawToken_Unresolved _ _ }
'Comments' { AlexTokenTag AlexRawToken_Comments _ _ }
'Outer' { AlexTokenTag AlexRawToken_Outer _ _ }
'Objects' { AlexTokenTag AlexRawToken_Objects _ _ }
'map' { AlexTokenTag AlexRawToken_map _ _ }
'string' { AlexTokenTag AlexRawToken_string _ _ }
'*ast.Scope' { AlexTokenTag AlexRawToken_astScope _ _ }
'Low' { AlexTokenTag AlexRawToken_Low _ _ }
'High' { AlexTokenTag AlexRawToken_High _ _ }
'*ast.SliceExpr' { AlexTokenTag AlexRawToken_astSliceExpr _ _ }
'Max' { AlexTokenTag AlexRawToken_Max _ _ }
'Slice3' { AlexTokenTag AlexRawToken_Slice3 _ _ }
'Elt' { AlexTokenTag AlexRawToken_Elt _ _ }
'Len' { AlexTokenTag AlexRawToken_Len _ _ }
'*ast.ArrayType' { AlexTokenTag AlexRawToken_astArrayType _ _ }
'*ast.ParenExpr' { AlexTokenTag AlexRawToken_astParenExpr _ _ }
'*ast.InterfaceType' { AlexTokenTag AlexRawToken_astInterfaceType _ _ }
'Interface' { AlexTokenTag AlexRawToken_Interface _ _ }
'Methods' { AlexTokenTag AlexRawToken_Methods _ _ }
'For' { AlexTokenTag AlexRawToken_For _ _ }
'Post' { AlexTokenTag AlexRawToken_Post _ _ }
'*ast.ForStmt' { AlexTokenTag AlexRawToken_astForStmt _ _ }
'*ast.IncDecStmt' { AlexTokenTag AlexRawToken_astIncDecStmt _ _ }
'Label' { AlexTokenTag AlexRawToken_Label _ _ }
'continue' { AlexTokenTag AlexRawToken_continue _ _ }
'*ast.BranchStmt' { AlexTokenTag AlexRawToken_astBranchStmt _ _ }
'Select' { AlexTokenTag AlexRawToken_Select _ _ }
'*ast.SelectStmt' { AlexTokenTag AlexRawToken_astSelectStmt _ _ }
'Comm' { AlexTokenTag AlexRawToken_Comm _ _ }
'Case' { AlexTokenTag AlexRawToken_Case _ _ }
'*ast.CommClause' { AlexTokenTag AlexRawToken_astCommClause _ _ }
'break' { AlexTokenTag AlexRawToken_break _ _ }
'Go' { AlexTokenTag AlexRawToken_Go _ _ }
'Call' { AlexTokenTag AlexRawToken_Call _ _ }
'*ast.GoStmt' { AlexTokenTag AlexRawToken_astGoStmt _ _ }
'*ast.FuncLit' { AlexTokenTag AlexRawToken_astFuncLit _ _ }
'*ast.MapType' { AlexTokenTag AlexRawToken_astMapType _ _ }
'Map' { AlexTokenTag AlexRawToken_Map _ _ }
'*ast.RangeStmt' { AlexTokenTag AlexRawToken_astRangeStmt _ _ }
'Range' { AlexTokenTag AlexRawToken_Range _ _ }
'range' { AlexTokenTag AlexRawToken_range _ _ }
'Defer' { AlexTokenTag AlexRawToken_Defer _ _ }
'*ast.DeferStmt' { AlexTokenTag AlexRawToken_astDeferStmt _ _ }
'*ast.TypeSwitchStmt' { AlexTokenTag AlexRawToken_astTypeSwitchStmt _ _ }
'Switch' { AlexTokenTag AlexRawToken_Switch _ _ }
'*ast.CaseClause' { AlexTokenTag AlexRawToken_astCaseClause _ _ }
'*ast.SwitchStmt' { AlexTokenTag AlexRawToken_astSwitchStmt _ _ }
'const' { AlexTokenTag AlexRawToken_const _ _ }
'*ast.Ellipsis' { AlexTokenTag AlexRawToken_astEllipsis _ _ }
'*ast.ChanType' { AlexTokenTag AlexRawToken_astChanType _ _ }
'Begin' { AlexTokenTag AlexRawToken_Begin _ _ }
'Arrow' { AlexTokenTag AlexRawToken_Arrow _ _ }
'Dir' { AlexTokenTag AlexRawToken_Dir _ _ }
'*ast.LabeledStmt' { AlexTokenTag AlexRawToken_astLabeledStmt _ _ }
'Stmt' { AlexTokenTag AlexRawToken_Stmt _ _ }
'*ast.IndexListExpr' { AlexTokenTag AlexRawToken_astIndexListExpr _ _ }
'Indices' { AlexTokenTag AlexRawToken_Indices _ _ }
'*ast.SendStmt' { AlexTokenTag AlexRawToken_astSendStmt _ _ }
'Chan' { AlexTokenTag AlexRawToken_Chan _ _ }
'*ast.EmptyStmt' { AlexTokenTag AlexRawToken_astEmptyStmt _ _ }
'Semicolon' { AlexTokenTag AlexRawToken_Semicolon _ _ }
'Implicit' { AlexTokenTag AlexRawToken_Implicit _ _ }
'true' { AlexTokenTag AlexRawToken_true _ _ }
'GoVersion' { AlexTokenTag AlexRawToken_GoVersion _ _ }
'ValueEnd' { AlexTokenTag AlexRawToken_ValueEnd _ _ }
-- last keywords first part

-- ************
-- *          *
-- * location *
-- *          *
-- ************

-- ************
-- *          *
-- * integers *
-- *          *
-- ************

INT { AlexTokenTag (AlexRawToken_INT i) _ _ }
ID { AlexTokenTag (AlexRawToken_ID s) _ _ }
QUOTED_ID { AlexTokenTag (AlexRawToken_QUOTED_ID s) _ _ }

-- *************************
-- *                       *
-- * grammar specification *
-- *                       *
-- *************************
%%

-- ************
-- *          *
-- * optional *
-- *          *
-- ************
optional(a): { Nothing } | a { Just $1 }

-- **********
-- *        *
-- * ornull *
-- *        *
-- **********
ornull(a): 'nil' { Nothing } | a { Just $1 }
ordash(a): '-' { Nothing } | a { Just $1 }
orempty(a): 'nil' { [] } | a { $1 }

-- ************
-- *          *
-- * numbered *
-- *          *
-- ************
numbered(a): INT ':' a { $3 }

-- **********************
-- *                    *
-- * parametrized lists *
-- *                    *
-- **********************
listof(a): a { [$1] } | a listof(a) { $1:$2 }

-- *********************
-- *                   *
-- * Ast root: program *
-- *                   *
-- *********************
program:
'*ast.File'
'{'
    'Doc' ':' 'nil'
    'Package' ':' filename ':' location
    'Name' ':' identifier 
    'Decls' ':' orempty(stmts)
    'FileStart' ':' filename ':' location
    'FileEnd' ':' filename ':' location
    'Scope' ':' ornull(scope)
    'Imports' ':' ornull(imports)
    'Unresolved' ':' ornull(unresolved)
    'Comments' ':' 'nil'
    optional(go_version)
'}'
{
    Ast.Root
    {
        Ast.filename = getFilename $1,
        Ast.stmts = typesFirst $16
    }
}

-- go >= 1.21 prints the file's //go:build version
go_version: 'GoVersion' ':' QUOTED_ID { Nothing }

-- go >= 1.26 prints the end of a literal
value_end: 'ValueEnd' ':' filename_location { Nothing }

scope_object: QUOTED_ID ':' '*' '(' 'obj' '@' INT ')' { Nothing }

scope_objects: { Nothing } | scope_object scope_objects { Nothing }

scope:
'*ast.Scope'
'{'
    'Outer' ':' 'nil'
    'Objects' ':' 'map' '[' 'string' ']' '*ast.Object' '(' 'len' '=' INT ')' '{' scope_objects '}'
'}'
{
    Nothing
}

imported_obj: INT ':' '*' '(' 'obj' '@' INT ')' { Nothing }

imported_objs:
imported_obj { Nothing } |
imported_obj imported_objs { Nothing }

imports:
'[' ']' '*ast.ImportSpec' '(' 'len' '=' INT ')' '{' imported_objs '}'
{
    Nothing
}

unresolved_obj: INT ':' '*' '(' 'obj' '@' INT ')' { Nothing }

unresolved_objs:
unresolved_obj { Nothing } |
unresolved_obj unresolved_objs { Nothing }

unresolved:
'[' ']' '*ast.Ident' '(' 'len' '=' INT ')' '{' unresolved_objs '}'
{
    Nothing
}

tokenID:
'import' { "import" } |
'var'    { "var"    } |
'nil'    { "null"   } |
'type'   { "type"   } |
'const'  { "const"  } |
'func'   { "func"   } |
ID       { "id"     }

stmts:
'[' ']' 'ast.Decl' '(' 'len' '=' INT ')'
'{'
    numbered_stmts
'}'
{
    $10
} |
'[' ']' 'ast.Stmt' '(' 'len' '=' INT ')'
'{'
    numbered_stmts
'}'
{
    $10
}

numbered_stmts:
numbered_stmt { [$1] } |
numbered_stmt numbered_stmts { $1:$2 }

specs:
'[' ']' 'ast.Spec' '(' 'len' '=' INT ')'
'{'
    numbered_stmts
'}'
{
    $10
}

paren:
filename ':' location { Nothing } |
'-'                   { Nothing }

stmt_gendecl:
'*ast.GenDecl'
'{'
    'Doc' ':' 'nil'
    'TokPos' ':' filename ':' location
    'Tok' ':' tokenID
    'Lparen' ':' paren
    'Specs' ':' specs
    'Rparen' ':' paren
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent
    {
        Ast.stmtBlockContent = $19,
        Ast.stmtBlockLocation = $10 
    }
}

exp_str:
'*ast.BasicLit'
'{'
    'ValuePos' ':' filename ':' location
    optional(value_end)
    'Kind' ':' 'STRING'
    'Value' ':' QUOTED_ID
'}'
{
    Token.ConstStr
    {
        Token.constStrValue = tokIDValue $14,
        Token.constStrLocation = $7 {
            Location.colEnd = 2 + (Location.colEnd $7) + (fromIntegral (length (tokIDValue $14)))
        }
    }
}

exp_int:
'*ast.BasicLit'
'{'
    'ValuePos' ':' filename ':' location
    optional(value_end)
    'Kind' ':' 'INT'
    'Value' ':' QUOTED_ID
'}'
{
    Token.ConstInt
    {
        Token.constIntValue = 8888,
        Token.constIntLocation = $7
    }
}

exp_other_lit:
'*ast.BasicLit'
'{'
    'ValuePos' ':' filename ':' location
    optional(value_end)
    'Kind' ':' ID
    'Value' ':' QUOTED_ID
'}'
{
    Ast.ExpStr $ Ast.ExpStrContent $ Token.ConstStr (tokIDValue $14) $7
}

exp_call:
'*ast.CallExpr'
'{'
    'Fun' ':' exp
    'Lparen' ':' filename ':' location
    'Args' ':' orempty(values)
    'Ellipsis' ':' ordash(filename_location)
    'Rparen' ':' filename ':' location
'}'
{
    let loc = case (startloc $5) of { Nothing -> $10; Just l -> l } in Ast.ExpCall $ Ast.ExpCallContent
    {
        Ast.callee = withoutTypeArgs $5,
        Ast.args = $13,
        Ast.expCallLocation = loc {
            Location.lineEnd = Location.lineEnd $21,
            Location.colEnd = Location.colEnd $21 + 1
        }
    }
}

var_subscript:
'*ast.IndexExpr'
'{'
    'X' ':' exp
    'Lbrack' ':' filename ':' location
    'Index' ':' exp
    'Rbrack' ':' filename ':' location
'}'
{
    Ast.VarSubscript $ Ast.VarSubscriptContent
    {
        Ast.varSubscriptLhs = $5,
        Ast.varSubscriptIdx = $13,
        Ast.varSubscriptLocation = $10
    }
}

var_field:
'*ast.SelectorExpr'
'{'
    'X' ':' exp
    'Sel' ':' identifier
'}'
{
    let loc = case (startloc $5) of { Nothing -> Token.location $8; Just l -> l }  in Ast.VarField $ Ast.VarFieldContent
    {
        Ast.varFieldLhs = $5,
        Ast.varFieldName = Token.FieldName $8,
        Ast.varFieldLocation = loc {
            Location.lineEnd = Location.lineEnd ( Token.location $8 ),
            Location.colEnd = Location.colEnd ( Token.location $8 )
        }
    }
}

var_simple: identifier { Ast.VarSimple $ Ast.VarSimpleContent $ Token.VarName $1 }

var_object:
'*' '(' 'obj' '@' INT ')'
{
    Ast.VarSimple $ Ast.VarSimpleContent $ Token.VarName $ Token.Named "obj" dummyLoc
}

var:
var_object    { $1 } |
var_simple    { $1 } |
var_field     { $1 } |
var_star      { $1 } |
var_subscript { $1 }

exp_var:
var { Ast.ExpVar $ Ast.ExpVarContent $1 }

operator:
'*'  { Nothing } |
'+'  { Nothing } |
'-'  { Nothing } |
'!'  { Nothing } |
'&'  { Just "ampersand" } |
'++' { Nothing } |
'&&' { Nothing } |
'|'  { Nothing } |
'||' { Nothing } |
':=' { Nothing } |
'='  { Nothing } |
'>=' { Nothing } |
'+=' { Nothing } |
'>'  { Nothing } |
'<-' { Nothing } |
'<=' { Nothing } |
'==' { Nothing } |
'!=' { Nothing } |
'range' { Nothing } |
OTHER_OP { Nothing }

exp_binop:
'*ast.BinaryExpr'
'{'
    'X' ':' exp
    'OpPos' ':' filename ':' location
    'Op' ':' operator
    'Y' ':' exp
'}'
{
    Ast.ExpBinop $ Ast.ExpBinopContent
    {
        Ast.expBinopLeft = $5,
        Ast.expBinopRight = $16,
        Ast.expBinopOperator = Ast.PLUS,
        Ast.expBinopLocation = $10
    }
}

var_star:
'*ast.StarExpr'
'{'
    'Star' ':' filename ':' location
    'X' ':' exp
'}'
{
    Ast.VarSubscript $ Ast.VarSubscriptContent {
        Ast.varSubscriptLhs = $10,
        Ast.varSubscriptIdx = Ast.ExpInt $ Ast.ExpIntContent $ Token.ConstInt 0 $7,
        Ast.varSubscriptLocation = $7
    }
}

exp_unop:
'*ast.UnaryExpr'
'{'
    'OpPos' ':' ordash(filename_location)
    'Op' ':' operator
    'X' ':' exp
'}'
{
    case $8 of {
        Nothing -> $11;
        Just s -> case s of {
            "ampersand" -> Ast.ExpCall $ Ast.ExpCallContent {
                Ast.callee = Ast.ExpVar $ Ast.ExpVarContent $ Ast.VarSimple $ Ast.VarSimpleContent $ Token.VarName $ Token.Named "ampersand" (case $5 of { Just l -> l; _ -> dummyLoc }),
                Ast.args = [$11],
                Ast.expCallLocation = case $5 of { Just l -> l; _ -> dummyLoc }
            };
            _ -> $11
        }
    }
}

kv:
'*ast.KeyValueExpr'
'{'
    'Key' ':' exp
    'Colon' ':' filename ':' location
    'Value' ':' exp
'}'
{
    $13
}

element:
INT ':' kv { $3 } |
INT ':' exp { $3 }

elements:
element { [$1] } |
element elements { $1:$2 }

elts:
'[' ']' 'ast.Expr' '(' 'len' '=' INT ')'
'{'
    elements
'}'
{
    $10
}

exp_dict:
'*ast.CompositeLit'
'{'
    'Type' ':' ornull(exp)
    'Lbrace' ':' filename ':' location
    'Elts' ':' orempty(elts)
    'Rbrace' ':' filename ':' location
    'Incomplete' ':' 'false'
'}'
{
    let loc = case $5 of {
        Nothing -> $18;
        Just e -> case (startloc e) of {
            Nothing -> $18;
            Just l -> l
        }
    } in Ast.ExpCall $ Ast.ExpCallContent {
        Ast.callee = case $5 of {
            Nothing -> Ast.ExpVar $ Ast.ExpVarContent $ Ast.VarSimple $ Ast.VarSimpleContent $ Token.VarName $ Token.Named "composite" $18;
            Just e -> e
        }, 
        Ast.args = $13,
        Ast.expCallLocation = loc {
            Location.lineEnd = Location.lineEnd $18,
            Location.colEnd = Location.colEnd $18
        }
    }
}

exp_ty_assert:
'*ast.TypeAssertExpr'
'{'
    'X' ':' exp
    'Lparen' ':' filename ':' location
    'Type' ':' ornull(exp)
    'Rparen' ':' filename ':' location
'}'
{
    $5
}

exp_slice:
'*ast.SliceExpr'
'{'
    'X' ':' exp
    'Lbrack' ':' filename ':' location
    'Low' ':' ornull(exp)
    'High' ':' ornull(exp)
    'Max' ':' ornull(exp)
    'Slice3' ':' bool
    'Rbrack' ':' filename ':' location
'}'
{
    $5
}

exp_array:
'*ast.ArrayType'
'{'
    'Lbrack' ':' filename ':' location
    'Len' ':' ornull(exp)
    'Elt' ':' exp
'}'
{
    $13
}

bool: 'false' { False } | 'true' { True }

-- variadic param type ...T is T ( [...]T has no Elt )
exp_ellipsis:
'*ast.Ellipsis'
'{'
    'Ellipsis' ':' filename_location
    'Elt' ':' ornull(exp)
'}'
{
    case $8 of { Just e -> e; Nothing -> Ast.ExpNull $ Ast.ExpNullContent $ Token.ConstNull $5 }
}

exp_chantype:
'*ast.ChanType'
'{'
    'Begin' ':' filename_location
    'Arrow' ':' ordash(filename_location)
    'Dir' ':' INT
    'Value' ':' exp
'}'
{
    $14
}

-- f[T1, T2] : a generic instantiation is f
exp_index_list:
'*ast.IndexListExpr'
'{'
    'X' ':' exp
    'Lbrack' ':' filename_location
    'Indices' ':' values
    'Rbrack' ':' filename_location
'}'
{
    $5
}

-- a func type used as a type ( a param of func type, a method of an interface )
exp_functype:
type_func
{
    Ast.ExpNull $ Ast.ExpNullContent $ Token.ConstNull (fst (fst $1))
}

exp_paren:
'*ast.ParenExpr'
'{'
    'Lparen' ':' filename ':' location
    'X' ':' exp
    'Rparen' ':' filename ':' location
'}'
{
    $10
}

exp_interface:
'*ast.InterfaceType'
'{'
    'Interface' ':' filename ':' location
    'Methods' ':' fields
    'Incomplete' ':' 'false'
'}'
{
    interfaceType $7 [ n | (Just names, _, _) <- $10, n <- names ]
}

exp_lambda:
'*ast.FuncLit'
'{'
    'Type' ':' type_func
    'Body' ':' stmt
'}'
{
    Ast.ExpLambda $ Ast.ExpLambdaContent
    {
        Ast.expLambdaParams = snd (fst $5),
        Ast.expLambdaBody = [$8],
        Ast.expLambdaLocation = (fst (fst $5)) {
            Location.colEnd = Location.colStart (fst (fst $5)) + (fromIntegral (length "func"))
        }
    }
}

exp_maptype:
'*ast.MapType'
'{'
    'Map' ':' filename ':' location
    'Key' ':' exp
    'Value' ':' exp
'}'
{
    let v = Ast.VarSimple $ Ast.VarSimpleContent $ Token.VarName $ Token.Named "mapify" $7
    in Ast.ExpCall $ Ast.ExpCallContent
    {
        Ast.callee = Ast.ExpVar $ Ast.ExpVarContent v,
        Ast.args = [$10,$13],
        Ast.expCallLocation = $7
    }
}

exp:
exp_str { Ast.ExpStr $ Ast.ExpStrContent $1 } |
exp_int { Ast.ExpInt $ Ast.ExpIntContent $1 } |
exp_var { $1 } |
exp_dict { $1 } |
exp_call { $1 } |
exp_unop { $1 } |
exp_maptype { $1 } |
exp_slice { $1 } |
exp_binop { $1 } |
exp_paren { $1 } |
exp_lambda { $1 } |
exp_array { $1 } |
exp_struct { $1 } |
exp_interface { $1 } |
exp_ty_assert { $1 } |
exp_other_lit { $1 } |
exp_ellipsis { $1 } |
exp_chantype { $1 } |
exp_index_list { $1 } |
exp_functype { $1 }

stmt_import:
'*ast.ImportSpec'
'{'
    'Doc' ':' 'nil'
    'Name' ':' ornull(identifier)
    'Path' ':' exp_str
    'Comment' ':' 'nil'
    'EndPos' ':' '-'
'}'
{
    import_normalizer (getGithubUrl $1) (getSourceDirectories $1) $8 $11
}

numbered_identifier:
INT ':' identifier { $3 }

numbered_identifiers:
numbered_identifier { [$1] } |
numbered_identifier numbered_identifiers { $1:$2 }

names:
'[' ']' '*ast.Ident' '(' 'len' '=' INT ')'
'{'
    numbered_identifiers
'}'
{
    $10
}

numbered_exp:
INT ':' exp { $3 }

numbered_exps:
numbered_exp { [$1] } |
numbered_exp numbered_exps { $1:$2 }

values:
'[' ']' 'ast.Expr' '(' 'len' '=' INT ')'
'{'
    numbered_exps
'}'
{
    $10
}

stmt_decvar:
'*ast.ValueSpec'
'{'
    'Doc' ':' 'nil'
    'Names' ':' names
    'Type' ':' ornull(exp)
    'Values' ':' orempty(values)
    'Comment' ':' 'nil'
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent
    {
        Ast.stmtBlockContent = vardecify $8 $14 $11,
        Ast.stmtBlockLocation = dummyLoc
    }
}

-- a field : ( names, type, tag ) ; no names = embedded / anonymous
field:
'*ast.Field'
'{'
    'Doc' ':' 'nil'
    'Names' ':' ornull(names)
    'Type' ':' exp
    'Tag' ':' ornull(exp_str)
    'Comment' ':' 'nil'
'}'
{
    ($8, $11, $14)
}

field_list:
'[' ']' '*ast.Field' '(' 'len' '=' INT ')'
'{'
    listof(numbered(field_or_ref))
'}'
{
    catMaybes $10
}

-- a type param's field is printed first by its object ( see object_decl )
field_or_ref:
field { Just $1 } |
'*' '(' 'obj' '@' INT ')' { Nothing }

filename_location: filename ':' location { $3 }

fields:
'*ast.FieldList'
'{'
    'Opening' ':' ordash(filename_location)
    'List' ':' ornull(field_list)
    'Closing' ':' ordash(filename_location)
'}'
{
    case $8 of { Nothing -> []; Just f -> f }
}

exp_struct:
'*ast.StructType'
'{'
    'Struct' ':' filename ':' location
    'Fields' ':' fields
    'Incomplete' ':' 'false'
'}'
{
    Ast.ExpCall $ Ast.ExpCallContent
    {
        Ast.callee = Ast.ExpVar $ Ast.ExpVarContent $ Ast.VarSimple $ Ast.VarSimpleContent $ Token.VarName $ Token.Named
        {
            Token.content = "structify",
            Token.location = $7
        },
        Ast.args = concat [ fieldme x y z | (x,y,z) <- structFieldsFrom $10 ],
        Ast.expCallLocation = $7
    }
}

stmt_class:
'*ast.TypeSpec'
'{'
    'Doc' ':' 'nil'
    'Name' ':' identifier
    'TypeParams' ':' ornull(fields)
    'Assign' ':' ordash(filename_location)
    'Type' ':' exp
    'Comment' ':' 'nil'
'}'
{
    Ast.StmtClass $ Ast.StmtClassContent
    {
        Ast.stmtClassName = Token.ClassName $8,
        Ast.stmtClassSupers = [],
        Ast.stmtClassDataMembers = dataMembersFrom $17,
        Ast.stmtClassMethods = classMethodsFrom (Token.ClassName $8) $17
    }
}

stmt_type:
stmt_class { $1 }

type_func:
'*ast.FuncType'
'{'
    'Func' ':' ordash(filename_location)
    'TypeParams' ':' ornull(fields)
    'Params' ':' fields
    'Results' ':' ornull(fields)
'}'
{
    let loc = case $5 of { Just l -> l; Nothing -> dummyLoc } in ((loc, paramsFromFields $11), resultType $14)
}

block_stmts:
'[' ']' 'ast.Stmt' '(' 'len' '=' INT ')'
'{'
    numbered_stmts
'}'
{
    $10
}

stmt_block:
'*ast.BlockStmt'
'{'
    'Lbrace' ':' filename ':' location
    'List' ':' ornull(block_stmts)
    'Rbrace' ':' filename ':' location
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent (case $10 of { Just l -> l; _ -> [] }) $7
}

classes: fields { paramsFromFields $1 }

stmt_func:
'*ast.FuncDecl'
'{'
    'Doc' ':' 'nil'
    'Recv' ':' orempty(classes)
    'Name' ':' identifier
    'Type' ':' type_func
    'Body' ':' ornull(stmt)
'}'
{
    case $8 of
        [] -> Ast.StmtFunc $ Ast.StmtFuncContent
              {
                  Ast.stmtFuncReturnType = snd $14,
                  Ast.stmtFuncName = Token.FuncName $11,
                  Ast.stmtFuncParams = snd (fst $14),
                  Ast.stmtFuncBody = maybeToList $17,
                  Ast.stmtFuncAnnotations = [],
                  Ast.stmtFuncLocation = Token.location $11 
              }
        (p:_) -> Ast.StmtMethod $ Ast.StmtMethodContent
                 {
                     Ast.stmtMethodReturnType = snd $14,
                     Ast.stmtMethodName = Token.MethodName $11,
                     Ast.stmtMethodParams = [selfParam p] ++ (snd (fst $14)),
                     Ast.stmtMethodBody = receiverBinding p ++ maybeToList $17,
                     Ast.stmtMethodAnnotations = [],
                     Ast.stmtMethodLocation = Token.location $11,
                     Ast.hostingClassName = receiverClass $11 p,
                     Ast.hostingClassSupers = [],
                     Ast.hostingClassAnnotations = []
                 }
}

stmt_decl:
'*ast.DeclStmt'
'{'
    'Decl' ':' stmt
'}'
{
    $5
}

stmt_if:
'*ast.IfStmt'
'{'
    'If' ':' filename ':' location
    'Init' ':' ornull(stmt)
    'Cond' ':' exp
    'Body' ':' stmt
    'Else' ':' ornull(stmt)
'}'
{
    let stmt = Ast.StmtIf $ Ast.StmtIfContent {
        Ast.stmtIfCond = $13,
        Ast.stmtIfBody = [$16],
        Ast.stmtElseBody = case $19 of { Nothing -> []; Just s -> [s] },
        Ast.stmtIfLocation = $7
    } in case $10 of {
        Nothing -> stmt;
        Just init_stmt -> Ast.StmtBlock (Ast.StmtBlockContent [ init_stmt, stmt ] $7 )
    }
}

numbered_var:
INT ':' var { $3 }

numbered_vars:
numbered_var { ($1,[]) } |
numbered_var numbered_vars { ($1,(fst $2):(snd $2)) }

stmt_assign:
'*ast.AssignStmt'
'{'
    'Lhs' ':' '[' ']' 'ast.Expr' '(' 'len' '=' INT ')' '{' numbered_vars '}'
    'TokPos' ':' filename ':' location
    'Tok' ':' operator
    'Rhs' ':' '[' ']' 'ast.Expr' '(' 'len' '=' INT ')' '{' numbered_exps '}'
'}'
{
    tupleAssign $20 ((fst $14):(snd $14)) $35
}

stmt_exp:
'*ast.ExprStmt'
'{'
    'X' ':' exp
'}'
{
    Ast.StmtExp $5
}

stmt_return:
'*ast.ReturnStmt'
'{'
    'Return' ':' filename ':' location
    'Results' ':' orempty(values)
'}'
{
    Ast.StmtReturn $ Ast.StmtReturnContent
    {
        Ast.stmtReturnValue = returned $7 $10,
        Ast.stmtReturnLocation = $7
    }
}

stmt_obj:
'*' '(' 'obj' '@' INT ')'
{
    StmtExp $ ExpInt $ ExpIntContent $ Token.ConstInt 0 (Location "" 1 1 1 1)
}

stmt_for:
'*ast.ForStmt'
'{'
    'For' ':' filename ':' location
    'Init' ':' ornull(stmt)
    'Cond' ':' ornull(exp)
    'Post' ':' ornull(stmt)
    'Body' ':' stmt
'}'
{
    let true = Ast.ExpBool (Ast.ExpBoolContent (Token.ConstBool True $7)) in Ast.StmtWhile $ Ast.StmtWhileContent
    {
        Ast.stmtWhileCond = case $13 of { Nothing -> true; Just e -> e },
        Ast.stmtWhileBody = [$19],
        Ast.stmtWhileLocation = $7
    }
}

stmt_incdec:
'*ast.IncDecStmt'
'{'
    'X' ':' var
    'TokPos' ':' filename ':' location
    'Tok' ':' operator
'}'
{
    Ast.StmtAssign $ Ast.StmtAssignContent
    {
        Ast.stmtAssignLhs = $5,
        Ast.stmtAssignRhs = Ast.ExpVar $ Ast.ExpVarContent $5
    }
}

stmt_continue:
'*ast.BranchStmt'
'{'
    'TokPos' ':' filename ':' location
    'Tok' ':' 'continue'
    'Label' ':' ornull(identifier)
'}'
{
    Ast.StmtContinue $ Ast.StmtContinueContent $7
}

stmt_break:
'*ast.BranchStmt'
'{'
    'TokPos' ':' filename ':' location
    'Tok' ':' 'break'
    'Label' ':' ornull(identifier)
'}'
{
    Ast.StmtContinue $ Ast.StmtContinueContent $7
}


-- goto / fallthrough
stmt_branch_other:
'*ast.BranchStmt'
'{'
    'TokPos' ':' filename ':' location
    'Tok' ':' ID
    'Label' ':' ornull(identifier)
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent [] $7
}

stmt_labeled:
'*ast.LabeledStmt'
'{'
    'Label' ':' identifier
    'Colon' ':' filename_location
    'Stmt' ':' stmt
'}'
{
    $11
}

-- ch <- v
stmt_send:
'*ast.SendStmt'
'{'
    'Chan' ':' exp
    'Arrow' ':' filename_location
    'Value' ':' exp
'}'
{
    Ast.StmtExp $11
}

stmt_empty:
'*ast.EmptyStmt'
'{'
    'Semicolon' ':' filename_location
    'Implicit' ':' bool
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent [] $5
}

stmt_switch:
'*ast.SelectStmt'
'{'
    'Select' ':' filename ':' location
    'Body' ':' stmt
'}'
{
    $10
}

stmt_case:
'*ast.CommClause'
'{'
    'Case' ':' filename ':' location
    'Comm' ':' ornull(stmt)
    'Colon' ':' filename ':' location
    'Body' ':' orempty(stmts)
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent (maybeToList $10 ++ $18) $7
}

stmt_go:
'*ast.GoStmt'
'{'
    'Go' ':' filename ':' location
    'Call' ':' exp
    
'}'
{
    Ast.StmtExp $10
}

range_stmt_token:
':=' { Nothing } |
'='  { Nothing } |
ID   { Nothing }

stmt_range:
'*ast.RangeStmt'
'{'
    'For' ':' filename ':' location
    'Key' ':' ornull(exp)
    'Value' ':' ornull(exp)
    'TokPos' ':' ordash(filename_location)
    'Tok' ':' range_stmt_token
    'Range' ':' filename ':' location
    'X' ':' exp
    'Body' ':' stmt
'}'
{
    rangeStmt $7 (catMaybes [$10, $13]) $27 $30
}

stmt_defer:
'*ast.DeferStmt'
'{'
    'Defer' ':' filename ':' location
    'Call' ':' exp
'}'
{
    Ast.StmtExp $10
}

stmt_switch2:
'*ast.TypeSwitchStmt'
'{'
    'Switch' ':' filename ':' location
    'Init' ':' ornull(stmt)
    'Assign' ':' stmt
    'Body' ':' stmt
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent (maybeToList $10 ++ [$13, $16]) $7
}

exprs:
'[' ']' 'ast.Expr' '(' 'len' '=' INT ')'
'{'
    listof(numbered_exp)
'}'
{
    $10
}

stmt_caseclause:
'*ast.CaseClause'
'{'
    'Case' ':' filename ':' location
    'List' ':' ornull(exprs)
    'Colon' ':' filename ':' location
    'Body' ':' orempty(stmts)
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent {
        Ast.stmtBlockContent = $18,
        Ast.stmtBlockLocation = $7
    }
}

stmt_switch3:
'*ast.SwitchStmt'
'{'
    'Switch' ':' filename ':' location
    'Init' ':' ornull(stmt)
    'Tag' ':' ornull(exp)
    'Body' ':' stmt
'}'
{
    Ast.StmtBlock $ Ast.StmtBlockContent (maybeToList $10 ++ map Ast.StmtExp (maybeToList $13) ++ [$16]) $7
}

stmt:
stmt_assign  { $1 } |
stmt_gendecl { $1 } |
stmt_type    { $1 } |
stmt_switch  { $1 } |
stmt_switch2 { $1 } |
stmt_switch3 { $1 } |
stmt_defer   { $1 } |
stmt_case    { $1 } |
stmt_caseclause { $1 } |
stmt_go      { $1 } |
stmt_if      { $1 } |
stmt_for     { $1 } |
stmt_obj     { $1 } |
stmt_exp     { $1 } |
stmt_func    { $1 } |
stmt_incdec  { $1 } |
stmt_range   { $1 } |
stmt_import  { $1 } |
stmt_block   { $1 } |
stmt_return  { $1 } |
stmt_decl    { $1 } |
stmt_continue { $1 } |
stmt_break { $1 } |
stmt_branch_other { $1 } |
stmt_labeled { $1 } |
stmt_send { $1 } |
stmt_empty { $1 } |
stmt_decvar  { $1 }

numbered_stmt:
INT ':' stmt
{
    $3
}

objectdata:
INT { Nothing } |
'nil' { Nothing }

object_1:
'*ast.Object'
'{'
    'Kind' ':' tokenID
    'Name' ':' QUOTED_ID
    'Decl' ':' object_decl
    'Data' ':' objectdata
    'Type' ':' tokenID
'}'
{
    Nothing
}

object_2: '*' '(' 'obj' '@' INT ')' { Nothing }

object_decl: stmt { Nothing } | field { Nothing }

object:
object_1 { $1 } |
object_2 { $1 }

identifier:
'*ast.Ident'
'{'
    'NamePos' ':' filename ':' location
    'Name' ':' QUOTED_ID
    'Obj' ':' ornull(object)
'}'
{
    Token.Named
    {
        Token.content = tokIDValue $10,
        Token.location = Location {
            Location.filename = Location.filename $7,
            Location.lineStart = Location.lineStart $7,
            Location.colStart = Location.colStart $7,
            Location.lineEnd = Location.lineStart $7,
            Location.colEnd = (Location.colStart $7) + (fromIntegral (length (tokIDValue $10)))
        }
    }
}

filename:
ID '.' ID { Nothing }

location:
INT ':' INT
{
    Location
    {
        Location.filename = getFilename $1,
        lineStart = fromIntegral (tokIntValue $1),
        colStart = (fromIntegral (tokIntValue $3)),
        lineEnd = fromIntegral (tokIntValue $1),
        colEnd = (fromIntegral (tokIntValue $3))
    }
}

{
dummyExp :: Location -> Ast.Exp
dummyExp loc = Ast.ExpInt $ Ast.ExpIntContent $ Token.ConstInt 888 loc

dummyVar :: Location -> Ast.Var
dummyVar loc = Ast.VarSimple $ Ast.VarSimpleContent {
    Ast.varName = Token.VarName $ Token.Named {
        Token.content = "bestVarInTheWorld",
        Token.location = loc
    }
}

stringifyVarSimple :: Ast.VarSimpleContent -> String
stringifyVarSimple (Ast.VarSimpleContent (Token.VarName (Token.Named v _))) = v

stringifyVarField :: Ast.VarFieldContent -> String
stringifyVarField (Ast.VarFieldContent (Ast.ExpVar (Ast.ExpVarContent v)) (Token.FieldName (Token.Named f _)) _) = (stringify' v) ++ "." ++ f

stringify' :: Ast.Var -> String	
stringify' (Ast.VarSimple v) = stringifyVarSimple v
stringify' (Ast.VarField v) = stringifyVarField v
stringify' _ = "MOISH"

stringify :: [ Ast.Var ] -> String
stringify = concatMap stringify' 

startloc :: Ast.Exp -> Maybe Location
startloc (Ast.ExpVar (Ast.ExpVarContent (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName v))))) = Just (Token.location v)
startloc (Ast.ExpVar (Ast.ExpVarContent (Ast.VarField (Ast.VarFieldContent e _ _)))) = startloc e
startloc (Ast.ExpCall (Ast.ExpCallContent callee _ _)) = startloc callee
startloc _ = Nothing

unquote :: String -> String
unquote s = let n = length s in take (n-2) (drop 1 s)

nameExp' :: Ast.Var -> Maybe Ast.Var
nameExp' (Ast.VarField v) = Just (Ast.VarField v)
nameExp' (Ast.VarSimple v) = Just (Ast.VarSimple v)
nameExp' (Ast.VarSubscript v) = Just (Ast.VarSubscript v)

dummyLoc :: Location
dummyLoc = Location "T" 1 1 1 1

jsonme :: Maybe Token.ConstStr -> Token.Named
jsonme Nothing = Token.Named "string" dummyLoc
jsonme (Just s) = case "json:" `isInfixOf` (Token.constStrValue s) of {
    True -> Token.Named "json" (Token.constStrLocation s);
    False -> Token.Named "string" (Token.constStrLocation s)
}

-- | a struct field `f v` is the field read `v.f` ( its type `v` as the lhs ),
-- and a field with a `json:` tag one more : `<dhscanner-json-tag>.f`
fieldme :: Token.Named -> Ast.Var -> Token.Named -> [ Ast.Exp ]
fieldme f v info = fieldRead v f : [ fieldRead (varme (Token.Named jsonTagMarker (Token.location info))) f | Token.content info == "json" ]

fieldRead :: Ast.Var -> Token.Named -> Ast.Exp
fieldRead v f = Ast.ExpVar $ Ast.ExpVarContent $ Ast.VarField $ Ast.VarFieldContent {
    Ast.varFieldLhs = Ast.ExpVar (Ast.ExpVarContent v),
    Ast.varFieldName = Token.FieldName f,
    Ast.varFieldLocation = Token.location f
}

-- | marks a struct field with a `json:` tag ( 'fieldme' ) : no go identifier
jsonTagMarker :: String
jsonTagMarker = "<dhscanner-json-tag>"

isJsonTagMarker :: Ast.Var -> Bool
isJsonTagMarker (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName v))) = Token.content v == jsonTagMarker
isJsonTagMarker _ = False

paramify :: Maybe Ast.Var -> [ Token.Named ] -> [ Ast.Param ]
paramify Nothing names = Data.List.map paramifySingleNoType names
paramify (Just v) names = Data.List.map (paramifySingleWithType v) names

paramifySingleNoType :: Token.Named -> Ast.Param
paramifySingleNoType name = Ast.Param {
    Ast.paramName = Token.ParamName name,
    Ast.paramNominalType = Just (varme (Token.Named "any" (Token.location name))),
    Ast.paramSerialIdx = 0,
    Ast.paramAnnotations = []
}

paramifySingleWithType :: Ast.Var -> Token.Named -> Ast.Param
paramifySingleWithType t name = Ast.Param {
    Ast.paramName = Token.ParamName name,
    Ast.paramNominalType = Just t,
    Ast.paramSerialIdx = 0,
    Ast.paramAnnotations = []
}

nameExp :: Ast.Exp -> Maybe Ast.Var
nameExp (Ast.ExpVar (Ast.ExpVarContent v)) = nameExp' v
nameExp _ = Nothing

-- | the data member `f`, its nominal type `v` ( the field's declared type )
dataFrom :: Ast.Var -> Token.Named -> Ast.DataMember
dataFrom v f = Ast.DataMember {
    Ast.dataMemberName = Token.MemberName f,
    Ast.dataMemberNominalType = Just v,
    Ast.dataMemberInitValue = Nothing,
    Ast.dataMemberAnnotations = []
}

dataMemberFrom'' :: Token.FieldName -> Ast.Var -> Maybe (Token.MemberName, Ast.DataMember)
dataMemberFrom'' (Token.FieldName f) v = Just ((Token.MemberName f), dataFrom v f)

-- | `keep` : which of the field reads 'fieldme' made ( by their lhs )
dataMemberFrom' :: (Ast.Var -> Bool) -> Ast.VarFieldContent -> Maybe (Token.MemberName, Ast.DataMember)
dataMemberFrom' keep (Ast.VarFieldContent (Ast.ExpVar (Ast.ExpVarContent v)) field _) | keep v = dataMemberFrom'' field v
dataMemberFrom' _ _ = Nothing

dataMemberFrom :: (Ast.Var -> Bool) -> Ast.Exp -> Maybe (Token.MemberName, Ast.DataMember)
dataMemberFrom keep (Ast.ExpVar (Ast.ExpVarContent (Ast.VarField v))) = dataMemberFrom' keep v
dataMemberFrom _ _ = Nothing

dataMembersFrom4 :: (Ast.Var -> Bool) -> [ Ast.Exp ] -> Map Token.MemberName Ast.DataMember
dataMembersFrom4 keep = Data.Map.fromList . mapMaybe (dataMemberFrom keep)

dataMembersFrom''' :: (Ast.Var -> Bool) -> [ Ast.Exp ] -> Ast.DataMembers
dataMembersFrom''' keep args = Ast.DataMembers (dataMembersFrom4 keep args)

dataMembersFrom'' :: (Ast.Var -> Bool) -> Token.Named -> [ Ast.Exp ] -> Ast.DataMembers
dataMembersFrom'' keep v args = case ((Token.content v) == "structify") of {
    True -> dataMembersFrom''' keep args;
    False -> Ast.DataMembers Data.Map.empty
}

dataMembersFrom' :: (Ast.Var -> Bool) -> Ast.Exp -> [ Ast.Exp ] -> Ast.DataMembers
dataMembersFrom' keep (Ast.ExpVar (Ast.ExpVarContent (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName v))))) args = dataMembersFrom'' keep v args
dataMembersFrom' _ _ _ = Ast.DataMembers Data.Map.empty

dataMembersWith :: (Ast.Var -> Bool) -> Ast.Exp -> Ast.DataMembers
dataMembersWith keep (Ast.ExpCall call) = dataMembersFrom' keep (Ast.callee call) (Ast.args call)
dataMembersWith _ _ = Ast.DataMembers Data.Map.empty

-- | a struct's data members, each with its declared type
dataMembersFrom :: Ast.Exp -> Ast.DataMembers
dataMembersFrom = dataMembersWith (not . isJsonTagMarker)

-- | a struct's data members with a `json:` tag
jsonMembersFrom :: Ast.Exp -> Ast.DataMembers
jsonMembersFrom = dataMembersWith isJsonTagMarker

paramFrom :: Token.Named -> Ast.Param
paramFrom name = Ast.Param {
    Ast.paramName = Token.ParamName (Token.Named "json" (Token.location name)),
    Ast.paramNominalType = Just (varme (Token.Named "json" (Token.location name))),
    Ast.paramSerialIdx = 0,
    Ast.paramAnnotations = []
}

-- | an interface with methods, `interfacify( m1, m2, .. )` ( an empty one,
-- `interface{}`, stays null ) : its type spec is a class like a struct's,
-- whose methods have no body ( 'interfaceMethodsFrom' ). Embedded
-- interfaces ( a field with no names ) are left out.
interfaceType :: Location -> [ Token.Named ] -> Ast.Exp
interfaceType loc [] = Ast.ExpNull $ Ast.ExpNullContent $ Token.ConstNull loc
interfaceType loc methods = Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = Ast.ExpVar (Ast.ExpVarContent (varme (Token.Named "interfacify" loc))),
    Ast.args = [ Ast.ExpVar (Ast.ExpVarContent (varme m)) | m <- methods ],
    Ast.expCallLocation = loc
}

-- | the methods of a struct's class ( its `json:` tagged members ) or an
-- interface's ( its method names, no body )
classMethodsFrom :: Token.ClassName -> Ast.Exp -> Ast.Methods
classMethodsFrom c t = Ast.Methods (union (Ast.actualMethods (methodsFrom c (jsonMembersFrom t))) (interfaceMethodsFrom c t))

interfaceMethodsFrom :: Token.ClassName -> Ast.Exp -> Map Token.MethodName Ast.StmtMethodContent
interfaceMethodsFrom c (Ast.ExpCall (Ast.ExpCallContent (Ast.ExpVar (Ast.ExpVarContent (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName f))))) args _))
    | Token.content f == "interfacify" = fromList [ (Token.MethodName m, interfaceMethod c m) | Ast.ExpVar (Ast.ExpVarContent (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName m)))) <- args ]
interfaceMethodsFrom _ _ = empty

interfaceMethod :: Token.ClassName -> Token.Named -> Ast.StmtMethodContent
interfaceMethod c name = Ast.StmtMethodContent {
    Ast.stmtMethodReturnType = Nothing,
    Ast.stmtMethodName = Token.MethodName name,
    Ast.stmtMethodParams = [],
    Ast.stmtMethodBody = [],
    Ast.stmtMethodAnnotations = [],
    Ast.stmtMethodLocation = Token.location name,
    Ast.hostingClassName = c,
    Ast.hostingClassSupers = [],
    Ast.hostingClassAnnotations = []
}

methodFrom :: Token.ClassName -> Ast.DataMember -> Ast.StmtMethodContent
methodFrom c (Ast.DataMember (Token.MemberName name) _ _ _) = Ast.StmtMethodContent {
    Ast.stmtMethodReturnType = Nothing,
    Ast.stmtMethodName = Token.MethodName name,
    Ast.stmtMethodParams = [paramFrom name],
    Ast.stmtMethodBody = [],
    Ast.stmtMethodAnnotations = [],
    Ast.stmtMethodLocation = (Token.location name),
    Ast.hostingClassName = c,
    Ast.hostingClassSupers = [],
    Ast.hostingClassAnnotations = []
}

toMethodPair :: Token.ClassName -> (Token.MemberName, Ast.DataMember) -> (Token.MethodName, Ast.StmtMethodContent)
toMethodPair c ((Token.MemberName name), d) = ((Token.MethodName name), methodFrom c d)

toMethodPairs :: Token.ClassName -> [(Token.MemberName, Ast.DataMember)] -> [(Token.MethodName, Ast.StmtMethodContent)]
toMethodPairs c = Data.List.map (toMethodPair c)

methodsFrom'' :: Token.ClassName -> Map Token.MemberName Ast.DataMember -> Map Token.MethodName Ast.StmtMethodContent
methodsFrom'' c = Data.Map.fromList . (toMethodPairs c) . Data.Map.toList

methodsFrom' :: Token.ClassName -> Map Token.MemberName Ast.DataMember -> Ast.Methods
methodsFrom' c = Ast.Methods . (methodsFrom'' c)

methodsFrom :: Token.ClassName -> Ast.DataMembers -> Ast.Methods
methodsFrom c (Ast.DataMembers dataMembers) = methodsFrom' c dataMembers

superify' :: Ast.Var -> Token.SuperName
superify' (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName v))) = Token.SuperName v
superify' (Ast.VarField (Ast.VarFieldContent _ (Token.FieldName v) _)) = Token.SuperName v
superify' (Ast.VarSubscript (Ast.VarSubscriptContent _ _ l)) = Token.SuperName (Token.Named "subscript" l)

superify :: [ Ast.Var ] -> [ Token.SuperName ]
superify = Data.List.map superify' 

vardecify' :: Token.Named -> Ast.Exp -> Ast.Stmt
vardecify' v exp = Ast.StmtAssign $ Ast.StmtAssignContent {
    Ast.stmtAssignLhs = Ast.VarSimple $ Ast.VarSimpleContent $ Token.VarName v,
    Ast.stmtAssignRhs = exp
}

vardecify'' :: Token.Named -> [ Token.Named ] -> Token.Named -> [ Ast.Stmt ]
vardecify'' name names t = [ Ast.StmtVardec $ Ast.StmtVardecContent {
    Ast.stmtVardecName = Token.VarName name,
    Ast.stmtVardecNominalType = Just (varme t),
    Ast.stmtVardecInitValue = Nothing,
    Ast.stmtVardecLocation = Token.location name
}]

vardecify :: [ Token.Named ] -> [ Ast.Exp ] -> Maybe Exp -> [ Ast.Stmt ]
vardecify names [] t = [ vardec n (t >>= typeOf) | n <- names ]
vardecify names exps _ = unblock (tupleAssign (Token.location (head names)) (map varme names) exps)

vardec :: Token.Named -> Maybe Ast.Var -> Ast.Stmt
vardec name t = Ast.StmtVardec $ Ast.StmtVardecContent {
    Ast.stmtVardecName = Token.VarName name,
    Ast.stmtVardecNominalType = t,
    Ast.stmtVardecInitValue = Nothing,
    Ast.stmtVardecLocation = Token.location name
}

unblock :: Ast.Stmt -> [ Ast.Stmt ]
unblock (Ast.StmtBlock (Ast.StmtBlockContent stmts _)) = stmts
unblock s = [ s ]

assign :: Ast.Var -> Ast.Exp -> Ast.Stmt
assign v e = Ast.StmtAssign $ Ast.StmtAssignContent { Ast.stmtAssignLhs = v, Ast.stmtAssignRhs = e }

isBlank :: Ast.Var -> Bool
isBlank (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName (Token.Named "_" _)))) = True
isBlank _ = False

-- | a, b := x, y : pairwise ; a, b := f() : one temporary gets f() , every lhs gets
-- the temporary ( the element index is dropped, no flow is lost ) ; _ is skipped
tupleAssign :: Location -> [ Ast.Var ] -> [ Ast.Exp ] -> Ast.Stmt
tupleAssign loc lhs rhs
    | length lhs == length rhs = block loc [ assign v e | (v, e) <- zip lhs rhs, not (isBlank v) ] (map Ast.StmtExp [ e | (v, e) <- zip lhs rhs, isBlank v ])
    | otherwise = case (Prelude.filter (not . isBlank) lhs, rhs) of
        ([], es) -> block loc [] (map Ast.StmtExp es)
        ([v], (e:_)) -> assign v e
        (vs, (e:_)) -> let tmp = varme (Token.Named ("tuple_" ++ show (Location.lineStart loc) ++ "_" ++ show (Location.colStart loc)) loc)
                       in block loc (assign tmp e : [ assign v (Ast.ExpVar (Ast.ExpVarContent tmp)) | v <- vs ]) []
        (_, []) -> block loc [] []
    where
        block l assigns rest = case assigns ++ rest of { [ s ] -> s; ss -> Ast.StmtBlock (Ast.StmtBlockContent ss l) }

-- | for k, v := range x { body } : k and v get <dhscanner-instrumentation>[iterate-over](x)
rangeStmt :: Location -> [ Ast.Exp ] -> Ast.Exp -> Ast.Stmt -> Ast.Stmt
rangeStmt loc targets x body = Ast.StmtBlock $ Ast.StmtBlockContent ([ assign v (iterateOver loc x) | Ast.ExpVar (Ast.ExpVarContent v) <- targets, not (isBlank v) ] ++ [ loop ]) loc
    where loop = Ast.StmtWhile $ Ast.StmtWhileContent { Ast.stmtWhileCond = x, Ast.stmtWhileBody = [ body ], Ast.stmtWhileLocation = loc }

-- | the value of `return a, b, ..` : a single value as is, several values as
-- one instrumented call ( tag [tuple] ), so the calls in every value stay
returned :: Location -> [ Ast.Exp ] -> Maybe Ast.Exp
returned _ [] = Nothing
returned _ [ v ] = Just v
returned loc vs = Just $ Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = Ast.ExpVar $ Ast.ExpVarContent $ varme (Token.Named "<dhscanner-instrumentation>[tuple]" loc),
    Ast.args = vs,
    Ast.expCallLocation = loc
}

-- | a go package's top level declarations have no order : imports, then
-- type declarations, then the rest ( each in source order ), so a method
-- finds its type declared, also one declared further down the file ( eg a
-- type of a sibling file of the package, appended by the go front )
typesFirst :: [ Ast.Stmt ] -> [ Ast.Stmt ]
typesFirst stmts = imports ++ types ++ rest
    where
        imports = Prelude.filter isImportDecl stmts
        types = Prelude.filter (\s -> not (isImportDecl s) && isTypeDecl s) stmts
        rest = Prelude.filter (\s -> not (isImportDecl s) && not (isTypeDecl s)) stmts

isImportDecl :: Ast.Stmt -> Bool
isImportDecl (Ast.StmtImport _) = True
isImportDecl (Ast.StmtBlock (Ast.StmtBlockContent ss _)) = not (null ss) && all isImportDecl ss
isImportDecl _ = False

isTypeDecl :: Ast.Stmt -> Bool
isTypeDecl (Ast.StmtClass _) = True
isTypeDecl (Ast.StmtBlock (Ast.StmtBlockContent ss _)) = any isTypeDecl ss
isTypeDecl _ = False

iterateOver :: Location -> Ast.Exp -> Ast.Exp
iterateOver loc x = Ast.ExpCall $ Ast.ExpCallContent {
    Ast.callee = Ast.ExpVar $ Ast.ExpVarContent $ varme (Token.Named "<dhscanner-instrumentation>[iterate-over]" loc),
    Ast.args = [ x ],
    Ast.expCallLocation = loc
}

-- | the type a type expression names : *T is T, T[A] / pkg.T[A, B] is T / pkg.T
typeOf :: Ast.Exp -> Maybe Ast.Var
typeOf (Ast.ExpVar (Ast.ExpVarContent (Ast.VarSubscript s))) = typeOf (Ast.varSubscriptLhs s)
typeOf (Ast.ExpVar (Ast.ExpVarContent v)) = Just v
typeOf _ = Nothing

-- | f[T](x) calls f
withoutTypeArgs :: Ast.Exp -> Ast.Exp
withoutTypeArgs (Ast.ExpVar (Ast.ExpVarContent (Ast.VarSubscript s))) = withoutTypeArgs (Ast.varSubscriptLhs s)
withoutTypeArgs e = e

type Field = (Maybe [ Token.Named ], Ast.Exp, Maybe Token.ConstStr)

-- | func f() (T, error) returns T : the first result's type
resultType :: Maybe [ Field ] -> Maybe Ast.Var
resultType (Just ((_, t, _):_)) = typeOf t
resultType _ = Nothing

-- | the receiver is param 0 named self ( as python's , a call's args leave it
-- out ) ; its own name is bound to self first thing : func (r *T) m() { r := self ; .. }
selfParam :: Ast.Param -> Ast.Param
selfParam p = p { Ast.paramName = Token.ParamName (Token.Named "self" (Token.location (Token.getParamNameToken (Ast.paramName p)))) }

receiverBinding :: Ast.Param -> [ Ast.Stmt ]
receiverBinding p = case Token.getParamNameToken (Ast.paramName p) of
    Token.Named "_" _ -> []
    name -> [ assign (varme name) (Ast.ExpVar (Ast.ExpVarContent (varme (Token.Named "self" (Token.location name))))) ]

-- | func (r *T) m() is a method of T ( the receiver's type, without * and type args )
receiverClass :: Token.Named -> Ast.Param -> Token.ClassName
receiverClass _ (Ast.Param _ (Just (Ast.VarSimple (Ast.VarSimpleContent (Token.VarName t)))) _ _) = Token.ClassName t
receiverClass method _ = Token.ClassName method

paramsFromFields :: [ Field ] -> [ Ast.Param ]
paramsFromFields = concatMap paramsFromField

paramsFromField :: Field -> [ Ast.Param ]
paramsFromField (Nothing, t, _) = [ Ast.Param {
    Ast.paramName = Token.ParamName (Token.Named "_" (Location "" 1 1 1 1)),
    Ast.paramNominalType = typeOf t,
    Ast.paramSerialIdx = 0,
    Ast.paramAnnotations = []
} ]
paramsFromField (Just names, t, _) = paramify (typeOf t) names

structFieldsFrom :: [ Field ] -> [ (Token.Named, Ast.Var, Token.Named) ]
structFieldsFrom fs = [ (name, typeOrAny name t, jsonme tag) | (Just names, t, tag) <- fs, name <- names ]
    where typeOrAny name t = fromMaybe (varme (Token.Named "any" (Token.location name))) (typeOf t)

getLastSegment :: String -> String
getLastSegment = last . splitOn "/"

isGoMajorVersionSegment :: String -> Bool
isGoMajorVersionSegment ('v':majorVersion) = not (null majorVersion) && all isDigit majorVersion
isGoMajorVersionSegment _ = False

getThirdPartyPackageName :: String -> String
getThirdPartyPackageName importPath = getThirdPartyPackageName' (reverse (splitOn "/" importPath))

getThirdPartyPackageName' :: [ String ] -> String
getThirdPartyPackageName' [] = ""
getThirdPartyPackageName' [ segment ] = segment
getThirdPartyPackageName' (lastSegment:prevSegment:_) = getThirdPartyPackageName'' (isGoMajorVersionSegment lastSegment) lastSegment prevSegment

getThirdPartyPackageName'' :: Bool -> String -> String -> String
getThirdPartyPackageName'' True _ prevSegment = prevSegment
getThirdPartyPackageName'' False lastSegment _ = lastSegment

isGithubImportPath :: String -> Bool
isGithubImportPath importPath = "github.com/" `isPrefixOf` importPath

normalizeThirdPartyImportSource :: String -> String
normalizeThirdPartyImportSource importPath = normalizeThirdPartyImportSource' (isGithubImportPath importPath) importPath

normalizeThirdPartyImportSource' :: Bool -> String -> String
normalizeThirdPartyImportSource' True importPath = getThirdPartyPackageName importPath
normalizeThirdPartyImportSource' False importPath = importPath

extractRepoRelativeImportPath :: String -> String -> Maybe String
extractRepoRelativeImportPath githubUrl imported = extractRepoRelativeImportPath' ((githubUrl ++ "/") `isPrefixOf` imported) githubUrl imported

extractRepoRelativeImportPath' :: Bool -> String -> String -> Maybe String
extractRepoRelativeImportPath' False _ _ = Nothing
extractRepoRelativeImportPath' True githubUrl imported = extractRepoRelativeImportPath'' (drop (Prelude.length githubUrl + 1) imported)

extractRepoRelativeImportPath'' :: String -> Maybe String
extractRepoRelativeImportPath'' "" = Nothing
extractRepoRelativeImportPath'' relative = Just relative

isKnownSourceDirectory :: [ String ] -> String -> Bool
isKnownSourceDirectory dirs candidate = candidate `elem` dirs

import_local' :: Token.ConstStr -> String -> Ast.Stmt
import_local' imported localPath = Ast.StmtImport $ Ast.StmtImportContent {
    Ast.stmtImportSource = ImportLocal (ImportLocalDir localPath),
    Ast.stmtImportSpecific = Nothing,
    Ast.stmtImportAlias = Just (Ast.ImportAlias (getLastSegment localPath)),
    Ast.stmtImportLocation = Token.constStrLocation imported
}

import_local'' :: Token.Named -> Token.ConstStr -> String -> Ast.Stmt
import_local'' alias imported localPath = Ast.StmtImport $ Ast.StmtImportContent {
    Ast.stmtImportSource = ImportLocal (ImportLocalDir localPath),
    Ast.stmtImportSpecific = Nothing,
    Ast.stmtImportAlias = Just (Ast.ImportAlias (Token.content alias)),
    Ast.stmtImportLocation = Token.constStrLocation imported
}

import_normalizer' :: Token.ConstStr -> Ast.Stmt
import_normalizer' s = Ast.StmtImport $ Ast.StmtImportContent {
    Ast.stmtImportSource = ImportThirdParty (ImportThirdPartyContent (normalizeThirdPartyImportSource (Token.constStrValue s))),
    Ast.stmtImportSpecific = Nothing,
    Ast.stmtImportAlias = Just (Ast.ImportAlias (getThirdPartyPackageName (Token.constStrValue s))),
    Ast.stmtImportLocation = Token.constStrLocation s
}

import_normalizer'' :: Token.Named -> Token.ConstStr -> Ast.Stmt
import_normalizer'' alias imported = Ast.StmtImport $ Ast.StmtImportContent {
    Ast.stmtImportSource = ImportThirdParty (ImportThirdPartyContent (normalizeThirdPartyImportSource (Token.constStrValue imported))),
    Ast.stmtImportSpecific = Nothing,
    Ast.stmtImportAlias = Just (Ast.ImportAlias (Token.content alias)),
    Ast.stmtImportLocation = Token.constStrLocation imported
}

import_normalizer''' :: String -> [ String ] -> Token.ConstStr -> Ast.Stmt
import_normalizer''' githubUrl dirs imported = case extractRepoRelativeImportPath githubUrl (Token.constStrValue imported) of {
    Nothing -> import_normalizer' imported;
    Just localPath -> case isKnownSourceDirectory dirs localPath of {
        True -> import_local' imported localPath;
        False -> import_normalizer' imported
    }
}

import_normalizer4 :: String -> [ String ] -> Token.Named -> Token.ConstStr -> Ast.Stmt
import_normalizer4 githubUrl dirs alias imported = import_normalizer4' (extractRepoRelativeImportPath githubUrl (Token.constStrValue imported)) dirs alias imported

import_normalizer4' :: Maybe String -> [ String ] -> Token.Named -> Token.ConstStr -> Ast.Stmt
import_normalizer4' Nothing _ alias imported = import_normalizer'' alias imported
import_normalizer4' (Just localPath) dirs alias imported = import_normalizer4'' (isKnownSourceDirectory dirs localPath) localPath alias imported

import_normalizer4'' :: Bool -> String -> Token.Named -> Token.ConstStr -> Ast.Stmt
import_normalizer4'' True localPath alias imported = import_local'' alias imported localPath
import_normalizer4'' False _ alias imported = import_normalizer'' alias imported

import_normalizer :: Maybe String -> [ String ] -> Maybe Token.Named -> Token.ConstStr -> Ast.Stmt
import_normalizer Nothing _ Nothing imported = import_normalizer' imported
import_normalizer Nothing _ (Just alias) imported = import_normalizer'' alias imported
import_normalizer (Just githubUrl) dirs Nothing imported = import_normalizer''' githubUrl dirs imported
import_normalizer (Just githubUrl) dirs (Just alias) imported = import_normalizer4 githubUrl dirs alias imported

varme :: Token.Named -> Ast.Var
varme = Ast.VarSimple . Ast.VarSimpleContent . Token.VarName

-- ***********
-- *         *
-- * lexwrap *
-- *         *
-- ***********
lexwrap :: (AlexTokenTag -> Alex a) -> Alex a
lexwrap = (alexMonadScan >>=)

-- **************
-- *            *
-- * parseError *
-- *            *
-- **************
parseError :: AlexTokenTag -> Alex a
parseError t = alexError' (tokenLoc t)

-- ****************
-- *              *
-- * parseProgram *
-- *              *
-- ****************
parseProgram :: Common.SourceCodeFilePath -> Common.SourceCodeContent -> Common.AdditionalRepoInfo -> Either String Ast.Root
parseProgram (Common.SourceCodeFilePath fp) (Common.SourceCodeContent content) additionalInfo = runAlex' parse fp additionalInfo content
}
