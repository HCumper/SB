/* Syntax recognizer translated from SB.g4. See README.md. */
%require "3.8"
%glr-parser
%define parse.error detailed
%locations
%code requires {
#include "sb_support.h"
}
%code {
int yylex(void);
void yyerror(const char *message);
static int sb_merge(int a, int b) { (void)a; (void)b; return 0; }
}
%start program
%token Define ProcedureKw FunctionKw End SelectKw ErrorKw WhenErrorKw Refer Implic ImplicBool ImplicDouble ImplicLong Local Dimension If Else Then On For Next To Step Repeat Exit Until When Return Go GoTo Sub GoSub Data Read Restore Remainder Manifest And Or Xor Not Mod Div Instr CaseSensEq NotEqual LessEqual GreaterEqual Less Greater Equal Plus Minus Multiply Divide XorSym Caret Amp AmpAmp PipePipe Hash Colon Semi Comma Bang Backslash Tilde Question Point LeftParen RightParen LeftBracket RightBracket Newline Comment ID Integer HexInteger Real String
%%

program
    : ebnf_1 %merge <sb_merge> { $$ = 0; }
    ;

line
    : ebnf_2 ebnf_3 Newline %merge <sb_merge> { $$ = 0; }
    | lineNumber Colon Newline %merge <sb_merge> { $$ = 0; }
    ;

stmtlist
    : ebnf_4 stmt ebnf_7 ebnf_8 %merge <sb_merge> { $$ = 0; }
    ;

plainStmtlist
    : ebnf_9 stmt ebnf_12 %merge <sb_merge> { $$ = 0; }
    ;

stmt
    : simpleStmt %merge <sb_merge> { $$ = 0; }
    | procedureDef %merge <sb_merge> { $$ = 0; }
    | functionDef %merge <sb_merge> { $$ = 0; }
    | forStmt %merge <sb_merge> { $$ = 0; }
    | repeatStmt %merge <sb_merge> { $$ = 0; }
    | ifStmt %merge <sb_merge> { $$ = 0; }
    | selectStmt %merge <sb_merge> { $$ = 0; }
    | whenStmt %merge <sb_merge> { $$ = 0; }
    ;

simpleStmt
    : Dimension dimList %merge <sb_merge> { $$ = 0; }
    | Local localList %merge <sb_merge> { $$ = 0; }
    | ebnf_13 unparenthesizedlist %merge <sb_merge> { $$ = 0; }
    | manifestStmt %merge <sb_merge> { $$ = 0; }
    | Refer unparenthesizedlist %merge <sb_merge> { $$ = 0; }
    | Comment %merge <sb_merge> { $$ = 0; }
    | Next ID %merge <sb_merge> { $$ = 0; }
    | Exit ID %merge <sb_merge> { $$ = 0; }
    | gotoStmt %merge <sb_merge> { $$ = 0; }
    | gosubStmt %merge <sb_merge> { $$ = 0; }
    | onGotoStmt %merge <sb_merge> { $$ = 0; }
    | onGosubStmt %merge <sb_merge> { $$ = 0; }
    | Return ebnf_14 %merge <sb_merge> { $$ = 0; }
    | Data exprList %merge <sb_merge> { $$ = 0; }
    | Read lvalueList %merge <sb_merge> { $$ = 0; }
    | Restore ebnf_15 %merge <sb_merge> { $$ = 0; }
    | assignmentStmt %merge <sb_merge> { $$ = 0; }
    | channelProcCallStmt %merge <sb_merge> { $$ = 0; }
    | procedureCallStmt %merge <sb_merge> { $$ = 0; }
    ;

gotoStmt
    : Go To expr %merge <sb_merge> { $$ = 0; }
    | GoTo expr %merge <sb_merge> { $$ = 0; }
    ;

gosubStmt
    : Go Sub expr %merge <sb_merge> { $$ = 0; }
    | GoSub expr %merge <sb_merge> { $$ = 0; }
    ;

onGotoStmt
    : On expr ebnf_16 exprList %merge <sb_merge> { $$ = 0; }
    ;

onGosubStmt
    : On expr ebnf_17 exprList %merge <sb_merge> { $$ = 0; }
    ;

assignmentStmt
    : lvalue Equal expr %merge <sb_merge> { $$ = 0; }
    ;

channelProcCallStmt
    : ID chanArg ebnf_18 %merge <sb_merge> { $$ = 0; }
    ;

procedureCallStmt
    : ID ebnf_19 %merge <sb_merge> { $$ = 0; }
    ;

lvalue
    : postfixName %merge <sb_merge> { $$ = 0; }
    ;

lvalueList
    : lvalue ebnf_21 %merge <sb_merge> { $$ = 0; }
    ;

stmtArglist
    : parenthesizedlist %merge <sb_merge> { $$ = 0; }
    | stmtTail %merge <sb_merge> { $$ = 0; }
    ;

stmtTail
    : ebnf_22 %merge <sb_merge> { $$ = 0; }
    ;

stmtSegment
    : separator ebnf_23 %merge <sb_merge> { $$ = 0; }
    | stmtArg %merge <sb_merge> { $$ = 0; }
    ;

stmtArg
    : chanArg %merge <sb_merge> { $$ = 0; }
    | toChanArg %merge <sb_merge> { $$ = 0; }
    | rangedExpr %merge <sb_merge> { $$ = 0; }
    ;

toChanArg
    : To expr %merge <sb_merge> { $$ = 0; }
    ;

rangedExpr
    : expr ebnf_25 %merge <sb_merge> { $$ = 0; }
    ;

chanArg
    : Hash expr %merge <sb_merge> { $$ = 0; }
    ;

arg
    : chanArg %merge <sb_merge> { $$ = 0; }
    | expr %merge <sb_merge> { $$ = 0; }
    ;

postfixName
    : ID ebnf_26 %merge <sb_merge> { $$ = 0; }
    ;

postfixArg
    : LeftParen ebnf_27 RightParen %merge <sb_merge> { $$ = 0; }
    ;

postfixArgList
    : postfixArgItem ebnf_29 %merge <sb_merge> { $$ = 0; }
    ;

postfixArgItem
    : chanArg %merge <sb_merge> { $$ = 0; }
    | expr ebnf_32 %merge <sb_merge> { $$ = 0; }
    ;

procedureDef
    : Define ProcedureKw ID formalParams Newline ebnf_33 ebnf_34 endDef ebnf_35 %merge <sb_merge> { $$ = 0; }
    ;

functionDef
    : Define FunctionKw ID formalParams Newline ebnf_36 ebnf_37 endDef ebnf_38 %merge <sb_merge> { $$ = 0; }
    ;

definitionBodyLine
    : not_end_def line %merge <sb_merge> { $$ = 0; }
    ;

formalParams
    : ebnf_42 %merge <sb_merge> { $$ = 0; }
    ;

endDef
    : End Define %merge <sb_merge> { $$ = 0; }
    ;

endFor
    : End For %merge <sb_merge> { $$ = 0; }
    ;

endRepeat
    : End Repeat %merge <sb_merge> { $$ = 0; }
    ;

endIf
    : End If %merge <sb_merge> { $$ = 0; }
    ;

endSelect
    : End SelectKw %merge <sb_merge> { $$ = 0; }
    ;

endWhen
    : End When %merge <sb_merge> { $$ = 0; }
    ;

forStmt
    : For ID Equal ebnf_43 forStartExpr To forEndExpr ebnf_44 ebnf_46 ebnf_51 %merge <sb_merge> { $$ = 0; }
    ;

forPrefixItem
    : expr Comma %merge <sb_merge> { $$ = 0; }
    ;

forStartExpr
    : expr %merge <sb_merge> { $$ = 0; }
    ;

forEndExpr
    : expr %merge <sb_merge> { $$ = 0; }
    ;

forSuffixItem
    : Comma expr %merge <sb_merge> { $$ = 0; }
    ;

forStepExpr
    : expr %merge <sb_merge> { $$ = 0; }
    ;

forBody
    : ebnf_52 forTerminator %merge <sb_merge> { $$ = 0; }
    ;

forBodyLine
    : ebnf_53 ebnf_54 Newline %merge <sb_merge> { $$ = 0; }
    | lineNumber Colon Newline %merge <sb_merge> { $$ = 0; }
    ;

forTerminator
    : ebnf_55 endFor ebnf_56 ebnf_58 %merge <sb_merge> { $$ = 0; }
    | ebnf_59 plainStmtlist Colon endFor ebnf_60 ebnf_62 %merge <sb_merge> { $$ = 0; }
    | ebnf_63 Next ID ebnf_65 %merge <sb_merge> { $$ = 0; }
    | ebnf_66 plainStmtlist Colon Next ID ebnf_68 %merge <sb_merge> { $$ = 0; }
    ;

repeatStmt
    : Repeat ID ebnf_72 %merge <sb_merge> { $$ = 0; }
    ;

repeatBodyLine
    : not_end_repeat line %merge <sb_merge> { $$ = 0; }
    ;

ifStmt
    : If expr ebnf_81 %merge <sb_merge> { $$ = 0; }
    ;

ifBlock
    : ebnf_82 %merge <sb_merge> { $$ = 0; }
    ;

elseBlock
    : ebnf_83 Else Newline ebnf_84 %merge <sb_merge> { $$ = 0; }
    ;

ifBodyLine
    : if_body_guard line %merge <sb_merge> { $$ = 0; }
    ;

elseBodyLine
    : else_body_guard line %merge <sb_merge> { $$ = 0; }
    ;

ifTerminator
    : ebnf_85 endIf %merge <sb_merge> { $$ = 0; }
    | ebnf_86 plainStmtlist Colon endIf %merge <sb_merge> { $$ = 0; }
    ;

selectStmt
    : SelectKw On expr Newline ebnf_87 ebnf_88 endSelect %merge <sb_merge> { $$ = 0; }
    ;

selectBodyItem
    : not_end_select selectItem %merge <sb_merge> { $$ = 0; }
    ;

selectItem
    : onClause %merge <sb_merge> { $$ = 0; }
    | compactOnClause %merge <sb_merge> { $$ = 0; }
    | line %merge <sb_merge> { $$ = 0; }
    ;

onClause
    : ebnf_89 On expr Equal selectRangeList ebnf_91 Newline %merge <sb_merge> { $$ = 0; }
    ;

compactOnClause
    : ebnf_92 Equal selectRangeList ebnf_94 Newline ebnf_95 %merge <sb_merge> { $$ = 0; }
    ;

selectRangeList
    : rangeexpr ebnf_97 %merge <sb_merge> { $$ = 0; }
    ;

compactClauseBodyLine
    : compact_guard line %merge <sb_merge> { $$ = 0; }
    ;

dimList
    : dimItem ebnf_99 %merge <sb_merge> { $$ = 0; }
    ;

dimItem
    : ID LeftParen exprList RightParen %merge <sb_merge> { $$ = 0; }
    ;

whenStmt
    : ebnf_100 Newline ebnf_101 ebnf_102 endWhen %merge <sb_merge> { $$ = 0; }
    | When expr Newline ebnf_103 ebnf_104 endWhen %merge <sb_merge> { $$ = 0; }
    ;

whenBodyLine
    : not_end_when line %merge <sb_merge> { $$ = 0; }
    ;

exprList
    : expr ebnf_106 %merge <sb_merge> { $$ = 0; }
    ;

expr
    : orExpr %merge <sb_merge> { $$ = 0; }
    ;

orExpr
    : andExpr ebnf_109 %merge <sb_merge> { $$ = 0; }
    ;

andExpr
    : notExpr ebnf_112 %merge <sb_merge> { $$ = 0; }
    ;

notExpr
    : Not notExpr %merge <sb_merge> { $$ = 0; }
    | compareExpr %merge <sb_merge> { $$ = 0; }
    ;

compareExpr
    : instrExpr ebnf_115 %merge <sb_merge> { $$ = 0; }
    ;

instrExpr
    : concatExpr ebnf_117 %merge <sb_merge> { $$ = 0; }
    ;

concatExpr
    : addExpr ebnf_119 %merge <sb_merge> { $$ = 0; }
    ;

addExpr
    : mulExpr ebnf_122 %merge <sb_merge> { $$ = 0; }
    ;

mulExpr
    : powExpr ebnf_125 %merge <sb_merge> { $$ = 0; }
    ;

powExpr
    : unaryExpr ebnf_127 %merge <sb_merge> { $$ = 0; }
    ;

unaryExpr
    : ebnf_128 unaryExpr %merge <sb_merge> { $$ = 0; }
    | primary %merge <sb_merge> { $$ = 0; }
    ;

primary
    : Integer %merge <sb_merge> { $$ = 0; }
    | HexInteger %merge <sb_merge> { $$ = 0; }
    | Real %merge <sb_merge> { $$ = 0; }
    | String %merge <sb_merge> { $$ = 0; }
    | LeftParen expr RightParen %merge <sb_merge> { $$ = 0; }
    | postfixName %merge <sb_merge> { $$ = 0; }
    ;

parenthesizedlist
    : LeftParen expr ebnf_130 RightParen %merge <sb_merge> { $$ = 0; }
    ;

unparenthesizedlist
    : expr ebnf_132 %merge <sb_merge> { $$ = 0; }
    ;

localList
    : localItem ebnf_134 %merge <sb_merge> { $$ = 0; }
    ;

localItem
    : ID ebnf_136 %merge <sb_merge> { $$ = 0; }
    ;

manifestStmt
    : Manifest Colon manifestItem ebnf_138 %merge <sb_merge> { $$ = 0; }
    ;

manifestItem
    : ID Equal expr %merge <sb_merge> { $$ = 0; }
    ;

separator
    : Comma %merge <sb_merge> { $$ = 0; }
    | Bang %merge <sb_merge> { $$ = 0; }
    | Semi %merge <sb_merge> { $$ = 0; }
    | Backslash %merge <sb_merge> { $$ = 0; }
    ;

rangeexpr
    : expr To expr %merge <sb_merge> { $$ = 0; }
    | expr %merge <sb_merge> { $$ = 0; }
    | Remainder %merge <sb_merge> { $$ = 0; }
    ;

lineNumber
    : Integer %merge <sb_merge> { $$ = 0; }
    ;

ebnf_1
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_1 line %merge <sb_merge> { $$ = 0; }
    ;

ebnf_2
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_3
    : %empty %merge <sb_merge> { $$ = 0; }
    | stmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_4
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_4 Colon %merge <sb_merge> { $$ = 0; }
    ;

ebnf_5
    : Colon %merge <sb_merge> { $$ = 0; }
    | ebnf_5 Colon %merge <sb_merge> { $$ = 0; }
    ;

ebnf_6
    : ebnf_5 stmt %merge <sb_merge> { $$ = 0; }
    ;

ebnf_7
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_7 ebnf_6 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_8
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_8 Colon %merge <sb_merge> { $$ = 0; }
    ;

ebnf_9
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_9 Colon %merge <sb_merge> { $$ = 0; }
    ;

ebnf_10
    : Colon %merge <sb_merge> { $$ = 0; }
    | ebnf_10 Colon %merge <sb_merge> { $$ = 0; }
    ;

ebnf_11
    : ebnf_10 stmt %merge <sb_merge> { $$ = 0; }
    ;

ebnf_12
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_12 ebnf_11 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_13
    : Implic %merge <sb_merge> { $$ = 0; }
    | ImplicBool %merge <sb_merge> { $$ = 0; }
    | ImplicDouble %merge <sb_merge> { $$ = 0; }
    | ImplicLong %merge <sb_merge> { $$ = 0; }
    ;

ebnf_14
    : %empty %merge <sb_merge> { $$ = 0; }
    | expr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_15
    : %empty %merge <sb_merge> { $$ = 0; }
    | expr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_16
    : Go To %merge <sb_merge> { $$ = 0; }
    | GoTo %merge <sb_merge> { $$ = 0; }
    ;

ebnf_17
    : Go Sub %merge <sb_merge> { $$ = 0; }
    | GoSub %merge <sb_merge> { $$ = 0; }
    ;

ebnf_18
    : %empty %merge <sb_merge> { $$ = 0; }
    | stmtTail %merge <sb_merge> { $$ = 0; }
    ;

ebnf_19
    : %empty %merge <sb_merge> { $$ = 0; }
    | stmtArglist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_20
    : Comma lvalue %merge <sb_merge> { $$ = 0; }
    ;

ebnf_21
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_21 ebnf_20 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_22
    : stmtSegment %merge <sb_merge> { $$ = 0; }
    | ebnf_22 stmtSegment %merge <sb_merge> { $$ = 0; }
    ;

ebnf_23
    : %empty %merge <sb_merge> { $$ = 0; }
    | stmtArg %merge <sb_merge> { $$ = 0; }
    ;

ebnf_24
    : To expr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_25
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_24 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_26
    : %empty %merge <sb_merge> { $$ = 0; }
    | postfixArg %merge <sb_merge> { $$ = 0; }
    ;

ebnf_27
    : %empty %merge <sb_merge> { $$ = 0; }
    | postfixArgList %merge <sb_merge> { $$ = 0; }
    ;

ebnf_28
    : Comma postfixArgItem %merge <sb_merge> { $$ = 0; }
    ;

ebnf_29
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_29 ebnf_28 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_30
    : %empty %merge <sb_merge> { $$ = 0; }
    | expr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_31
    : To ebnf_30 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_32
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_31 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_33
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_33 definitionBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_34
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_35
    : %empty %merge <sb_merge> { $$ = 0; }
    | ID %merge <sb_merge> { $$ = 0; }
    ;

ebnf_36
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_36 definitionBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_37
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_38
    : %empty %merge <sb_merge> { $$ = 0; }
    | ID %merge <sb_merge> { $$ = 0; }
    ;

ebnf_39
    : Comma ID %merge <sb_merge> { $$ = 0; }
    ;

ebnf_40
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_40 ebnf_39 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_41
    : LeftParen ID ebnf_40 RightParen %merge <sb_merge> { $$ = 0; }
    ;

ebnf_42
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_41 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_43
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_43 forPrefixItem %merge <sb_merge> { $$ = 0; }
    ;

ebnf_44
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_44 forSuffixItem %merge <sb_merge> { $$ = 0; }
    ;

ebnf_45
    : Step forStepExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_46
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_45 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_47
    : %empty %merge <sb_merge> { $$ = 0; }
    | ID %merge <sb_merge> { $$ = 0; }
    ;

ebnf_48
    : %empty %merge <sb_merge> { $$ = 0; }
    | ID %merge <sb_merge> { $$ = 0; }
    ;

ebnf_49
    : Colon endFor ebnf_48 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_50
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_49 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_51
    : Colon Comment Newline forBody %merge <sb_merge> { $$ = 0; }
    | Colon endFor ebnf_47 %merge <sb_merge> { $$ = 0; }
    | Colon stmtlist ebnf_50 %merge <sb_merge> { $$ = 0; }
    | Newline forBody %merge <sb_merge> { $$ = 0; }
    ;

ebnf_52
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_52 forBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_53
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_54
    : %empty %merge <sb_merge> { $$ = 0; }
    | plainStmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_55
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_56
    : %empty %merge <sb_merge> { $$ = 0; }
    | ID %merge <sb_merge> { $$ = 0; }
    ;

ebnf_57
    : Colon stmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_58
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_57 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_59
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_60
    : %empty %merge <sb_merge> { $$ = 0; }
    | ID %merge <sb_merge> { $$ = 0; }
    ;

ebnf_61
    : Colon stmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_62
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_61 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_63
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_64
    : Colon stmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_65
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_64 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_66
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_67
    : Colon stmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_68
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_67 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_69
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_69 repeatBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_70
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_71
    : %empty %merge <sb_merge> { $$ = 0; }
    | ID %merge <sb_merge> { $$ = 0; }
    ;

ebnf_72
    : Colon stmtlist %merge <sb_merge> { $$ = 0; }
    | Newline ebnf_69 ebnf_70 endRepeat ebnf_71 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_73
    : %empty %merge <sb_merge> { $$ = 0; }
    | elseBlock %merge <sb_merge> { $$ = 0; }
    ;

ebnf_74
    : %empty %merge <sb_merge> { $$ = 0; }
    | elseBlock %merge <sb_merge> { $$ = 0; }
    ;

ebnf_75
    : Then %merge <sb_merge> { $$ = 0; }
    | Colon %merge <sb_merge> { $$ = 0; }
    ;

ebnf_76
    : %empty %merge <sb_merge> { $$ = 0; }
    | Colon %merge <sb_merge> { $$ = 0; }
    ;

ebnf_77
    : ebnf_76 stmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_78
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_77 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_79
    : Colon Else ebnf_78 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_80
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_79 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_81
    : Then Newline ifBlock ebnf_73 ifTerminator %merge <sb_merge> { $$ = 0; }
    | Newline ifBlock ebnf_74 ifTerminator %merge <sb_merge> { $$ = 0; }
    | ebnf_75 stmtlist ebnf_80 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_82
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_82 ifBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_83
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_84
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_84 elseBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_85
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_86
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_87
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_87 selectBodyItem %merge <sb_merge> { $$ = 0; }
    ;

ebnf_88
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_89
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_90
    : Colon stmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_91
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_90 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_92
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_93
    : Colon stmtlist %merge <sb_merge> { $$ = 0; }
    ;

ebnf_94
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_93 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_95
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_95 compactClauseBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_96
    : Comma rangeexpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_97
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_97 ebnf_96 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_98
    : Comma dimItem %merge <sb_merge> { $$ = 0; }
    ;

ebnf_99
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_99 ebnf_98 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_100
    : When ErrorKw %merge <sb_merge> { $$ = 0; }
    | WhenErrorKw %merge <sb_merge> { $$ = 0; }
    ;

ebnf_101
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_101 whenBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_102
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_103
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_103 whenBodyLine %merge <sb_merge> { $$ = 0; }
    ;

ebnf_104
    : %empty %merge <sb_merge> { $$ = 0; }
    | lineNumber %merge <sb_merge> { $$ = 0; }
    ;

ebnf_105
    : Comma expr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_106
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_106 ebnf_105 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_107
    : Or %merge <sb_merge> { $$ = 0; }
    | PipePipe %merge <sb_merge> { $$ = 0; }
    | Xor %merge <sb_merge> { $$ = 0; }
    | XorSym %merge <sb_merge> { $$ = 0; }
    ;

ebnf_108
    : ebnf_107 andExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_109
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_109 ebnf_108 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_110
    : And %merge <sb_merge> { $$ = 0; }
    | AmpAmp %merge <sb_merge> { $$ = 0; }
    ;

ebnf_111
    : ebnf_110 notExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_112
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_112 ebnf_111 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_113
    : Equal %merge <sb_merge> { $$ = 0; }
    | NotEqual %merge <sb_merge> { $$ = 0; }
    | Less %merge <sb_merge> { $$ = 0; }
    | LessEqual %merge <sb_merge> { $$ = 0; }
    | Greater %merge <sb_merge> { $$ = 0; }
    | GreaterEqual %merge <sb_merge> { $$ = 0; }
    | CaseSensEq %merge <sb_merge> { $$ = 0; }
    ;

ebnf_114
    : ebnf_113 instrExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_115
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_115 ebnf_114 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_116
    : Instr concatExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_117
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_116 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_118
    : Amp addExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_119
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_119 ebnf_118 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_120
    : Plus %merge <sb_merge> { $$ = 0; }
    | Minus %merge <sb_merge> { $$ = 0; }
    ;

ebnf_121
    : ebnf_120 mulExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_122
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_122 ebnf_121 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_123
    : Multiply %merge <sb_merge> { $$ = 0; }
    | Divide %merge <sb_merge> { $$ = 0; }
    | Mod %merge <sb_merge> { $$ = 0; }
    | Div %merge <sb_merge> { $$ = 0; }
    ;

ebnf_124
    : ebnf_123 powExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_125
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_125 ebnf_124 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_126
    : Caret unaryExpr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_127
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_127 ebnf_126 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_128
    : Plus %merge <sb_merge> { $$ = 0; }
    | Minus %merge <sb_merge> { $$ = 0; }
    | Not %merge <sb_merge> { $$ = 0; }
    ;

ebnf_129
    : separator expr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_130
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_130 ebnf_129 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_131
    : separator expr %merge <sb_merge> { $$ = 0; }
    ;

ebnf_132
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_132 ebnf_131 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_133
    : Comma localItem %merge <sb_merge> { $$ = 0; }
    ;

ebnf_134
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_134 ebnf_133 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_135
    : LeftParen exprList RightParen %merge <sb_merge> { $$ = 0; }
    ;

ebnf_136
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_135 %merge <sb_merge> { $$ = 0; }
    ;

ebnf_137
    : Colon manifestItem %merge <sb_merge> { $$ = 0; }
    ;

ebnf_138
    : %empty %merge <sb_merge> { $$ = 0; }
    | ebnf_138 ebnf_137 %merge <sb_merge> { $$ = 0; }
    ;

not_end_def: %?{ !sb_end_ahead() } { $$ = 0; } ;

not_end_repeat: %?{ !sb_end_ahead() } { $$ = 0; } ;

if_body_guard: %?{ !sb_else_ahead() && !sb_end_ahead() && !sb_inline_end_ahead() } { $$ = 0; } ;

else_body_guard: %?{ !sb_end_ahead() && !sb_inline_end_ahead() } { $$ = 0; } ;

not_end_select: %?{ !sb_end_ahead() } { $$ = 0; } ;

compact_guard: %?{ !sb_equal_ahead() && !sb_end_ahead() } { $$ = 0; } ;

not_end_when: %?{ !sb_end_ahead() } { $$ = 0; } ;

%%
