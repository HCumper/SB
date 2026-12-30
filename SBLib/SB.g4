


grammar SB;

options {
    caseInsensitive = true;
}

@parser::members {
    private bool IsElseLineAhead() =>
        TokenStream.LA(1) == Else || (TokenStream.LA(1) == Integer && TokenStream.LA(2) == Else);

    private bool IsEndIfLineAhead() =>
        TokenStream.LA(1) == End
        || (TokenStream.LA(1) == Integer && TokenStream.LA(2) == End)
        || IsInlineEndIfLineAhead();

    // "a : END REPeat x" needs no predicate: only repeatTerminator can parse such a line.
    private bool IsEndRepeatLineAhead() =>
        TokenStream.LA(1) == End || (TokenStream.LA(1) == Integer && TokenStream.LA(2) == End);

    private bool IsEndDefLineAhead() =>
        TokenStream.LA(1) == End || (TokenStream.LA(1) == Integer && TokenStream.LA(2) == End);

    private bool IsEndWhenLineAhead() {
        int first = TokenStream.LA(1) == Integer ? TokenStream.LA(2) : TokenStream.LA(1);
        return first == End || first == EndWhenKw;
    }

    private bool IsEndSelectLineAhead() =>
        TokenStream.LA(1) == End || (TokenStream.LA(1) == Integer && TokenStream.LA(2) == End);

    private bool IsSelectClauseHeaderAhead() =>
        TokenStream.LA(1) == Equal || (TokenStream.LA(1) == Integer && TokenStream.LA(2) == Equal);

    private bool IsInlineEndIfLineAhead() => InlineClosersExceedOpeners(If);

    // A line ends the enclosing block when it holds more ": END <keyword>" closers than
    // <keyword> openers: "IF a : b : END IF : c" closes its own short-form IF, while
    // "b : END IF" and "IF a : b : END IF : END IF" close the block around them.
    private bool InlineClosersExceedOpeners(int keyword) {
        int i = 1;
        if (TokenStream.LA(i) == Integer) {
            i++;
        }

        int opened = 0, closed = 0, previous = 0;
        while (true) {
            int la = TokenStream.LA(i);
            if (la == Newline || la == Antlr4.Runtime.TokenConstants.EOF) {
                return closed > opened;
            }

            if (la == keyword && previous != End) {
                opened++;
            }

            if (la == End && previous == Colon && TokenStream.LA(i + 1) == keyword) {
                closed++;
            }

            previous = la;
            i++;
        }
    }
}

// ============================================================
// Parser Rules
// ============================================================

program: line* EOF;

// A line may hold nothing but colons, as in '100 ::'.
line: lineNumber? stmtlist? Newline | lineNumber? Colon+ Newline;

stmtlist: Colon* stmt (Colon+ stmt)* Colon*;

plainStmtlist: Colon* stmt (Colon+ stmt)*;

stmt:
    simpleStmt     # SimpleStatement
    | procedureDef # ProcedureDefinitionStmt
    | functionDef  # FunctionDefinitionStmt
    | forStmt      # ForStatement
    | repeatStmt   # RepeatStatement
    | ifStmt       # IfStatement
    | selectStmt   # SelectStatement
    | whenStmt     # WhenStatement
;

simpleStmt:
    Dimension dimList                                                       # Dim
    | Local localList                                                       # LocalDecl
    | (Implic | ImplicBool | ImplicDouble | ImplicLong) unparenthesizedlist # ImplicitDecl
    | manifestStmt                                                          # ManifestDecl
    | Refer unparenthesizedlist                                             # ReferenceDecl
    | Comment                                                               # Remark
    | Next ID                                                               # NextStmt
    | Exit ID                                                               # ExitStmt
    | gotoStmt                                                              # GotoStatement
    | gosubStmt                                                             # GosubStatement
    | onGotoStmt                                                            # OnGotoStatement
    | onGosubStmt                                                           # OnGosubStatement
    | Return expr?                                                          # ReturnStmt
    | Data exprList                                                         # DataStmt
    | Read lvalueList                                                       # ReadStmt
    | Restore expr?                                                         # RestoreStmt
    | assignmentStmt                                                        # AssignmentStatement
    | channelProcCallStmt                                                   # ChannelProcCall
    | procedureCallStmt                                                     # ProcedureCallStatement
;

// ============================================================
// GO TO / GO SUB
// ============================================================

gotoStmt: Go To expr | GoTo expr;

gosubStmt: Go Sub expr | GoSub expr;

onGotoStmt: On expr (Go To | GoTo) exprList;

onGosubStmt: On expr (Go Sub | GoSub) exprList;

// ============================================================
// Assignment / calls
// ============================================================

assignmentStmt: lvalue Equal expr;

// Procedure call with leading channel argument e.g. PRINT #1, x
channelProcCallStmt: ID chanArg stmtTail?;

// Ordinary procedure call — arglist is optional to allow bare calls like CLS, STOP
procedureCallStmt: ID stmtArglist?;

lvalue: postfixName;

lvalueList: lvalue (Comma lvalue)*;

stmtArglist: parenthesizedlist | stmtTail;

stmtTail: stmtSegment+;

stmtSegment: separator stmtArg? | stmtArg;

// CONNECT #4 TO #3 joins two channels.
stmtArg: chanArg (To chanArg)? | toChanArg | rangedExpr;

toChanArg: To expr;

// SAVE f$, 100 TO names every line from 100 on.
rangedExpr: expr (To expr?)?;

chanArg: Hash expr;

arg: chanArg | expr;

// ============================================================
// Identifier / postfix forms
// ============================================================

// A second bracket group slices an element: c$(i)(a TO b) is c$(i, a TO b).
postfixName: ID postfixArg? postfixArg?;

// A bracket group after a string literal picks characters from it: "JanFebMar"(m*3-2 TO m*3).
stringSlice: String LeftParen postfixArgItem RightParen;

postfixArg: LeftParen postfixArgList? RightParen;

// A resident function may take ';', '\' or '!' between its arguments, or a leading separator,
// as in FLEN(\file$). Semantic analysis rejects them in subscripts.
postfixArgList: separator* postfixArgItem (separator+ postfixArgItem)*;

// Either end of a slice may be left out: a$( TO 3), a$(4 TO), a$( TO ).
postfixArgItem: chanArg | expr (To expr?)? | To expr?;

// ============================================================
// Procedure / Function definitions
// ============================================================

procedureDef:
    Define ProcedureKw ID formalParams Newline definitionBodyLine* lineNumber? endDef ID?
;

functionDef:
    Define FunctionKw ID formalParams Newline definitionBodyLine* lineNumber? endDef ID?
;

definitionBodyLine: {!IsEndDefLineAhead()}? line;

// Formal parameters are plain identifiers only — not full expressions
formalParams: (LeftParen ID (Comma ID)* RightParen)?;

// ============================================================
// Compound end-markers as parser rules
// (avoids multi-word lexer tokens with embedded spaces)
// ============================================================

endDef: End Define;

endFor: End For;

endRepeat: End Repeat;

endIf: End If;

endSelect: End SelectKw;

// END_WHEN is the Turbo toolkit's name for END WHEN, as WHEN_ERROR is for WHEN ERROR.
endWhen: End When | EndWhenKw;

// ============================================================
// Control flow
// ============================================================

// The list may mix values and ranges in any order, and each range has its own STEP:
// FOR i = 1, 3 TO 9 STEP 2, 20 TO 30.
forStmt:
    For ID Equal forItem (Comma forItem)* (
        Colon Comment Newline forBody // long form + trailing remark
        | Colon endFor ID? // short form, empty body
        | Colon stmtlist (Colon endFor ID?)? // short form, optional trailing END FOR
        | Newline forBody // long form
    )
;

forItem: forStartExpr (To forEndExpr (Step forStepExpr)?)?;

forStartExpr: expr;

forEndExpr: expr;

forStepExpr: expr;

forBody: forBodyLine*? forTerminator;

forBodyLine:
    lineNumber? plainStmtlist? Newline
    | lineNumber? Colon+ Newline
;

forTerminator:
    lineNumber? endFor ID? (Colon stmtlist)?
    | lineNumber? plainStmtlist Colon endFor ID? (Colon stmtlist)?
    | lineNumber? Next ID (Colon stmtlist)?
    | lineNumber? plainStmtlist Colon Next ID (Colon stmtlist)?
;

repeatStmt:
    Repeat ID (
        Colon stmtlist (Colon endRepeat ID?)? // short form
        | (Colon Comment)? Newline repeatBodyLine* repeatTerminator
    )
;

repeatBodyLine: {!IsEndRepeatLineAhead()}? line;

repeatTerminator:
    lineNumber? endRepeat ID?
    | lineNumber? plainStmtlist Colon endRepeat ID?
;

ifStmt:
    If expr (
        // Long form. As in Turbo, "IF a:" with nothing after the colon opens one too.
        (Then | Colon)? Newline ifBlock elseBlock? ifTerminator
        // Short form; an END IF on the same line closes it, and the line's later
        // statements run whatever the condition.
        | (Then | Colon) thenStmts (Colon Else (Colon? elseStmts)?)? (Colon endIf)?
        // The THEN part may be empty: "IF a: ELSE b" and "IF a THEN : ELSE b".
        | (Then | Colon) Colon* Else (Colon? elseStmts)? (Colon endIf)?
    )
;

thenStmts: stmtlist;

elseStmts: stmtlist;

ifBlock: ifBodyLine*;

elseBlock: lineNumber? Else Newline elseBodyLine*;

ifBodyLine: {!IsElseLineAhead() && !IsEndIfLineAhead()}? line;

elseBodyLine: {!IsEndIfLineAhead()}? line;

ifTerminator:
    lineNumber? endIf
    | lineNumber? plainStmtlist Colon endIf
;

// SELect ON expr
//   ON expr = range : stmts
//   = range : stmts
//   ...
// END SELect
//
// The short form is all on one line: SELect ON x = 1, 5 TO 9 : stmts, or with its clauses
// after a colon: SELect ON x : =1 : stmts : =2 : stmts. ON may be left out of either form.
selectStmt:
    SelectKw On? expr (Colon+ Comment?)? Newline selectBodyItem* lineNumber? endSelect
    | SelectKw On? postfixName Colon* selectClauseHead+ (Colon endSelect)?
;

selectBodyItem: {!IsEndSelectLineAhead()}? selectItem;

selectItem: onClause | compactOnClause | line;

onClause:
    lineNumber? On expr Equal selectRangeList clauseStmts? selectClauseHead* Newline
;

compactOnClause:
    lineNumber? selectClauseHead+ Newline compactClauseBodyLine*
;

// One line may hold several clauses: =1 : a : =2 : b.
selectClauseHead: (On postfixName)? Equal selectRangeList clauseStmts?;

// "=1:" may end at its colon, with its statements on the following lines.
clauseStmts: Colon+ stmtlist?;

selectRangeList: rangeexpr (Comma rangeexpr)*;

compactClauseBodyLine:
    {!IsSelectClauseHeaderAhead() && !IsEndSelectLineAhead()}? line
;

dimList: dimItem (Comma dimItem)*;

dimItem: ID LeftParen exprList RightParen;

// WHEN ERROR ... END WHEN
// WHEN expr  ... END WHEN
whenStmt: (When ErrorKw | WhenErrorKw Integer?) Newline whenBodyLine* lineNumber? endWhen # WhenErrorStmt
    | When expr Newline whenBodyLine* lineNumber? endWhen                        # WhenCondStmt
;

whenBodyLine: {!IsEndWhenLineAhead()}? line;

// ============================================================
// Expressions
// ============================================================

exprList: expr (Comma expr)*;

expr: orExpr;

orExpr: andExpr ((Or | PipePipe | Xor | XorSym) andExpr)*;

andExpr: notExpr ((And | AmpAmp) notExpr)*;

// ~~ (bitwise NOT) shares NOT's priority, as in Turbo's parser.
notExpr: (Not | TildeTilde) notExpr | compareExpr;

// The priorities are SuperBASIC's, which Turbo's parser shares (priority%, P 11246): from the
// highest, unary + and -, &, INSTR, ^, * / DIV MOD, + -, comparisons, NOT, AND, OR and XOR.
// So "n="&a+1 is ("n="&a)+1, and a$ INSTR b$ - 1 is (a$ INSTR b$) - 1.

// Includes == case-sensitive equality
compareExpr:
    addExpr (
        (
            Equal
            | NotEqual
            | Less
            | LessEqual
            | Greater
            | GreaterEqual
            | CaseSensEq
        ) addExpr
    )*
;

addExpr: mulExpr ((Plus | Minus) mulExpr)*;

mulExpr: powExpr ((Multiply | Divide | Mod | Div) powExpr)*;

powExpr: instrExpr (Caret instrExpr)*;

instrExpr: concatExpr (Instr concatExpr)*;

concatExpr: unaryExpr (Amp unaryExpr)*;

// Unary minus/plus handled here — NOT in the Real lexer rule. After another operator NOT still
// takes everything of a higher priority: x = NOT a + b is x = (NOT (a + b)).
unaryExpr: (Plus | Minus) unaryExpr | (Not | TildeTilde) compareExpr | primary;

primary:
    Integer
    | HexInteger
    | Real
    | stringSlice
    | String
    | LeftParen expr RightParen
    | postfixName
;

// ============================================================
// Shared sub-rules
// ============================================================

parenthesizedlist: LeftParen expr (separator expr)* RightParen;

unparenthesizedlist: expr (separator expr)*;

localList: localItem (Comma localItem)*;

localItem: ID (LeftParen exprList RightParen)?;

manifestStmt: Manifest Colon manifestItem (Colon manifestItem)*;

manifestItem: ID Equal expr;

separator: Comma | Bang | Semi | Backslash;

// REMAINDER is the catch-all clause in SELect ON
rangeexpr: expr To expr | expr | Remainder;

lineNumber: Integer;

// ============================================================
// Lexer Rules
// ============================================================

// ---------- Single-word keywords ----------
// All compound end-markers are handled at the parser level
// so no multi-word tokens with embedded spaces appear here.

Define: 'DEF' ('INE')?;
ProcedureKw: 'PROC' ('EDURE')?;
// SuperBASIC's FuNction and LOCal may be shortened to their capitals, FN and LOC.
FunctionKw: 'FUNC' ('TION')? | 'FN';
End: 'END';
SelectKw: 'SEL' ('ECT')?;
ErrorKw: 'ERROR';
WhenErrorKw: 'WHEN_ERROR';
EndWhenKw: 'END_WHEN';

Refer: 'REFERENCE';
Implic: 'IMPLICIT%' | 'IMPLICIT$';
ImplicBool: 'IMPLICITB';
ImplicDouble: 'IMPLICITD';
ImplicLong: 'IMPLICITL';
Local: 'LOC' ('AL')?;
Dimension: 'DIM';
If: 'IF';
Else: 'ELSE';
Then: 'THEN';
On: 'ON';
For: 'FOR';
Next: 'NEXT';
To: 'TO';
Step: 'STEP';
Repeat: 'REP' ('EAT')?;
Exit: 'EXIT';
Until: 'UNTIL';
When: 'WHEN';
Return: 'RET' ('URN')?;
Go: 'GO';
GoTo: 'GOTO';
Sub: 'SUB';
GoSub: 'GOSUB';
Data: 'DATA';
Read: 'READ';
Restore: 'REST' ('ORE')?;
Remainder: 'REMAINDER';
Manifest: 'MANIFEST';

// ---------- Operators ----------
And: 'AND';
Or: 'OR';
Xor: 'XOR';
Not: 'NOT';
Mod: 'MOD';
Div: 'DIV';
Instr: 'INSTR';

// ---------- Multi-char symbols (longest match first) ----------
CaseSensEq: '==';
NotEqual: '<>';
LessEqual: '<=';
GreaterEqual: '>=';
Less: '<';
Greater: '>';
Equal: '=';
Plus: '+';
Minus: '-';
Multiply: '*';
Divide: '/';
XorSym: '^^';
Caret: '^';
Amp: '&';
AmpAmp: '&&';
PipePipe: '||';
Hash: '#';
Colon: ':';
Semi: ';';
Comma: ',';
Bang: '!';
Backslash: '\\';
TildeTilde: '~~';
Tilde: '~';
Question: '?';
Point: '.';
LeftParen: '(';
RightParen: ')';
LeftBracket: '[';
RightBracket: ']';

// ---------- Whitespace ----------
Whitespace: [ \t]+ -> skip;
Newline: '\r'? '\n';

// LET is legal but meaningless — skip it entirely
Let: 'LET' -> skip;

// ---------- Comments ----------
// REMark, or its short form REM, consumes to end of line as a single token.
// A name that only begins with it, such as remark_1 or remaining, is an ID, as on the QL.
Comment: 'REMark' (~[0-9A-Z_\r\n] ~[\r\n]*)? | 'REM' (~[0-9A-Z_%$\r\n] ~[\r\n]*)?;

// ---------- Identifiers ----------
// Must appear after ALL keyword rules so keywords take lexer precedence
ID: [A-Z_] [0-9A-Z_]* [%$]?;

// ---------- Literals ----------
Integer: DIGIT+;

HexInteger: '$' HEXDIGIT+;

// No leading minus — unaryExpr handles negation
// DIGIT* allows forms like .5
Real:
    DIGIT* Point DIGIT+ ([E] [+\-]? DIGIT+)?
    | DIGIT+ [E] [+\-]? DIGIT+
;

String: '"' ~["\r\n]* '"' | '\'' ~['\r\n]* '\'';

// ---------- Fragments ----------
fragment LETTER: [A-Z];
fragment DIGIT: [0-9];
fragment HEXDIGIT: [0-9A-F];