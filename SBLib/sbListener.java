// Generated from lib/sb.g4 by ANTLR 4.13.2
import org.antlr.v4.runtime.tree.ParseTreeListener;

/**
 * This interface defines a complete listener for a parse tree produced by
 * {@link sbParser}.
 */
public interface sbListener extends ParseTreeListener {
	/**
	 * Enter a parse tree produced by {@link sbParser#program}.
	 * @param ctx the parse tree
	 */
	void enterProgram(sbParser.ProgramContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#program}.
	 * @param ctx the parse tree
	 */
	void exitProgram(sbParser.ProgramContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#line}.
	 * @param ctx the parse tree
	 */
	void enterLine(sbParser.LineContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#line}.
	 * @param ctx the parse tree
	 */
	void exitLine(sbParser.LineContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#stmtlist}.
	 * @param ctx the parse tree
	 */
	void enterStmtlist(sbParser.StmtlistContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#stmtlist}.
	 * @param ctx the parse tree
	 */
	void exitStmtlist(sbParser.StmtlistContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Dim}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterDim(sbParser.DimContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Dim}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitDim(sbParser.DimContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Loc}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterLoc(sbParser.LocContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Loc}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitLoc(sbParser.LocContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Implicit}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterImplicit(sbParser.ImplicitContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Implicit}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitImplicit(sbParser.ImplicitContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Reference}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterReference(sbParser.ReferenceContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Reference}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitReference(sbParser.ReferenceContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Proc}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterProc(sbParser.ProcContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Proc}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitProc(sbParser.ProcContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Func}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterFunc(sbParser.FuncContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Func}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitFunc(sbParser.FuncContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Longfor}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterLongfor(sbParser.LongforContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Longfor}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitLongfor(sbParser.LongforContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Shortfor}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterShortfor(sbParser.ShortforContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Shortfor}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitShortfor(sbParser.ShortforContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Shortrepeat}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterShortrepeat(sbParser.ShortrepeatContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Shortrepeat}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitShortrepeat(sbParser.ShortrepeatContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Longrepeat}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterLongrepeat(sbParser.LongrepeatContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Longrepeat}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitLongrepeat(sbParser.LongrepeatContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Shortif}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterShortif(sbParser.ShortifContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Shortif}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitShortif(sbParser.ShortifContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Longif}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterLongif(sbParser.LongifContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Longif}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitLongif(sbParser.LongifContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Longselect}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterLongselect(sbParser.LongselectContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Longselect}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitLongselect(sbParser.LongselectContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Remark}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterRemark(sbParser.RemarkContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Remark}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitRemark(sbParser.RemarkContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Onselect}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterOnselect(sbParser.OnselectContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Onselect}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitOnselect(sbParser.OnselectContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Nextstmt}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterNextstmt(sbParser.NextstmtContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Nextstmt}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitNextstmt(sbParser.NextstmtContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Exitstmt}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterExitstmt(sbParser.ExitstmtContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Exitstmt}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitExitstmt(sbParser.ExitstmtContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Assignment}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterAssignment(sbParser.AssignmentContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Assignment}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitAssignment(sbParser.AssignmentContext ctx);
	/**
	 * Enter a parse tree produced by the {@code IdentifierOnly}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void enterIdentifierOnly(sbParser.IdentifierOnlyContext ctx);
	/**
	 * Exit a parse tree produced by the {@code IdentifierOnly}
	 * labeled alternative in {@link sbParser#stmt}.
	 * @param ctx the parse tree
	 */
	void exitIdentifierOnly(sbParser.IdentifierOnlyContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#prochdr}.
	 * @param ctx the parse tree
	 */
	void enterProchdr(sbParser.ProchdrContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#prochdr}.
	 * @param ctx the parse tree
	 */
	void exitProchdr(sbParser.ProchdrContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#funchdr}.
	 * @param ctx the parse tree
	 */
	void enterFunchdr(sbParser.FunchdrContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#funchdr}.
	 * @param ctx the parse tree
	 */
	void exitFunchdr(sbParser.FunchdrContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#identifier}.
	 * @param ctx the parse tree
	 */
	void enterIdentifier(sbParser.IdentifierContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#identifier}.
	 * @param ctx the parse tree
	 */
	void exitIdentifier(sbParser.IdentifierContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#parenthesizedlist}.
	 * @param ctx the parse tree
	 */
	void enterParenthesizedlist(sbParser.ParenthesizedlistContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#parenthesizedlist}.
	 * @param ctx the parse tree
	 */
	void exitParenthesizedlist(sbParser.ParenthesizedlistContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#unparenthesizedlist}.
	 * @param ctx the parse tree
	 */
	void enterUnparenthesizedlist(sbParser.UnparenthesizedlistContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#unparenthesizedlist}.
	 * @param ctx the parse tree
	 */
	void exitUnparenthesizedlist(sbParser.UnparenthesizedlistContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#separator}.
	 * @param ctx the parse tree
	 */
	void enterSeparator(sbParser.SeparatorContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#separator}.
	 * @param ctx the parse tree
	 */
	void exitSeparator(sbParser.SeparatorContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#constexpr}.
	 * @param ctx the parse tree
	 */
	void enterConstexpr(sbParser.ConstexprContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#constexpr}.
	 * @param ctx the parse tree
	 */
	void exitConstexpr(sbParser.ConstexprContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#rangeexpr}.
	 * @param ctx the parse tree
	 */
	void enterRangeexpr(sbParser.RangeexprContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#rangeexpr}.
	 * @param ctx the parse tree
	 */
	void exitRangeexpr(sbParser.RangeexprContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#terminator}.
	 * @param ctx the parse tree
	 */
	void enterTerminator(sbParser.TerminatorContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#terminator}.
	 * @param ctx the parse tree
	 */
	void exitTerminator(sbParser.TerminatorContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#lineNumber}.
	 * @param ctx the parse tree
	 */
	void enterLineNumber(sbParser.LineNumberContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#lineNumber}.
	 * @param ctx the parse tree
	 */
	void exitLineNumber(sbParser.LineNumberContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#endFor}.
	 * @param ctx the parse tree
	 */
	void enterEndFor(sbParser.EndForContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#endFor}.
	 * @param ctx the parse tree
	 */
	void exitEndFor(sbParser.EndForContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#endDef}.
	 * @param ctx the parse tree
	 */
	void enterEndDef(sbParser.EndDefContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#endDef}.
	 * @param ctx the parse tree
	 */
	void exitEndDef(sbParser.EndDefContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#endRepeat}.
	 * @param ctx the parse tree
	 */
	void enterEndRepeat(sbParser.EndRepeatContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#endRepeat}.
	 * @param ctx the parse tree
	 */
	void exitEndRepeat(sbParser.EndRepeatContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#endIf}.
	 * @param ctx the parse tree
	 */
	void enterEndIf(sbParser.EndIfContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#endIf}.
	 * @param ctx the parse tree
	 */
	void exitEndIf(sbParser.EndIfContext ctx);
	/**
	 * Enter a parse tree produced by {@link sbParser#endSelect}.
	 * @param ctx the parse tree
	 */
	void enterEndSelect(sbParser.EndSelectContext ctx);
	/**
	 * Exit a parse tree produced by {@link sbParser#endSelect}.
	 * @param ctx the parse tree
	 */
	void exitEndSelect(sbParser.EndSelectContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Not}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void enterNot(sbParser.NotContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Not}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void exitNot(sbParser.NotContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Instr}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void enterInstr(sbParser.InstrContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Instr}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void exitInstr(sbParser.InstrContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Parenthesized}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void enterParenthesized(sbParser.ParenthesizedContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Parenthesized}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void exitParenthesized(sbParser.ParenthesizedContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Term}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void enterTerm(sbParser.TermContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Term}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void exitTerm(sbParser.TermContext ctx);
	/**
	 * Enter a parse tree produced by the {@code Binary}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void enterBinary(sbParser.BinaryContext ctx);
	/**
	 * Exit a parse tree produced by the {@code Binary}
	 * labeled alternative in {@link sbParser#expr}.
	 * @param ctx the parse tree
	 */
	void exitBinary(sbParser.BinaryContext ctx);
}