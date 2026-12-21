module ExtensionNames

open System
open System.IO

open Types
open SyntaxAst

// ExtensionNames decides which undeclared names in a program are keywords that a resident
// toolkit provides when the compiled program runs.
//
// Turbo takes every procedure and function loaded in the machine that runs it. SB has no such
// machine to ask, so it knows the published toolkits below and is told of any others. Unlike
// BuiltIns, these names are only reserved in a program that leaves them free: one that declares
// or assigns MORE keeps its own MORE.

let private names (text: string) =
    text.Split([| ' '; ','; ';'; '\t'; '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
    |> Array.map normalizeIdentifier
    |> Set.ofArray

/// Keywords of the ROMs and of widely used toolkits that BuiltIns does not already hold. Those of
/// Toolkit II and SMSQ/E are the ones in the procedure tables of the SMSQ/E source.
let toolkitNames =
    // The ROM's version string and network station, which SB's own runtimes do not have.
    names "NET VER$"
    // Toolkit II, and the later versions of it in SMSQ/E.
    + names """
        AJOB ALARM ALCHP ALTKEY BGET BIN BIN$ BPUT CDEC$ CHAR_DEF CHAR_INC CLCHP CLOCK COPY_H COPY_O
        CURDIS CURSEN CURSPRLOAD CURSPROFF CURSPRON DATAD$ DATA_USE DDOWN DEL_DEFB DESTD$ DEST_USE
        DLIST DNEXT DO DUP ED ERT ET EW EX EXF EXTRAS EX_M FBKDT FDAT FDEC$ FET FEW FEX FEXP$ FEX_M
        FLEN FMAKE_DIR FNAME$ FOPEN FOP_DIR FOP_IN FOP_NEW FOP_OVER FPOS FREE_MEM FSERVE FTEST FTYP
        FUPDT FVERS FXTRA GET HEX HEX$ HGET HPUT IDEC$ JOB$ JOBID JOBS LGET LPUT LRESPR MAKE_DIR
        NFS_USE NXJOB OJOB OPEN_DIR OPEN_OVER PARNAM$ PARSTR$ PARTYP PARUSE PJOB PRINT_USING PROGD$
        PROG_USE PUT RECHP RENAME RJOB SAVE_O SBYTES_O SET_FBKDT SET_FUPDT SET_FVERS SEXEC_O SPJOB
        SPL SPLF SPL_USE STAT SYSSPRLOAD TK2_EXT TRUNCATE UPUT VIEW WCOPY WDEL WDIR WGET WMON WPUT
        WREN WSTAT WTV"""
    // SBASIC and the rest of SMSQ/E.
    + names """
        ALPHA_BLEND BGCOLOUR_24 BGCOLOUR_QL BGIMAGE CACHE_OFF CACHE_ON CHK_HEAP COLOUR_24
        COLOUR_NATIVE COLOUR_PAL COLOUR_QL COPYBACK DAY% DEVTYPE DMEDIUM_DENSITY DMEDIUM_DRIVE$
        DMEDIUM_FORMAT DMEDIUM_FREE DMEDIUM_NAME$ DMEDIUM_RDONLY DMEDIUM_REMOVE DMEDIUM_TOTAL
        DMEDIUM_TYPE EOFW EPROM_LOAD FSEND_EVENT HOME_CSET HOME_CURR$ HOME_DEF HOME_DIR$ HOME_FILE$
        HOME_SET HOME_VER$ INSTR_CASE IO_PRIORITY JOB_NAME LANGUAGE LANGUAGE$ LANG_USE MACHINE
        MONTH% OUTLN PALETTE_8 PALETTE_QL PEEKS PEEKS$ PEEKS_F PEEKS_L PEEKS_W POKES POKES$ POKES_F
        POKES_L POKES_W POKE_F PROCESSOR PROT_DATE PROT_MEM QLOAD QLRUN QMERGE QMRUN QSAVE QSAVE_O
        QUIT RCNT_ADDF RCNT_GALJ RCNT_GALL RCNT_GARJ RCNT_GARR RCNT_GFFA$ RCNT_GFFJ$ RCNT_HASH$
        RCNT_INFO RCNT_JOBS RCNT_LOAD RCNT_REMV RCNT_SAVE RCNT_SYNC RESET SBASIC SCR_BASE SCR_LLEN
        SCR_XLIM SCR_YLIM SEND_EVENT SERIALIZED TRA WAIT_EVENT WEEKDAY% WRITETHROUGH YEAR%"""
    // The Pointer Environment, Hotkey System, Window Manager and display.
    + names """
        A_EMULATOR CKEYOFF CKEYON DISP_BLANK DISP_COLOUR DISP_INVERSE DISP_MODE DISP_RATE DISP_SIZE
        DISP_TYPE EXEP FEP HOT_CHP HOT_CHP1 HOT_CMD HOT_DO HOT_GETSTUFF$ HOT_GO HOT_KEY HOT_LIST
        HOT_LOAD HOT_LOAD1 HOT_NAME$ HOT_OFF HOT_PICK HOT_REMV HOT_RES HOT_RES1 HOT_SET HOT_STOP
        HOT_STUFF HOT_THING HOT_THING1 HOT_TYPE HOT_WAKE MOUSE_SPEED MOUSE_STUFF PE_BGOFF PE_BGON
        SP_GET SP_GETCOUNT SP_JOBOWNPAL SP_JOBPAL SP_RESET SP_SET TH_FIX WM_BLOCK WM_BORDER WM_INK
        WM_MOVEALPHA WM_MOVEMODE WM_PAPER WM_STRIP"""
    // Device drivers.
    + names """
        DEV_LIST DEV_NEXT DEV_USE DEV_USE$ DEV_USEN FLP_DENSITY FLP_DRIVE FLP_DRIVE$ FLP_SEC
        FLP_START FLP_STEP FLP_TRACK FLP_USE KBD_TABLE PAR_ABORT PAR_BUFF PAR_CLEAR PAR_PULSE
        PAR_USE PAR_WAIT PRT_ABORT PRT_BUFF PRT_CLEAR PRT_USE PRT_USE$ RAM_USE SER_ABORT SER_BUFF
        SER_CDEOF SER_CLEAR SER_FLOW SER_PAUSE SER_ROOM SER_USE WIN_DRIVE WIN_DRIVE$ WIN_FORMAT
        WIN_REMV WIN_SLUG WIN_START WIN_STOP WIN_USE WIN_WP"""
    // Keywords of one machine's SMSQ/E: Atari, Q40, Q68, QL-SD, QPC, QXL and SMSQmulator.
    + names """
        ALFM A_MACHINE A_PROCESSOR CARD_CREATE CARD_DIR$ CARD_INIT CARD_RENF CD_ALLTIME CD_CLOSE
        CD_EJECT CD_FIRSTTRACK CD_HOUR CD_HSG2RED CD_INIT CD_ISCLOSED CD_ISINSERTED CD_ISPAUSED
        CD_ISPLAYING CD_LASTTRACK CD_LENGTH CD_MINUTE CD_PLAY CD_RED2HSG CD_RESUME CD_SECOND CD_STOP
        CD_TRACK CD_TRACKLENGTH CD_TRACKSTART CD_TRACKTIME DISP_UPDATE DOS_DRIVE DOS_DRIVE$ DOS_USE
        EMU_EXIT EMU_HOSTOS$ EMU_MINIMIZE EMU_NETADDR$ EMU_NETNAME$ EMU_SYNCSCRAP EMU_SYNCSCRAP_STOP
        EMU_VER$ EMU_WINDOWTITLE FAT_DRIVE FAT_DRIVE$ FAT_USE FAT_WP FREE_FMEM I2POLL JTMRGET
        JTMRSET JVAIEFP JVAMBAR JVAQLFP JVASGET JVASPUT JVAVOL JVA_EXIT JVA_HOSTOS$ JVA_IEFP
        JVA_IS_QLSCREMU% JVA_MBAR JVA_MBAR_STATUS JVA_MINIMIZE JVA_NETADDR$ JVA_NETNAME$ JVA_POPUP
        JVA_QLFP JVA_QLSCREMU JVA_SCRUPDT JVA_SGET JVA_SOUNDING JVA_SPUT JVA_SYNCSCRAP
        JVA_SYNCSCRAP_STOP JVA_TMRGET JVA_TMRSET JVA_VER$ JVA_VOL JVA_WINDOWTITLE KILLSOUND
        MEMD_WRITE MEM_USE MEM_USE$ NFA_USE NFA_USE$ PAR_DEFAULTPRINTER$ PAR_GETFILTER
        PAR_GETPRINTER$ PAR_PRINTERCOUNT PAR_PRINTERNAME$ PAR_SETFILTER PAR_SETPRINTER QPC_CMDLINE$
        QPC_EXEC QPC_EXIT QPC_HOSTOS QPC_MAXIMIZE QPC_MINIMIZE QPC_MSPEED QPC_NETNAME$ QPC_QLSCREMU
        QPC_RESTORE QPC_SYNCSCRAP QPC_VER$ QPC_WINDOWSIZE QPC_WINDOWTITLE QUB_DRIVE QUB_DRIVE$
        QUB_USE QUB_WP QUERY_JAVA QXL_EXT RES_128 RES_SIZE SER_GETPORT$ SER_SETPORT SETRATE10
        SETRATE20 SFA_USE SFA_USE$ SOUNDFILE SOUNDFILE2 SOUNDFILE3 SOUNDSAMPLE SOUNDSAMPLE2
        SOUNDSAMPLE3 WIN_CHECK WIN_SAFE WIN_USE$"""
    // Turbo's parser functions for a vector address and a channel (P 12446-12448).
    + names "TURBO_CH TURBO_V"

/// The names given with --extensions: the words of a file, or of the text itself.
let parse (value: string) =
    names (if File.Exists value then File.ReadAllText value else value)

/// Every name a program uses, and those it gives a meaning of its own anywhere in it. A name
/// declared in one routine can be seen from others, as LOCal variables are, so one declaration
/// settles the name for the whole program.
let private usedAndDeclared (Program(_, lines)) =
    let used = Collections.Generic.HashSet<string>()
    let declared = Collections.Generic.HashSet<string>()
    let uses (name: string) = used.Add(normalizeIdentifier name) |> ignore
    let declares (name: string) = declared.Add(normalizeIdentifier name) |> ignore
    let rec expr node =
        match node with
        | GroupedExpr(_, _, inner)
        | UnaryExpr(_, _, _, inner) -> expr inner
        | SliceRange(_, _, lhs, rhs)
        | BinaryExpr(_, _, _, lhs, rhs) ->
            expr lhs
            expr rhs
        | Identifier(_, _, name) -> uses name
        | PostfixName(_, _, name, args) ->
            uses name
            args |> Option.iter exprs
        | NumberLiteral _
        | StringLiteral _ -> ()
    and exprs nodes = nodes |> List.iter expr
    let target node =
        match node with
        | Identifier(_, _, name)
        | PostfixName(_, _, name, _) -> declares name
        | _ -> ()
        expr node
    let rec line (Line(_, _, stmts)) = stmts |> List.iter stmt
    and block body =
        match body with
        | StatementBlock stmts -> stmts |> List.iter stmt
        | LineBlock lines -> lines |> List.iter line
    and call name args =
        uses name
        if normalizeIdentifier name = "INPUT" then args |> List.map withoutArgumentSeparator |> List.iter target else exprs args
    and stmt node =
        match node with
        | ProcedureDef(_, name, parameters, body, _, _)
        | FunctionDef(_, name, parameters, body, _, _) ->
            declares name
            parameters |> List.iter declares
            body |> List.iter line
        | DimStmt(_, items) ->
            for name, bounds in items do
                declares name
                exprs bounds
        | LocalStmt(_, items) ->
            for name, bounds in items do
                declares name
                bounds |> Option.iter exprs
        | ImplicitStmt(_, _, items) -> items |> List.iter declares
        | ManifestStmt(_, items) ->
            for name, value in items do
                declares name
                expr value
        | Assignment(_, lhs, rhs) ->
            target lhs
            expr rhs
        | ReadStmt(_, targets) -> targets |> List.iter target
        | ForStmt(_, name, prefix, start, finish, suffix, step, body, _) ->
            declares name
            exprs (prefix @ [ start; finish ] @ suffix @ Option.toList step)
            block body
        | RepeatStmt(_, name, body, _) ->
            declares name
            block body
        | ProcedureCall(_, name, args) -> call name args
        | ChannelProcedureCall(_, name, channel, args)
        | ImplicitChannelProcedureCall(_, name, channel, args) ->
            expr channel
            call name args
        | IfStmt(_, condition, thenBlock, elseBlock) ->
            expr condition
            block thenBlock
            elseBlock |> Option.iter block
        | SelectStmt(_, selector, clauses) ->
            expr selector
            for SelectClause(_, _, range, body) in clauses do
                expr range
                body |> Option.iter block
        | WhenStmt(_, condition, body, _) ->
            condition |> Option.iter expr
            body |> List.iter line
        | ReferenceStmt(_, items)
        | DataStmt(_, items) -> exprs items
        | GotoStmt(_, target)
        | GosubStmt(_, target) -> expr target
        | OnGotoStmt(_, selector, targets)
        | OnGosubStmt(_, selector, targets) -> exprs (selector :: targets)
        | ReturnStmt(_, value)
        | RestoreStmt(_, value) -> value |> Option.iter expr
        | ExitStmt _
        | NextStmt _
        | Remark _ -> ()
    lines |> List.iter line
    set used, set declared

/// The extension keywords a program calls: the known names, and those the user gave, that the
/// program uses without declaring them.
let usedBy (declaredByUser: Set<string>) (ast: Ast) =
    let used, declared = usedAndDeclared ast
    Set.difference (Set.intersect used (Set.union toolkitNames declaredByUser)) declared
