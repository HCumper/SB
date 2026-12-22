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

/// The word of --extensions that takes every procedure and function a program calls without
/// defining it as a toolkit keyword.
[<Literal>]
let anyUndefined = "*"

/// How an undefined name appears where it is used: called, as a procedure or with arguments; a
/// string name with the one argument that could be a character or slice of a variable, a$(n) or
/// a$(1 TO 4); read as a value; or passed whole as an argument to the named routine or array.
type private NameUse =
    | Called
    | Sliced
    | Read
    | Passed of routine: string

/// Every name a program uses, and those it gives a meaning of its own anywhere in it. A name
/// declared in one routine can be seen from others, as LOCal variables are, so one declaration
/// settles the name for the whole program. Also the arrays it dimensions, and each use of a
/// name in order: whether it is called, sliced, read or passed whole to a routine that is not a
/// built-in. Such a routine may set its parameter, so p e can be what gives e its value.
let private usedAndDeclared (Program(_, lines)) =
    let used = Collections.Generic.HashSet<string>()
    let declared = Collections.Generic.HashSet<string>()
    let arrays = Collections.Generic.HashSet<string>()
    let nameUses = Collections.Generic.List<string * SourcePosition * NameUse>()
    let uses (name: string) = used.Add(normalizeIdentifier name) |> ignore
    let declares (name: string) = declared.Add(normalizeIdentifier name) |> ignore
    let note (name: string) position nameUse =
        if name <> "" then nameUses.Add((normalizeIdentifier name, position, nameUse))
    let rec wholeName node =
        match node with
        | UnaryExpr(_, _, ("#" | "," | ";" | "\\" | "!"), inner) -> wholeName inner
        | Identifier(_, position, name)
        | PostfixName(_, position, name, None) -> Some(name, position)
        | _ -> None
    let rec expr node =
        match node with
        | GroupedExpr(_, _, inner)
        | UnaryExpr(_, _, _, inner) -> expr inner
        | SliceRange(_, _, lhs, rhs)
        | BinaryExpr(_, _, _, lhs, rhs) ->
            expr lhs
            expr rhs
        | Identifier(_, position, name)
        | PostfixName(_, position, name, None) ->
            uses name
            note name position Read
        | PostfixName(_, position, name, Some args) ->
            uses name
            let sliced =
                match args with
                | [ UnaryExpr(_, _, ("#" | "," | ";" | "\\" | "!"), _) ] -> false
                | [ _ ] -> name.EndsWith '$'
                | _ -> false
            note name position (if sliced then Sliced else Called)
            arguments name args
        | NumberLiteral _
        | StringLiteral _ -> ()
    and exprs nodes = nodes |> List.iter expr
    // A built-in takes values. TURBO_V takes a name, whose vector address it gives.
    and arguments routine args =
        match normalizeIdentifier routine with
        | "TURBO_V" -> args |> List.iter named
        | _ when Option.isSome (BuiltIns.tryFind routine) -> exprs args
        | _ ->
            for arg in args do
                match wholeName arg with
                | Some(name, position) ->
                    uses name
                    note name position (Passed(normalizeIdentifier routine))
                | None -> expr arg
    and named node =
        match wholeName node with
        | Some(name, _) -> uses name
        | None -> expr node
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
    and call position name args =
        uses name
        note name position Called
        if normalizeIdentifier name = "INPUT" then args |> List.map withoutArgumentSeparator |> List.iter target else arguments name args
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
                arrays.Add(normalizeIdentifier name) |> ignore
                exprs bounds
        | LocalStmt(_, items) ->
            for name, bounds in items do
                declares name
                bounds |> Option.iter (fun bounds ->
                    arrays.Add(normalizeIdentifier name) |> ignore
                    exprs bounds)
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
        | ProcedureCall(position, name, args) -> call position name args
        | ChannelProcedureCall(position, name, channel, args)
        | ImplicitChannelProcedureCall(position, name, channel, args) ->
            expr channel
            call position name args
        | IfStmt(_, condition, thenBlock, elseBlock) ->
            expr condition
            block thenBlock
            elseBlock |> Option.iter block
        | SelectStmt(_, selector, clauses) ->
            expr selector
            for SelectClause(_, _, range, body) in clauses do
                match range with
                | Identifier(_, _, name) when normalizeIdentifier name = "REMAINDER" -> ()
                | _ -> expr range
                body |> Option.iter block
        | WhenStmt(_, condition, body, _) ->
            condition |> Option.iter expr
            body |> List.iter line
        | ReferenceStmt(_, items)
        | DataStmt(_, items) -> items |> List.iter named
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
    set used, set declared, set arrays, List.ofSeq nameUses

let private isPassed = function Passed _ -> true | _ -> false

/// Each name the program uses that it does not define, with where it is first used and how it
/// is used: no DEFine, assignment or declaration in the program gives it a meaning, and it is
/// not a built-in. An index of a dimensioned array, or of a sliced variable, is read, not passed.
let private undefinedUses ast =
    let _, declared, arrays, nameUses = usedAndDeclared ast
    let indexesRead indexed =
        List.map (fun (name, position, nameUse) ->
            match nameUse with
            | Passed routine when Set.contains routine indexed -> name, position, Read
            | _ -> name, position, nameUse)
    let undefined =
        nameUses
        |> List.filter (fun (name, _, _) -> not (declared.Contains name) && Option.isNone (BuiltIns.tryFind name))
        |> indexesRead arrays
    let slicedVariables =
        undefined
        |> List.groupBy (fun (name, _, _) -> name)
        |> List.filter (fun (_, uses) ->
            let has test = uses |> List.exists (fun (_, _, nameUse) -> test nameUse)
            has ((=) Sliced) && has isPassed && not (has ((=) Called)))
        |> List.map fst
        |> Set.ofList
    undefined
    |> indexesRead slicedVariables
    |> List.groupBy (fun (name, _, _) -> name)
    |> List.map (fun (name, nameUses) ->
        let _, position, _ = List.head nameUses
        name, position, nameUses |> List.map (fun (_, _, nameUse) -> nameUse))

/// The names that --extensions=* takes as toolkit keywords, with where each is first used: those
/// the program calls, and those it reads as a value, without defining them. A name it also
/// passes whole to a routine is a variable instead, as GET #3,x : PRINT x reads what GET sets;
/// so is a string name it slices, as GET #3,a$ : PRINT a$(1 TO 4) does.
let undefinedIn (ast: Ast) =
    undefinedUses ast
    |> List.filter (fun (_, _, nameUses) ->
        nameUses |> List.contains Called
        || not (nameUses |> List.exists isPassed))
    |> List.map (fun (name, position, _) -> name, position)

/// The undefined names that a program only ever passes whole to routines, or also slices, with
/// where each is first used. --extensions=* leaves them as variables, which the routines may set,
/// though one could be a toolkit function: PRINT_USING #1,"##.#",RAMTOP. A device name such as
/// ser1 is left out, as it is passed as the name itself.
let possibleFunctionsIn (ast: Ast) =
    undefinedUses ast
    |> List.filter (fun (name, _, nameUses) ->
        nameUses |> List.exists isPassed
        && not (nameUses |> List.contains Called)
        && (nameUses |> List.forall isPassed || nameUses |> List.contains Sliced)
        && not (looksLikeDeviceName name))
    |> List.map (fun (name, position, _) -> name, position)

/// The extension keywords a program calls: the known names, and those the user gave, that the
/// program uses without declaring them. With --extensions=*, they include every name the program
/// calls or reads without defining it.
let usedBy (declaredByUser: Set<string>) (ast: Ast) =
    let used, declared, _, _ = usedAndDeclared ast
    let named = Set.difference (Set.intersect used (Set.union toolkitNames declaredByUser)) declared
    if declaredByUser.Contains anyUndefined then
        Set.union named (undefinedIn ast |> List.map fst |> Set.ofList)
    else
        named
