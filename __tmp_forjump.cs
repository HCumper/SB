using System;
using System.Collections.Generic;
using SBGeneratedRuntime;
using static SBGeneratedRuntime.GeneratedRuntime;

public static class SB
{
    private static readonly Cell v0_I = new Cell();

    private static readonly object?[] __data = new object?[] {  };
    private static readonly Dictionary<int, int> __restorePoints = new Dictionary<int, int> {  };

    #warning Main contains numbered line targets inside structured scopes. Generated C# lowers those scopes to flat labels so jumps compile, but runtime behavior may differ from the interpreter.
    public static void Main()
    {
        InitializeProgramState(__data, __restorePoints);
        RegisterGlobal("I", v0_I);
        v0_I.Value = null;
        void __run()
        {
            var __loop0Initialized = false;
            var __loop0Index = 0;
            var __loop0End = 0;
            var __loop0Step = 0;
            int? __dispatchLine = null;
            __dispatch: ;
            if (__dispatchLine.HasValue)
            {
                var __targetLine = __dispatchLine.Value;
                __dispatchLine = null;
                switch (__targetLine)
                {
                    case 10: goto line_10;
                    case 20: goto line_20;
                    case 100: goto line_100;
                    case 120: goto line_120;
                    case 130: goto line_130;
                    default: throw new InvalidOperationException($"Target line {__targetLine} does not exist.");
                }
            }
            __stmt0: ;
            line_10: ;
            __stmt1: ;
            __dispatchLine = 100;
            goto __dispatch;
            __stmt2: ;
            line_20: ;
            __stmt3: ;
            __loop0Test: ;
            if (!__loop0Initialized)
            {
                __loop0Step = AsInt(1);
                __loop0End = AsInt(2);
                __loop0Index = AsInt(1);
                __loop0Initialized = true;
            }
            if (!(__loop0Step >= 0 ? __loop0Index <= __loop0End : __loop0Index >= __loop0End)) goto __loop0Exit;
            __loop0Body: ;
            v0_I.Value = __loop0Index;
            __stmt8: ;
            line_100: ;
            __stmt9: ;
            ExecuteBuiltInStatement("PRINT", null, v0_I.Value);
            __loop0Next: ;
            __loop0Index += __loop0Step;
            goto __loop0Test;
            __loop0Exit: ;
            __loop0Initialized = false;
            __stmt4: ;
            line_120: ;
            __stmt5: ;
            ExecuteBuiltInStatement("PRINT", null, "AFTER");
            __stmt6: ;
            line_130: ;
            __stmt7: ;
            ExecuteBuiltInStatement("STOP", null);
        }
        try
        {
            __run();
        }
        catch (OperationCanceledException)
        {
        }
    }
}
