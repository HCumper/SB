using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using SBRuntime;

namespace SBGeneratedRuntime;

public sealed class LoopControlException : Exception
{
    public LoopControlException(int loopId, bool isNext)
    {
        LoopId = loopId;
        IsNext = isNext;
    }

    public int LoopId { get; }
    public bool IsNext { get; }
}

public sealed class RetryControlException : Exception
{
    public RetryControlException(int? lineNumber)
    {
        LineNumber = lineNumber;
    }

    public int? LineNumber { get; }
}

public sealed class ContinueControlException : Exception
{
    public ContinueControlException(int? lineNumber)
    {
        LineNumber = lineNumber;
    }

    public int? LineNumber { get; }
}

// A routine's GO TO to a line of the main program, or a WHEN ERROR clause's from an error in the routine.
public sealed class LineJumpException : Exception
{
    public LineJumpException(int lineNumber)
    {
        LineNumber = lineNumber;
        Frames = GeneratedRuntime.CurrentFrames();
    }

    public int LineNumber { get; }

    // The routines' variables, which stay in force.
    public Dictionary<string, Cell>[] Frames { get; }
}

public enum ErrorActionKind
{
    Retry,
    Continue,
    Stop,
    Return
}

public readonly struct ErrorAction
{
    private ErrorAction(ErrorActionKind kind, int? lineNumber, object? value = null)
    {
        Kind = kind;
        LineNumber = lineNumber;
        Value = value;
    }

    public ErrorActionKind Kind { get; }
    public int? LineNumber { get; }
    public object? Value { get; }

    public static ErrorAction Retry(int? lineNumber) => new ErrorAction(ErrorActionKind.Retry, lineNumber);
    public static ErrorAction Continue(int? lineNumber) => new ErrorAction(ErrorActionKind.Continue, lineNumber);
    public static ErrorAction Stop() => new ErrorAction(ErrorActionKind.Stop, null);
    public static ErrorAction Return(object? value) => new ErrorAction(ErrorActionKind.Return, null, value);
}

public enum CellType
{
    // A parameter without % or $, which takes any value.
    Any,
    Integer,
    Float,
    String
}

// A variable or array element. DIM gives a string the most characters it can hold. A parameter that takes a
// variable by reference is the variable's own cell, so what is assigned to it becomes the variable's type.
public sealed class Cell
{
    private object? _value;

    public Cell(object? value = null, CellType type = CellType.Any)
    {
        _value = value;
        Type = type;
    }

    public CellType Type { get; }

    // As on the QL, a variable has the state of the last FOR loop that it was in, which the END FOR of any other loop
    // on it finds there.
    public ForState? Loop { get; set; }

    public object? Value
    {
        get => _value;
        set => _value = Type switch
        {
            CellType.Float => value is double ? value : GeneratedRuntime.AsDouble(value),
            CellType.Integer => GeneratedRuntime.AsInteger(value),
            CellType.String => Fitting(GeneratedRuntime.AsString(value)),
            _ => value is string text ? Fitting(text) : value
        };
    }

    // DIM gives a variable its array.
    public void SetArray(ArrayPart array) => _value = array;

    public int? MaxLength { get; set; }

    private string Fitting(string text) => text.Length > MaxLength ? text.Substring(0, MaxLength.Value) : text;
}

// A range among an array's or a string's subscripts: a(2 TO 4). Null stands for a bound that is left out.
public readonly record struct IndexRange(int? Start, int? Finish);

// A variable as an argument of a built-in, which reads it when all of the arguments have been worked out: one of them
// can call a function that changes it.
public sealed record Place(Cell Cell);

// A channel as a function's argument: INKEY$(#3).
public readonly record struct ChannelNumber(int Id);

// An array, or the part of one that a(1) or a(2 TO 4) is, which shares the array's elements.
public sealed class ArrayPart
{
    // For each dimension, its greatest index and how far apart its neighbouring indexes are among the elements.
    private readonly (int Bound, int Stride)[] _bounds;
    private readonly int _first;
    private readonly Cell?[] _elements;
    // The most characters of a string array's elements, the last bound of its DIM.
    private readonly int? _textLength;
    private readonly CellType _type;
    // The elements of an array that has not met its DIM yet, and so has no bounds.
    private readonly Dictionary<string, Cell>? _unbounded;

    public ArrayPart(CellType type, params int[] dimensions)
    {
        _type = type;
        var count = dimensions.Length;
        if (type == CellType.String && count > 1)
        {
            _textLength = RuntimeValues.dimensionedStringLength(dimensions[--count]);
        }

        _bounds = new (int, int)[count];
        var size = 1L;
        for (var i = count - 1; i >= 0; i--)
        {
            _bounds[i] = (dimensions[i], (int)size);
            size *= dimensions[i] + 1L;
            if (size > 100_000_000)
            {
                throw SuperBasicError.OutOfMemory();
            }
        }

        _elements = new Cell?[count == 0 ? 0 : size];
        _unbounded = count == 0 ? new Dictionary<string, Cell>() : null;
    }

    private ArrayPart(ArrayPart whole, int first, (int, int)[] bounds)
    {
        _type = whole._type;
        _elements = whole._elements;
        _textLength = whole._textLength;
        _first = first;
        _bounds = bounds;
    }

    public CellType Type => _type;

    // The bounds that DIMN gives.
    public IEnumerable<int> Dimensions
    {
        get
        {
            var bounds = _bounds.Select(bound => bound.Bound);
            return _textLength is int length ? bounds.Append(length) : bounds;
        }
    }

    // How many of the subscripts choose an element. One more is a character of a string.
    private int ElementIndexCount => _bounds.Length;

    // Finds the element, or the part, that subscripts name. For a string array the last one can be left over: with
    // DIM a$(2,3), a$(1) is a string and a$(1,2) its second character.
    public object Find(object?[] indexes, out object? character)
    {
        character = null;
        if (_unbounded is not null)
        {
            var key = GeneratedRuntime.ArrayKey(indexes);
            if (!_unbounded.TryGetValue(key, out var existing))
            {
                _unbounded[key] = existing = NewElement();
            }

            return existing;
        }

        var first = _first;
        List<(int, int)>? kept = null;
        for (var i = 0; i < indexes.Length; i++)
        {
            if (i == ElementIndexCount)
            {
                character = kept is null && _textLength.HasValue && i == indexes.Length - 1 ? indexes[i] : throw OutOfRange(indexes);
                break;
            }

            var (bound, stride) = _bounds[i];
            if (indexes[i] is IndexRange range)
            {
                var start = range.Start ?? 0;
                var finish = range.Finish ?? bound;
                if (start < 0 || start > finish || finish > bound)
                {
                    throw OutOfRange(indexes);
                }

                first += start * stride;
                (kept ??= new List<(int, int)>()).Add((finish - start, stride));
            }
            else
            {
                var index = GeneratedRuntime.AsInteger(indexes[i]);
                if (index < 0 || index > bound)
                {
                    throw OutOfRange(indexes);
                }

                first += index * stride;
            }
        }

        if (kept is null && indexes.Length >= ElementIndexCount)
        {
            return _elements[first] ??= NewElement();
        }

        return new ArrayPart(this, first, (kept ?? new List<(int, int)>()).Concat(_bounds.Skip(indexes.Length)).ToArray());
    }

    private Cell NewElement() =>
        new Cell(_type switch { CellType.String => string.Empty, CellType.Float => 0.0, _ => 0 }, _type) { MaxLength = _textLength };

    private static Exception OutOfRange(object?[] indexes) =>
        new IndexOutOfRangeException($"Array index {GeneratedRuntime.ArrayKey(indexes)} is out of range.");
}

// How far a FOR loop has come: the next of its values and ranges, and the last range that it came to.
public sealed class ForState(int id, int itemCount, bool isParameter)
{
    public int Id { get; } = id;
    public int ItemCount { get; } = itemCount;
    public bool IsParameter { get; } = isParameter;
    public int Item { get; set; }
    public bool HasRange { get; set; }
    public double Start { get; set; }
    public double End { get; set; }
    public double Step { get; set; }
}

// Steps a FOR loop over its values and ranges, which the program works out when the loop comes to them.
public sealed class ForLoop
{
    private readonly Cell _variable;
    private readonly bool _isInteger;
    private readonly int _id;
    private readonly bool _isParameter;
    private ForState _state;

    // The loop variable is a float, unless its name ends in %. As on the QL, it is cleared before the first
    // start is worked out: FOR n=n TO 5 starts from 0.
    public ForLoop(Cell variable, bool isInteger, int id, int itemCount, bool isParameter)
    {
        _variable = variable;
        _isInteger = isInteger;
        _id = id;
        _isParameter = isParameter;
        _state = _variable.Loop = new ForState(id, itemCount, isParameter);
        SetVariable(0);
    }

    // The next of the loop's values and ranges, or -1 when another loop has ended this one.
    public int Item { get; private set; }

    // Sets the variable for the next pass of the range that the loop is in, or returns false when it has to go
    // on to its next item. A range steps on from the variable, which the body may have changed, and after the
    // last pass the variable keeps the value it had there.
    public bool HasPass()
    {
        _state = _variable.Loop ?? throw SuperBasicError.NotFound();
        // A later FOR on the variable has taken it from this loop, which ends when that one has no more passes. When it
        // has, the QL goes on in that loop, even in a routine that has returned. That is an error here. The QL drops a
        // loop on a parameter when its routine returns, so that this one finds none.
        var isOther = _state.Id != _id;
        if (isOther && (_state.Item < _state.ItemCount || (_state.IsParameter && !_isParameter)))
        {
            throw SuperBasicError.NotFound();
        }

        if (_state.HasRange)
        {
            var value = RuntimeValues.nextForValue(GeneratedRuntime.AsDouble(_variable.Value), _state.End, _state.Step);
            if (!double.IsNaN(value))
            {
                SetVariable(isOther ? throw SuperBasicError.NotFound() : value);
                return true;
            }
        }

        Item = isOther ? -1 : _state.Item;
        return false;
    }

    // The same at a loop's end, which a GO TO can reach before the FOR has run.
    public static bool HasPass(ForLoop? loop) => loop is null ? throw SuperBasicError.NotFound() : loop.HasPass();

    // An item that is one value.
    public void Take(object? value)
    {
        SetVariable(GeneratedRuntime.AsDouble(value));
        _state.HasRange = false;
        _state.Item++;
    }

    // One that is a range: first its start, then its end, and then its step, which returns false when it has no pass.
    public void Start(object? start)
    {
        _state.Start = GeneratedRuntime.AsDouble(start);
        SetVariable(_state.Start);
    }

    public void End(object? end) => _state.End = GeneratedRuntime.AsDouble(end);

    public bool Step(object? step)
    {
        _state.Step = GeneratedRuntime.AsDouble(step);
        _state.HasRange = true;
        _state.Item++;
        return RuntimeValues.forLoopCovers(_state.Start, _state.End, _state.Step);
    }

    private void SetVariable(double value) =>
        _variable.Value = _isInteger ? (int)RuntimeValues.roundToInteger(value) : value;
}

public static class GeneratedRuntime
{
    private sealed class DynamicFrameScope : IDisposable
    {
        private readonly int _depth;

        public DynamicFrameScope(Dictionary<string, Cell> bindings)
        {
            _depth = __dynamicFrames.Count;
            __dynamicFrames.Add(bindings);
        }

        // Leaves the routine, with whatever GO TO has left in force in it.
        public void Dispose() => LeaveFrames(_depth);
    }

    private static readonly DateTime QlEpoch = new DateTime(1961, 1, 1, 0, 0, 0, DateTimeKind.Utc);
    private static readonly Dictionary<int, byte> __memory = new Dictionary<int, byte>();
    private static readonly Dictionary<int, QlFile> __files = new Dictionary<int, QlFile>();
    // The channels that are the console: the QL's first three, and those that OPEN gives a window.
    private static readonly HashSet<int> __consoleChannels = new HashSet<int> { 0, 1, 2 };
    private static readonly List<Dictionary<string, Cell>> __dynamicFrames = new List<Dictionary<string, Cell>>();
    private static readonly Dictionary<string, Cell> __globalCells = new Dictionary<string, Cell>(StringComparer.OrdinalIgnoreCase);
    private static Random __random = new QlRandom();
    private static int __screenMode = 4;
    private static DateTime __beepEnd = DateTime.MinValue;
    private static int __lastErrorNumber;
    private static string __lastErrorName = string.Empty;
    private static string __lastErrorDescription = string.Empty;
    private static int? __lastErrorLine;
    private static int? __lastRetryLine;
    private static int? __lastContinueLine;
    private static readonly Dictionary<int, (int Left, int Top)> __screenWindowOrigins = new Dictionary<int, (int Left, int Top)>();
    private static readonly Dictionary<int, (int X, int Y)> __screenCursors = new Dictionary<int, (int X, int Y)>();
    private static readonly Dictionary<int, (int X, int Y)> __graphicsCursors = new Dictionary<int, (int X, int Y)>();
    private static readonly Dictionary<int, HashSet<string>> __graphicsPixels = new Dictionary<int, HashSet<string>>();
    private static readonly Dictionary<int, int> __graphicsFillModes = new Dictionary<int, int>();
    private static readonly Dictionary<int, (double X, double Y, double Z)> __graphicsScales = new Dictionary<int, (double X, double Y, double Z)>();
    private static readonly Dictionary<int, int> __graphicsOverModes = new Dictionary<int, int>();
    private static readonly Dictionary<int, int> __graphicsUnderModes = new Dictionary<int, int>();
    private static readonly Dictionary<int, int> __graphicsFlashModes = new Dictionary<int, int>();
    private static readonly Dictionary<int, bool> __graphicsPenDownModes = new Dictionary<int, bool>();
    private static readonly Dictionary<int, double> __graphicsHeadings = new Dictionary<int, double>();
    private static readonly Dictionary<int, (int Width, int Height)> __screenCharacterSizes = new Dictionary<int, (int Width, int Height)>();
    private static readonly Dictionary<int, (int Font1, int Font2)> __screenCharacterFonts = new Dictionary<int, (int Font1, int Font2)>();
    private static readonly Dictionary<int, int> __screenScrollValues = new Dictionary<int, int>();
    private static readonly Dictionary<int, int?> __screenWidthValues = new Dictionary<int, int?>();
    private static readonly Dictionary<int, int> __screenPanValues = new Dictionary<int, int>();
    private static readonly Dictionary<int, int[]?> __screenRecolorValues = new Dictionary<int, int[]?>();
    private static readonly Dictionary<int, int[]?> __screenPaletteValues = new Dictionary<int, int[]?>();
    private static readonly Dictionary<int, int[]> __screenInkColors = new Dictionary<int, int[]>();
    private static readonly Dictionary<int, int> __screenPaperColors = new Dictionary<int, int>();
    private static readonly Dictionary<int, int[]> __screenStripColors = new Dictionary<int, int[]>();
    private static readonly Dictionary<int, (int Size, int? Color)> __screenBorderValues = new Dictionary<int, (int Size, int? Color)>();
    private static object?[] __data = Array.Empty<object?>();
    private static Dictionary<int, int> __restorePoints = new Dictionary<int, int>();
    private static int __dataPointer;
    private static object? __inputChannel;
    private static long __clockOffsetSeconds;

    public static void InitializeProgramState(object?[] data, Dictionary<int, int> restorePoints)
    {
        foreach (var file in __files.Values)
        {
            ((IDisposable)file).Dispose();
        }

        __files.Clear();
        __consoleChannels.Clear();
        __consoleChannels.UnionWith(new[] { 0, 1, 2 });
        __memory.Clear();
        __dynamicFrames.Clear();
        __globalCells.Clear();
        __random = new QlRandom();
        __screenMode = 4;
        __beepEnd = DateTime.MinValue;
        __lastErrorNumber = 0;
        __lastErrorName = string.Empty;
        __lastErrorDescription = string.Empty;
        __lastErrorLine = null;
        __lastRetryLine = null;
        __lastContinueLine = null;
        __screenWindowOrigins.Clear();
        __screenCursors.Clear();
        __graphicsCursors.Clear();
        __graphicsPixels.Clear();
        __graphicsFillModes.Clear();
        __graphicsScales.Clear();
        __graphicsOverModes.Clear();
        __graphicsUnderModes.Clear();
        __graphicsFlashModes.Clear();
        __graphicsPenDownModes.Clear();
        __graphicsHeadings.Clear();
        __screenCharacterSizes.Clear();
        __screenCharacterFonts.Clear();
        __screenScrollValues.Clear();
        __screenWidthValues.Clear();
        __screenPanValues.Clear();
        __screenRecolorValues.Clear();
        __screenPaletteValues.Clear();
        __screenInkColors.Clear();
        __screenPaperColors.Clear();
        __screenStripColors.Clear();
        __screenBorderValues.Clear();
        __data = data ?? Array.Empty<object?>();
        __restorePoints = restorePoints ?? new Dictionary<int, int>();
        __dataPointer = 0;
        __inputChannel = null;
        __clockOffsetSeconds = 0L;
    }

    public static int AsInt(object? value)
    {
        return value switch
        {
            null => 0,
            int i => i,
            double d => (int)RuntimeValues.roundToInteger(d),
            float f => (int)RuntimeValues.roundToInteger(f),
            string s => RuntimeValues.parseInteger(s),
            _ => 0
        };
    }

    // A value as a 16-bit integer. One that does not fit is SuperBASIC's overflow error.
    public static int AsInteger(object? value)
    {
        if (value is int integer && (short)integer == integer)
        {
            return integer;
        }

        if (value is string text)
        {
            return RuntimeValues.parseShortInteger(text);
        }

        var number = value is double d ? RuntimeValues.roundToInteger(d) : AsInt(value);
        return RuntimeValues.fitsInteger(number)
            ? (int)number
            : throw new OverflowException($"Overflow: {AsString(value)} does not fit an integer.");
    }

    // The result of integer arithmetic is an integer while it fits one: a%+1 is 32768, a float, when
    // a% is 32767. Only storing it in an integer overflows.
    public static object? IntegerResult(object? value)
    {
        var number = RuntimeValues.roundToInteger(AsDouble(value));
        return RuntimeValues.fitsInteger(number) ? (int)number : number;
    }

    // Division by zero, SQRT(-1) and the like are overflow errors.
    private static object? Finite(double value) =>
        double.IsFinite(value) ? value : throw new OverflowException("Overflow: a division by zero, or a value out of range.");

    public static double AsDouble(object? value)
    {
        return value switch
        {
            null => 0.0,
            int i => i,
            double d => d,
            float f => f,
            string s => RuntimeValues.parseNumber(s),
            _ => 0.0
        };
    }

    // Numbers become text as on the QL (RuntimeValues.formatNumber).
    public static string AsString(object? value) => value switch
    {
        null => string.Empty,
        string s => s,
        double d => RuntimeValues.formatNumber(d),
        float f => RuntimeValues.formatNumber(f),
        int i => RuntimeValues.formatNumber(i),
        IndexRange range => $"{range.Start} TO {range.Finish}",
        _ => Convert.ToString(value, CultureInfo.InvariantCulture) ?? string.Empty
    };

    public static object? CoerceAssignmentValue(string targetType, object? value) => targetType switch
    {
        "int" => AsInteger(value),
        "float" => AsDouble(value),
        "string" => AsString(value),
        _ => value
    };

    public static bool IsTrue(object? value)
    {
        return value switch
        {
            null => false,
            string s => !string.IsNullOrEmpty(s),
            _ => Math.Abs(AsDouble(value)) > double.Epsilon
        };
    }

    // Whether the values of a SELect clause match. As on the QL, an error in working them out is no error: they don't.
    public static object? FalseOnError(Func<object?> condition)
    {
        try
        {
            return condition();
        }
        catch (Exception ex) when (!IsControlFlowException(ex) && !ex.Data.Contains(RoutineErrorKey))
        {
            return 0;
        }
    }

    private const string RoutineErrorKey = "SB.RoutineError";

    // Calls a function of the program for such a value. An error in the function's own lines is an error.
    public static object? CallInRange(Cell[] args, Func<Cell[], object?> routine)
    {
        try
        {
            return routine(args);
        }
        catch (Exception ex) when (!IsControlFlowException(ex))
        {
            ex.Data[RoutineErrorKey] = true;
            throw;
        }
    }

    public static bool IsControlFlowException(Exception ex)
    {
        return ex is LoopControlException
            || ex is RetryControlException
            || ex is ContinueControlException
            || ex is LineJumpException
            || ex is OperationCanceledException;
    }

    // What the main program or a routine returns after a subroutine that it ran by itself.
    public static readonly object SubroutineReturned = new object();

    public static Exception EndOfProgram() => new OperationCanceledException("The program has ended.");

    public static Exception BadLine() => new SuperBasicError(-21, "ERR_BL", "Bad line of Basic");

    public static Exception ReturnOutsideRoutine() =>
        new SuperBasicError(-7, "ERR_NF", "RETurn outside a routine or a subroutine.");

    // The error of ON GO TO and ON GO SUB when their list has no such line.
    public static Exception OutsideList(int chosen) => new IndexOutOfRangeException($"ON {chosen} is out of range.");

    // The line that GO TO and the like go to: this one, or if it does not exist the next one that does. After the
    // last line the program ends.
    public static int FindLine(int[] lines, int line)
    {
        var index = Array.BinarySearch(lines, line);
        index = index < 0 ? ~index : index;
        return index < lines.Length ? lines[index] : throw EndOfProgram();
    }

    // Runs the main program from a line, or from its start, and goes on there after a routine's GO TO to it.
    public static object? RunMain(Func<int?, object?> run, int? line)
    {
        var depth = __dynamicFrames.Count;
        while (true)
        {
            try
            {
                return run(line);
            }
            catch (LineJumpException jump)
            {
                // The routines will not return, so one frame keeps their variables, the latest of each name.
                var joined = new Dictionary<string, Cell>(StringComparer.OrdinalIgnoreCase);
                foreach (var frame in jump.Frames.Skip(depth).Reverse())
                {
                    foreach (var binding in frame)
                    {
                        joined.TryAdd(binding.Key, binding.Value);
                    }
                }

                LeaveFrames(depth);
                __dynamicFrames.Add(joined);
                line = jump.LineNumber;
            }
        }
    }

    public static Dictionary<string, Cell>[] CurrentFrames() => __dynamicFrames.ToArray();

    private static void LeaveFrames(int depth)
    {
        if (__dynamicFrames.Count > depth)
        {
            __dynamicFrames.RemoveRange(depth, __dynamicFrames.Count - depth);
        }
    }

    public static string ArrayKey(object?[] indexes) =>
        string.Join(",", indexes.Select(index => index is IndexRange ? AsString(index) : AsInt(index).ToString(CultureInfo.InvariantCulture)));

    // Notes an error for ERNUM and the like, with the line it happened in.
    public static void RecordLastError(Exception ex, int? lineNumber, int? continueLineNumber)
    {
        __lastErrorLine = lineNumber;
        __lastRetryLine = lineNumber;
        __lastContinueLine = continueLineNumber;
        RecordLastError(ex);
    }

    // The same for an error in a WHEN_ERROR 1 clause, which keeps the line of the first.
    public static void RecordLastError(Exception ex)
    {
        var error = ex switch
        {
            SuperBasicError basic => (basic.Number, basic.Name, basic.Message),
            FileNotFoundException or DirectoryNotFoundException => (-7, "ERR_NF", "Not found"),
            NotSupportedException => (-19, "ERR_NI", "Not implemented"),
            ArithmeticException => (-18, "ERR_OV", "Overflow"),
            IndexOutOfRangeException => (-4, "ERR_OR", "Out of range"),
            ArgumentException => (-15, "ERR_BP", "Bad parameter"),
            InvalidOperationException invalid when invalid.Message.Contains("Memory address", StringComparison.OrdinalIgnoreCase) => (-15, "ERR_BP", "Bad parameter"),
            InvalidOperationException invalid when invalid.Message.Contains("Dynamic storage", StringComparison.OrdinalIgnoreCase) => (-15, "ERR_BP", "Bad parameter"),
            IOException => (-16, "ERR_FE", "File error"),
            _ => (-19, "ERR_NI", "Not implemented")
        };

        __lastErrorNumber = error.Item1;
        __lastErrorName = error.Item2;
        __lastErrorDescription = error.Item3;
    }

    public static string FormatLastError()
    {
        if (string.IsNullOrEmpty(__lastErrorDescription))
        {
            return string.Empty;
        }

        return __lastErrorLine.HasValue
            ? $"{__lastErrorDescription} ({__lastErrorNumber}) at line {__lastErrorLine.Value}"
            : $"{__lastErrorDescription} ({__lastErrorNumber})";
    }

    // A routine starts. One that calls itself too deeply runs out of memory, as on the QL.
    public static IDisposable PushDynamicFrame(Dictionary<string, Cell> bindings) =>
        System.Runtime.CompilerServices.RuntimeHelpers.TryEnsureSufficientExecutionStack()
            ? new DynamicFrameScope(bindings)
            : throw SuperBasicError.OutOfMemory();

    // Runs the program on a stack with room for as deep a recursion as the QL has memory for.
    public static void RunProgram(Action run)
    {
        System.Runtime.ExceptionServices.ExceptionDispatchInfo? failure = null;
        var thread = new System.Threading.Thread(
            () =>
            {
                try
                {
                    run();
                }
                catch (OperationCanceledException)
                {
                }
                catch (Exception ex)
                {
                    failure = System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(ex);
                }
            },
            256 * 1024 * 1024);
        thread.Start();
        thread.Join();
        failure?.Throw();
    }

    public static void RegisterGlobal(string name, Cell cell)
    {
        __globalCells[name] = cell;
    }

    // DIM empties the array and gives it its size, every time it runs. The last bound of a string array is the
    // length of its elements. An array without bounds has not met its DIM yet.
    public static void DimensionArray(Cell cell, CellType type, params object?[] bounds) =>
        cell.SetArray(new ArrayPart(type, bounds.Select(DimensionSize).ToArray()));

    public static void DimensionString(Cell cell, object? length)
    {
        cell.MaxLength = RuntimeValues.dimensionedStringLength(DimensionSize(length));
        cell.Value = string.Empty;
    }

    private static int DimensionSize(object? bound)
    {
        var size = AsInteger(bound);
        return size >= 0 ? size : throw new IndexOutOfRangeException("A DIM size cannot be negative.");
    }

    // The bounds of an array, or the length that DIM gave a string.
    private static IEnumerable<int> GetDimensions(Cell cell) =>
        cell.Value is ArrayPart array ? array.Dimensions
        : cell.MaxLength is int length ? new[] { length }
        : Array.Empty<int>();

    public static string GraphicsPointKey(int x, int y) => $"{x},{y}";

    public static HashSet<string> EnsureGraphicsPixels(int channelId)
    {
        EnsureScreenState(channelId);
        if (!__graphicsPixels.TryGetValue(channelId, out var pixels))
        {
            pixels = new HashSet<string>(StringComparer.Ordinal);
            __graphicsPixels[channelId] = pixels;
        }

        return pixels;
    }

    public static (int X, int Y) GetGraphicsCursor(int channelId)
    {
        EnsureScreenState(channelId);
        return __graphicsCursors[channelId];
    }

    public static void SetGraphicsCursor(int channelId, int x, int y)
    {
        EnsureScreenState(channelId);
        __graphicsCursors[channelId] = (x, y);
    }

    public static void ClearGraphicsState(int channelId)
    {
        EnsureScreenState(channelId);
        __graphicsPixels[channelId].Clear();
        __graphicsCursors[channelId] = (0, 0);
    }

    public static void ClearConsoleForChannel(object? channel, int channelId)
    {
        if (channel is not null)
        {
            return;
        }

        try
        {
            Console.Clear();
        }
        catch
        {
        }
    }

    public static void PlotPoint(int channelId, int x, int y)
    {
        EnsureGraphicsPixels(channelId).Add(GraphicsPointKey(x, y));
        RenderGraphicsPointToConsole(channelId, x, y);
    }

    public static ConsoleColor MapQlColorToConsole(int color)
    {
        return (Math.Abs(color) % 8) switch
        {
            0 => ConsoleColor.Black,
            1 => ConsoleColor.Blue,
            2 => ConsoleColor.Red,
            3 => ConsoleColor.Magenta,
            4 => ConsoleColor.Green,
            5 => ConsoleColor.Cyan,
            6 => ConsoleColor.Yellow,
            _ => ConsoleColor.White
        };
    }

    public static void RenderGraphicsPointToConsole(int channelId, int x, int y)
    {
        if (!IsConsoleBackedChannel(channelId))
        {
            return;
        }

        try
        {
            if (Console.IsOutputRedirected || x < 0 || y < 0)
            {
                return;
            }

            EnsureScreenState(channelId);
            var origin = __screenWindowOrigins[channelId];
            var left = origin.Left + (x / 8);
            var top = origin.Top + (y / 10);

            if (left < 0 || top < 0)
            {
                return;
            }

            if (Console.BufferWidth > 0)
            {
                left = Math.Min(left, Console.BufferWidth - 1);
            }

            if (Console.BufferHeight > 0)
            {
                top = Math.Min(top, Console.BufferHeight - 1);
            }

            var previousLeft = Console.CursorLeft;
            var previousTop = Console.CursorTop;
            var previousForeground = Console.ForegroundColor;
            var previousBackground = Console.BackgroundColor;
            var inks = __screenInkColors[channelId];
            var paper = __screenPaperColors[channelId];
            Console.ForegroundColor = MapQlColorToConsole(inks.Length > 0 ? inks[0] : 7);
            Console.BackgroundColor = MapQlColorToConsole(paper);
            Console.SetCursorPosition(left, top);
            Console.Write('█');
            Console.ForegroundColor = previousForeground;
            Console.BackgroundColor = previousBackground;
            Console.SetCursorPosition(previousLeft, previousTop);
        }
        catch
        {
        }
    }

    public static int HasPoint(int channelId, int x, int y)
    {
        return EnsureGraphicsPixels(channelId).Contains(GraphicsPointKey(x, y)) ? 1 : 0;
    }

    public static void DrawLineSegment(int channelId, int startX, int startY, int endX, int endY)
    {
        var deltaX = endX - startX;
        var deltaY = endY - startY;
        var steps = Math.Max(Math.Abs(deltaX), Math.Abs(deltaY));
        if (steps == 0)
        {
            PlotPoint(channelId, startX, startY);
            return;
        }

        for (var step = 0; step <= steps; step++)
        {
            var x = (int)Math.Round(startX + (deltaX * (step / (double)steps)));
            var y = (int)Math.Round(startY + (deltaY * (step / (double)steps)));
            PlotPoint(channelId, x, y);
        }
    }

    public static void PlotPointDouble(int channelId, double x, double y)
    {
        PlotPoint(channelId, (int)Math.Round(x), (int)Math.Round(y));
    }

    public static void DrawLineSegmentDouble(int channelId, double startX, double startY, double endX, double endY)
    {
        DrawLineSegment(channelId, (int)Math.Round(startX), (int)Math.Round(startY), (int)Math.Round(endX), (int)Math.Round(endY));
    }

    public static void DrawPolyline(int channelId, IReadOnlyList<(double X, double Y)> points, bool closeShape)
    {
        if (points.Count == 0)
        {
            return;
        }

        if (points.Count == 1)
        {
            var point = points[0];
            PlotPointDouble(channelId, point.X, point.Y);
            return;
        }

        for (var index = 1; index < points.Count; index++)
        {
            var start = points[index - 1];
            var end = points[index];
            DrawLineSegmentDouble(channelId, start.X, start.Y, end.X, end.Y);
        }

        if (closeShape)
        {
            var start = points[^1];
            var end = points[0];
            DrawLineSegmentDouble(channelId, start.X, start.Y, end.X, end.Y);
        }
    }

    public static void FillRectanglePixels(int channelId, int startX, int startY, int endX, int endY)
    {
        var minX = Math.Min(startX, endX);
        var maxX = Math.Max(startX, endX);
        var minY = Math.Min(startY, endY);
        var maxY = Math.Max(startY, endY);

        for (var y = minY; y <= maxY; y++)
        {
            for (var x = minX; x <= maxX; x++)
            {
                PlotPoint(channelId, x, y);
            }
        }
    }

    public static void DrawFilledEllipse(int channelId, double centerX, double centerY, double radiusX, double radiusY, double angleDegrees)
    {
        var normalizedRadiusX = Math.Max(1.0, Math.Abs(radiusX));
        var normalizedRadiusY = Math.Max(1.0, Math.Abs(radiusY));
        var rotation = angleDegrees * Math.PI / 180.0;
        var cosAngle = Math.Cos(rotation);
        var sinAngle = Math.Sin(rotation);
        var minX = (int)Math.Floor(centerX - normalizedRadiusX - 1.0);
        var maxX = (int)Math.Ceiling(centerX + normalizedRadiusX + 1.0);
        var minY = (int)Math.Floor(centerY - normalizedRadiusY - 1.0);
        var maxY = (int)Math.Ceiling(centerY + normalizedRadiusY + 1.0);

        for (var py = minY; py <= maxY; py++)
        {
            for (var px = minX; px <= maxX; px++)
            {
                var localX = px - centerX;
                var localY = py - centerY;
                var rotatedX = (localX * cosAngle) + (localY * sinAngle);
                var rotatedY = (-localX * sinAngle) + (localY * cosAngle);
                var norm =
                    ((rotatedX * rotatedX) / (normalizedRadiusX * normalizedRadiusX))
                    + ((rotatedY * rotatedY) / (normalizedRadiusY * normalizedRadiusY));

                if (norm <= 1.0)
                {
                    PlotPoint(channelId, px, py);
                }
            }
        }
    }

    public static List<(double X, double Y)> SampleEllipse(double centerX, double centerY, double radiusX, double radiusY, double angleDegrees, double startAngle, double endAngle, bool closeShape)
    {
        var normalizedRadiusX = Math.Max(1.0, Math.Abs(radiusX));
        var normalizedRadiusY = Math.Max(1.0, Math.Abs(radiusY));
        var rotation = angleDegrees * Math.PI / 180.0;
        var startRadians = startAngle * Math.PI / 180.0;
        var endRadians = endAngle * Math.PI / 180.0;
        var delta =
            closeShape
                ? Math.PI * 2.0
                : endRadians >= startRadians
                    ? endRadians - startRadians
                    : ((Math.PI * 2.0) - startRadians) + endRadians;
        var span = Math.Max(0.001, delta);
        var steps = Math.Max(24, (int)Math.Ceiling(Math.Max(normalizedRadiusX, normalizedRadiusY) * span / 3.0));
        var points = new List<(double X, double Y)>(steps + 1);

        for (var step = 0; step <= steps; step++)
        {
            var t = startRadians + (span * step / (double)steps);
            var localX = normalizedRadiusX * Math.Cos(t);
            var localY = normalizedRadiusY * Math.Sin(t);
            var rotatedX = (localX * Math.Cos(rotation)) - (localY * Math.Sin(rotation));
            var rotatedY = (localX * Math.Sin(rotation)) + (localY * Math.Cos(rotation));
            points.Add((centerX + rotatedX, centerY + rotatedY));
        }

        return points;
    }

    public static void DrawEllipseShape(int channelId, double centerX, double centerY, double radiusX, double radiusY, double angleDegrees)
    {
        var points = SampleEllipse(centerX, centerY, radiusX, radiusY, angleDegrees, 0.0, 360.0, true);
        DrawPolyline(channelId, points, true);

        if (GetGraphicsFillMode(channelId) != 0)
        {
            DrawFilledEllipse(channelId, centerX, centerY, radiusX, radiusY, angleDegrees);
        }
    }

    public static void DrawArcShape(int channelId, double startX, double startY, double endX, double endY, double angleRadians)
    {
        var deltaX = endX - startX;
        var deltaY = endY - startY;
        var chord = Math.Sqrt((deltaX * deltaX) + (deltaY * deltaY));

        if (chord < 0.001 || Math.Abs(angleRadians) < 0.001)
        {
            DrawLineSegmentDouble(channelId, startX, startY, endX, endY);
            return;
        }

        var halfAngle = angleRadians / 2.0;
        var sinHalf = Math.Sin(halfAngle);
        var tanHalf = Math.Tan(halfAngle);

        if (Math.Abs(sinHalf) < 0.000001 || Math.Abs(tanHalf) < 0.000001)
        {
            DrawLineSegmentDouble(channelId, startX, startY, endX, endY);
            return;
        }

        var radius = chord / (2.0 * Math.Abs(sinHalf));
        var midpointX = (startX + endX) / 2.0;
        var midpointY = (startY + endY) / 2.0;
        var perpendicularX = -deltaY / chord;
        var perpendicularY = deltaX / chord;
        var offset = chord / (2.0 * tanHalf);
        var centerX = midpointX + (perpendicularX * offset);
        var centerY = midpointY + (perpendicularY * offset);
        var startAngle = Math.Atan2(startY - centerY, startX - centerX);
        var steps = Math.Max(24, (int)Math.Ceiling(radius * Math.Abs(angleRadians) / 3.0));
        var points = new List<(double X, double Y)>(steps + 1);

        for (var step = 0; step <= steps; step++)
        {
            var t = startAngle + (angleRadians * step / (double)steps);
            points.Add((centerX + (radius * Math.Cos(t)), centerY + (radius * Math.Sin(t))));
        }

        DrawPolyline(channelId, points, false);
    }

    public static void SetPaperColor(int channelId, int value)
    {
        EnsureScreenState(channelId);
        __screenPaperColors[channelId] = value;
    }

    public static void SetCharacterSizeState(int channelId, int width, int height)
    {
        EnsureScreenState(channelId);
        __screenCharacterSizes[channelId] = (width, height);
    }

    public static void SetCharacterFontsState(int channelId, int font1, int font2)
    {
        EnsureScreenState(channelId);
        var current = __screenCharacterFonts[channelId];
        __screenCharacterFonts[channelId] =
            (font1 == -1 ? current.Font1 : font1, font2 == -1 ? current.Font2 : font2);
    }

    public static void SetScrollState(int channelId, int value)
    {
        EnsureScreenState(channelId);
        __screenScrollValues[channelId] = value;
    }

    public static void SetWidthState(int channelId, int value)
    {
        EnsureScreenState(channelId);
        __screenWidthValues[channelId] = value;
    }

    public static void SetPanState(int channelId, int value)
    {
        EnsureScreenState(channelId);
        __screenPanValues[channelId] = value;
    }

    public static void SetRecolorState(int channelId, int[] values)
    {
        EnsureScreenState(channelId);
        __screenRecolorValues[channelId] = values.ToArray();
    }

    public static void SetPaletteState(int channelId, int[] values)
    {
        EnsureScreenState(channelId);
        __screenPaletteValues[channelId] = values.ToArray();
    }

    public static void SetInkColors(int channelId, int[] values)
    {
        EnsureScreenState(channelId);
        __screenInkColors[channelId] = values.ToArray();
    }

    public static void SetStripColors(int channelId, int[] values)
    {
        EnsureScreenState(channelId);
        __screenStripColors[channelId] = values.ToArray();
    }

    public static void SetBorderState(int channelId, int size, int? color)
    {
        EnsureScreenState(channelId);
        __screenBorderValues[channelId] = (size, color);
    }

    public static int GetGraphicsFillMode(int channelId)
    {
        EnsureScreenState(channelId);
        return __graphicsFillModes[channelId];
    }

    public static void SetGraphicsFillMode(int channelId, int value)
    {
        EnsureScreenState(channelId);
        __graphicsFillModes[channelId] = value;
    }

    public static void SetGraphicsScaleState(int channelId, double x, double y, double z)
    {
        EnsureScreenState(channelId);
        __graphicsScales[channelId] = (x, y, z);
    }

    public static void SetGraphicsOverMode(int channelId, int value)
    {
        EnsureScreenState(channelId);
        __graphicsOverModes[channelId] = value;
    }

    public static void SetGraphicsUnderMode(int channelId, int value)
    {
        EnsureScreenState(channelId);
        __graphicsUnderModes[channelId] = value;
    }

    public static void SetGraphicsFlashMode(int channelId, int value)
    {
        EnsureScreenState(channelId);
        __graphicsFlashModes[channelId] = value;
    }

    public static void SetGraphicsPenDownMode(int channelId, bool value)
    {
        EnsureScreenState(channelId);
        __graphicsPenDownModes[channelId] = value;
    }

    public static void SetGraphicsHeading(int channelId, double value)
    {
        EnsureScreenState(channelId);
        __graphicsHeadings[channelId] = value;
    }

    public static double GetGraphicsHeading(int channelId)
    {
        EnsureScreenState(channelId);
        return __graphicsHeadings[channelId];
    }

    private static Cell? FindRoutineCell(string name)
    {
        for (var index = __dynamicFrames.Count - 1; index >= 0; index--)
        {
            if (__dynamicFrames[index].TryGetValue(name, out var cell))
            {
                return cell;
            }
        }

        return null;
    }

    // The variable that a name means now, as on the QL: that of the latest routine that declares it, or the
    // global one.
    public static Cell LookupDynamicCell(string name) =>
        FindRoutineCell(name)
        ?? __globalCells.GetValueOrDefault(name)
        ?? throw new InvalidOperationException($"Dynamic storage '{name}' does not exist.");

    // The same, for a global variable whose cell is known, or for a routine's variable in its WHEN ERRor clause.
    // The routine may have returned, and then the name can mean a variable that has no value yet.
    public static Cell VisibleCell(string name, Cell? otherwise)
    {
        var cell = FindRoutineCell(name) ?? otherwise ?? __globalCells.GetValueOrDefault(name);
        if (cell is null)
        {
            cell = new Cell(name.EndsWith('$') ? string.Empty : 0);
            RegisterGlobal(name, cell);
        }

        return cell;
    }

    // What subscripts name: an element, a part of an array, or a string with one of its characters or a range of them.
    private static object Find(Cell cell, object?[] indexes, out object? character)
    {
        if (cell.Value is ArrayPart array)
        {
            return array.Find(indexes, out character);
        }

        character = cell.Value is string && indexes.Length == 1
            ? indexes[0]
            : throw new ArgumentException("Target is not an array.");
        return cell;
    }

    public static IndexRange Range(object? start, object? finish) =>
        new IndexRange(start is null ? null : AsInteger(start), finish is null ? null : AsInteger(finish));

    // The variable that a routine's parameter stands for: an element, or a part of the array, such as a row.
    public static Cell GetArrayCell(Cell arrayCell, params object?[] indexes)
    {
        var found = Find(arrayCell, indexes, out var character);
        return character is not null ? InvalidReferenceActualCell("String character targets cannot be used as by-reference storage locations.")
            : found as Cell ?? new Cell(found);
    }

    // a$(start TO finish) = value. A missing start is the first character, and a missing finish the end.
    public static void SetStringSlice(Cell target, object? start, object? finish, object? value)
    {
        var first = start is null ? 1 : AsInt(start);
        int? last = finish is null ? null : AsInt(finish);
        var text = RuntimeValues.replaceSlice(AsString(target.Value), target.MaxLength, first, last, AsString(value));
        target.Value = text is null
            ? throw new IndexOutOfRangeException($"String range {first} TO {last} is out of range.")
            : text.Value;
    }

    // An element as an argument of a built-in, which reads it, but not a part of a string, later.
    public static object? GetArrayPlace(Cell arrayCell, params object?[] indexes) =>
        Find(arrayCell, indexes, out var character) is Cell cell && character is null ? new Place(cell) : GetArrayValue(arrayCell, indexes);

    // The same of a$(1), which is an element if a$ turns out to be an array.
    public static object? GetCharacterPlace(Cell source, object? index) =>
        source.Value is ArrayPart ? GetArrayPlace(source, index) : GetStringCharValue(source, index);

    private static object? ArgumentValue(object? argument) => argument is Place place ? place.Cell.Value : argument;

    private static void ReadArguments(object?[] arguments)
    {
        for (var index = 0; index < arguments.Length; index++)
        {
            arguments[index] = ArgumentValue(arguments[index]);
        }
    }

    public static object? GetArrayValue(Cell arrayCell, params object?[] indexes)
    {
        var found = Find(arrayCell, indexes, out var character);
        return found is not Cell cell ? found : character is null ? cell.Value : GetStringCharValue(cell, character);
    }

    public static void SetArrayValue(Cell arrayCell, object? value, params object?[] indexes)
    {
        var found = Find(arrayCell, indexes, out var character);
        if (found is not Cell cell)
        {
            throw new ArgumentException("Only one element of an array can be assigned at a time.");
        }

        switch (character)
        {
            case null:
                cell.Value = value;
                break;
            case IndexRange range:
                SetStringSlice(cell, range.Start, range.Finish, value);
                break;
            default:
                SetStringCharValue(cell, character, value);
                break;
        }
    }

    // Reads a$(start TO finish) of a value, or of a variable that DIM gave a size.
    public static string GetSlice(object? value, int? maxLength, IndexRange range) =>
        RuntimeValues.readSlice(AsString(value), maxLength, range.Start ?? 1, range.Finish)?.Value
        ?? throw new IndexOutOfRangeException($"String range {AsString(range)} is out of range.");

    // Character 0 of a DIMmed string is its length, and those past its text read as spaces.
    // A parameter, or a name found in a calling routine, may turn out to be a string array: then
    // a$(2) is its element.
    public static object? GetStringCharValue(Cell source, object? index)
    {
        if (source.Value is ArrayPart)
        {
            return GetArrayValue(source, index);
        }

        if (index is IndexRange range)
        {
            return GetSlice(source.Value, source.MaxLength, range);
        }

        var text = AsString(source.Value);
        var oneBasedIndex = AsInt(index);
        if (oneBasedIndex >= 1 && oneBasedIndex <= text.Length)
        {
            return text[oneBasedIndex - 1].ToString();
        }

        if (source.MaxLength is not int length)
        {
            return oneBasedIndex == 0 && text.Length == 0
                ? string.Empty
                : throw new IndexOutOfRangeException($"String index {oneBasedIndex} is out of range.");
        }

        if (oneBasedIndex < 0 || oneBasedIndex > length)
        {
            throw new IndexOutOfRangeException($"String index {oneBasedIndex} is out of range.");
        }

        return oneBasedIndex == 0 ? text.Length : " ";
    }

    public static Cell InvalidReferenceActualCell(string message) => throw new ArgumentException(message);
    public static object? InvalidReferenceActualValue(string message) => throw new ArgumentException(message);

    private static bool IsGraphicsBuiltInName(string name)
    {
        switch (name.ToUpperInvariant())
        {
            case "CLEAR":
            case "WIDTH":
            case "PAN":
            case "PALETTE":
            case "PLOT":
            case "POINT":
            case "POINT_R":
            case "DRAW":
            case "DLINE":
            case "LINE_R":
            case "CIRCLE_R":
            case "ELLIPSE_R":
            case "ARC_R":
            case "FILL":
            case "PENDOWN":
            case "PENUP":
            case "TURN":
            case "TURNTO":
                return true;
            default:
                return false;
        }
    }

    private static Exception UnsupportedBuiltInFunctionException(string name)
    {
        if (IsGraphicsBuiltInName(name))
        {
            return new NotSupportedException($"Graphics built-in function '{name}' is not supported by the generated C# backend yet.");
        }

        return new NotSupportedException($"Built-in function '{name}' is not supported by the generated C# backend yet.");
    }

    private static Exception UnsupportedBuiltInStatementException(string name)
    {
        switch (name.ToUpperInvariant())
        {
            case "RUN":
            case "LOAD":
            case "LRUN":
            case "MERGE":
            case "MRUN":
            case "SAVE":
            case "NEW":
                return new NotSupportedException("Program-management built-ins are not meaningful in generated C# programs.");
            case "SEXEC":
            case "SBYTES":
            case "CALL":
            case "RESPR":
            case "LOADMEM":
            case "SAVEMEM":
            case "SYSVAR":
                return new NotSupportedException($"Host-specific built-in statement '{name}' is explicitly unsupported by the generated C# backend.");
        }

        if (name.StartsWith("TURBO", StringComparison.OrdinalIgnoreCase))
        {
            return new NotSupportedException($"Turbo toolkit built-in statement '{name}' is not supported by the generated C# backend yet.");
        }

        if (IsGraphicsBuiltInName(name))
        {
            return new NotSupportedException($"Graphics built-in statement '{name}' is not supported by the generated C# backend yet.");
        }

        return new NotSupportedException($"Built-in statement '{name}' is not supported by the generated C# backend yet.");
    }

    // Changes a character of the text. Room that DIM made past the text can be written to, but the
    // string's length stays as it is.
    public static void SetStringCharValue(Cell target, object? index, object? replacement)
    {
        if (target.Value is ArrayPart || index is IndexRange)
        {
            SetArrayValue(target, replacement, index);
            return;
        }

        var text = AsString(target.Value);
        var oneBasedIndex = AsInt(index);
        if (oneBasedIndex >= 1 && oneBasedIndex <= text.Length)
        {
            var buffer = text.ToCharArray();
            var replacementText = AsString(replacement);
            buffer[oneBasedIndex - 1] = replacementText.Length > 0 ? replacementText[0] : ' ';
            target.Value = new string(buffer);
        }
        else if (oneBasedIndex < 1 || target.MaxLength is not int length || oneBasedIndex > length)
        {
            throw new IndexOutOfRangeException($"String index {oneBasedIndex} is out of range.");
        }
    }

    public static object? Identity(object? value) => value;
    public static object? Negate(object? value) => -AsDouble(value);
    // NOT, AND, OR and XOR are logical: any number but 0 is true, and the result is 1 or 0.
    public static object? LogicalNot(object? value) => AsDouble(value) == 0.0 ? 1 : 0;
    public static object? LogicalAnd(object? left, object? right) => AsDouble(left) != 0.0 & AsDouble(right) != 0.0 ? 1 : 0;
    public static object? LogicalOr(object? left, object? right) => AsDouble(left) != 0.0 | AsDouble(right) != 0.0 ? 1 : 0;
    public static object? LogicalXor(object? left, object? right) => AsDouble(left) != 0.0 ^ AsDouble(right) != 0.0 ? 1 : 0;
    public static object? BitwiseNot(object? value) => ~AsInteger(value);
    // + is always arithmetic in SuperBASIC; & concatenates.
    public static object? Add(object? left, object? right) => Finite(QlFloat.add(AsDouble(left), AsDouble(right)));
    public static object? Subtract(object? left, object? right) => Finite(QlFloat.subtract(AsDouble(left), AsDouble(right)));
    public static object? Multiply(object? left, object? right) => Finite(QlFloat.multiply(AsDouble(left), AsDouble(right)));
    public static object? Divide(object? left, object? right) => Finite(QlFloat.divide(AsDouble(left), AsDouble(right)));
    public static object? Power(object? left, object? right) => Finite(QlFloat.power(AsDouble(left), AsDouble(right)));
    public static object? Concat(object? left, object? right) => AsString(left) + AsString(right);
    public static object? IntegerDivide(object? left, object? right) => RuntimeValues.floorDivide(AsInteger(left), AsInteger(right));
    public static object? Modulo(object? left, object? right) => RuntimeValues.floorModulo(AsInteger(left), AsInteger(right));
    public static object? BitwiseAnd(object? left, object? right) => AsInteger(left) & AsInteger(right);
    public static object? BitwiseOr(object? left, object? right) => AsInteger(left) | AsInteger(right);
    public static object? BitwiseXor(object? left, object? right) => AsInteger(left) ^ AsInteger(right);
    // Strings compare as the QL ROM compares them: letters in order, and numbers inside them by value.
    private static int Compare(object? left, object? right) =>
        left is string || right is string
            ? RuntimeValues.compareStrings(false, AsString(left), AsString(right))
            : AsDouble(left).CompareTo(AsDouble(right));
    public static int CompareEqual(object? left, object? right) => Compare(left, right) == 0 ? 1 : 0;
    public static int CompareAlmostEqual(object? left, object? right) =>
        left is string || right is string
            ? (RuntimeValues.almostEqualStrings(AsString(left), AsString(right)) ? 1 : 0)
            : (RuntimeValues.almostEqualFloats(AsDouble(left), AsDouble(right)) ? 1 : 0);
    public static int CompareNotEqual(object? left, object? right) => CompareEqual(left, right) == 0 ? 1 : 0;
    public static int CompareLessThan(object? left, object? right) => Compare(left, right) < 0 ? 1 : 0;
    public static int CompareLessThanOrEqual(object? left, object? right) => Compare(left, right) <= 0 ? 1 : 0;
    public static int CompareGreaterThan(object? left, object? right) => Compare(left, right) > 0 ? 1 : 0;
    public static int CompareGreaterThanOrEqual(object? left, object? right) => Compare(left, right) >= 0 ? 1 : 0;
    // a$ INSTR b$ is the position of a$ within b$, ignoring case.
    public static int Instr(object? left, object? right) => RuntimeValues.findString(AsString(left), AsString(right));
    public static object? SliceRange(object? left, object? right) => Range(left, right);
    public static object? ApplyUnary(string name, object? value) => throw new NotSupportedException($"Unary operator '{name}' is not supported by the generated backend yet.");
    public static object? ApplyBinary(string name, object? left, object? right) => throw new NotSupportedException($"Binary operator '{name}' is not supported by the generated backend yet.");

    public static DateTime CurrentUtcNow() => DateTime.UtcNow.AddSeconds(__clockOffsetSeconds);

    public static int SecondsSinceQlEpoch() => (int)CurrentUtcNow().Subtract(QlEpoch).TotalSeconds;

    public static DateTime FromQlSeconds(long seconds) => QlEpoch.AddSeconds(seconds);

    public static bool TryConsumePendingInputKey()
    {
        if (Console.IsInputRedirected)
        {
            try
            {
                if (Console.In.Peek() >= 0)
                {
                    Console.In.Read();
                    return true;
                }
            }
            catch
            {
            }
        }

        try
        {
            if (Console.KeyAvailable)
            {
                Console.ReadKey(intercept: true);
                return true;
            }
        }
        catch
        {
        }

        return false;
    }

    public static int NormalizeChannelId(object? channel, int defaultChannel) => channel is null ? defaultChannel : AsInt(channel);

    public static bool IsConsoleBackedChannel(int channelId) =>
        !__files.ContainsKey(channelId);

    public static void EnsureScreenState(int channelId)
    {
        if (!__screenWindowOrigins.ContainsKey(channelId))
        {
            __screenWindowOrigins[channelId] = (0, 0);
        }

        if (!__screenCursors.ContainsKey(channelId))
        {
            __screenCursors[channelId] = (0, 0);
        }

        if (!__graphicsCursors.ContainsKey(channelId))
        {
            __graphicsCursors[channelId] = (0, 0);
        }

        if (!__graphicsPixels.ContainsKey(channelId))
        {
            __graphicsPixels[channelId] = new HashSet<string>(StringComparer.Ordinal);
        }

        if (!__screenPaperColors.ContainsKey(channelId))
        {
            __screenPaperColors[channelId] = 0;
        }

        if (!__screenInkColors.ContainsKey(channelId))
        {
            __screenInkColors[channelId] = new[] { 7 };
        }

        if (!__screenStripColors.ContainsKey(channelId))
        {
            __screenStripColors[channelId] = new[] { __screenPaperColors[channelId] };
        }

        if (!__screenCharacterSizes.ContainsKey(channelId))
        {
            __screenCharacterSizes[channelId] = (0, 0);
        }

        if (!__graphicsFillModes.ContainsKey(channelId))
        {
            __graphicsFillModes[channelId] = 0;
        }

        if (!__graphicsScales.ContainsKey(channelId))
        {
            __graphicsScales[channelId] = (100.0, 0.0, 0.0);
        }

        if (!__graphicsOverModes.ContainsKey(channelId))
        {
            __graphicsOverModes[channelId] = 0;
        }

        if (!__graphicsUnderModes.ContainsKey(channelId))
        {
            __graphicsUnderModes[channelId] = 0;
        }

        if (!__graphicsFlashModes.ContainsKey(channelId))
        {
            __graphicsFlashModes[channelId] = 0;
        }

        if (!__graphicsPenDownModes.ContainsKey(channelId))
        {
            __graphicsPenDownModes[channelId] = true;
        }

        if (!__graphicsHeadings.ContainsKey(channelId))
        {
            __graphicsHeadings[channelId] = 0.0;
        }

        if (!__screenCharacterFonts.ContainsKey(channelId))
        {
            __screenCharacterFonts[channelId] = (-1, -1);
        }

        if (!__screenScrollValues.ContainsKey(channelId))
        {
            __screenScrollValues[channelId] = 0;
        }

        if (!__screenWidthValues.ContainsKey(channelId))
        {
            __screenWidthValues[channelId] = null;
        }

        if (!__screenPanValues.ContainsKey(channelId))
        {
            __screenPanValues[channelId] = 0;
        }

        if (!__screenRecolorValues.ContainsKey(channelId))
        {
            __screenRecolorValues[channelId] = null;
        }

        if (!__screenPaletteValues.ContainsKey(channelId))
        {
            __screenPaletteValues[channelId] = null;
        }

        if (!__screenBorderValues.ContainsKey(channelId))
        {
            __screenBorderValues[channelId] = (0, null);
        }
    }

    public static void SetScreenCursor(int channelId, int x, int y)
    {
        EnsureScreenState(channelId);
        __screenCursors[channelId] = (Math.Max(0, x), Math.Max(0, y));
    }

    public static void SetWindowOrigin(int channelId, int x, int y)
    {
        EnsureScreenState(channelId);
        __screenWindowOrigins[channelId] = (Math.Max(0, x), Math.Max(0, y));
        __screenCursors[channelId] = (0, 0);
    }

    public static void PositionConsoleCursor(int channelId)
    {
        if (!IsConsoleBackedChannel(channelId))
        {
            return;
        }

        try
        {
            if (Console.IsOutputRedirected)
            {
                return;
            }

            EnsureScreenState(channelId);
            var origin = __screenWindowOrigins[channelId];
            var cursor = __screenCursors[channelId];
            var left = Math.Max(0, origin.Left + cursor.X);
            var top = Math.Max(0, origin.Top + cursor.Y);
            if (Console.BufferWidth > 0)
            {
                left = Math.Min(left, Console.BufferWidth - 1);
            }

            if (Console.BufferHeight > 0)
            {
                top = Math.Min(top, Console.BufferHeight - 1);
            }

            Console.SetCursorPosition(left, top);
        }
        catch
        {
        }
    }

    public static void CaptureConsoleCursor(int channelId)
    {
        if (!IsConsoleBackedChannel(channelId))
        {
            return;
        }

        try
        {
            if (Console.IsOutputRedirected)
            {
                return;
            }

            EnsureScreenState(channelId);
            var origin = __screenWindowOrigins[channelId];
            var left = Console.CursorLeft;
            var top = Console.CursorTop;
            __screenCursors[channelId] = (Math.Max(0, left - origin.Left), Math.Max(0, top - origin.Top));
        }
        catch
        {
        }
    }

    // The file that a channel is, or null for one that is the console.
    private static QlFile? FileOf(int channelId) =>
        __files.TryGetValue(channelId, out var file) ? file
        : __consoleChannels.Contains(channelId) ? null
        : throw SuperBasicError.ChannelNotOpen();

    private static QlFile RequireFile(object? channel) => FileOf(NormalizeChannelId(channel, 3)) ?? throw SuperBasicError.BadParameter();

    public static void WriteLineToChannel(object? channel, string line)
    {
        var channelId = NormalizeChannelId(channel, 1);
        if (FileOf(channelId) is { } file)
        {
            file.Write(line + "\n");
            file.Column = 0;
            return;
        }

        PositionConsoleCursor(channelId);
        Console.Out.WriteLine(line);
        Console.Out.Flush();
        var cursor = __screenCursors.GetValueOrDefault(channelId);
        __screenCursors[channelId] = (0, cursor.Y + 1);
        CaptureConsoleCursor(channelId);
    }

    public static void WriteToChannel(object? channel, string text)
    {
        var channelId = NormalizeChannelId(channel, 1);
        if (FileOf(channelId) is { } file)
        {
            file.Write(text);
            file.Column = BuiltInStatements.printColumnAfter(file.Column, text);
            return;
        }

        PositionConsoleCursor(channelId);
        Console.Out.Write(text);
        Console.Out.Flush();
        var cursor = __screenCursors.GetValueOrDefault(channelId);
        __screenCursors[channelId] = (BuiltInStatements.printColumnAfter(cursor.X, text), cursor.Y);
        CaptureConsoleCursor(channelId);
    }

    public static string? ReadLineFromChannel(object? channel) =>
        FileOf(NormalizeChannelId(channel, 0)) is { } file ? file.ReadLine() : Console.In.ReadLine();

    private static bool IsConsoleDevice(string path)
    {
        var device = path.Trim().ToUpperInvariant();
        return new[] { "CON", "SCR" }.Any(name => device == name || device.StartsWith(name + "_", StringComparison.Ordinal));
    }

    private static void OpenChannel(string statement, int channelId, string path)
    {
        CloseChannel(channelId);
        if (IsConsoleDevice(path))
        {
            __consoleChannels.Add(channelId);
            return;
        }

        var fullPath = ResolvePath(path);
        __files[channelId] = statement switch
        {
            "OPEN_IN" => QlFile.OpenForReading(fullPath),
            "APPEND" => QlFile.OpenForAppending(fullPath),
            // OPEN is for a file that exists, which keeps what it holds.
            "OPEN" => QlFile.OpenForUpdate(fullPath),
            _ => QlFile.Create(fullPath)
        };
    }

    public static void CloseChannel(int channelId)
    {
        __screenCursors.Remove(channelId);
        __consoleChannels.Remove(channelId);
        if (__files.Remove(channelId, out var file) && !__files.ContainsValue(file))
        {
            ((IDisposable)file).Dispose();
        }
    }

    // GET, BGET, PUT and BPUT: finds the file, and goes to the place in it that they start from.
    public static QlFile StartFileTransfer(object? channel, object? position)
    {
        var file = RequireFile(ArgumentValue(channel));
        if (ArgumentValue(position) is { } start)
        {
            file.Position = (long)AsDouble(start);
        }

        return file;
    }

    // As in Toolkit II, a float variable that gave the place to start from is given the place where the file is now, but
    // not one that a FOR loop has used.
    public static void ReturnFilePosition(QlFile file, object? position)
    {
        if (position is Place { Cell: { Loop: null } cell } && (cell.Type == CellType.Float || (cell.Type == CellType.Any && cell.Value is not (int or string))))
        {
            cell.Value = (double)file.Position;
        }
    }

    // GET reads a value of the type that the variable has.
    public static object GetFromFile(QlFile file, object? currentValue) => currentValue switch
    {
        int => file.GetInteger(),
        string => file.GetString(),
        _ => file.GetFloat()
    };

    public static object GetByteFromFile(QlFile file, object? currentValue) =>
        currentValue is string ? throw SuperBasicError.BadParameter() : file.ReadByte();

    // GET #6,a$(1). Toolkit II changes a copy of the character, unless DIM made the string. If a$ turns out to be an
    // array, a$(1) is an element.
    public static void GetCharacterFromFile(QlFile file, Cell target, object? index, bool isByte)
    {
        var isElement = target.Value is ArrayPart;
        _ = isElement ? GetArrayCell(target, index) : GetStringCharValue(target, index);
        var text = isByte ? throw SuperBasicError.BadParameter() : file.GetString();
        if (isElement || target.MaxLength is not null)
        {
            SetStringCharValue(target, index, text);
        }
    }

    private static SBValue ToRuntimeValue(object? value) => value switch
    {
        int number => RuntimeValues.ofInt(number),
        string text => RuntimeValues.ofString(text),
        _ => RuntimeValues.ofFloat(AsDouble(value))
    };

    // The values have been worked out by now, and that may have moved in the file.
    public static void PutToFile(object? channel, object? position, params object?[] values)
    {
        var file = StartFileTransfer(channel, position);
        foreach (var value in values)
        {
            file.Put(ToRuntimeValue(ArgumentValue(value)));
        }

        ReturnFilePosition(file, position);
    }

    public static void PutBytesToFile(object? channel, object? position, params object?[] values)
    {
        var file = StartFileTransfer(channel, position);
        foreach (var value in values)
        {
            file.PutBytes(ToRuntimeValue(ArgumentValue(value)));
        }

        ReturnFilePosition(file, position);
    }

    public static List<(double X, double Y, double Radius, double? Ratio, double? Angle)> ParseCircleGroups(object?[] args)
    {
        var values = args.Select(AsDouble).ToArray();
        List<(double X, double Y, double Radius, double? Ratio, double? Angle)>? Loop(int index)
        {
            if (index == values.Length)
            {
                return new List<(double X, double Y, double Radius, double? Ratio, double? Angle)>();
            }

            if (values.Length - index == 3)
            {
                return new List<(double X, double Y, double Radius, double? Ratio, double? Angle)>
                {
                    (values[index], values[index + 1], values[index + 2], null, null)
                };
            }

            if (values.Length - index == 5)
            {
                return new List<(double X, double Y, double Radius, double? Ratio, double? Angle)>
                {
                    (values[index], values[index + 1], values[index + 2], values[index + 3], values[index + 4])
                };
            }

            if (values.Length - index >= 5)
            {
                var asEllipse = Loop(index + 5);
                if (asEllipse is not null)
                {
                    asEllipse.Insert(0, (values[index], values[index + 1], values[index + 2], values[index + 3], values[index + 4]));
                    return asEllipse;
                }

                var asCircle = Loop(index + 3);
                if (asCircle is not null)
                {
                    asCircle.Insert(0, (values[index], values[index + 1], values[index + 2], null, null));
                    return asCircle;
                }
            }
            else if (values.Length - index >= 3)
            {
                var asCircle = Loop(index + 3);
                if (asCircle is not null)
                {
                    asCircle.Insert(0, (values[index], values[index + 1], values[index + 2], null, null));
                    return asCircle;
                }
            }

            return null;
        }

        return Loop(0) ?? throw new InvalidOperationException("Built-in statement expects arguments in groups of 3 or 5.");
    }

    public static List<(double? StartX, double? StartY, double EndX, double EndY, double Angle)> ParseArcGroups(object?[] args)
    {
        (double, double)? TrySplitRange(object? value) =>
            value is IndexRange range ? (range.Start ?? 0, range.Finish ?? 0) : null;

        List<(double? StartX, double? StartY, double EndX, double EndY, double Angle)> Loop(int index, double? pendingEndX)
        {
            if (index >= args.Length)
            {
                if (pendingEndX.HasValue)
                {
                    throw new InvalidOperationException("Built-in statement expects arguments in groups of x1,y1 TO x2,y2,angle or TO x2,y2,angle.");
                }

                return new List<(double? StartX, double? StartY, double EndX, double EndY, double Angle)>();
            }

            if (pendingEndX.HasValue)
            {
                if (index + 1 >= args.Length)
                {
                    throw new InvalidOperationException("Built-in statement expects arguments in groups of x1,y1 TO x2,y2,angle or TO x2,y2,angle.");
                }

                var y2 = AsDouble(args[index]);
                var angle = AsDouble(args[index + 1]);
                var rest = Loop(index + 2, null);
                rest.Insert(0, (null, null, pendingEndX.Value, y2, angle));
                return rest;
            }

            if (index + 3 < args.Length && TrySplitRange(args[index + 1]) is { } rangedStart)
            {
                var angle = AsDouble(args[index + 3]);
                var rest = Loop(index + 4, null);
                rest.Insert(0, (AsDouble(args[index]), rangedStart.Item1, rangedStart.Item2, AsDouble(args[index + 2]), angle));
                return rest;
            }

            if (index + 4 < args.Length)
            {
                var rest = Loop(index + 5, null);
                rest.Insert(0, (AsDouble(args[index]), AsDouble(args[index + 1]), AsDouble(args[index + 2]), AsDouble(args[index + 3]), AsDouble(args[index + 4])));
                return rest;
            }

            if (index + 2 < args.Length)
            {
                var rest = Loop(index + 3, null);
                rest.Insert(0, (null, null, AsDouble(args[index]), AsDouble(args[index + 1]), AsDouble(args[index + 2])));
                return rest;
            }

            throw new InvalidOperationException("Built-in statement expects arguments in groups of x1,y1 TO x2,y2,angle or TO x2,y2,angle.");
        }

        return Loop(0, null);
    }

    public static void SetChannelTarget(object? channel, object? sourceChannelValue)
    {
        var logicalChannelId = NormalizeChannelId(channel, 1);
        var sourceChannelId = AsInt(sourceChannelValue);

        var file = FileOf(sourceChannelId);
        CloseChannel(logicalChannelId);
        if (file is null)
        {
            __consoleChannels.Add(logicalChannelId);
        }
        else
        {
            __files[logicalChannelId] = file;
        }
    }

    public static string ResolvePath(object? value)
    {
        var raw = AsString(value).Trim();
        if (string.IsNullOrWhiteSpace(raw))
        {
            throw new InvalidOperationException("Path cannot be empty.");
        }

        return Path.GetFullPath(raw);
    }

    public static byte ReadMemoryByte(int address)
    {
        if (address < 0)
        {
            throw new InvalidOperationException($"Memory address {address} is invalid.");
        }

        return __memory.TryGetValue(address, out var value) ? value : (byte)0;
    }

    public static void WriteMemoryByte(int address, int value)
    {
        if (address < 0)
        {
            throw new InvalidOperationException($"Memory address {address} is invalid.");
        }

        __memory[address] = (byte)(value & 255);
    }

    public static int PeekMemory(int address, int width)
    {
        return width switch
        {
            1 => ReadMemoryByte(address),
            // The high byte comes first, as on the QL, and the word has a sign.
            2 => (short)((ReadMemoryByte(address) << 8) | ReadMemoryByte(address + 1)),
            4 => (ReadMemoryByte(address) << 24)
                 | (ReadMemoryByte(address + 1) << 16)
                 | (ReadMemoryByte(address + 2) << 8)
                 | ReadMemoryByte(address + 3),
            _ => throw new InvalidOperationException($"Unsupported memory width {width}.")
        };
    }

    public static void PokeMemory(int address, int value, int width)
    {
        switch (width)
        {
            case 1:
                WriteMemoryByte(address, value);
                break;
            case 2:
                WriteMemoryByte(address, value >> 8);
                WriteMemoryByte(address + 1, value);
                break;
            case 4:
                WriteMemoryByte(address, value >> 24);
                WriteMemoryByte(address + 1, value >> 16);
                WriteMemoryByte(address + 2, value >> 8);
                WriteMemoryByte(address + 3, value);
                break;
            default:
                throw new InvalidOperationException($"Unsupported memory width {width}.");
        }
    }

    public static bool IsEndOfFile(int channelId) => FileOf(channelId)?.IsEndOfFile ?? false;

    public static ConsoleKeyInfo? TryReadConsoleKey()
    {
        if (Console.IsInputRedirected)
        {
            try
            {
                var next = Console.In.Peek();
                if (next >= 0)
                {
                    var ch = (char)Console.In.Read();
                    if (ch == '\r' && Console.In.Peek() == '\n')
                    {
                        Console.In.Read();
                    }
                    return new ConsoleKeyInfo(ch, 0, false, false, false);
                }
            }
            catch
            {
            }
        }

        try
        {
            if (Console.KeyAvailable)
            {
                return Console.ReadKey(intercept: true);
            }
        }
        catch
        {
        }

        return null;
    }

    private static ManagedKeyInfo TryReadManagedKey()
    {
        var key = TryReadConsoleKey();
        if (!key.HasValue)
        {
            return null!;
        }

        var code = QlKeys.ofConsoleKey(key.Value);
        return new ManagedKeyInfo(code, code == 0 ? string.Empty : ((char)code).ToString());
    }

    // Waits for a key or for so many of the QL's 50 frames a second. A negative number, or no
    // number, waits for a key as long as it takes.
    // BEEP duration, pitch and up to six more numbers, which a PC's beep has no use for. BEEP alone stops the sound.
    private static void Beep(object?[] args)
    {
        if (args.Length is 1 or > 8)
        {
            throw SuperBasicError.BadParameter();
        }

        __beepEnd = DateTime.MinValue;
        if (args.Length == 0)
        {
            return;
        }

        var pitch = AsInteger(args[1]);
        var end = DateTime.UtcNow.AddMilliseconds(BuiltInStatements.beepMilliseconds(AsInteger(args[0])));
        __beepEnd = end;
        // The program goes on while the sound does. A high pitch is a low note: 0 is about 1080 Hz.
        var frequency = Math.Clamp((int)(11447 / (10.6 + (pitch & 255))), 37, 32767);
        new System.Threading.Thread(() =>
        {
            while (__beepEnd == end && DateTime.UtcNow < end)
            {
                try { Console.Beep(frequency, (int)Math.Clamp((end - DateTime.UtcNow).TotalMilliseconds, 1, 250)); } catch { return; }
            }
        }) { IsBackground = true }.Start();
    }

    private static void Pause(object?[] args)
    {
        if (args.Length > 1)
        {
            throw new NotSupportedException("Built-in statement 'PAUSE' expects one value at most.");
        }

        var frames = args.Length == 0 ? -1 : (int)Math.Clamp(RuntimeValues.roundToInteger(AsDouble(args[0])), -32768.0, 32767.0);
        if (frames < 0 && Console.IsInputRedirected)
        {
            // Such input can end, and then no key would ever come.
            Console.In.Read();
            return;
        }

        ManagedBuiltInBridge.Pause(frames, CurrentUtcNow, TryReadManagedKey, System.Threading.Thread.Sleep);
    }

    public static object? InvokeBuiltInFunction(string name, params object?[] args)
    {
        ReadArguments(args);
        switch (name.ToUpperInvariant())
        {
            case "DATE": return (double)SecondsSinceQlEpoch();
            case "EOF": return IsEndOfFile(AsInt(args.ElementAtOrDefault(0))) ? 1.0 : 0.0;
            case "ERLIN": return __lastErrorLine ?? 0;
            case "ERNUM": return __lastErrorNumber;
            case "ERR_NC":
            case "ERR_NJ":
            case "ERR_OM":
            case "ERR_OR":
            case "ERR_BO":
            case "ERR_NO":
            case "ERR_NF":
            case "ERR_EX":
            case "ERR_IU":
            case "ERR_EF":
            case "ERR_DF":
            case "ERR_BN":
            case "ERR_TE":
            case "ERR_FF":
            case "ERR_BP":
            case "ERR_FE":
            case "ERR_XP":
            case "ERR_OV":
            case "ERR_NI":
            case "ERR_RO":
            case "ERR_BL":
                return string.Equals(__lastErrorName, name.ToUpperInvariant(), StringComparison.Ordinal) ? 1 : 0;
            case "BEEPING": return DateTime.UtcNow < __beepEnd ? 1.0 : 0.0;
            case "DIMN":
            {
                if (args.ElementAtOrDefault(0) is not Cell arrayCell)
                {
                    return 0;
                }

                // DIMN(array) is DIMN(array, 1).
                var requestedDimension = args.Length > 1 ? AsInt(args[1]) : 1;
                return requestedDimension >= 1 ? GetDimensions(arrayCell).ElementAtOrDefault(requestedDimension - 1) : 0;
            }
            case "FPOS": return (double)RequireFile(args.ElementAtOrDefault(0)).Position;
            case "INKEY":
            case "INKEY$":
            {
                // INKEY$(#3) of a file is its next character.
                if (args.ElementAtOrDefault(0) is ChannelNumber channel)
                {
                    if (FileOf(channel.Id) is { } file)
                    {
                        var key = file.IsEndOfFile ? 0 : file.ReadByte();
                        return name.EndsWith('$') ? ((char)key).ToString() : key;
                    }

                    args = args[1..];
                }

                goto default;
            }
            case "PEEK": return PeekMemory(AsInt(args.ElementAtOrDefault(0)), 1);
            case "PEEK_W": return PeekMemory(AsInt(args.ElementAtOrDefault(0)), 2);
            case "PEEK_L": return (double)PeekMemory(AsInt(args.ElementAtOrDefault(0)), 4);
            case "POINT":
            {
                var channelId = args.Length >= 3 ? NormalizeChannelId(args.ElementAtOrDefault(0), 1) : 1;
                var x = args.Length >= 3 ? AsInt(args.ElementAtOrDefault(1)) : AsInt(args.ElementAtOrDefault(0));
                var y = args.Length >= 3 ? AsInt(args.ElementAtOrDefault(2)) : AsInt(args.ElementAtOrDefault(1));
                return HasPoint(channelId, x, y);
            }
            case "POINT_R":
            {
                var channelId = args.Length >= 3 ? NormalizeChannelId(args.ElementAtOrDefault(0), 1) : 1;
                var cursor = GetGraphicsCursor(channelId);
                var deltaX = args.Length >= 3 ? AsInt(args.ElementAtOrDefault(1)) : AsInt(args.ElementAtOrDefault(0));
                var deltaY = args.Length >= 3 ? AsInt(args.ElementAtOrDefault(2)) : AsInt(args.ElementAtOrDefault(1));
                return HasPoint(channelId, cursor.X + deltaX, cursor.Y + deltaY);
            }
            default:
                return ManagedBuiltInBridge.InvokeGeneratedFunction(
                    name,
                    args,
                    new Func<DateTime>(CurrentUtcNow),
                    __random,
                    new Func<string, string>(name => Environment.GetEnvironmentVariable(name) ?? string.Empty),
                    TryReadManagedKey,
                    System.Threading.Thread.Sleep,
                    new Func<int, bool>(IsEndOfFile));
        }
    }

    private const string PrintContinueMarker = "\uE000PRINT_CONTINUE\uE000";

    public static void ExecuteBuiltInStatement(string name, object? channel, params object?[] args)
    {
        channel = ArgumentValue(channel);
        ReadArguments(args);
        // A statement that works on a channel needs one that is open.
        if (channel is not null && name.ToUpperInvariant() is not ("OPEN" or "OPEN_IN" or "OPEN_NEW" or "APPEND" or "CLOSE" or "SET_CHANNEL"))
        {
            FileOf(AsInt(channel));
        }

        switch (name.ToUpperInvariant())
        {
            // The prompts behind INPUT's last variable, which are only for a window.
            case "INPUT" when FileOf(NormalizeChannelId(channel, 1)) is not null:
                break;
            case "INPUT":
            case "PRINT":
                // A trailing ';', ',', '!' or 'TO n' ends the arguments with the continue marker and
                // keeps the cursor on the line.
                var printChannel = NormalizeChannelId(channel, 1);
                var printColumn = FileOf(printChannel)?.Column ?? __screenCursors.GetValueOrDefault(printChannel).X;
                var printText = ManagedBuiltInBridge.FormatPrintLine(args, printColumn);
                if (args.Length > 0 && args[^1] is string last && last == PrintContinueMarker)
                    WriteToChannel(channel, printText);
                else
                    WriteLineToChannel(channel, printText);
                break;
            case "REFERENCE":
                break;
            case "RETRY":
                throw new RetryControlException(args.Length == 0 ? null : AsInteger(args.ElementAtOrDefault(0)));
            case "CONTINUE":
                throw new ContinueControlException(args.Length == 0 ? null : AsInteger(args.ElementAtOrDefault(0)));
            case "RANDOMISE":
                var seed = Math.Floor(AsDouble(args.ElementAtOrDefault(0)));
                __random = args.Length == 0 ? new QlRandom()
                    : Math.Abs(seed) <= int.MaxValue ? new QlRandom((int)seed)
                    : throw SuperBasicError.Overflow();
                break;
            case "MODE":
                __screenMode = AsInt(args.ElementAtOrDefault(0));
                break;
            case "PAUSE":
                Pause(args);
                break;
            case "WAIT":
            {
                var duration = Math.Max(0, AsInt(args.ElementAtOrDefault(0)));
                while (duration > 0)
                {
                    if (TryConsumePendingInputKey())
                    {
                        break;
                    }

                    var slice = Math.Min(20, duration);
                    System.Threading.Thread.Sleep(slice);
                    duration -= slice;
                }

                break;
            }
            case "SDATE":
                if (args.Length == 6)
                {
                    // SDATE year, month, day, hours, minutes, seconds
                    var desired = new DateTime(AsInt(args[0]), AsInt(args[1]), AsInt(args[2]), AsInt(args[3]), AsInt(args[4]), AsInt(args[5]), DateTimeKind.Utc);
                    __clockOffsetSeconds = (int)desired.Subtract(QlEpoch).TotalSeconds - SecondsSinceQlEpoch();
                }
                else if (args.Length >= 1)
                {
                    __clockOffsetSeconds = AsInt(args.ElementAtOrDefault(0)) - SecondsSinceQlEpoch();
                }
                break;
            case "SLUG":
            {
                var count = Math.Max(0, AsInt(args.ElementAtOrDefault(0)));
                for (var i = 0; i < count; i++)
                {
                    System.Threading.Thread.SpinWait(1000);
                }

                break;
            }
            case "FLUSH":
                while (Console.KeyAvailable)
                {
                    Console.ReadKey(true);
                }
                break;
            case "BEEP":
                Beep(args);
                break;
            case "POKE":
                PokeMemory(AsInt(args.ElementAtOrDefault(0)), AsInt(args.ElementAtOrDefault(1)), 1);
                break;
            case "POKE_W":
                PokeMemory(AsInt(args.ElementAtOrDefault(0)), AsInt(args.ElementAtOrDefault(1)), 2);
                break;
            case "POKE_L":
                PokeMemory(AsInt(args.ElementAtOrDefault(0)), AsInt(args.ElementAtOrDefault(1)), 4);
                break;
            case "OPEN":
            case "OPEN_IN":
            case "OPEN_NEW":
            case "APPEND":
                OpenChannel(name.ToUpperInvariant(), NormalizeChannelId(channel, 3), AsString(args.ElementAtOrDefault(0)));
                break;
            case "CLOSE":
                CloseChannel(NormalizeChannelId(channel, 3));
                break;
            case "DELETE":
                ManagedBuiltInBridge.ExecuteGeneratedDelete(args, new Action<string>(path => QlFile.Delete(ResolvePath(path))));
                break;
            case "COPY":
            case "COPY_N":
                ManagedBuiltInBridge.ExecuteGeneratedCopy(args, new Action<string, string>((sourcePath, targetPath) => QlFile.Copy(ResolvePath(sourcePath), ResolvePath(targetPath))));
                break;
            case "MOVE":
                ManagedBuiltInBridge.ExecuteGeneratedRename(args, new Action<string, string>((sourcePath, targetPath) => QlFile.Move(ResolvePath(sourcePath), ResolvePath(targetPath))));
                break;
            case "RENAME":
                ManagedBuiltInBridge.ExecuteGeneratedRename(args, new Action<string, string>((sourcePath, targetPath) => QlFile.Move(ResolvePath(sourcePath), ResolvePath(targetPath))));
                break;
            case "TRUNCATE":
                RequireFile(channel).Truncate();
                break;
            case "SET_POSITION":
                RequireFile(channel).Position = (long)AsDouble(args.ElementAtOrDefault(0));
                break;
            case "SET_CHANNEL":
                ManagedBuiltInBridge.ExecuteGeneratedSetChannel(args.ElementAtOrDefault(0) ?? channel ?? 1, new Action<object?>(source => SetChannelTarget(channel, source)));
                break;
            case "DIR":
            {
                var path = args.Length == 0 ? Directory.GetCurrentDirectory() : ResolvePath(args.ElementAtOrDefault(0));
                foreach (var entry in Directory.EnumerateFileSystemEntries(path).Select(Path.GetFileName).OrderBy(x => x, StringComparer.OrdinalIgnoreCase))
                {
                    WriteLineToChannel(channel, entry ?? string.Empty);
                }

                break;
            }
            case "REPORT":
                if (args.Length == 0)
                {
                    var formatted = FormatLastError();
                    if (!string.IsNullOrEmpty(formatted))
                    {
                        WriteLineToChannel(channel, formatted);
                    }
                }
                else
                {
                    WriteLineToChannel(channel, AsString(args.ElementAtOrDefault(0)));
                }

                break;
            case "CLS":
                ManagedBuiltInBridge.ExecuteGeneratedCls(
                    NormalizeChannelId(channel, 1),
                    new Action<int>(ClearGraphicsState),
                    new Action<int, int, int>(SetScreenCursor),
                    new Action(() => ClearConsoleForChannel(channel, NormalizeChannelId(channel, 1))));
                break;
            case "WINDOW":
                ManagedBuiltInBridge.ExecuteGeneratedWindow(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int, int>(SetWindowOrigin),
                    new Action<int>(PositionConsoleCursor));
                break;
            case "AT":
                ManagedBuiltInBridge.ExecuteGeneratedAt(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int, int>(SetScreenCursor),
                    new Action<int>(PositionConsoleCursor));
                break;
            case "CURSOR":
            {
                if (args.Length >= 2)
                {
                    var channelId = NormalizeChannelId(channel, 1);
                    SetScreenCursor(channelId, AsInt(args.ElementAtOrDefault(0)), AsInt(args.ElementAtOrDefault(1)));
                    PositionConsoleCursor(channelId);
                }

                break;
            }
            case "CSIZE":
                ManagedBuiltInBridge.ExecuteGeneratedCharacterSize(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int, int>(SetCharacterSizeState));
                break;
            case "CHAR_USE":
            case "S_FONT":
                ManagedBuiltInBridge.ExecuteGeneratedCharacterFonts(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int, int>(SetCharacterFontsState));
                break;
            case "PLOT":
                ManagedBuiltInBridge.ExecuteGeneratedPlot(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int, int>(PlotPoint),
                    new Action<int, int, int>(SetGraphicsCursor));
                break;
            case "DRAW":
            case "DLINE":
                ManagedBuiltInBridge.ExecuteGeneratedDrawRelative(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Func<int, ValueTuple<int, int>>(channelId =>
                    {
                        var cursor = GetGraphicsCursor(channelId);
                        return new ValueTuple<int, int>(cursor.X, cursor.Y);
                    }),
                    new Action<int, int, int, int, int>(DrawLineSegment),
                    new Action<int, int, int>(SetGraphicsCursor));
                break;
            case "LINE":
                ManagedBuiltInBridge.ExecuteGeneratedLine(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int, int, int, int>(DrawLineSegment),
                    new Action<int, int, int>(SetGraphicsCursor));
                break;
            case "LINE_R":
                ManagedBuiltInBridge.ExecuteGeneratedLineRelative(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Func<int, ValueTuple<int, int>>(channelId =>
                    {
                        var cursor = GetGraphicsCursor(channelId);
                        return new ValueTuple<int, int>(cursor.X, cursor.Y);
                    }),
                    new Action<int, int, int, int, int>(DrawLineSegment),
                    new Action<int, int, int>(SetGraphicsCursor));
                break;
            case "CIRCLE":
            {
                var channelId = NormalizeChannelId(channel, 1);
                foreach (var group in ParseCircleGroups(args))
                {
                    if (group.Ratio.HasValue && group.Angle.HasValue)
                    {
                        var ratioScale = Math.Max(0.05, Math.Abs(group.Ratio.Value));
                        var ellipseRadiusX = Math.Max(1.0, Math.Abs(group.Radius) * ratioScale);
                        var ellipseRadiusY = Math.Max(1.0, Math.Abs(group.Radius));
                        DrawEllipseShape(channelId, group.X, group.Y, ellipseRadiusX, ellipseRadiusY, -group.Angle.Value);
                    }
                    else
                    {
                        var radius = Math.Max(1.0, Math.Abs(group.Radius));
                        DrawEllipseShape(channelId, group.X, group.Y, radius, radius, 0.0);
                    }

                    SetGraphicsCursor(channelId, (int)Math.Round(group.X), (int)Math.Round(group.Y));
                }

                break;
            }
            case "CIRCLE_R":
            {
                var channelId = NormalizeChannelId(channel, 1);
                foreach (var group in ParseCircleGroups(args))
                {
                    var origin = GetGraphicsCursor(channelId);
                    var centerX = origin.X + group.X;
                    var centerY = origin.Y + group.Y;
                    if (group.Ratio.HasValue && group.Angle.HasValue)
                    {
                        var ratioScale = Math.Max(0.05, Math.Abs(group.Ratio.Value));
                        var ellipseRadiusX = Math.Max(1.0, Math.Abs(group.Radius) * ratioScale);
                        var ellipseRadiusY = Math.Max(1.0, Math.Abs(group.Radius));
                        DrawEllipseShape(channelId, centerX, centerY, ellipseRadiusX, ellipseRadiusY, -group.Angle.Value);
                    }
                    else
                    {
                        var radius = Math.Max(1.0, Math.Abs(group.Radius));
                        DrawEllipseShape(channelId, centerX, centerY, radius, radius, 0.0);
                    }

                    SetGraphicsCursor(channelId, (int)Math.Round(centerX), (int)Math.Round(centerY));
                }

                break;
            }
            case "ELLIPSE":
            {
                if (args.Length >= 5)
                {
                    var channelId = NormalizeChannelId(channel, 1);
                    var x = AsDouble(args.ElementAtOrDefault(0));
                    var y = AsDouble(args.ElementAtOrDefault(1));
                    var radius = Math.Abs(AsDouble(args.ElementAtOrDefault(2)));
                    var ratio = Math.Max(0.05, Math.Abs(AsDouble(args.ElementAtOrDefault(3))));
                    var angle = AsDouble(args.ElementAtOrDefault(4));
                    DrawEllipseShape(channelId, x, y, Math.Max(1.0, radius * ratio), Math.Max(1.0, radius), -angle);
                    SetGraphicsCursor(channelId, (int)Math.Round(x), (int)Math.Round(y));
                }

                break;
            }
            case "ELLIPSE_R":
            {
                if (args.Length >= 5)
                {
                    var channelId = NormalizeChannelId(channel, 1);
                    var origin = GetGraphicsCursor(channelId);
                    var centerX = origin.X + AsDouble(args.ElementAtOrDefault(0));
                    var centerY = origin.Y + AsDouble(args.ElementAtOrDefault(1));
                    var radius = Math.Abs(AsDouble(args.ElementAtOrDefault(2)));
                    var ratio = Math.Max(0.05, Math.Abs(AsDouble(args.ElementAtOrDefault(3))));
                    var angle = AsDouble(args.ElementAtOrDefault(4));
                    DrawEllipseShape(channelId, centerX, centerY, Math.Max(1.0, radius * ratio), Math.Max(1.0, radius), -angle);
                    SetGraphicsCursor(channelId, (int)Math.Round(centerX), (int)Math.Round(centerY));
                }

                break;
            }
            case "ARC":
            {
                var channelId = NormalizeChannelId(channel, 1);
                foreach (var group in ParseArcGroups(args))
                {
                    var startX = group.StartX ?? GetGraphicsCursor(channelId).X;
                    var startY = group.StartY ?? GetGraphicsCursor(channelId).Y;
                    if (Math.Abs(group.Angle) >= (2.0 * Math.PI))
                    {
                        throw new InvalidOperationException("Built-in statement 'ARC' requires ABS(angle) to be less than 2*PI.");
                    }

                    DrawArcShape(channelId, startX, startY, group.EndX, group.EndY, -group.Angle);
                    SetGraphicsCursor(channelId, (int)Math.Round(group.EndX), (int)Math.Round(group.EndY));
                }

                break;
            }
            case "ARC_R":
            {
                var channelId = NormalizeChannelId(channel, 1);
                foreach (var group in ParseArcGroups(args))
                {
                    var origin = GetGraphicsCursor(channelId);
                    var startX = group.StartX.HasValue ? origin.X + group.StartX.Value : origin.X;
                    var startY = group.StartY.HasValue ? origin.Y + group.StartY.Value : origin.Y;
                    var endX = origin.X + group.EndX;
                    var endY = origin.Y + group.EndY;
                    if (Math.Abs(group.Angle) >= (2.0 * Math.PI))
                    {
                        throw new InvalidOperationException("Built-in statement 'ARC_R' requires ABS(angle) to be less than 2*PI.");
                    }

                    DrawArcShape(channelId, startX, startY, endX, endY, -group.Angle);
                    SetGraphicsCursor(channelId, (int)Math.Round(endX), (int)Math.Round(endY));
                }

                break;
            }
            case "BLOCK":
            {
                if (args.Length >= 5)
                {
                    var channelId = NormalizeChannelId(channel, 1);
                    var width = Math.Max(0, (int)Math.Round(AsDouble(args.ElementAtOrDefault(0))));
                    var height = Math.Max(0, (int)Math.Round(AsDouble(args.ElementAtOrDefault(1))));
                    var x = (int)Math.Round(AsDouble(args.ElementAtOrDefault(2)));
                    var y = (int)Math.Round(AsDouble(args.ElementAtOrDefault(3)));
                    FillRectanglePixels(channelId, x, y, x + Math.Max(0, width - 1), y + Math.Max(0, height - 1));
                    SetGraphicsCursor(channelId, x, y);
                }

                break;
            }
            case "FILL":
                ManagedBuiltInBridge.ExecuteGeneratedFill(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int>(SetGraphicsFillMode));
                break;
            case "SCALE":
                ManagedBuiltInBridge.ExecuteGeneratedScale(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, double, double, double>(SetGraphicsScaleState));
                break;
            case "OVER":
                ManagedBuiltInBridge.ExecuteGeneratedGraphicsMode(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int>(SetGraphicsOverMode));
                break;
            case "UNDER":
                ManagedBuiltInBridge.ExecuteGeneratedGraphicsMode(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int>(SetGraphicsUnderMode));
                break;
            case "FLASH":
                ManagedBuiltInBridge.ExecuteGeneratedGraphicsMode(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int>(SetGraphicsFlashMode));
                break;
            case "PENDOWN":
                ManagedBuiltInBridge.ExecuteGeneratedPenDown(
                    NormalizeChannelId(channel, 1),
                    new Action<int, bool>(SetGraphicsPenDownMode));
                break;
            case "PENUP":
                ManagedBuiltInBridge.ExecuteGeneratedPenUp(
                    NormalizeChannelId(channel, 1),
                    new Action<int, bool>(SetGraphicsPenDownMode));
                break;
            case "TURN":
                ManagedBuiltInBridge.ExecuteGeneratedTurn(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Func<int, double>(GetGraphicsHeading),
                    new Action<int, double>(SetGraphicsHeading));
                break;
            case "TURNTO":
                ManagedBuiltInBridge.ExecuteGeneratedTurnTo(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, double>(SetGraphicsHeading));
                break;
            case "PAPER":
                ManagedBuiltInBridge.ExecuteGeneratedPaper(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int>(SetPaperColor),
                    new Action<int, int[]>(SetStripColors));
                break;
            case "INK":
                ManagedBuiltInBridge.ExecuteGeneratedInk(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int[]>(SetInkColors));
                break;
            case "STRIP":
                ManagedBuiltInBridge.ExecuteGeneratedStrip(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int[]>(SetStripColors));
                break;
            case "BORDER":
                ManagedBuiltInBridge.ExecuteGeneratedBorder(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int, int?>((channelId, size, color) => SetBorderState(channelId, size, color)));
                break;
            case "CLEAR":
                ManagedBuiltInBridge.ExecuteGeneratedClear(
                    NormalizeChannelId(channel, 1),
                    new Action<int>(ClearGraphicsState));
                break;
            case "SCROLL":
                ManagedBuiltInBridge.ExecuteGeneratedScroll(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int>(SetScrollState));
                break;
            case "WIDTH":
                ManagedBuiltInBridge.ExecuteGeneratedWidth(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int>(SetWidthState));
                break;
            case "PAN":
                ManagedBuiltInBridge.ExecuteGeneratedPan(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int>(SetPanState));
                break;
            case "RECOL":
                ManagedBuiltInBridge.ExecuteGeneratedRecolor(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int[]>(SetRecolorState));
                break;
            case "PALETTE":
                ManagedBuiltInBridge.ExecuteGeneratedPalette(
                    NormalizeChannelId(channel, 1),
                    args,
                    new Action<int, int[]>(SetPaletteState));
                break;
            case "POINT":
            case "POINT_R":
                throw UnsupportedBuiltInStatementException(name);
            case "STOP":
                throw new OperationCanceledException("STOP encountered.");
            default:
                throw UnsupportedBuiltInStatementException(name);
        }
    }

    // Writes INPUT's prompts. Without a variable, INPUT waits for a line and forgets it.
    public static void ExecuteInput(object? channel, object?[] prompts, bool hasVariables)
    {
        channel = ArgumentValue(channel);
        ReadArguments(prompts);
        __inputChannel = channel;
        // As on the QL, prompts are only for a window, not for a file that INPUT reads.
        if (FileOf(NormalizeChannelId(channel, 1)) is not null)
        {
            return;
        }

        if (prompts.Length > 0)
        {
            WriteToChannel(channel, ManagedBuiltInBridge.FormatPrintLine(prompts));
        }

        if (!hasVariables)
        {
            ReadLineFromChannel(channel);
        }
    }

    // Each variable of an INPUT takes a line of its own. A parameter is what its argument is: text for
    // a string variable.
    public static object? ReadInputValue(string targetType, object? currentValue = null)
    {
        var line = ReadLineFromChannel(__inputChannel) ?? throw SuperBasicError.EndOfFile();
        return ManagedBuiltInBridge.ParseInputValue(targetType == "void" ? (currentValue is string ? "string" : "float") : targetType, line);
    }

    public static object? ReadDataValue(string targetType)
    {
        if (__dataPointer >= __data.Length)
        {
            throw SuperBasicError.EndOfFile();
        }

        // READ assigns like any other assignment: a target with no declared type keeps the value as is.
        // An item that is not a constant is worked out when it is read.
        var item = __data[__dataPointer++];
        return CoerceAssignmentValue(targetType, item is Func<object?> expression ? expression() : item);
    }

    public static void RestoreData() => __dataPointer = 0;

    public static void RestoreToLine(int line)
    {
        var restoreTarget = __restorePoints
            .Where(entry => entry.Key >= line)
            .OrderBy(entry => entry.Key)
            .Select(entry => (int?)entry.Value)
            .FirstOrDefault();

        // After the last DATA there is nothing for READ.
        __dataPointer = restoreTarget ?? __data.Length;
    }
}
