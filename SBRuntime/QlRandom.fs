namespace SBRuntime

open System

/// SuperBASIC's random numbers, which come in the ROM's own order: RANDOMISE with a number gives the same ones
/// as on the QL.
type QlRandom private (start: uint32) =
    inherit Random()

    let mutable state = start

    let next () =
        state <- state * 355u + 354u
        state

    /// RANDOMISE number.
    new (seed: int) =
        let seed = uint32 seed
        QlRandom((((seed >>> 16) ||| (seed <<< 16)) + seed) &&& ~~~1u)

    /// RANDOMISE by itself, and a program that has none.
    new () = QlRandom(Environment.TickCount * 7919)

    /// RND(first TO last). As on the QL, a range of all 65536 integers gives its first one.
    member _.Between(first: int, last: int) =
        let count = uint32 (last - first + 1) &&& 0xFFFFu
        first + int (((next () >>> 16) * count) >>> 16)

    override _.Sample() = float (next ()) / 4294967296.0
    override this.NextDouble() = this.Sample()
    override this.Next(minValue: int, maxValue: int) = if maxValue - minValue <= 1 then minValue else this.Between(minValue, maxValue - 1)
    override this.Next(maxValue: int) = this.Next(0, maxValue)
    override this.Next() = this.Next(0, 32768)
