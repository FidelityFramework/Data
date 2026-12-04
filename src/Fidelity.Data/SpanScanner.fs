/// Shared SIMD-accelerated span scanner and fast character writer for Fidelity.Data.
/// Zero external dependencies (replaces XParsec across JSON, TOML, CSV, XML, and YAML).
namespace Fidelity.Data

open System
open System.Runtime.CompilerServices
open System.Runtime.Intrinsics
open System.Text

module internal SpanScanner =

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let inline isAsciiDigit (c: char) = c >= '0' && c <= '9'

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let inline isHexDigit (c: char) =
        (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let inline hexValue (c: char) =
        if c >= '0' && c <= '9' then int c - int '0'
        elif c >= 'a' && c <= 'f' then int c - int 'a' + 10
        else int c - int 'A' + 10

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let inline isJsonWs (c: char) =
        c = ' ' || c = '\t' || c = '\n' || c = '\r'

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let inline isInlineWs (c: char) =
        c = ' ' || c = '\t'

    /// Skip JSON/XML whitespace (' ', '\t', '\n', '\r') with AVX2/Vector128 fast path.
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let skipWs (s: string) (pos: byref<int>) =
        let len = s.Length
        let mutable i = pos
        if Vector256.IsHardwareAccelerated && i + 16 <= len then
            let vSpace = Vector256.Create(uint16 ' ')
            let vTab   = Vector256.Create(uint16 '\t')
            let vLf    = Vector256.Create(uint16 '\n')
            let vCr    = Vector256.Create(uint16 '\r')
            let span = s.AsSpan()
            let mutable cont = true
            while cont && i + 16 <= len do
                let raw = System.Runtime.InteropServices.MemoryMarshal.Cast<char, uint16>(span.Slice(i, 16))
                let v = Vector256.Create<uint16>(raw)
                let m =
                    Vector256.Equals(v, vSpace)
                    ||| Vector256.Equals(v, vTab)
                    ||| Vector256.Equals(v, vLf)
                    ||| Vector256.Equals(v, vCr)
                let bits = m.ExtractMostSignificantBits()
                if bits = 0xFFFFu then
                    i <- i + 16
                else
                    let inv = (~~~bits) &&& 0xFFFFu
                    i <- i + System.Numerics.BitOperations.TrailingZeroCount(inv)
                    cont <- false
        while i < len && isJsonWs s.[i] do
            i <- i + 1
        pos <- i

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let skipInlineWs (s: string) (pos: byref<int>) =
        let len = s.Length
        let mutable i = pos
        while i < len && isInlineWs s.[i] do
            i <- i + 1
        pos <- i

    /// SIMD-accelerated scan for the end of a plain JSON string run
    /// (stops at '"', '\\', control < 0x20, or surrogate 0xD800..0xDFFF).
    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let scanJsonPlainRunSafe (s: string) (start: int) : int =
        let len = s.Length
        let mutable i = start
        if Vector256.IsHardwareAccelerated && i + 16 <= len then
            let vQuote = Vector256.Create(uint16 '"')
            let vBack  = Vector256.Create(uint16 '\\')
            let vCtrl  = Vector256.Create(uint16 0x0020)
            let vSurrLo = Vector256.Create(uint16 0xD800)
            let vSurrHi = Vector256.Create(uint16 0xDFFF)
            let span = s.AsSpan()
            let mutable cont = true
            while cont && i + 16 <= len do
                let raw = System.Runtime.InteropServices.MemoryMarshal.Cast<char, uint16>(span.Slice(i, 16))
                let v = Vector256.Create<uint16>(raw)
                let isSpecial =
                    Vector256.Equals(v, vQuote)
                    ||| Vector256.Equals(v, vBack)
                    ||| Vector256.LessThan(v, vCtrl)
                    ||| (Vector256.GreaterThanOrEqual(v, vSurrLo) &&& Vector256.LessThanOrEqual(v, vSurrHi))
                let bits = isSpecial.ExtractMostSignificantBits()
                if bits = 0u then
                    i <- i + 16
                else
                    i <- i + System.Numerics.BitOperations.TrailingZeroCount(bits)
                    cont <- false
        let mutable scanning = true
        while scanning && i < len do
            let c = s.[i]
            if c = '"' || c = '\\' || c <= '\u001F' || (c >= '\uD800' && c <= '\uDFFF') then
                scanning <- false
            else
                i <- i + 1
        i

    [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
    let inline startsWithAt (s: string) (pos: int) (lit: string) : bool =
        pos + lit.Length <= s.Length && String.CompareOrdinal(s, pos, lit, 0, lit.Length) = 0

    /// Fast pooled-array character writer (zero intermediate string concatenation).
    [<Sealed>]
    type CharWriter(initialCap: int) =
        let mutable buf = GC.AllocateUninitializedArray<char>(max 64 initialCap)
        let mutable len = 0

        let grow extra =
            let needed = len + extra
            let mutable cap = buf.Length * 2
            while cap < needed do cap <- cap * 2
            let next = GC.AllocateUninitializedArray<char>(cap)
            Array.Copy(buf, 0, next, 0, len)
            buf <- next

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member _.WriteChar(c: char) =
            if len >= buf.Length then grow 1
            buf.[len] <- c
            len <- len + 1

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member _.WriteString(s: string) =
            let n = s.Length
            if n > 0 then
                if len + n > buf.Length then grow n
                s.CopyTo(0, buf, len, n)
                len <- len + n

        [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
        member _.WriteSlice(s: string, start: int, count: int) =
            if count > 0 then
                if len + count > buf.Length then grow count
                s.CopyTo(start, buf, len, count)
                len <- len + count

        member _.Clear() = len <- 0
        member _.Length = len
        override _.ToString() = String(buf, 0, len)
