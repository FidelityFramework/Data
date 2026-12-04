/// RFC 8259 JSON parser built on SIMD span scanning (zero XParsec, zero closures).
namespace Fidelity.Data.JSON

open System
open Fidelity.Data.SpanScanner

/// Parser implementation for JSON.
module JsonParser =

    let private parseHex4 (s: string) (pos: byref<int>) : Result<int, string> =
        if pos + 4 > s.Length then
            Error $"JSON parse error at position {pos}: Incomplete unicode escape"
        else
            let c0, c1, c2, c3 = s.[pos], s.[pos + 1], s.[pos + 2], s.[pos + 3]
            if isHexDigit c0 && isHexDigit c1 && isHexDigit c2 && isHexDigit c3 then
                pos <- pos + 4
                Ok ((hexValue c0 <<< 12) ||| (hexValue c1 <<< 8) ||| (hexValue c2 <<< 4) ||| hexValue c3)
            else
                Error $"JSON parse error at position {pos}: Invalid unicode escape"

    let private parseString (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        if pos >= len || s.[pos] <> '"' then
            Error $"JSON parse error at position {pos}: Expected '\"'"
        else
            pos <- pos + 1
            let firstEnd = scanJsonPlainRunSafe s pos
            if firstEnd < len && s.[firstEnd] = '"' then
                // Zero-copy fast path: entire string had no escapes or surrogates!
                let res = s.Substring(pos, firstEnd - pos)
                pos <- firstEnd + 1
                Ok res
            else
                let w = CharWriter(max 32 (firstEnd - pos + 16))
                if firstEnd > pos then w.WriteSlice(s, pos, firstEnd - pos)
                pos <- firstEnd
                let mutable err : string option = None
                let mutable closed = false
                while not closed && err.IsNone do
                    if pos >= len then
                        err <- Some $"JSON parse error at position {pos}: Unterminated string"
                    else
                        let c = s.[pos]
                        if c = '"' then
                            pos <- pos + 1
                            closed <- true
                        elif c = '\\' then
                            pos <- pos + 1
                            if pos >= len then
                                err <- Some $"JSON parse error at position {pos}: Unterminated escape"
                            else
                                let esc = s.[pos]
                                pos <- pos + 1
                                match esc with
                                | '"'  -> w.WriteChar '"'
                                | '\\' -> w.WriteChar '\\'
                                | '/'  -> w.WriteChar '/'
                                | 'b'  -> w.WriteChar '\b'
                                | 'f'  -> w.WriteChar '\f'
                                | 'n'  -> w.WriteChar '\n'
                                | 'r'  -> w.WriteChar '\r'
                                | 't'  -> w.WriteChar '\t'
                                | 'u'  ->
                                    match parseHex4 s &pos with
                                    | Error e -> err <- Some e
                                    | Ok high ->
                                        if high >= 0xD800 && high <= 0xDBFF then
                                            if pos + 2 <= len && s.[pos] = '\\' && s.[pos + 1] = 'u' then
                                                pos <- pos + 2
                                                match parseHex4 s &pos with
                                                | Error e -> err <- Some e
                                                | Ok low when low >= 0xDC00 && low <= 0xDFFF ->
                                                    w.WriteChar (char high)
                                                    w.WriteChar (char low)
                                                | Ok _ ->
                                                    err <- Some $"JSON parse error at position {pos}: A high surrogate must be followed by a low surrogate escape"
                                            else
                                                err <- Some $"JSON parse error at position {pos}: A high surrogate must be followed by a low surrogate escape"
                                        elif high >= 0xDC00 && high <= 0xDFFF then
                                            err <- Some $"JSON parse error at position {pos}: An unpaired low surrogate is not a Unicode scalar"
                                        else
                                            w.WriteChar (char high)
                                | _ -> err <- Some $"JSON parse error at position {pos - 1}: Invalid escape: \\{esc}"
                        elif c <= '\u001F' then
                            err <- Some $"JSON parse error at position {pos}: Unescaped control character"
                        elif c >= '\uD800' && c <= '\uDBFF' then
                            if pos + 1 < len && s.[pos + 1] >= '\uDC00' && s.[pos + 1] <= '\uDFFF' then
                                w.WriteChar c
                                w.WriteChar s.[pos + 1]
                                pos <- pos + 2
                            else
                                err <- Some $"JSON parse error at position {pos}: Unpaired high surrogate"
                        elif c >= '\uDC00' && c <= '\uDFFF' then
                            err <- Some $"JSON parse error at position {pos}: An unpaired low surrogate is not a Unicode scalar"
                        else
                            let nextEnd = scanJsonPlainRunSafe s pos
                            w.WriteSlice(s, pos, nextEnd - pos)
                            pos <- nextEnd
                match err with
                | Some e -> Error e
                | None -> Ok (w.ToString())

    let private parseNumber (s: string) (pos: byref<int>) : Result<JsonValue, string> =
        let start = pos
        let len = s.Length
        while pos < len && (let c = s.[pos] in isAsciiDigit c || c = '+' || c = '-' || c = '.' || c = 'e' || c = 'E') do
            pos <- pos + 1
        let token = s.Substring(start, pos - start)
        match JsonNumberLiteral.tryCreate token with
        | Ok literal -> Ok (JsonValue.NumberLiteral literal)
        | Error message -> Error $"JSON parse error at position {start}: {message}"

    let rec private parseValue (s: string) (pos: byref<int>) (depth: int) (maxDepth: int) : Result<JsonValue, string> =
        let len = s.Length
        if pos >= len then
            Error $"JSON parse error at position {pos}: Unexpected end of input"
        else
            match s.[pos] with
            | '"' ->
                match parseString s &pos with
                | Ok str -> Ok (JsonValue.String str)
                | Error e -> Error e
            | '{' ->
                if depth >= maxDepth then
                    Error $"JSON parse error at position {pos}: Maximum JSON nesting depth of {maxDepth} exceeded"
                else
                    pos <- pos + 1
                    skipWs s &pos
                    if pos < len && s.[pos] = '}' then
                        pos <- pos + 1
                        Ok (JsonValue.Object [])
                    else
                        let pairs = ResizeArray<string * JsonValue>()
                        let mutable err : string option = None
                        let mutable doneObj = false
                        while not doneObj && err.IsNone do
                            skipWs s &pos
                            match parseString s &pos with
                            | Error e -> err <- Some e
                            | Ok key ->
                                skipWs s &pos
                                if pos >= len || s.[pos] <> ':' then
                                    err <- Some $"JSON parse error at position {pos}: Expected ':'"
                                else
                                    pos <- pos + 1
                                    skipWs s &pos
                                    match parseValue s &pos (depth + 1) maxDepth with
                                    | Error e -> err <- Some e
                                    | Ok v ->
                                        pairs.Add(key, v)
                                        skipWs s &pos
                                        if pos < len && s.[pos] = ',' then
                                            pos <- pos + 1
                                        elif pos < len && s.[pos] = '}' then
                                            pos <- pos + 1
                                            doneObj <- true
                                        else
                                            err <- Some $"JSON parse error at position {pos}: Expected ',' or '}}'"
                        match err with
                        | Some e -> Error e
                        | None -> Ok (JsonValue.Object (Seq.toList pairs))
            | '[' ->
                if depth >= maxDepth then
                    Error $"JSON parse error at position {pos}: Maximum JSON nesting depth of {maxDepth} exceeded"
                else
                    pos <- pos + 1
                    skipWs s &pos
                    if pos < len && s.[pos] = ']' then
                        pos <- pos + 1
                        Ok (JsonValue.Array [])
                    else
                        let items = ResizeArray<JsonValue>()
                        let mutable err : string option = None
                        let mutable doneArr = false
                        while not doneArr && err.IsNone do
                            skipWs s &pos
                            match parseValue s &pos (depth + 1) maxDepth with
                            | Error e -> err <- Some e
                            | Ok v ->
                                items.Add(v)
                                skipWs s &pos
                                if pos < len && s.[pos] = ',' then
                                    pos <- pos + 1
                                elif pos < len && s.[pos] = ']' then
                                    pos <- pos + 1
                                    doneArr <- true
                                else
                                    err <- Some $"JSON parse error at position {pos}: Expected ',' or ']'"
                        match err with
                        | Some e -> Error e
                        | None -> Ok (JsonValue.Array (Seq.toList items))
            | 't' ->
                if startsWithAt s pos "true" then pos <- pos + 4; Ok (JsonValue.Bool true)
                else Error $"JSON parse error at position {pos}: Expected 'true'"
            | 'f' ->
                if startsWithAt s pos "false" then pos <- pos + 5; Ok (JsonValue.Bool false)
                else Error $"JSON parse error at position {pos}: Expected 'false'"
            | 'n' ->
                if startsWithAt s pos "null" then pos <- pos + 4; Ok JsonValue.Null
                else Error $"JSON parse error at position {pos}: Expected 'null'"
            | c when c = '-' || isAsciiDigit c ->
                parseNumber s &pos
            | c ->
                Error $"JSON parse error at position {pos}: Unexpected character: '{c}'"

    /// Parse with a nonnegative nesting limit, counting open arrays and objects.
    let parseWithMaxDepth (maxDepth: int) (input: string) : Result<JsonValue, string> =
        if maxDepth < 0 then Error "Maximum JSON nesting depth must be nonnegative."
        elif isNull input then Error "JSON input must not be null."
        else
            let mutable pos = 0
            skipWs input &pos
            match parseValue input &pos 0 maxDepth with
            | Error e -> Error e
            | Ok value ->
                skipWs input &pos
                if pos <> input.Length then
                    Error $"JSON parse error at position {pos}: Unexpected trailing character '{input.[pos]}'"
                else
                    Ok value

    /// Parse a JSON string, limiting open arrays and objects to 64 levels.
    let parse (input: string) : Result<JsonValue, string> =
        parseWithMaxDepth 64 input
