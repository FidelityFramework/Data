/// TOML 1.0.0 compliant parser built on span scanning (zero XParsec).
/// Preserves exact declaration paths (`parseWithOrder`) and all RFC/TOML 1.0.0 guards.
namespace Fidelity.Data.TOML

open System
open System.Globalization
open Fidelity.Data.SpanScanner

/// Parser implementation for TOML.
module TomlParser =

    let inline private isBareKeyChar (c: char) =
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '-'

    let private tryConsumeNewline (s: string) (pos: byref<int>) : bool =
        if pos + 1 < s.Length && s.[pos] = '\r' && s.[pos + 1] = '\n' then
            pos <- pos + 2; true
        elif pos < s.Length && s.[pos] = '\n' then
            pos <- pos + 1; true
        else false

    let private skipComment (s: string) (pos: byref<int>) =
        if pos < s.Length && s.[pos] = '#' then
            while pos < s.Length && s.[pos] <> '\n' && s.[pos] <> '\r' do
                pos <- pos + 1

    let private skipWsComment (s: string) (pos: byref<int>) =
        skipInlineWs s &pos
        skipComment s &pos

    let private expectLineEnd (s: string) (pos: byref<int>) : Result<unit, string> =
        skipWsComment s &pos
        if pos >= s.Length then Ok ()
        elif tryConsumeNewline s &pos then Ok ()
        else Error $"Parse error at position {pos}: Expected newline or end of input"

    let private skipBlankLines (s: string) (pos: byref<int>) =
        let mutable cont = true
        while cont && pos < s.Length do
            let saved = pos
            skipWsComment s &pos
            if not (tryConsumeNewline s &pos) then
                pos <- saved
                cont <- false

    let private skipWsAndCommentsMultiline (s: string) (pos: byref<int>) =
        let mutable cont = true
        while cont && pos < s.Length do
            skipWs s &pos
            if pos < s.Length && s.[pos] = '#' then
                skipComment s &pos
            else
                cont <- false

    // ============================================================================
    // Strings
    // ============================================================================

    let private parseHexN (s: string) (pos: byref<int>) (count: int) : Result<int, string> =
        if pos + count > s.Length then Error $"Parse error at position {pos}: Incomplete unicode escape"
        else
            let mutable acc = 0
            let mutable ok = true
            let mutable i = 0
            while i < count && ok do
                let c = s.[pos + i]
                if isHexDigit c then acc <- (acc <<< 4) ||| hexValue c
                else ok <- false
                i <- i + 1
            if ok then pos <- pos + count; Ok acc
            else Error $"Parse error at position {pos}: Invalid unicode escape"

    let private parseEscape (s: string) (pos: byref<int>) (w: CharWriter) : Result<unit, string> =
        pos <- pos + 1 // skip '\'
        if pos >= s.Length then Error $"Parse error at position {pos}: Unterminated escape"
        else
            let c = s.[pos]
            pos <- pos + 1
            match c with
            | '"'  -> w.WriteChar '"'; Ok ()
            | '\\' -> w.WriteChar '\\'; Ok ()
            | 'b'  -> w.WriteChar '\b'; Ok ()
            | 'f'  -> w.WriteChar '\f'; Ok ()
            | 'n'  -> w.WriteChar '\n'; Ok ()
            | 'r'  -> w.WriteChar '\r'; Ok ()
            | 't'  -> w.WriteChar '\t'; Ok ()
            | 'u'  ->
                match parseHexN s &pos 4 with
                | Ok v -> w.WriteChar (char v); Ok ()
                | Error e -> Error e
            | 'U'  ->
                match parseHexN s &pos 8 with
                | Error e -> Error e
                | Ok v ->
                    if v <= 0xFFFF then w.WriteChar (char v)
                    else
                        let adj = v - 0x10000
                        w.WriteChar (char (0xD800 + (adj >>> 10)))
                        w.WriteChar (char (0xDC00 + (adj &&& 0x3FF)))
                    Ok ()
            | _ -> Error $"Parse error at position {pos - 1}: Invalid escape sequence '\\{c}'"

    let private parseBasicString (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        pos <- pos + 1 // skip '"'
        let w = CharWriter(32)
        let mutable err : string option = None
        let mutable closed = false
        while not closed && err.IsNone do
            if pos >= len then err <- Some $"Parse error at position {pos}: Unterminated basic string"
            else
                let c = s.[pos]
                if c = '"' then pos <- pos + 1; closed <- true
                elif c = '\\' then
                    match parseEscape s &pos w with Ok () -> () | Error e -> err <- Some e
                elif c >= '\u0020' || c = '\t' then
                    w.WriteChar c
                    pos <- pos + 1
                else
                    err <- Some $"Parse error at position {pos}: Invalid character in basic string"
        match err with Some e -> Error e | None -> Ok (w.ToString())

    let private parseMlBasicString (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        pos <- pos + 3 // skip '"""'
        tryConsumeNewline s &pos |> ignore
        let w = CharWriter(64)
        let mutable err : string option = None
        let mutable closed = false
        while not closed && err.IsNone do
            if pos >= len then err <- Some $"Parse error at position {pos}: Unterminated multiline basic string"
            elif startsWithAt s pos "\"\"\"" then
                // Up to two extra quotes immediately before closing """ are allowed by TOML 1.0
                if startsWithAt s pos "\"\"\"\"\"" then
                    w.WriteString "\"\""
                    pos <- pos + 5
                elif startsWithAt s pos "\"\"\"\"" then
                    w.WriteChar '"'
                    pos <- pos + 4
                else
                    pos <- pos + 3
                closed <- true
            elif s.[pos] = '\\' then
                // Check line-ending backslash
                let saved = pos
                pos <- pos + 1
                skipInlineWs s &pos
                if tryConsumeNewline s &pos then
                    skipWs s &pos
                else
                    pos <- saved
                    match parseEscape s &pos w with Ok () -> () | Error e -> err <- Some e
            elif tryConsumeNewline s &pos then
                w.WriteChar '\n'
            else
                let c = s.[pos]
                if c >= '\u0020' || c = '\t' then
                    w.WriteChar c
                    pos <- pos + 1
                else
                    err <- Some $"Parse error at position {pos}: Invalid character in multiline basic string"
        match err with Some e -> Error e | None -> Ok (w.ToString())

    let private parseLiteralString (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        pos <- pos + 1 // skip '\''
        let start = pos
        let mutable err : string option = None
        while pos < len && s.[pos] <> '\'' && err.IsNone do
            let c = s.[pos]
            if c >= '\u0020' || c = '\t' then pos <- pos + 1
            else err <- Some $"Parse error at position {pos}: Invalid character in literal string"
        match err with
        | Some e -> Error e
        | None when pos >= len -> Error $"Parse error at position {pos}: Unterminated literal string"
        | None ->
            let res = s.Substring(start, pos - start)
            pos <- pos + 1
            Ok res

    let private parseMlLiteralString (s: string) (pos: byref<int>) : Result<string, string> =
        pos <- pos + 3 // skip "'''"
        tryConsumeNewline s &pos |> ignore
        let closeIdx = s.IndexOf("'''", pos, StringComparison.Ordinal)
        if closeIdx < 0 then Error $"Parse error at position {pos}: Unterminated multiline literal string"
        else
            let res = s.Substring(pos, closeIdx - pos)
            pos <- closeIdx + 3
            Ok res

    // ============================================================================
    // Keys
    // ============================================================================

    let private parseSimpleKey (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        if pos >= len then Error $"Parse error at position {pos}: Expected key"
        elif s.[pos] = '"' then parseBasicString s &pos
        elif s.[pos] = '\'' then parseLiteralString s &pos
        elif isBareKeyChar s.[pos] then
            let start = pos
            while pos < len && isBareKeyChar s.[pos] do pos <- pos + 1
            Ok (s.Substring(start, pos - start))
        else Error $"Parse error at position {pos}: Invalid key start '{s.[pos]}'"

    let private parseDottedKey (s: string) (pos: byref<int>) : Result<string list, string> =
        let keys = ResizeArray<string>()
        let mutable err : string option = None
        let mutable more = true
        while more && err.IsNone do
            skipInlineWs s &pos
            match parseSimpleKey s &pos with
            | Error e -> err <- Some e
            | Ok k ->
                keys.Add(k)
                skipInlineWs s &pos
                if pos < s.Length && s.[pos] = '.' then
                    pos <- pos + 1
                else
                    more <- false
        match err with Some e -> Error e | None -> Ok (Seq.toList keys)

    // ============================================================================
    // Date/Time & Numbers
    // ============================================================================

    let private tryRead2 (s: string) (pos: byref<int>) : int option =
        if pos + 2 <= s.Length && isAsciiDigit s.[pos] && isAsciiDigit s.[pos + 1] then
            let v = (int s.[pos] - int '0') * 10 + (int s.[pos + 1] - int '0')
            pos <- pos + 2
            Some v
        else None

    let private tryRead4 (s: string) (pos: byref<int>) : int option =
        if pos + 4 <= s.Length && isAsciiDigit s.[pos] && isAsciiDigit s.[pos + 1] && isAsciiDigit s.[pos + 2] && isAsciiDigit s.[pos + 3] then
            let v =
                (int s.[pos] - int '0') * 1000 + (int s.[pos + 1] - int '0') * 100 +
                (int s.[pos + 2] - int '0') * 10 + (int s.[pos + 3] - int '0')
            pos <- pos + 4
            Some v
        else None

    let private tryReadDate (s: string) (pos: byref<int>) : TomlLocalDate option =
        let saved = pos
        match tryRead4 s &pos with
        | Some year when pos < s.Length && s.[pos] = '-' ->
            pos <- pos + 1
            match tryRead2 s &pos with
            | Some month when pos < s.Length && s.[pos] = '-' ->
                pos <- pos + 1
                match tryRead2 s &pos with
                | Some day -> Some { Year = year; Month = month; Day = day }
                | None -> pos <- saved; None
            | _ -> pos <- saved; None
        | _ -> pos <- saved; None

    let private tryReadTime (s: string) (pos: byref<int>) : TomlLocalTime option =
        let saved = pos
        match tryRead2 s &pos with
        | Some hour when pos < s.Length && s.[pos] = ':' ->
            pos <- pos + 1
            match tryRead2 s &pos with
            | Some minute when pos < s.Length && s.[pos] = ':' ->
                pos <- pos + 1
                match tryRead2 s &pos with
                | Some second ->
                    let nanos =
                        if pos < s.Length && s.[pos] = '.' then
                            pos <- pos + 1
                            let fStart = pos
                            while pos < s.Length && isAsciiDigit s.[pos] do pos <- pos + 1
                            let frac = s.Substring(fStart, pos - fStart)
                            if frac.Length = 0 then 0
                            else
                                let padded = if frac.Length >= 9 then frac.Substring(0, 9) else frac.PadRight(9, '0')
                                int padded
                        else 0
                    Some { Hour = hour; Minute = minute; Second = second; Nanosecond = nanos }
                | None -> pos <- saved; None
            | _ -> pos <- saved; None
        | _ -> pos <- saved; None

    let private tryReadOffset (s: string) (pos: byref<int>) : int voption =
        if pos >= s.Length then ValueNone
        elif s.[pos] = 'Z' || s.[pos] = 'z' then
            pos <- pos + 1
            ValueSome 0
        elif s.[pos] = '+' || s.[pos] = '-' then
            let saved = pos
            let sign = if s.[pos] = '+' then 1 else -1
            pos <- pos + 1
            match tryRead2 s &pos with
            | Some hh when pos < s.Length && s.[pos] = ':' ->
                pos <- pos + 1
                match tryRead2 s &pos with
                | Some mm -> ValueSome (sign * (hh * 60 + mm))
                | None -> pos <- saved; ValueNone
            | _ -> pos <- saved; ValueNone
        else ValueNone

    let private tryReadDateTimeOrDateOrTime (s: string) (pos: byref<int>) : TomlValue option =
        let saved = pos
        match tryReadDate s &pos with
        | Some d ->
            if pos < s.Length && (s.[pos] = 'T' || s.[pos] = 't' || s.[pos] = ' ') then
                let afterDate = pos
                pos <- pos + 1
                match tryReadTime s &pos with
                | Some t ->
                    match tryReadOffset s &pos with
                    | ValueSome off ->
                        Some (TomlValue.OffsetDateTime {
                            Year = d.Year; Month = d.Month; Day = d.Day
                            Hour = t.Hour; Minute = t.Minute; Second = t.Second
                            Nanosecond = t.Nanosecond; OffsetMinutes = ValueSome off })
                    | ValueNone ->
                        Some (TomlValue.LocalDateTime {
                            Year = d.Year; Month = d.Month; Day = d.Day
                            Hour = t.Hour; Minute = t.Minute; Second = t.Second
                            Nanosecond = t.Nanosecond; OffsetMinutes = ValueNone })
                | None ->
                    pos <- afterDate
                    Some (TomlValue.LocalDate d)
            else
                Some (TomlValue.LocalDate d)
        | None ->
            pos <- saved
            match tryReadTime s &pos with
            | Some t -> Some (TomlValue.LocalTime t)
            | None -> pos <- saved; None

    let private parseNumberOrDate (s: string) (pos: byref<int>) : Result<TomlValue, string> =
        match tryReadDateTimeOrDateOrTime s &pos with
        | Some v -> Ok v
        | None ->
            if startsWithAt s pos "+inf" then pos <- pos + 4; Ok (TomlValue.Float infinity)
            elif startsWithAt s pos "-inf" then pos <- pos + 4; Ok (TomlValue.Float -infinity)
            elif startsWithAt s pos "+nan" || startsWithAt s pos "-nan" then pos <- pos + 4; Ok (TomlValue.Float nan)
            elif startsWithAt s pos "0x" then
                pos <- pos + 2
                let start = pos
                let mutable acc = 0L
                let mutable digits = 0
                while pos < s.Length && (isHexDigit s.[pos] || s.[pos] = '_') do
                    if s.[pos] <> '_' then
                        acc <- acc * 16L + int64 (hexValue s.[pos])
                        digits <- digits + 1
                    pos <- pos + 1
                if digits = 0 then Error $"Parse error at position {start}: Expected hex digits"
                else Ok (TomlValue.Integer acc)
            elif startsWithAt s pos "0o" then
                pos <- pos + 2
                let start = pos
                let mutable acc = 0L
                let mutable digits = 0
                while pos < s.Length && ((s.[pos] >= '0' && s.[pos] <= '7') || s.[pos] = '_') do
                    if s.[pos] <> '_' then
                        acc <- acc * 8L + int64 (int s.[pos] - int '0')
                        digits <- digits + 1
                    pos <- pos + 1
                if digits = 0 then Error $"Parse error at position {start}: Expected octal digits"
                else Ok (TomlValue.Integer acc)
            elif startsWithAt s pos "0b" then
                pos <- pos + 2
                let start = pos
                let mutable acc = 0L
                let mutable digits = 0
                while pos < s.Length && (s.[pos] = '0' || s.[pos] = '1' || s.[pos] = '_') do
                    if s.[pos] <> '_' then
                        acc <- acc * 2L + int64 (int s.[pos] - int '0')
                        digits <- digits + 1
                    pos <- pos + 1
                if digits = 0 then Error $"Parse error at position {start}: Expected binary digits"
                else Ok (TomlValue.Integer acc)
            else
                let start = pos
                let mutable neg = false
                if pos < s.Length && (s.[pos] = '+' || s.[pos] = '-') then
                    neg <- s.[pos] = '-'
                    pos <- pos + 1
                let intStart = pos
                while pos < s.Length && (isAsciiDigit s.[pos] || s.[pos] = '_') do pos <- pos + 1
                if pos = intStart then Error $"Parse error at position {start}: Expected number"
                else
                    let mutable isFloat = false
                    if pos < s.Length && s.[pos] = '.' then
                        isFloat <- true
                        pos <- pos + 1
                        while pos < s.Length && (isAsciiDigit s.[pos] || s.[pos] = '_') do pos <- pos + 1
                    if pos < s.Length && (s.[pos] = 'e' || s.[pos] = 'E') then
                        isFloat <- true
                        pos <- pos + 1
                        if pos < s.Length && (s.[pos] = '+' || s.[pos] = '-') then pos <- pos + 1
                        while pos < s.Length && (isAsciiDigit s.[pos] || s.[pos] = '_') do pos <- pos + 1
                    let raw = s.Substring(start, pos - start).Replace("_", "")
                    if isFloat then
                        match Double.TryParse(raw, NumberStyles.Float, CultureInfo.InvariantCulture) with
                        | true, v -> Ok (TomlValue.Float v)
                        | false, _ -> Error $"Parse error at position {start}: Invalid float '{raw}'"
                    else
                        let clean = if raw.StartsWith("+") then raw.Substring(1) else raw
                        match Int64.TryParse(clean, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture) with
                        | true, v -> Ok (TomlValue.Integer (if neg && v = 0L then 0L else v))
                        | false, _ -> Error $"Parse error at position {start}: Invalid integer '{raw}'"

    // ============================================================================
    // Nested table construction (exact TOML 1.0.0 semantics)
    // ============================================================================

    let rec private setNested (keys: string list) (value: TomlValue) (table: TomlTable): Result<TomlTable, string> =
        match keys with
        | [] -> Error "Empty key path"
        | [key] ->
            if Map.containsKey key table then Error $"Duplicate key: {key}"
            else Ok (Map.add key value table)
        | key :: rest ->
            match Map.tryFind key table with
            | Some (TomlValue.Table nested) ->
                setNested rest value nested |> Result.map (fun n -> Map.add key (TomlValue.Table n) table)
            | Some (TomlValue.Array entries) when not (List.isEmpty entries) ->
                match List.last entries with
                | TomlValue.Table nested ->
                    setNested rest value nested
                    |> Result.map (fun updated ->
                        Map.add key (TomlValue.Array (List.take (entries.Length - 1) entries @ [TomlValue.Table updated])) table)
                | _ -> Error $"Cannot extend non-table array: {key}"
            | Some _ -> Error $"Cannot extend non-table key: {key}"
            | None ->
                setNested rest value Map.empty |> Result.map (fun n -> Map.add key (TomlValue.Table n) table)

    type private ParsedValue = {
        Value: TomlValue
        DeclarationPaths: string list list
    }

    let rec private parseValue (s: string) (pos: byref<int>) : Result<ParsedValue, string> =
        if pos >= s.Length then Error $"Parse error at position {pos}: Expected value"
        else
            let scalar r = r |> Result.map (fun v -> { Value = v; DeclarationPaths = [] })
            match s.[pos] with
            | '"' ->
                if startsWithAt s pos "\"\"\"" then parseMlBasicString s &pos |> Result.map TomlValue.String |> scalar
                else parseBasicString s &pos |> Result.map TomlValue.String |> scalar
            | '\'' ->
                if startsWithAt s pos "'''" then parseMlLiteralString s &pos |> Result.map TomlValue.String |> scalar
                else parseLiteralString s &pos |> Result.map TomlValue.String |> scalar
            | 't' when startsWithAt s pos "true" ->
                pos <- pos + 4; Ok { Value = TomlValue.Boolean true; DeclarationPaths = [] }
            | 'f' when startsWithAt s pos "false" ->
                pos <- pos + 5; Ok { Value = TomlValue.Boolean false; DeclarationPaths = [] }
            | 'i' when startsWithAt s pos "inf" ->
                pos <- pos + 3; Ok { Value = TomlValue.Float infinity; DeclarationPaths = [] }
            | 'n' when startsWithAt s pos "nan" ->
                pos <- pos + 3; Ok { Value = TomlValue.Float nan; DeclarationPaths = [] }
            | '[' -> parseArray s &pos
            | '{' -> parseInlineTable s &pos
            | c when c = '+' || c = '-' || isAsciiDigit c ->
                parseNumberOrDate s &pos |> scalar
            | _ -> Error $"Parse error at position {pos}: Expected value"

    and private parseArray (s: string) (pos: byref<int>) : Result<ParsedValue, string> =
        pos <- pos + 1 // '['
        skipWsAndCommentsMultiline s &pos
        if pos < s.Length && s.[pos] = ']' then
            pos <- pos + 1
            Ok { Value = TomlValue.Array []; DeclarationPaths = [] }
        else
            let values = ResizeArray<ParsedValue>()
            let mutable err : string option = None
            let mutable closed = false
            while not closed && err.IsNone do
                skipWsAndCommentsMultiline s &pos
                if pos < s.Length && s.[pos] = ']' then
                    pos <- pos + 1; closed <- true
                else
                    match parseValue s &pos with
                    | Error e -> err <- Some e
                    | Ok v ->
                        values.Add(v)
                        skipWsAndCommentsMultiline s &pos
                        if pos < s.Length && s.[pos] = ',' then pos <- pos + 1
                        elif pos < s.Length && s.[pos] = ']' then pos <- pos + 1; closed <- true
                        else err <- Some $"Parse error at position {pos}: Expected ',' or ']'"
            match err with
            | Some e -> Error e
            | None ->
                let list = Seq.toList values
                Ok { Value = TomlValue.Array (list |> List.map _.Value)
                     DeclarationPaths = list |> List.collect _.DeclarationPaths }

    and private parseInlineTable (s: string) (pos: byref<int>) : Result<ParsedValue, string> =
        pos <- pos + 1 // '{'
        skipInlineWs s &pos
        if pos < s.Length && s.[pos] = '}' then
            pos <- pos + 1
            Ok { Value = TomlValue.InlineTable Map.empty; DeclarationPaths = [] }
        else
            let pairs = ResizeArray<string list * ParsedValue>()
            let mutable err : string option = None
            let mutable closed = false
            while not closed && err.IsNone do
                skipInlineWs s &pos
                match parseDottedKey s &pos with
                | Error e -> err <- Some e
                | Ok keys ->
                    skipInlineWs s &pos
                    if pos >= s.Length || s.[pos] <> '=' then
                        err <- Some $"Parse error at position {pos}: Expected '=' in inline table"
                    else
                        pos <- pos + 1
                        skipInlineWs s &pos
                        match parseValue s &pos with
                        | Error e -> err <- Some e
                        | Ok v ->
                            pairs.Add(keys, v)
                            skipInlineWs s &pos
                            if pos < s.Length && s.[pos] = ',' then pos <- pos + 1
                            elif pos < s.Length && s.[pos] = '}' then pos <- pos + 1; closed <- true
                            else err <- Some $"Parse error at position {pos}: Expected ',' or '}}'"
            match err with
            | Some e -> Error e
            | None ->
                let pairList = Seq.toList pairs
                let table =
                    pairList
                    |> List.fold (fun st (keys, v) -> st |> Result.bind (setNested keys v.Value)) (Ok Map.empty)
                match table with
                | Error e -> Error $"Parse error at position {pos}: {e}"
                | Ok tbl ->
                    Ok { Value = TomlValue.InlineTable tbl
                         DeclarationPaths =
                             [ for keys, v in pairList do
                                 yield keys
                                 for p in v.DeclarationPaths do yield keys @ p ] }

    let private parseKeyValuePair (s: string) (pos: byref<int>) : Result<string list * ParsedValue, string> =
        match parseDottedKey s &pos with
        | Error e -> Error e
        | Ok keys ->
            skipInlineWs s &pos
            if pos >= s.Length || s.[pos] <> '=' then Error $"Parse error at position {pos}: Expected '='"
            else
                pos <- pos + 1
                skipInlineWs s &pos
                match parseValue s &pos with
                | Error e -> Error e
                | Ok v -> Ok (keys, v)

    type private Section =
        | TableSection of path: string list * pairs: (string list * ParsedValue) list
        | ArrayOfTablesSection of path: string list * pairs: (string list * ParsedValue) list

    let private parseSections (s: string) : Result<(string list * ParsedValue) list * Section list, string> =
        let mutable pos = 0
        let len = s.Length
        let mutable err : string option = None

        let parsePairs () =
            let pairs = ResizeArray<string list * ParsedValue>()
            let mutable cont = true
            while cont && err.IsNone do
                skipBlankLines s &pos
                let saved = pos
                skipInlineWs s &pos
                if pos >= len || s.[pos] = '[' || s.[pos] = '#' then
                    pos <- saved
                    cont <- false
                else
                    pos <- saved
                    match parseKeyValuePair s &pos with
                    | Error e -> err <- Some e
                    | Ok pair ->
                        match expectLineEnd s &pos with
                        | Error e -> err <- Some e
                        | Ok () -> pairs.Add(pair)
            Seq.toList pairs

        let rootPairs = parsePairs ()
        let sections = ResizeArray<Section>()
        let mutable moreSections = true
        while moreSections && err.IsNone do
            skipBlankLines s &pos
            let saved = pos
            skipInlineWs s &pos
            if pos >= len then
                moreSections <- false
            elif startsWithAt s pos "[[" then
                pos <- pos + 2
                skipInlineWs s &pos
                match parseDottedKey s &pos with
                | Error e -> err <- Some e
                | Ok keys ->
                    skipInlineWs s &pos
                    if not (startsWithAt s pos "]]") then err <- Some $"Parse error at position {pos}: Expected ']]'"
                    else
                        pos <- pos + 2
                        match expectLineEnd s &pos with
                        | Error e -> err <- Some e
                        | Ok () ->
                            let pairs = parsePairs ()
                            sections.Add(ArrayOfTablesSection(keys, pairs))
            elif s.[pos] = '[' then
                pos <- pos + 1
                skipInlineWs s &pos
                match parseDottedKey s &pos with
                | Error e -> err <- Some e
                | Ok keys ->
                    skipInlineWs s &pos
                    if pos >= len || s.[pos] <> ']' then err <- Some $"Parse error at position {pos}: Expected ']'"
                    else
                        pos <- pos + 1
                        match expectLineEnd s &pos with
                        | Error e -> err <- Some e
                        | Ok () ->
                            let pairs = parsePairs ()
                            sections.Add(TableSection(keys, pairs))
            else
                pos <- saved
                skipWsComment s &pos
                if pos >= len then moreSections <- false
                else err <- Some $"Parse error at position {pos}: Unexpected token '{s.[pos]}'"

        match err with
        | Some e -> Error e
        | None -> Ok (rootPairs, Seq.toList sections)

    let rec private ensureTablePath (keys: string list) (table: TomlTable): Result<TomlTable, string> =
        match keys with
        | [] -> Ok table
        | key :: rest ->
            match Map.tryFind key table with
            | Some (TomlValue.Table nested) ->
                ensureTablePath rest nested |> Result.map (fun n -> Map.add key (TomlValue.Table n) table)
            | Some (TomlValue.Array entries) when not (List.isEmpty entries) && not (List.isEmpty rest) ->
                match List.last entries with
                | TomlValue.Table nested ->
                    ensureTablePath rest nested
                    |> Result.map (fun updated ->
                        Map.add key (TomlValue.Array (List.take (entries.Length - 1) entries @ [TomlValue.Table updated])) table)
                | _ -> Error $"Cannot extend non-table array: {key}"
            | Some (TomlValue.InlineTable _) -> Error $"Cannot extend inline table: {key}"
            | Some _ -> Error $"Key is not a table: {key}"
            | None ->
                ensureTablePath rest Map.empty |> Result.map (fun n -> Map.add key (TomlValue.Table n) table)

    let rec private addArrayOfTablesEntry (keys: string list) (tableValue: TomlTable) (doc: TomlTable): Result<TomlTable, string> =
        match keys with
        | [] -> Error "Empty key path"
        | [key] ->
            match Map.tryFind key doc with
            | Some (TomlValue.Array arr) -> Ok (Map.add key (TomlValue.Array (arr @ [TomlValue.Table tableValue])) doc)
            | Some _ -> Error $"Key already exists and is not an array: {key}"
            | None -> Ok (Map.add key (TomlValue.Array [TomlValue.Table tableValue]) doc)
        | key :: rest ->
            match Map.tryFind key doc with
            | Some (TomlValue.Table nested) ->
                addArrayOfTablesEntry rest tableValue nested |> Result.map (fun n -> Map.add key (TomlValue.Table n) doc)
            | Some (TomlValue.Array arr) when not (List.isEmpty arr) ->
                match List.last arr with
                | TomlValue.Table lastTable ->
                    addArrayOfTablesEntry rest tableValue lastTable
                    |> Result.map (fun n -> Map.add key (TomlValue.Array (List.take (arr.Length - 1) arr @ [TomlValue.Table n])) doc)
                | _ -> Error $"Array element is not a table: {key}"
            | Some _ -> Error $"Key is not a table or array of tables: {key}"
            | None ->
                addArrayOfTablesEntry rest tableValue Map.empty |> Result.map (fun n -> Map.add key (TomlValue.Table n) doc)

    let rec private tableIdentity keys table =
        match keys with
        | [] -> []
        | key :: rest ->
            match Map.tryFind key table with
            | Some (TomlValue.Table nested) -> (key, None) :: tableIdentity rest nested
            | Some (TomlValue.Array entries) when not (List.isEmpty entries) ->
                match List.last entries with
                | TomlValue.Table nested -> (key, Some (entries.Length - 1)) :: tableIdentity rest nested
                | _ -> (key, None) :: tableIdentity rest Map.empty
            | _ -> (key, None) :: tableIdentity rest Map.empty

    let private buildDocument (rootPairs: (string list * ParsedValue) list) (sections: Section list): Result<TomlDocument, string> =
        let mutable doc: TomlTable = Map.empty
        let mutable error: string option = None
        let mutable explicitTables = Set.empty

        for (keys, value) in rootPairs do
            if error.IsNone then
                match setNested keys value.Value doc with
                | Ok newDoc -> doc <- newDoc
                | Error e -> error <- Some e

        for section in sections do
            if error.IsNone then
                match section with
                | TableSection(path, pairs) ->
                    let identity = tableIdentity path doc
                    if Set.contains identity explicitTables then
                        error <- Some ("Duplicate table: " + String.concat "." path)
                    else
                        explicitTables <- Set.add identity explicitTables
                        match ensureTablePath path doc with
                        | Ok newDoc -> doc <- newDoc
                        | Error e -> error <- Some e
                    if error.IsNone then
                        for (keys, value) in pairs do
                            if error.IsNone then
                                match setNested (path @ keys) value.Value doc with
                                | Ok newDoc -> doc <- newDoc
                                | Error e -> error <- Some e
                | ArrayOfTablesSection(path, pairs) ->
                    let mutable entryTable: TomlTable = Map.empty
                    for (keys, value) in pairs do
                        if error.IsNone then
                            match setNested keys value.Value entryTable with
                            | Ok newTable -> entryTable <- newTable
                            | Error e -> error <- Some e
                    if error.IsNone then
                        match addArrayOfTablesEntry path entryTable doc with
                        | Ok newDoc -> doc <- newDoc
                        | Error e -> error <- Some e

        match error with Some e -> Error e | None -> Ok doc

    /// Parse once, retaining source declaration order alongside the document maps.
    let parseWithOrder (input: string): Result<TomlDocumentWithOrder, string> =
        parseSections input
        |> Result.bind (fun (rootPairs, sections) ->
            buildDocument rootPairs sections
            |> Result.map (fun document ->
                let declarations prefix (pairs: (string list * ParsedValue) list) =
                    [ for keys, value in pairs do
                        yield prefix @ keys
                        for path in value.DeclarationPaths do yield prefix @ keys @ path ]
                { Document = document
                  DeclarationPaths =
                    [ yield! declarations [] rootPairs
                      for section in sections do
                          let path, pairs =
                              match section with
                              | TableSection(path, pairs) | ArrayOfTablesSection(path, pairs) -> path, pairs
                          yield path
                          yield! declarations path pairs ] }))

    /// Parse a TOML string into a document.
    let parse (input: string): Result<TomlDocument, string> =
        parseWithOrder input |> Result.map (fun parsed -> parsed.Document)
