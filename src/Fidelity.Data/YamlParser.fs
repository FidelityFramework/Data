/// YAML 1.2 core-schema parser built on span scanning (zero XParsec).
namespace Fidelity.Data.YAML

open System
open Fidelity.Data.SpanScanner

/// Parser implementation for YAML.
module YamlParser =

    let inline private isNewline (c: char) = c = '\n' || c = '\r'

    let private tryConsumeNewline (s: string) (pos: byref<int>) : bool =
        if pos + 1 < s.Length && s.[pos] = '\r' && s.[pos + 1] = '\n' then
            pos <- pos + 2; true
        elif pos < s.Length && s.[pos] = '\n' then
            pos <- pos + 1; true
        else false

    let private skipComment (s: string) (pos: byref<int>) =
        if pos < s.Length && s.[pos] = '#' then
            while pos < s.Length && not (isNewline s.[pos]) do
                pos <- pos + 1

    let private skipTrailing (s: string) (pos: byref<int>) =
        skipInlineWs s &pos
        skipComment s &pos

    let private skipBlankLines (s: string) (pos: byref<int>) =
        let mutable cont = true
        while cont && pos < s.Length do
            match s.[pos] with
            | '\n' | '\r' -> if not (tryConsumeNewline s &pos) then cont <- false
            | '#' ->
                skipComment s &pos
                if not (tryConsumeNewline s &pos) then cont <- false
            | _ -> cont <- false

    let private consumeIndent (s: string) (pos: byref<int>) : int =
        let start = pos
        while pos < s.Length && s.[pos] = ' ' do
            pos <- pos + 1
        pos - start

    let private tryConsumeIndent (s: string) (pos: byref<int>) (n: int) : bool =
        if pos + n > s.Length then false
        else
            let mutable ok = true
            let mutable i = 0
            while i < n && ok do
                if s.[pos + i] <> ' ' then ok <- false
                i <- i + 1
            if ok then pos <- pos + n
            ok

    let private parseHexN (s: string) (pos: byref<int>) (count: int) : Result<int, string> =
        if pos + count > s.Length then Error $"YAML parse error at position {pos}: Incomplete hex escape"
        else
            let mutable acc = 0
            let mutable ok = true
            let mutable i = 0
            while i < count && ok do
                let c = s.[pos + i]
                if isHexDigit c then acc <- (acc <<< 4) ||| hexValue c
                else ok <- false
                i <- i + 1
            if ok then
                pos <- pos + count
                Ok acc
            else Error $"YAML parse error at position {pos}: Invalid hex escape"

    let private parseDoubleQuoted (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        if pos >= len || s.[pos] <> '"' then Error $"YAML parse error at position {pos}: Expected '\"'"
        else
            pos <- pos + 1
            let w = CharWriter(32)
            let mutable err : string option = None
            let mutable closed = false
            while not closed && err.IsNone do
                if pos >= len then err <- Some $"YAML parse error at position {pos}: Unterminated double-quoted string"
                else
                    let c = s.[pos]
                    if c = '"' then pos <- pos + 1; closed <- true
                    elif c = '\\' then
                        pos <- pos + 1
                        if pos >= len then err <- Some $"YAML parse error at position {pos}: Unterminated escape"
                        else
                            let esc = s.[pos]
                            pos <- pos + 1
                            match esc with
                            | '"' -> w.WriteChar '"'
                            | '\\' -> w.WriteChar '\\'
                            | '/' -> w.WriteChar '/'
                            | 'b' -> w.WriteChar '\b'
                            | 'f' -> w.WriteChar '\f'
                            | 'n' -> w.WriteChar '\n'
                            | 'r' -> w.WriteChar '\r'
                            | 't' -> w.WriteChar '\t'
                            | '0' -> w.WriteChar '\u0000'
                            | 'a' -> w.WriteChar '\a'
                            | 'e' -> w.WriteChar '\u001B'
                            | 'x' ->
                                match parseHexN s &pos 2 with
                                | Ok v -> w.WriteChar (char v)
                                | Error e -> err <- Some e
                            | 'u' ->
                                match parseHexN s &pos 4 with
                                | Ok v -> w.WriteChar (char v)
                                | Error e -> err <- Some e
                            | _ -> err <- Some $"YAML parse error at position {pos - 1}: Invalid YAML escape: \\{esc}"
                    else
                        w.WriteChar c
                        pos <- pos + 1
            match err with Some e -> Error e | None -> Ok (w.ToString())

    let private parseSingleQuoted (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        if pos >= len || s.[pos] <> '\'' then Error $"YAML parse error at position {pos}: Expected '''"
        else
            pos <- pos + 1
            let w = CharWriter(32)
            let mutable closed = false
            while not closed && pos < len do
                if s.[pos] = '\'' then
                    if pos + 1 < len && s.[pos + 1] = '\'' then
                        w.WriteChar '\''
                        pos <- pos + 2
                    else
                        pos <- pos + 1
                        closed <- true
                else
                    w.WriteChar s.[pos]
                    pos <- pos + 1
            if closed then Ok (w.ToString())
            else Error $"YAML parse error at position {pos}: Unterminated single-quoted string"

    let private parsePlainScalar (inFlow: bool) (s: string) (pos: byref<int>) : Result<string, string> =
        let start = pos
        let len = s.Length
        while pos < len && (
            let c = s.[pos]
            not (isNewline c) && c <> '#' && c <> ':' &&
            (not inFlow || (c <> ',' && c <> '[' && c <> ']' && c <> '{' && c <> '}'))) do
            pos <- pos + 1
        if pos = start then Error $"YAML parse error at position {pos}: Expected plain scalar"
        else Ok (s.Substring(start, pos - start).TrimEnd())

    let private resolveScalar (s: string) : YamlValue =
        match s with
        | "null" | "Null" | "NULL" | "~" -> YamlValue.Null
        | _ -> YamlValue.Scalar s

    let private readRestOfLine (str: string) (p: byref<int>) =
        let start = p
        while p < str.Length && not (isNewline str.[p]) do p <- p + 1
        str.Substring(start, p - start)

    let private parseBlockScalar (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        let isFolded = s.[pos] = '>'
        pos <- pos + 1
        let chomp =
            if pos < len && (s.[pos] = '-' || s.[pos] = '+') then
                let c = s.[pos]
                pos <- pos + 1
                Some c
            else None
        skipTrailing s &pos
        if not (tryConsumeNewline s &pos) then
            Error $"YAML parse error at position {pos}: Expected newline after block scalar indicator"
        else
            skipBlankLines s &pos
            let firstIndent = consumeIndent s &pos
            let blockIndent = max firstIndent 1
            let lines = ResizeArray<string>()
            lines.Add(readRestOfLine s &pos)
            let mutable cont = tryConsumeNewline s &pos
            while cont && pos < len do
                let saved = pos
                let ind = consumeIndent s &pos
                let line = readRestOfLine s &pos
                if ind >= blockIndent then
                    lines.Add(line)
                    cont <- tryConsumeNewline s &pos
                elif line.TrimEnd().Length = 0 then
                    lines.Add("")
                    cont <- tryConsumeNewline s &pos
                else
                    pos <- saved
                    cont <- false
            let content =
                if isFolded then
                    let w = CharWriter(64)
                    let mutable prevEmpty = false
                    for i = 0 to lines.Count - 1 do
                        let line = lines.[i]
                        if line = "" then
                            w.WriteChar '\n'
                            prevEmpty <- true
                        else
                            if i > 0 && not prevEmpty then w.WriteChar ' '
                            w.WriteString line
                            prevEmpty <- false
                    w.ToString()
                else
                    String.Join("\n", lines)
            let chomped =
                match chomp with
                | Some '-' -> content.TrimEnd('\n').TrimEnd('\r')
                | Some '+' -> content + "\n"
                | _ -> content.TrimEnd('\n').TrimEnd('\r') + "\n"
            Ok chomped

    let rec private parseFlowValue (s: string) (pos: byref<int>) : Result<YamlValue, string> =
        if pos >= s.Length then Error $"YAML parse error at position {pos}: Unexpected end of input"
        else
            match s.[pos] with
            | '[' -> parseFlowSequence s &pos
            | '{' -> parseFlowMapping s &pos
            | '"' -> parseDoubleQuoted s &pos |> Result.map YamlValue.Scalar
            | '\'' -> parseSingleQuoted s &pos |> Result.map YamlValue.Scalar
            | _ -> parsePlainScalar true s &pos |> Result.map resolveScalar

    and private parseFlowSequence (s: string) (pos: byref<int>) : Result<YamlValue, string> =
        pos <- pos + 1 // '['
        skipInlineWs s &pos
        if pos < s.Length && s.[pos] = ']' then
            pos <- pos + 1
            Ok (YamlValue.Sequence [])
        else
            let items = ResizeArray<YamlValue>()
            let mutable err : string option = None
            let mutable closed = false
            while not closed && err.IsNone do
                skipInlineWs s &pos
                match parseFlowValue s &pos with
                | Error e -> err <- Some e
                | Ok v ->
                    items.Add(v)
                    skipInlineWs s &pos
                    if pos < s.Length && s.[pos] = ',' then pos <- pos + 1
                    elif pos < s.Length && s.[pos] = ']' then pos <- pos + 1; closed <- true
                    else err <- Some $"YAML parse error at position {pos}: Expected ',' or ']'"
            match err with Some e -> Error e | None -> Ok (YamlValue.Sequence (Seq.toList items))

    and private parseFlowMapping (s: string) (pos: byref<int>) : Result<YamlValue, string> =
        pos <- pos + 1 // '{'
        skipInlineWs s &pos
        if pos < s.Length && s.[pos] = '}' then
            pos <- pos + 1
            Ok (YamlValue.Mapping [])
        else
            let pairs = ResizeArray<string * YamlValue>()
            let mutable err : string option = None
            let mutable closed = false
            while not closed && err.IsNone do
                skipInlineWs s &pos
                let keyRes =
                    if pos < s.Length && s.[pos] = '"' then parseDoubleQuoted s &pos
                    elif pos < s.Length && s.[pos] = '\'' then parseSingleQuoted s &pos
                    else parsePlainScalar true s &pos
                match keyRes with
                | Error e -> err <- Some e
                | Ok key ->
                    skipInlineWs s &pos
                    if pos >= s.Length || s.[pos] <> ':' then
                        err <- Some $"YAML parse error at position {pos}: Expected ':' in flow mapping"
                    else
                        pos <- pos + 1
                        skipInlineWs s &pos
                        match parseFlowValue s &pos with
                        | Error e -> err <- Some e
                        | Ok v ->
                            pairs.Add(key, v)
                            skipInlineWs s &pos
                            if pos < s.Length && s.[pos] = ',' then pos <- pos + 1
                            elif pos < s.Length && s.[pos] = '}' then pos <- pos + 1; closed <- true
                            else err <- Some $"YAML parse error at position {pos}: Expected ',' or '}}'"
            match err with Some e -> Error e | None -> Ok (YamlValue.Mapping (Seq.toList pairs))

    and private parseInlineValue (s: string) (pos: byref<int>) : Result<YamlValue, string> =
        if pos >= s.Length then Ok YamlValue.Null
        else
            match s.[pos] with
            | '[' -> parseFlowSequence s &pos
            | '{' -> parseFlowMapping s &pos
            | '"' -> parseDoubleQuoted s &pos |> Result.map YamlValue.Scalar
            | '\'' -> parseSingleQuoted s &pos |> Result.map YamlValue.Scalar
            | '|' | '>' -> parseBlockScalar s &pos |> Result.map YamlValue.Scalar
            | _ -> parsePlainScalar false s &pos |> Result.map resolveScalar

    and private parseNestedOrInline (indent: int) (s: string) (pos: byref<int>) : Result<YamlValue, string> =
        if pos >= s.Length then Ok YamlValue.Null
        elif isNewline s.[pos] || s.[pos] = '#' then
            skipTrailing s &pos
            if not (tryConsumeNewline s &pos) then Ok YamlValue.Null
            else
                skipBlankLines s &pos
                let saved = pos
                let childIndent = consumeIndent s &pos
                if childIndent > indent && pos < s.Length then
                    parseBlockValueAfterIndent childIndent s &pos
                else
                    pos <- saved
                    Ok YamlValue.Null
        else
            parseInlineValue s &pos

    and private parseBlockSequenceBody (indent: int) (s: string) (pos: byref<int>) : Result<YamlValue, string> =
        if not (startsWithAt s pos "- ") then
            Error $"YAML parse error at position {pos}: Expected '- '"
        else
            let items = ResizeArray<YamlValue>()
            let mutable err : string option = None
            let mutable cont = true
            let mutable first = true
            while cont && err.IsNone do
                let hasItem =
                    if first then
                        first <- false
                        true
                    else
                        let saved = pos
                        skipBlankLines s &pos
                        if tryConsumeIndent s &pos indent && startsWithAt s pos "- " then true
                        else
                            pos <- saved
                            false
                if hasItem then
                    pos <- pos + 2
                    skipInlineWs s &pos
                    match parseNestedOrInline indent s &pos with
                    | Error e -> err <- Some e
                    | Ok v ->
                        items.Add(v)
                        let saved = pos
                        skipTrailing s &pos
                        if not (tryConsumeNewline s &pos) then pos <- saved
                else
                    cont <- false
            match err with Some e -> Error e | None -> Ok (YamlValue.Sequence (Seq.toList items))

    and private tryParseBlockMappingPair (indent: int) (s: string) (pos: byref<int>) : Result<(string * YamlValue) option, string> =
        let saved = pos
        if pos >= s.Length || startsWithAt s pos "..." then Ok None
        else
            let keyRes =
                if s.[pos] = '"' then parseDoubleQuoted s &pos
                elif s.[pos] = '\'' then parseSingleQuoted s &pos
                else parsePlainScalar false s &pos
            match keyRes with
            | Error _ ->
                pos <- saved
                Ok None
            | Ok key ->
                skipInlineWs s &pos
                if pos >= s.Length || s.[pos] <> ':' then
                    pos <- saved
                    Ok None
                else
                    pos <- pos + 1
                    skipInlineWs s &pos
                    match parseNestedOrInline indent s &pos with
                    | Error e -> Error e
                    | Ok v ->
                        let afterV = pos
                        skipTrailing s &pos
                        if not (tryConsumeNewline s &pos) then pos <- afterV
                        Ok (Some (key, v))

    and private tryParseBlockMappingBody (indent: int) (s: string) (pos: byref<int>) : Result<YamlValue option, string> =
        match tryParseBlockMappingPair indent s &pos with
        | Error e -> Error e
        | Ok None -> Ok None
        | Ok (Some firstPair) ->
            let pairs = ResizeArray<string * YamlValue>()
            pairs.Add(firstPair)
            let mutable err : string option = None
            let mutable cont = true
            while cont && err.IsNone do
                let saved = pos
                skipBlankLines s &pos
                if tryConsumeIndent s &pos indent then
                    match tryParseBlockMappingPair indent s &pos with
                    | Error e -> err <- Some e
                    | Ok (Some pair) -> pairs.Add(pair)
                    | Ok None -> pos <- saved; cont <- false
                else
                    pos <- saved
                    cont <- false
            match err with Some e -> Error e | None -> Ok (Some (YamlValue.Mapping (Seq.toList pairs)))

    and private parseBlockValueAfterIndent (indent: int) (s: string) (pos: byref<int>) : Result<YamlValue, string> =
        if pos >= s.Length then Ok YamlValue.Null
        else
            match s.[pos] with
            | '-' when startsWithAt s pos "- " -> parseBlockSequenceBody indent s &pos
            | '[' -> parseFlowSequence s &pos
            | '{' -> parseFlowMapping s &pos
            | '"' ->
                let saved = pos
                match tryParseBlockMappingBody indent s &pos with
                | Ok (Some m) -> Ok m
                | Error e -> Error e
                | Ok None -> pos <- saved; parseDoubleQuoted s &pos |> Result.map YamlValue.Scalar
            | '\'' ->
                let saved = pos
                match tryParseBlockMappingBody indent s &pos with
                | Ok (Some m) -> Ok m
                | Error e -> Error e
                | Ok None -> pos <- saved; parseSingleQuoted s &pos |> Result.map YamlValue.Scalar
            | '|' | '>' -> parseBlockScalar s &pos |> Result.map YamlValue.Scalar
            | _ ->
                let saved = pos
                match tryParseBlockMappingBody indent s &pos with
                | Ok (Some m) -> Ok m
                | Error e -> Error e
                | Ok None ->
                    pos <- saved
                    parsePlainScalar false s &pos |> Result.map resolveScalar

    /// Parse a YAML string into a value (first document).
    let parse (input: string) : Result<YamlValue, string> =
        if String.IsNullOrWhiteSpace input then
            Ok YamlValue.Null
        else
            let mutable pos = 0
            skipBlankLines input &pos
            if startsWithAt input pos "---" then
                let saved = pos
                pos <- pos + 3
                skipTrailing input &pos
                if not (tryConsumeNewline input &pos) then pos <- saved
            skipBlankLines input &pos
            let valueRes =
                if pos < input.Length && (input.[pos] = '[' || input.[pos] = '{') then
                    parseFlowValue input &pos
                else
                    let indent = consumeIndent input &pos
                    parseBlockValueAfterIndent indent input &pos
            match valueRes with
            | Error e -> Error e
            | Ok value ->
                skipBlankLines input &pos
                if startsWithAt input pos "..." then
                    pos <- pos + 3
                    skipTrailing input &pos
                skipBlankLines input &pos
                Ok value
