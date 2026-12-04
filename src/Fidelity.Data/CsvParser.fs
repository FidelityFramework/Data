/// RFC 4180 CSV parser built on span scanning (zero XParsec).
namespace Fidelity.Data.CSV

open Fidelity.Data.SpanScanner

/// Parser implementation for CSV.
module CsvParser =

    let private parseQuotedField (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        pos <- pos + 1 // skip opening '"'
        let w = CharWriter(32)
        let mutable closed = false
        while not closed && pos < len do
            let c = s.[pos]
            if c = '"' then
                if pos + 1 < len && s.[pos + 1] = '"' then
                    w.WriteChar '"'
                    pos <- pos + 2
                else
                    pos <- pos + 1
                    closed <- true
            else
                w.WriteChar c
                pos <- pos + 1
        if closed then Ok (w.ToString())
        else Error $"CSV parse error at position {pos}: Unterminated quoted field"

    let private parseField (delim: char) (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        if pos < len && s.[pos] = '"' then
            parseQuotedField s &pos
        else
            let start = pos
            while pos < len && s.[pos] <> delim && s.[pos] <> '"' && s.[pos] <> '\n' && s.[pos] <> '\r' do
                pos <- pos + 1
            Ok (s.Substring(start, pos - start))

    let private parseRecord (delim: char) (s: string) (pos: byref<int>) : Result<string list, string> =
        let fields = ResizeArray<string>()
        let mutable err : string option = None
        let mutable more = true
        while more && err.IsNone do
            match parseField delim s &pos with
            | Error e -> err <- Some e
            | Ok f ->
                fields.Add(f)
                if pos < s.Length && s.[pos] = delim then
                    pos <- pos + 1
                else
                    more <- false
        match err with
        | Some e -> Error e
        | None -> Ok (Seq.toList fields)

    let private tryConsumeNewline (s: string) (pos: byref<int>) : bool =
        if pos + 1 < s.Length && s.[pos] = '\r' && s.[pos + 1] = '\n' then
            pos <- pos + 2; true
        elif pos < s.Length && s.[pos] = '\n' then
            pos <- pos + 1; true
        else false

    /// Parse a CSV string with the given configuration.
    let parseWith (config: CsvConfig) (input: string) : Result<CsvDocument, string> =
        let delim = config.Delimiter
        let mutable pos = 0
        let len = input.Length

        let parseRows () =
            let rows = ResizeArray<string list>()
            let mutable err : string option = None
            let mutable cont = pos < len
            while cont && err.IsNone do
                match parseRecord delim input &pos with
                | Error e -> err <- Some e
                | Ok r ->
                    rows.Add(r)
                    if tryConsumeNewline input &pos then
                        if pos >= len then cont <- false
                    elif pos >= len then
                        cont <- false
                    else
                        err <- Some $"CSV parse error at position {pos}: Unexpected character '{input.[pos]}'"
            match err with
            | Some e -> Error e
            | None ->
                Ok (rows |> Seq.toList |> List.filter (fun r -> not (r.Length = 1 && r.[0] = "")))

        if config.HasHeaders then
            match parseRecord delim input &pos with
            | Error e -> Error e
            | Ok headerRow ->
                if not (tryConsumeNewline input &pos) then
                    Error $"CSV parse error at position {pos}: Expected newline after header row"
                else
                    match parseRows () with
                    | Error e -> Error e
                    | Ok dataRows -> Ok { Headers = headerRow; Rows = dataRows }
        else
            match parseRows () with
            | Error e -> Error e
            | Ok dataRows -> Ok { Headers = []; Rows = dataRows }

    /// Parse a CSV string with default configuration (comma-delimited, with headers).
    let parse (input: string) : Result<CsvDocument, string> =
        parseWith CsvConfig.defaults input
