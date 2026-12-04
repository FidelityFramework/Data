/// XML 1.0 parser built on span scanning (zero XParsec).
namespace Fidelity.Data.XML

open System
open Fidelity.Data.SpanScanner

/// Parser implementation for XML.
module XmlParser =

    let private isNameStart (c: char) =
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = ':'

    let private isNameChar (c: char) =
        isNameStart c || isAsciiDigit c || c = '-' || c = '.'

    let private tryReadName (s: string) (pos: byref<int>) : string option =
        let len = s.Length
        if pos < len && isNameStart s.[pos] then
            let start = pos
            pos <- pos + 1
            while pos < len && isNameChar s.[pos] do
                pos <- pos + 1
            Some (s.Substring(start, pos - start))
        else None

    let private appendCodePoint (w: CharWriter) (value: int) =
        if value <= 0xFFFF then
            w.WriteChar (char value)
        else
            let adjusted = value - 0x10000
            w.WriteChar (char (0xD800 + (adjusted >>> 10)))
            w.WriteChar (char (0xDC00 + (adjusted &&& 0x3FF)))

    let private parseReference (s: string) (pos: byref<int>) (w: CharWriter) : Result<unit, string> =
        let start = pos
        let len = s.Length
        pos <- pos + 1 // skip '&'
        if pos < len && s.[pos] = '#' then
            pos <- pos + 1
            if pos < len && s.[pos] = 'x' then
                pos <- pos + 1
                let hexStart = pos
                let mutable acc = 0
                while pos < len && isHexDigit s.[pos] do
                    acc <- acc * 16 + hexValue s.[pos]
                    pos <- pos + 1
                if pos > hexStart && pos < len && s.[pos] = ';' then
                    pos <- pos + 1
                    appendCodePoint w acc
                    Ok ()
                else Error $"XML parse error at position {start}: Invalid hex character reference"
            else
                let decStart = pos
                let mutable acc = 0
                while pos < len && isAsciiDigit s.[pos] do
                    acc <- acc * 10 + (int s.[pos] - int '0')
                    pos <- pos + 1
                if pos > decStart && pos < len && s.[pos] = ';' then
                    pos <- pos + 1
                    appendCodePoint w acc
                    Ok ()
                else Error $"XML parse error at position {start}: Invalid decimal character reference"
        else
            let nameStart = pos
            while pos < len && s.[pos] <> ';' do
                pos <- pos + 1
            if pos >= len then
                Error $"XML parse error at position {start}: Unterminated entity reference"
            else
                let name = s.Substring(nameStart, pos - nameStart)
                pos <- pos + 1 // skip ';'
                match name with
                | "amp"  -> w.WriteChar '&'
                | "lt"   -> w.WriteChar '<'
                | "gt"   -> w.WriteChar '>'
                | "apos" -> w.WriteChar '\''
                | "quot" -> w.WriteChar '"'
                | _ ->
                    w.WriteChar '&'
                    w.WriteString name
                    w.WriteChar ';'
                Ok ()

    let private parseAttrValue (s: string) (pos: byref<int>) : Result<string, string> =
        let len = s.Length
        if pos >= len || (s.[pos] <> '"' && s.[pos] <> '\'') then
            Error $"XML parse error at position {pos}: Expected attribute quote"
        else
            let quote = s.[pos]
            pos <- pos + 1
            let w = CharWriter(32)
            let mutable err : string option = None
            let mutable closed = false
            while not closed && err.IsNone do
                if pos >= len then
                    err <- Some $"XML parse error at position {pos}: Unterminated attribute value"
                else
                    let c = s.[pos]
                    if c = quote then
                        pos <- pos + 1
                        closed <- true
                    elif c = '<' then
                        err <- Some $"XML parse error at position {pos}: '<' not allowed in attribute value"
                    elif c = '&' then
                        match parseReference s &pos w with
                        | Ok () -> ()
                        | Error e -> err <- Some e
                    else
                        w.WriteChar c
                        pos <- pos + 1
            match err with
            | Some e -> Error e
            | None -> Ok (w.ToString())

    let private parseAttributes (s: string) (pos: byref<int>) : Result<XmlAttribute list, string> =
        let attrs = ResizeArray<XmlAttribute>()
        let mutable err : string option = None
        let mutable cont = true
        while cont && err.IsNone do
            let beforeWs = pos
            skipWs s &pos
            if pos > beforeWs && pos < s.Length && isNameStart s.[pos] then
                match tryReadName s &pos with
                | None -> cont <- false
                | Some name ->
                    skipWs s &pos
                    if pos >= s.Length || s.[pos] <> '=' then
                        err <- Some $"XML parse error at position {pos}: Expected '=' after attribute '{name}'"
                    else
                        pos <- pos + 1
                        skipWs s &pos
                        match parseAttrValue s &pos with
                        | Error e -> err <- Some e
                        | Ok value -> attrs.Add({ Name = name; Value = value })
            else
                pos <- beforeWs
                cont <- false
        match err with
        | Some e -> Error e
        | None -> Ok (Seq.toList attrs)

    let private parseComment (s: string) (pos: byref<int>) : Result<XmlNode, string> =
        pos <- pos + 4 // skip "<!--"
        let closeIdx = s.IndexOf("-->", pos, StringComparison.Ordinal)
        if closeIdx < 0 then Error $"XML parse error at position {pos}: Unterminated comment"
        else
            let content = s.Substring(pos, closeIdx - pos)
            pos <- closeIdx + 3
            Ok (XmlNode.Comment content)

    let private parseCData (s: string) (pos: byref<int>) : Result<XmlNode, string> =
        pos <- pos + 9 // skip "<![CDATA["
        let closeIdx = s.IndexOf("]]>", pos, StringComparison.Ordinal)
        if closeIdx < 0 then Error $"XML parse error at position {pos}: Unterminated CDATA section"
        else
            let content = s.Substring(pos, closeIdx - pos)
            pos <- closeIdx + 3
            Ok (XmlNode.CData content)

    let private parsePI (s: string) (pos: byref<int>) : Result<XmlNode, string> =
        pos <- pos + 2 // skip "<?"
        match tryReadName s &pos with
        | None -> Error $"XML parse error at position {pos}: Expected PI target"
        | Some target ->
            let closeIdx = s.IndexOf("?>", pos, StringComparison.Ordinal)
            if closeIdx < 0 then Error $"XML parse error at position {pos}: Unterminated processing instruction"
            else
                let data = s.Substring(pos, closeIdx - pos).Trim()
                pos <- closeIdx + 2
                Ok (XmlNode.ProcessingInstruction (target, data))

    let private parseText (s: string) (pos: byref<int>) : Result<XmlNode, string> =
        let len = s.Length
        let w = CharWriter(32)
        let mutable err : string option = None
        while pos < len && s.[pos] <> '<' && err.IsNone do
            if s.[pos] = '&' then
                match parseReference s &pos w with
                | Ok () -> ()
                | Error e -> err <- Some e
            else
                let start = pos
                while pos < len && s.[pos] <> '<' && s.[pos] <> '&' do
                    pos <- pos + 1
                w.WriteSlice(s, start, pos - start)
        match err with
        | Some e -> Error e
        | None -> Ok (XmlNode.Text (w.ToString()))

    let rec private parseElement (s: string) (pos: byref<int>) : Result<XmlNode, string> =
        let len = s.Length
        if pos >= len || s.[pos] <> '<' then
            Error $"XML parse error at position {pos}: Expected '<'"
        else
            pos <- pos + 1
            match tryReadName s &pos with
            | None -> Error $"XML parse error at position {pos}: Expected element name"
            | Some elName ->
                match parseAttributes s &pos with
                | Error e -> Error e
                | Ok attrs ->
                    skipWs s &pos
                    if startsWithAt s pos "/>" then
                        pos <- pos + 2
                        Ok (XmlNode.Element (elName, attrs, []))
                    elif pos < len && s.[pos] = '>' then
                        pos <- pos + 1
                        let children = ResizeArray<XmlNode>()
                        let mutable err : string option = None
                        let mutable closed = false
                        while not closed && err.IsNone do
                            if pos >= len then
                                err <- Some $"XML parse error at position {pos}: Unclosed element <{elName}>"
                            elif startsWithAt s pos "</" then
                                pos <- pos + 2
                                match tryReadName s &pos with
                                | None -> err <- Some $"XML parse error at position {pos}: Expected closing tag name"
                                | Some closeName ->
                                    skipWs s &pos
                                    if pos >= len || s.[pos] <> '>' then
                                        err <- Some $"XML parse error at position {pos}: Expected '>' in closing tag"
                                    elif closeName <> elName then
                                        err <- Some $"XML parse error at position {pos}: Mismatched tags: <{elName}> closed by </{closeName}>"
                                    else
                                        pos <- pos + 1
                                        closed <- true
                            elif startsWithAt s pos "<!--" then
                                match parseComment s &pos with
                                | Ok n -> children.Add(n)
                                | Error e -> err <- Some e
                            elif startsWithAt s pos "<![CDATA[" then
                                match parseCData s &pos with
                                | Ok n -> children.Add(n)
                                | Error e -> err <- Some e
                            elif startsWithAt s pos "<?" then
                                match parsePI s &pos with
                                | Ok n -> children.Add(n)
                                | Error e -> err <- Some e
                            elif s.[pos] = '<' then
                                match parseElement s &pos with
                                | Ok n -> children.Add(n)
                                | Error e -> err <- Some e
                            else
                                match parseText s &pos with
                                | Ok n -> children.Add(n)
                                | Error e -> err <- Some e
                        match err with
                        | Some e -> Error e
                        | None -> Ok (XmlNode.Element (elName, attrs, Seq.toList children))
                    else
                        Error $"XML parse error at position {pos}: Expected '>' or '/>'"

    let private tryParseXmlDecl (s: string) (pos: byref<int>) : Result<XmlDeclaration option, string> =
        if not (startsWithAt s pos "<?xml") then Ok None
        else
            let saved = pos
            pos <- pos + 5
            let beforeWs = pos
            skipWs s &pos
            if pos = beforeWs then
                pos <- saved
                Ok None
            elif not (startsWithAt s pos "version") then
                Error $"XML parse error at position {pos}: Expected 'version' in XML declaration"
            else
                pos <- pos + 7
                skipWs s &pos
                if pos >= s.Length || s.[pos] <> '=' then
                    Error $"XML parse error at position {pos}: Expected '=' after version"
                else
                    pos <- pos + 1
                    skipWs s &pos
                    match parseAttrValue s &pos with
                    | Error e -> Error e
                    | Ok version ->
                        let mutable encoding = None
                        let mutable standalone = None
                        let mutable err : string option = None
                        let p1 = pos
                        skipWs s &pos
                        if pos > p1 && startsWithAt s pos "encoding" then
                            pos <- pos + 8
                            skipWs s &pos
                            if pos < s.Length && s.[pos] = '=' then
                                pos <- pos + 1
                                skipWs s &pos
                                match parseAttrValue s &pos with
                                | Ok enc -> encoding <- Some enc
                                | Error e -> err <- Some e
                            else err <- Some $"XML parse error at position {pos}: Expected '=' after encoding"
                        else pos <- p1
                        if err.IsNone then
                            let p2 = pos
                            skipWs s &pos
                            if pos > p2 && startsWithAt s pos "standalone" then
                                pos <- pos + 10
                                skipWs s &pos
                                if pos < s.Length && s.[pos] = '=' then
                                    pos <- pos + 1
                                    skipWs s &pos
                                    match parseAttrValue s &pos with
                                    | Ok st -> standalone <- Some st
                                    | Error e -> err <- Some e
                                else err <- Some $"XML parse error at position {pos}: Expected '=' after standalone"
                            else pos <- p2
                        match err with
                        | Some e -> Error e
                        | None ->
                            skipWs s &pos
                            if startsWithAt s pos "?>" then
                                pos <- pos + 2
                                Ok (Some { Version = version; Encoding = encoding; Standalone = standalone })
                            else
                                Error $"XML parse error at position {pos}: Expected '?>' to close XML declaration"

    let private skipMisc (s: string) (pos: byref<int>) : Result<unit, string> =
        let mutable err : string option = None
        let mutable cont = true
        while cont && err.IsNone do
            skipWs s &pos
            if startsWithAt s pos "<!--" then
                match parseComment s &pos with Ok _ -> () | Error e -> err <- Some e
            elif startsWithAt s pos "<?" then
                match parsePI s &pos with Ok _ -> () | Error e -> err <- Some e
            else
                cont <- false
        match err with Some e -> Error e | None -> Ok ()

    /// Parse an XML string into a document.
    let parse (input: string) : Result<XmlDocument, string> =
        let mutable pos = 0
        skipWs input &pos
        match tryParseXmlDecl input &pos with
        | Error e -> Error e
        | Ok decl ->
            match skipMisc input &pos with
            | Error e -> Error e
            | Ok () ->
                match parseElement input &pos with
                | Error e -> Error e
                | Ok root ->
                    match skipMisc input &pos with
                    | Error e -> Error e
                    | Ok () ->
                        skipWs input &pos
                        if pos <> input.Length then
                            Error $"XML parse error at position {pos}: Unexpected trailing content"
                        else
                            Ok { Declaration = decl; Root = root }
