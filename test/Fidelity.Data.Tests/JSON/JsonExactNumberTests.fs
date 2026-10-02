/// Exact numeric transport and untrusted JSON input boundaries.
module Fidelity.Data.JSON.Tests.JsonExactNumberTests

open Expecto
open Fidelity.Data.JSON

[<Tests>]
let exactNumbers =
    testList "JSON Exact Numbers" [
        for token in [
            "9007199254740993"
            "18446744073709551615"
            "18446744073709551616"
            "-9223372036854775808"
            "-9223372036854775809"
            "123456789012345678901234567890.00000000000000000000000100"
            "-0.0000000000000000000000000000000000000012300"
            "1.2500e+000999999999999999999999999999999999999999"
            "2.00E-9999999999999999999999999999999999999999999"
            "-0"
        ] do
            testCase ("preserves token " + token) <| fun _ ->
                let parsed = Json.parseOrFail token
                match parsed with
                | JsonValue.NumberLiteral literal ->
                    Expect.equal (JsonNumberLiteral.text literal) token "the AST retains every character"
                | other -> failtestf "Parsing selected a numeric representation: %A" other
                Expect.equal (Json.serialize parsed) token "compact output preserves scale and magnitude"
                Expect.equal (Json.serializePretty parsed) token "pretty output preserves the token"

        test "signed endpoints construct and decode exactly" {
            for value in [-9223372036854775808L; -9007199254740993L; -1L; 0L; 9007199254740993L; 9223372036854775807L] do
                let json = Json.ofInt64 value
                Expect.equal (Json.tryAsInt64 json) (Some value) "constructed integer is exact"
                Expect.equal (json |> Json.serialize |> Json.parseOrFail |> Json.tryAsInt64) (Some value) "wire roundtrip is exact"
            Expect.equal (Json.ofInt64 -9223372036854775808L |> Json.serialize) "-9223372036854775808" "minimum does not overflow during construction"
        }

        test "unsigned endpoints construct and decode exactly" {
            for value in [0UL; 1UL; 9007199254740993UL; 9223372036854775808UL; 18446744073709551615UL] do
                let json = Json.ofUInt64 value
                Expect.equal (Json.tryAsUInt64 json) (Some value) "constructed integer is exact"
                Expect.equal (json |> Json.serialize |> Json.parseOrFail |> Json.tryAsUInt64) (Some value) "wire roundtrip is exact"
            Expect.equal (Json.ofUInt64 18446744073709551615UL |> Json.serialize) "18446744073709551615" "maximum spelling is exact"
        }

        test "integer protocol conversions reject other numeric spellings" {
            for token in ["1.0"; "1e0"; "1E+0"; "0.1"; "-0.0"; "100000000000000000000000000000000000000000"] do
                let parsed = Json.parseOrFail token
                Expect.isNone (Json.tryAsInt64 parsed) ("signed rejection: " + token)
                Expect.isNone (Json.tryAsUInt64 parsed) ("unsigned rejection: " + token)
            Expect.isNone (Json.tryAsInt64 (JsonValue.Number 1.0)) "an explicitly selected float is not an exact integer token"
            Expect.isNone (Json.tryAsUInt64 (JsonValue.Number 1.0)) "float provenance cannot be recovered by truncating"
            Expect.isNone (Json.tryAsUInt64 (Json.parseOrFail "-0")) "unsigned syntax rejects a minus sign"
            Expect.equal (Json.tryAsInt64 (Json.parseOrFail "-0")) (Some 0L) "signed zero has an exact integer value"
        }

        test "integer overflow is refused at each endpoint" {
            for token in ["9223372036854775808"; "-9223372036854775809"] do
                Expect.isNone (Json.parseOrFail token |> Json.tryAsInt64) "signed overflow"
            Expect.isNone (Json.parseOrFail "18446744073709551616" |> Json.tryAsUInt64) "unsigned overflow"
            Expect.isNone (Json.parseOrFail "-1" |> Json.tryAsUInt64) "unsigned underflow"
        }

        test "float selection is explicit and cannot corrupt the retained token" {
            let exact = Json.parseOrFail "9007199254740993"
            Expect.equal (Json.asNumber exact) (Some 9007199254740992.0) "caller explicitly accepts binary rounding"
            Expect.equal (Json.serialize exact) "9007199254740993" "selection did not alter the AST"
            Expect.isNone (Json.parseOrFail "1e9999" |> Json.asNumber) "float overflow is refused"
            Expect.isNone (Json.asInt (JsonValue.Number 9223372036854775808.0)) "legacy float helper does not wrap at the signed boundary"
        }
    ]

[<Tests>]
let strictNumberGrammar =
    testList "JSON Numeric Grammar" [
        for token in [""; "-"; "+1"; "01"; "-01"; "00"; ".1"; "1."; "1.e1"; "1e"; "1e+"; "1e-"; "--1"; "1+2"; "NaN"; "Infinity"; " 1"; "1 "; "1_000"; "١"] do
            testCase ("refuse numeric token " + token) <| fun _ ->
                Expect.isError (JsonNumberLiteral.tryCreate token) "the public constructor cannot manufacture invalid JSON"
                if token <> " 1" && token <> "1 " then
                    Expect.isError (Json.parse token) "the document parser applies the same grammar"

        test "null token is rejected through Result" {
            Expect.isError (JsonNumberLiteral.tryCreate null) "no exception for null input"
            Expect.isError (Json.parse null) "no exception for null document"
        }
    ]

[<Tests>]
let nestingLimits =
    let nest count = String.replicate count "[" + "0" + String.replicate count "]"
    testList "JSON Nesting Limits" [
        test "default nesting accepts 64 and refuses 65 with a clear error" {
            Expect.isOk (Json.parse (nest 64)) "the documented boundary is inclusive"
            match Json.parse (nest 65) with
            | Error message ->
                Expect.stringContains message "Maximum JSON nesting depth of 64 exceeded" "the refusal identifies the limit"
                Expect.stringContains message "position 64:" "backtracking preserves the offending container position"
            | Ok _ -> failtest "A 65th container was admitted"
            Expect.isOk (Json.parse (nest 64)) "a refusal cannot leak into a subsequent parse"
        }

        test "very deep input is refused before recursion grows" {
            Expect.isError (Json.parse (nest 100000)) "hostile nesting is a normal Result error"
        }

        test "mixed object and array nesting shares one bound" {
            Expect.isOk (Json.parseWithMaxDepth 3 "{\"a\":[{}]}") "three open containers"
            Expect.isError (Json.parseWithMaxDepth 2 "{\"a\":[{}]}") "objects and arrays both count"
            Expect.isOk (Json.parseWithMaxDepth 1 "[1,2,3]") "siblings do not accumulate depth"
            Expect.isOk (Json.parseWithMaxDepth 0 "42") "scalars require no container depth"
            Expect.isError (Json.parseWithMaxDepth 0 "[]") "even an empty array is a container"
            Expect.isError (Json.parseWithMaxDepth -1 "null") "negative configuration is refused"
        }

        test "brackets inside strings do not affect depth" {
            Expect.isOk (Json.parseWithMaxDepth 1 "[\"[[[{{{\\\"\"]") "only structural tokens count"
            Expect.isOk (Json.parseWithMaxDepth 1 "{\"[\":\"}\"}") "keys are strings too"
        }
    ]

[<Tests>]
let unicodeScalars =
    testList "JSON Unicode Scalars" [
        test "escaped and raw surrogate pairs produce the same scalar" {
            let expected = JsonValue.String "😀"
            Expect.equal (Json.parseOrFail "\"\\uD83D\\uDE00\"") expected "valid escaped pair"
            Expect.equal (Json.parseOrFail "\"😀\"") expected "valid raw pair"
        }

        for input in ["\"\\uD800\""; "\"\\uDC00\""; "\"\\uD800\\u0041\""; "\"\\uD800\\uD800\""; "\"\\uDBFF\\uFFFF\""; "\"\\uDE00\\uD83D\""; "\"" + string (char 0xD800) + "\""; "\"" + string (char 0xDC00) + "\""] |> List.indexed do
            let index, json = input
            testCase ("invalid surrogate sequence " + string index) <| fun _ ->
                Expect.isError (Json.parse json) "malformed UTF-16 returns Error rather than throwing or constructing invalid text"

        test "long source buffer strings roundtrip" {
            let source = String.replicate 32768 "let x = 123\n"
            let json = JsonValue.String source |> Json.serialize
            Expect.equal (Json.parseOrFail json) (JsonValue.String source) "source text survives string assembly and escapes"
        }
    ]
