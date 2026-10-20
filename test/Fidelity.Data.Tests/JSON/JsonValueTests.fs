/// Tests for JSON value parsing: objects, arrays, strings, numbers, booleans, null.
module Fidelity.Data.JSON.Tests.JsonValueTests

open Expecto
open Fidelity.Data.JSON

let private literal text =
    match JsonNumberLiteral.tryCreate text with
    | Ok value -> JsonValue.NumberLiteral value
    | Error message -> failwith message

[<Tests>]
let nullTests =
    testList "JSON Null" [
        test "parse null" {
            Expect.equal (Json.parseOrFail "null") JsonValue.Null "null"
        }

        test "parse null with whitespace" {
            Expect.equal (Json.parseOrFail "  null  ") JsonValue.Null "null with ws"
        }
    ]

[<Tests>]
let boolTests =
    testList "JSON Booleans" [
        test "parse true" {
            Expect.equal (Json.parseOrFail "true") (JsonValue.Bool true) "true"
        }

        test "parse false" {
            Expect.equal (Json.parseOrFail "false") (JsonValue.Bool false) "false"
        }
    ]

[<Tests>]
let numberTests =
    testList "JSON Numbers" [
        for text in ["42"; "-7"; "3.14"; "1.5e10"; "2.5E-3"; "0"] do
            testCase ("parse exact token " + text) <| fun _ ->
                Expect.equal (Json.parseOrFail text) (literal text) "parsed numbers preserve their tokens"
    ]

[<Tests>]
let stringTests =
    testList "JSON Strings" [
        test "parse simple string" {
            Expect.equal (Json.parseOrFail "\"hello\"") (JsonValue.String "hello") "simple"
        }

        test "parse empty string" {
            Expect.equal (Json.parseOrFail "\"\"") (JsonValue.String "") "empty"
        }

        test "parse string with escapes" {
            let v = Json.parseOrFail "\"a\\nb\\tc\""
            Expect.equal v (JsonValue.String "a\nb\tc") "escape sequences"
        }

        test "parse string with unicode escape" {
            let v = Json.parseOrFail "\"\\u0041\""
            Expect.equal v (JsonValue.String "A") "unicode escape"
        }

        test "parse string with escaped quote" {
            let v = Json.parseOrFail "\"say \\\"hi\\\"\""
            Expect.equal v (JsonValue.String "say \"hi\"") "escaped quotes"
        }

        test "parse string with backslash" {
            let v = Json.parseOrFail "\"a\\\\b\""
            Expect.equal v (JsonValue.String "a\\b") "backslash"
        }

        test "parse string with solidus" {
            let v = Json.parseOrFail "\"a\\/b\""
            Expect.equal v (JsonValue.String "a/b") "solidus"
        }

        test "long ordinary runs preserve ASCII and non-ASCII characters" {
            let text = String.replicate 32768 "aλ中\uD7FF\uE000"
            Expect.equal (Json.parseOrFail ("\"" + text + "\"")) (JsonValue.String text)
                "one uninterrupted run retains BMP characters on both sides of the surrogate range"
        }

        test "ordinary runs meet every escape and raw surrogate pairs" {
            let run = String.replicate 2048 "plainλ"
            let encoded = run + "\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0041\\uD83D\\uDE00" + run + "😀" + run
            let expected = run + "\"\\/\b\f\n\r\tA😀" + run + "😀" + run
            Expect.equal (Json.parseOrFail ("\"" + encoded + "\"")) (JsonValue.String expected)
                "decoding at run boundaries neither drops nor duplicates characters"
        }

        test "long object keys use the same string decoding" {
            let key = String.replicate 2048 "field"
            let json = "{\"" + key + "\\u0041\":\"value\"}"
            Expect.equal (Json.parseOrFail json) (JsonValue.Object [key + "A", JsonValue.String "value"])
                "key parsing observes the same run and escape boundaries as values"
        }

        test "raw control characters remain invalid at run boundaries" {
            let run = String.replicate 2048 "plain"
            for code in 0..31 do
                for text in [string (char code) + run; run + string (char code); run + string (char code) + run] do
                    Expect.isError (Json.parse ("\"" + text + "\"")) "a run cannot absorb a raw control character"
                    Expect.isError (Json.parse ("{\"" + text + "\":0}")) "object keys reject raw controls too"
        }

        test "malformed surrogate sequences remain invalid between ordinary runs" {
            let run = String.replicate 2048 "plain"
            let malformed =
                [string (char 0xD800); string (char 0xDC00)
                 string (char 0xD800) + "A"; string (char 0xD800) + string (char 0xD800)
                 "\\uD800"; "\\uDC00"; "\\uD800\\u0041"; "\\uD800\\uD800"
                 string (char 0xD800) + "\\uDC00"; "\\uD800" + string (char 0xDC00)]
            for text in malformed do
                for encoded in [text + run; run + text; run + text + run] do
                    Expect.isError (Json.parse ("\"" + encoded + "\"")) "invalid Unicode cannot bypass decoding via a run"
                    Expect.isError (Json.parse ("{\"" + encoded + "\":0}")) "object keys retain the same Unicode validation"
        }
    ]

[<Tests>]
let arrayTests =
    testList "JSON Arrays" [
        test "parse empty array" {
            Expect.equal (Json.parseOrFail "[]") (JsonValue.Array []) "empty"
        }

        test "parse single-element array" {
            Expect.equal (Json.parseOrFail "[1]") (JsonValue.Array [JsonValue.ofInt64 1L]) "single"
        }

        test "parse multi-element array" {
            let v = Json.parseOrFail "[1, 2, 3]"
            let expected = JsonValue.Array [JsonValue.ofInt64 1L; JsonValue.ofInt64 2L; JsonValue.ofInt64 3L]
            Expect.equal v expected "multi"
        }

        test "parse mixed-type array" {
            let v = Json.parseOrFail "[1, \"two\", true, null]"
            let expected = JsonValue.Array [
                JsonValue.ofInt64 1L
                JsonValue.String "two"
                JsonValue.Bool true
                JsonValue.Null
            ]
            Expect.equal v expected "mixed types"
        }

        test "parse nested arrays" {
            let v = Json.parseOrFail "[[1, 2], [3, 4]]"
            let inner1 = JsonValue.Array [JsonValue.ofInt64 1L; JsonValue.ofInt64 2L]
            let inner2 = JsonValue.Array [JsonValue.ofInt64 3L; JsonValue.ofInt64 4L]
            Expect.equal v (JsonValue.Array [inner1; inner2]) "nested"
        }
    ]

[<Tests>]
let objectTests =
    testList "JSON Objects" [
        test "parse empty object" {
            Expect.equal (Json.parseOrFail "{}") (JsonValue.Object []) "empty"
        }

        test "parse simple object" {
            let v = Json.parseOrFail """{"name": "Alice"}"""
            Expect.equal (JsonValue.prop "name" v) (Some (JsonValue.String "Alice")) "name"
        }

        test "parse multi-key object" {
            let v = Json.parseOrFail """{"a": 1, "b": 2, "c": 3}"""
            Expect.equal (JsonValue.prop "a" v) (Some (JsonValue.ofInt64 1L)) "a"
            Expect.equal (JsonValue.prop "b" v) (Some (JsonValue.ofInt64 2L)) "b"
            Expect.equal (JsonValue.prop "c" v) (Some (JsonValue.ofInt64 3L)) "c"
        }

        test "parse nested object" {
            let v = Json.parseOrFail """{"outer": {"inner": 42}}"""
            let outer = JsonValue.prop "outer" v
            Expect.isSome outer "outer exists"
            Expect.equal (JsonValue.prop "inner" outer.Value) (Some (JsonValue.ofInt64 42L)) "inner"
        }

        test "parse object with array value" {
            let v = Json.parseOrFail """{"items": [1, 2, 3]}"""
            let items = JsonValue.prop "items" v
            Expect.isSome items "items exists"
            Expect.equal (JsonValue.items items.Value |> List.length) 3 "three items"
        }
    ]

[<Tests>]
let navigationTests =
    testList "JSON Navigation" [
        test "prop returns None for missing key" {
            let v = Json.parseOrFail """{"a": 1}"""
            Expect.isNone (JsonValue.prop "b" v) "missing key"
        }

        test "prop returns None for non-object" {
            Expect.isNone (JsonValue.prop "key" (JsonValue.Number 1.0)) "non-object"
        }

        test "asString extracts string" {
            Expect.equal (JsonValue.asString (JsonValue.String "hi")) (Some "hi") "string"
        }

        test "asNumber extracts number" {
            Expect.equal (JsonValue.asNumber (JsonValue.Number 3.14)) (Some 3.14) "number"
        }

        test "asInt extracts integer-valued number" {
            Expect.equal (JsonValue.asInt (JsonValue.Number 42.0)) (Some 42L) "int"
        }

        test "asInt returns None for fractional" {
            Expect.isNone (JsonValue.asInt (JsonValue.Number 3.14)) "fractional"
        }

        test "asBool extracts boolean" {
            Expect.equal (JsonValue.asBool (JsonValue.Bool true)) (Some true) "bool"
        }

        test "isNull detects null" {
            Expect.isTrue (JsonValue.isNull JsonValue.Null) "null"
        }

        test "isNull false for non-null" {
            Expect.isFalse (JsonValue.isNull (JsonValue.Number 0.0)) "non-null"
        }

        test "keys returns object keys" {
            let v = Json.parseOrFail """{"x": 1, "y": 2}"""
            Expect.equal (JsonValue.keys v) ["x"; "y"] "keys"
        }

        test "items returns array items" {
            let v = Json.parseOrFail "[1, 2]"
            Expect.equal (JsonValue.items v |> List.length) 2 "items"
        }

        test "item returns by index" {
            let v = Json.parseOrFail "[10, 20, 30]"
            Expect.equal (JsonValue.item 1 v) (Some (JsonValue.ofInt64 20L)) "item at 1"
        }

        test "count for array" {
            let v = Json.parseOrFail "[1, 2, 3]"
            Expect.equal (JsonValue.count v) 3 "count"
        }

        test "count for object" {
            let v = Json.parseOrFail """{"a": 1, "b": 2}"""
            Expect.equal (JsonValue.count v) 2 "count"
        }
    ]

[<Tests>]
let errorTests =
    testList "JSON Parse Errors" [
        test "empty input" {
            Expect.isError (Json.parse "") "empty"
        }

        test "invalid token" {
            Expect.isError (Json.parse "undefined") "invalid"
        }

        test "trailing comma in array" {
            Expect.isError (Json.parse "[1, 2,]") "trailing comma"
        }

        test "unclosed string" {
            Expect.isError (Json.parse "\"unclosed") "unclosed string"
        }

        test "unclosed array" {
            Expect.isError (Json.parse "[1, 2") "unclosed array"
        }
    ]
