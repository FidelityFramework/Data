/// Tests for TOML table parsing.
/// Covers tables, inline tables, dotted keys, and array of tables.
module Fidelity.Data.TOML.Tests.TableTests

open Expecto
open Fidelity.Data.TOML

[<Tests>]
let tableTests =
    testList "Tables" [
        test "simple table" {
            let input = """
[table]
key = "value"
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "table.key" doc) (Some "value") "Should access nested"
        }

        test "nested table" {
            let input = """
[parent]
name = "parent"

[parent.child]
name = "child"
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "parent.name" doc) (Some "parent") "Parent name"
            Expect.equal (Toml.getString "parent.child.name" doc) (Some "child") "Child name"
        }

        test "table headers allow leading spaces and tabs" {
            let input = "root = 1\r\n \t[parent.child] # child first\r\nvalue = 2\r\n\t [parent]\r\nname = 'parent'\r\n"
            let result = Toml.parse input
            Expect.isOk result "Whitespace before each header is insignificant"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "root" doc) (Some 1L) "Root value survives"
            Expect.equal (Toml.getInt "parent.child.value" doc) (Some 2L) "Indented child is nested"
            Expect.equal (Toml.getString "parent.name" doc) (Some "parent") "An implied parent may still be declared"
        }

        test "dotted key in root" {
            let input = "a.b.c = 1"
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "a.b.c" doc) (Some 1L) "Should access via path"
        }

        test "dotted key in table" {
            let input = """
[table]
a.b = 1
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "table.a.b" doc) (Some 1L) "Should access via path"
        }

        test "quoted key" {
            let input = """"key with spaces" = "value" """
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "key with spaces" doc) (Some "value") "Should work"
        }

        test "repeated explicit table headers are rejected" {
            for input in [
                "[table]\na = 1\n[table]\nb = 2\n"
                "[table]\n[table]\n"
                "[parent.child]\na = 1\n[\"parent\".child]\nb = 2\n"
            ] do
                Expect.isError (Toml.parse input) "One table cannot be explicitly declared twice"
        }

        test "implicit parents may be explicitly declared later" {
            let input = "[parent.child]\nvalue = 1\n[parent]\nname = 'parent'\n"
            let result = Toml.parse input
            Expect.isOk result "A child header only implicitly creates its parent"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "parent.child.value" doc) (Some 1L) "Child survives the later parent declaration"
            Expect.equal (Toml.getString "parent.name" doc) (Some "parent") "Parent receives its own fields"
        }
    ]

[<Tests>]
let inlineTableTests =
    testList "Inline Tables" [
        test "simple inline table" {
            let input = "key = { a = 1, b = 2 }"
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "key.a" doc) (Some 1L) "Should access a"
            Expect.equal (Toml.getInt "key.b" doc) (Some 2L) "Should access b"
        }

        test "nested inline table" {
            let input = "key = { inner = { x = 1 } }"
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "key.inner.x" doc) (Some 1L) "Should access nested"
        }

        test "inline dotted keys share implied parents" {
            let input = "key = { a.b = 1, a . c = 2, 'quoted.key'.leaf = 3, nested = { d.e = 4 } }"
            let result = Toml.parse input
            Expect.isOk result "Inline keys follow the same dotted-key grammar as document keys"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "key.a.b" doc) (Some 1L) "First child survives"
            Expect.equal (Toml.getInt "key.a.c" doc) (Some 2L) "Sibling shares its implied parent"
            Expect.equal (Toml.getInt "key.nested.d.e" doc) (Some 4L) "Nested inline tables accept dotted keys"
            match Toml.getTable "key" doc |> Option.bind (Map.tryFind "quoted.key") with
            | Some(TomlValue.Table table) -> Expect.equal (Toml.getInt "leaf" table) (Some 3L) "Quoted dots stay inside one key"
            | _ -> failtest "Expected quoted dotted key"
        }

        test "inline dotted keys reject duplicates and sealed table extension" {
            for input in [
                "key = { a.b = 1, a.b = 2 }"
                "key = { a.b = 1, 'a'.'b' = 2 }"
                "key = { a = 1, a.b = 2 }"
                "key = { a.b = 1, a = 2 }"
                "key = { a = { b = 1 }, a.c = 2 }"
                "key = { a = [1], a.b = 2 }"
                "key = { a.b = 1 }\nkey.a.c = 2"
                "key = { a.b = 1 }\n[key.a]\nc = 2"
            ] do
                Expect.isError (Toml.parse input) "Dotted paths cannot redefine values or reopen a complete inline table"
        }

        test "empty inline table" {
            let input = "key = {}"
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            match Toml.getValue "key" doc with
            | Some (TomlValue.InlineTable t) ->
                Expect.isEmpty (Map.toList t) "Should be empty"
            | _ -> failtest "Expected InlineTable"
        }

        test "duplicate inline keys are rejected before map construction" {
            for input in [
                "key = { a = 1, a = 2 }"
                "key = { a = 1, 'a' = 2 }"
                "key = { nested = { path = 'first', path = 'second' } }"
            ] do
                Expect.isError (Toml.parse input) "Inline table keys must be unique"
        }
    ]

[<Tests>]
let arrayOfTablesTests =
    testList "Array of Tables" [
        test "array table headers allow leading spaces and tabs" {
            let input = " \t[[products]]\nname = 'first'\n\t[products.details]\nvalue = 1\n  [[products]]\nname = 'second'\n"
            let result = Toml.parse input
            Expect.isOk result "Both array and ordinary headers accept indentation"
            let doc = Result.defaultValue Map.empty result
            match Toml.getValue "products" doc with
            | Some(TomlValue.Array [TomlValue.Table first; TomlValue.Table second]) ->
                Expect.equal (Toml.getInt "details.value" first) (Some 1L) "Indented subtable belongs to its array entry"
                Expect.equal (Toml.getString "name" second) (Some "second") "The next indented header starts another entry"
            | _ -> failtest "Expected two product tables"
        }

        test "ordinary headers are scoped to each array table entry" {
            let input =
                "[[products]]\nname = 'first'\n[products.details]\nvalue = 1\n"
                + "[[products]]\nname = 'second'\n[products.details]\nvalue = 2\n"
            let result = Toml.parse input
            Expect.isOk result "Each array entry owns its own details table"
            let doc = Result.defaultValue Map.empty result
            match Toml.getValue "products" doc with
            | Some(TomlValue.Array entries) ->
                let values =
                    entries |> List.map (function
                        | TomlValue.Table table -> Toml.getInt "details.value" table
                        | _ -> None)
                Expect.equal values [Some 1L; Some 2L] "Both table instances retain their own values"
            | _ -> failtest "Expected array of products"
        }

        test "ordinary headers cannot repeat within one array table entry" {
            let input = "[[products]]\n[products.details]\na = 1\n[products.details]\nb = 2\n"
            Expect.isError (Toml.parse input) "The same enclosing array entry cannot redefine its table"
        }

        test "simple array of tables" {
            let input = """
[[products]]
name = "Hammer"
price = 9.99

[[products]]
name = "Nail"
price = 0.05
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            match Toml.getValue "products" doc with
            | Some (TomlValue.Array arr) ->
                Expect.equal (List.length arr) 2 "Should have 2 products"
            | _ -> failtest "Expected Array"
        }

        test "nested array of tables" {
            let input = """
[[fruits]]
name = "apple"

[[fruits.varieties]]
name = "red delicious"

[[fruits.varieties]]
name = "granny smith"

[[fruits]]
name = "banana"

[[fruits.varieties]]
name = "plantain"
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            match Toml.getValue "fruits" doc with
            | Some (TomlValue.Array arr) ->
                Expect.equal (List.length arr) 2 "Should have 2 fruits"
            | _ -> failtest "Expected Array"
        }
    ]
