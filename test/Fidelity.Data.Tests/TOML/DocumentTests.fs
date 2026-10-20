/// Tests for complete TOML document parsing.
/// Covers multi-section documents, comments, and whitespace handling.
module Fidelity.Data.TOML.Tests.DocumentTests

open Expecto
open Fidelity.Data.TOML

[<Tests>]
let declarationOrderTests =
    let parsed input =
        match Toml.parseWithOrder input with
        | Ok result -> result
        | Error error -> failtest error
    testList "Declaration order" [
        test "comments and multiline strings do not become declarations" {
            let input =
                "# dependencies.Alpha precedes the declarations\n"
                + "description = \"\"\"\n[dependencies.Alpha]\npath = 'earlier-looking'\n\"\"\"\n"
                + "[dependencies.Zulu]\npath = 'first'\n[dependencies.Alpha]\npath = 'second'\n"
            let result = parsed input
            let children =
                result.DeclarationPaths
                |> List.choose (function "dependencies" :: name :: _ -> Some name | _ -> None)
                |> List.distinct
            Expect.equal children ["Zulu"; "Alpha"] "Declarations retain source order instead of map or substring order"
            Expect.equal (Toml.parse input) (Ok result.Document) "The existing parse contract retains the same document"
        }

        test "dotted keys and nested inline tables retain their declaration order" {
            let input = "root.z = { b = 1, a = { y = 2, x = 3 } }\nroot.a = 4\n"
            let result = parsed input
            Expect.equal result.DeclarationPaths
                [["root"; "z"]; ["root"; "z"; "b"]; ["root"; "z"; "a"]
                 ["root"; "z"; "a"; "y"]; ["root"; "z"; "a"; "x"]; ["root"; "a"]]
                "Nested inline declarations stay ordered before map construction"
            Expect.equal (Toml.getInt "root.z.a.x" result.Document) (Some 3L) "Values remain available through the existing API"
        }

        test "array table occurrences retain repeated declaration paths" {
            let input = "[[nodes]]\nname = 'first'\n[[nodes]]\nname = 'second'\n"
            let result = parsed input
            Expect.equal result.DeclarationPaths [["nodes"]; ["nodes"; "name"]; ["nodes"]; ["nodes"; "name"]]
                "Array occurrences are ordered without artificial key names"
            match Toml.getValue "nodes" result.Document with
            | Some(TomlValue.Array entries) -> Expect.equal entries.Length 2 "Both entries remain in the document"
            | _ -> failtest "Expected the existing array-of-tables representation"
        }

        test "inline dotted keys and indented headers preserve source declaration paths" {
            let input = "root = { z.b = 1, z.a = { y.x = 2 }, a = 3 }\n \t[group.child]\nvalue = 4\n\t[[items]]\nkey = { n.m = 5 }\n"
            let result = parsed input
            Expect.equal result.DeclarationPaths
                [["root"]; ["root"; "z"; "b"]; ["root"; "z"; "a"]; ["root"; "z"; "a"; "y"; "x"]; ["root"; "a"]
                 ["group"; "child"]; ["group"; "child"; "value"]; ["items"]; ["items"; "key"]; ["items"; "key"; "n"; "m"]]
                "Dotted paths expand only at declared dots; implied parents do not invent declarations"
            Expect.equal (Toml.parse input) (Ok result.Document) "Ordered parsing retains the existing document contract"
        }
    ]

[<Tests>]
let commentTests =
    testList "Comments" [
        test "line comment" {
            let input = """
# This is a comment
key = "value"
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "key" doc) (Some "value") "Should parse value"
        }

        test "inline comment" {
            let input = """key = "value" # inline comment"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "key" doc) (Some "value") "Should parse value"
        }

        test "comment only document" {
            let input = """
# Just a comment
# Another comment
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.isEmpty (Map.toList doc) "Should be empty"
        }
    ]

[<Tests>]
let whitespaceTests =
    testList "Whitespace" [
        test "empty document" {
            let input = ""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.isEmpty (Map.toList doc) "Should be empty"
        }

        test "whitespace only document" {
            let input = "   \n\n   \n"
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.isEmpty (Map.toList doc) "Should be empty"
        }

        test "indented headers allow a final whitespace-only line without newline" {
            for input in [
                " \t[table]\n \t "
                "root = 1\r\n\t[table]\r\n \t "
                "\t[[items]]\n \t "
            ] do
                let withNewline = Toml.parseWithOrder (input + "\n")
                let withoutNewline = Toml.parseWithOrder input
                Expect.isOk withoutNewline "Trailing horizontal whitespace does not require a newline"
                Expect.equal withoutNewline withNewline "End-of-input preserves the same tables and declaration order"
        }

        test "multiple blank lines" {
            let input = """
key1 = 1


key2 = 2
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "key1" doc) (Some 1L) "key1"
            Expect.equal (Toml.getInt "key2" doc) (Some 2L) "key2"
        }

        test "spaces around equals" {
            let input = "key   =   \"value\""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "key" doc) (Some "value") "Should parse"
        }
    ]

[<Tests>]
let multiSectionTests =
    testList "Multi-Section Documents" [
        test "root and table" {
            let input = """
root_key = "root"

[section]
section_key = "section"
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "root_key" doc) (Some "root") "Root key"
            Expect.equal (Toml.getString "section.section_key" doc) (Some "section") "Section key"
        }

        test "multiple tables" {
            let input = """
[server]
host = "localhost"
port = 8080

[database]
host = "db.example.com"
port = 5432
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "server.host" doc) (Some "localhost") "Server host"
            Expect.equal (Toml.getInt "server.port" doc) (Some 8080L) "Server port"
            Expect.equal (Toml.getString "database.host" doc) (Some "db.example.com") "DB host"
            Expect.equal (Toml.getInt "database.port" doc) (Some 5432L) "DB port"
        }

        test "deeply nested tables" {
            let input = """
[a]
x = 1

[a.b]
x = 2

[a.b.c]
x = 3

[a.b.c.d]
x = 4
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getInt "a.x" doc) (Some 1L) "a.x"
            Expect.equal (Toml.getInt "a.b.x" doc) (Some 2L) "a.b.x"
            Expect.equal (Toml.getInt "a.b.c.x" doc) (Some 3L) "a.b.c.x"
            Expect.equal (Toml.getInt "a.b.c.d.x" doc) (Some 4L) "a.b.c.d.x"
        }

        test "mixed root and tables with comments" {
            let input = """
# Application configuration
title = "My App"
version = "1.0.0"

# Server settings
[server]
host = "0.0.0.0"
port = 3000

# Feature flags
[features]
dark_mode = true
beta = false
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "title" doc) (Some "My App") "Title"
            Expect.equal (Toml.getString "version" doc) (Some "1.0.0") "Version"
            Expect.equal (Toml.getString "server.host" doc) (Some "0.0.0.0") "Server host"
            Expect.equal (Toml.getInt "server.port" doc) (Some 3000L) "Server port"
            Expect.equal (Toml.getBool "features.dark_mode" doc) (Some true) "Dark mode"
            Expect.equal (Toml.getBool "features.beta" doc) (Some false) "Beta"
        }
    ]

[<Tests>]
let realWorldTests =
    testList "Real World Examples" [
        test "cargo-style package config" {
            let input = """
[package]
name = "my-project"
version = "0.1.0"
authors = ["Alice <alice@example.com>", "Bob <bob@example.com>"]

[dependencies]
serde = "1.0"

[dev-dependencies]
test-framework = { version = "2.0", features = ["async"] }
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "package.name" doc) (Some "my-project") "Name"
            Expect.equal (Toml.getString "package.version" doc) (Some "0.1.0") "Version"
            Expect.equal (Toml.getStringArray "package.authors" doc) (Some ["Alice <alice@example.com>"; "Bob <bob@example.com>"]) "Authors"
            Expect.equal (Toml.getString "dependencies.serde" doc) (Some "1.0") "Serde dep"
        }

        test "fidproj-style config" {
            let input = """
[package]
name = "HelloWorld"
version = "0.1.0"

[compilation]
memory_model = "stack_only"
target = "native"

[dependencies]
alloy = { path = "../Alloy/src" }

[build]
sources = ["Main.fs"]
output = "hello"
output_kind = "freestanding"
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "package.name" doc) (Some "HelloWorld") "Name"
            Expect.equal (Toml.getString "compilation.memory_model" doc) (Some "stack_only") "Memory model"
            Expect.equal (Toml.getStringArray "build.sources" doc) (Some ["Main.fs"]) "Sources"
            Expect.equal (Toml.getString "build.output_kind" doc) (Some "freestanding") "Output kind"
        }

        test "config with arrays of tables" {
            let input = """
[server]
name = "main"

[[server.endpoints]]
path = "/api/users"
method = "GET"

[[server.endpoints]]
path = "/api/users"
method = "POST"

[[server.endpoints]]
path = "/api/health"
method = "GET"
"""
            let result = Toml.parse input
            Expect.isOk result "Should parse"
            let doc = Result.defaultValue Map.empty result
            Expect.equal (Toml.getString "server.name" doc) (Some "main") "Server name"
            match Toml.getValue "server.endpoints" doc with
            | Some (TomlValue.Array arr) ->
                Expect.equal (List.length arr) 3 "Should have 3 endpoints"
            | _ -> failtest "Expected Array"
        }
    ]

