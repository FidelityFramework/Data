# Data

Data parses and writes data formats in Clef. The [library manifest](clef/Data.fidproj) lists six format modules that share [SpanScanner](clef/SpanScanner.clef).

[Issues](https://forge.brdpt.dev/FidelityFramework/Data/issues) | [Milestones](https://forge.brdpt.dev/FidelityFramework/Data/milestones)

| Format | Parser | Source |
| --- | --- | --- |
| JSON | `jsonParseBytes`, `jsonParseBorrowed` | [Json.clef](clef/Json.clef) |
| TOML | `tomlParseBytes`, `tomlParseFidprojBytes` | [Toml.clef](clef/Toml.clef) |
| CSV | `csvParseBytes` | [Csv.clef](clef/Csv.clef) |
| YAML | `yamlParseBytes` | [Yaml.clef](clef/Yaml.clef) |
| XML | `xmlParseBytes` | [Xml.clef](clef/Xml.clef) |
| Markdown | `mdParseBytes` | [Markdown.clef](clef/Markdown.clef) |

## Use the library

For an application in a sibling directory, add the library to the dependencies in your `.fidproj`. The path is relative to the application's manifest.

```toml
[dependencies]
Data = { path = "../Data/clef/Data.fidproj" }
```

The caller supplies the input bytes and storage for the parsed document. For example, the JSON parser returns a status code and writes the root node index to `meta.[4]` on success.

```clef
open Data.SpanScanner
open Data.Json

let countFields () : int option =
    let bytes = fdStrToBytes "{\"items\":3}"
    let nodes = jsonNodeSoaCreate 16
    let textPool : int array = Array.zeroCreate 128
    let meta : int array = Array.zeroCreate 8
    let status = jsonParseBytes bytes bytes.Length nodes textPool meta
    if status = FD_OK then Some (jsonCount nodes meta.[4])
    else None
```

See the [test cases](clef/tests/Data.Tests.clef) for field lookup, error handling, and examples for each format.

## Check and run the tests

Run these commands from the repository root with the self-hosted `clef` toolchain on your path.

```sh
clef check clef/tests/Data.Tests.fidproj --analysis --no-cache
clef run clef/tests/Data.Tests.fidproj
```

The [benchmark project](clef/bench/Data.Bench.fidproj) also references sibling checkouts of clef and Composer.

## License

[MIT](LICENSE)
