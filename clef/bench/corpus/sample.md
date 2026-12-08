---
title: Fidelity.Data Hypergraph Architecture
version: 0.6.0
status: settled
---

# Fidelity.Data Architecture {#arch-top .spec-header}

Program Hypergraph Overview
===========================

Fidelity.Data parses structured formats directly into **flat, zero-allocation SoA arenas** with *compile-time* ProofKernel verification (`0` violated, `0` unsettled) and $O(n)$ linear scanning — see [the spec][SPEC], [PHG][], [top](#arch-top), [callout](#warn1), :badge[v0.6]{.pill color="blue"}, and footnote[^fn1].

> [!IMPORTANT]
> All tables are pre-allocated `int array` buffers with fail-closed `FD_ERR_OVERFLOW` and `FD_ERR_DEPTH` guards.

::::section{#sec-pipeline .container}
:::callout[Zero-Allocation Pipeline]{#warn1 .highlight level="high" open}
Visit <https://clef.dev> or https://example.com/docs.
Use ``Simd.matchEq4`` for 4-wide scans, ~~heap boxing~~ is forbidden, and `foo_bar_baz` identifiers stay intact.
:::

::diagram[SoA Hypergraph]{#diag1 src="phg.svg"}
::::

## Format Matrix

| Format | Layout | ProofKernel | Throughput |
| :--- | :---: | :---: | ---: |
| **JSON** | Flat SoA | *100%* | `~180 MB/s` |
| **TOML** | Flat SoA | *100%* | `~150 MB/s` |
| **Markdown** | Hypergraph \| GFM | *100%* | `SIMD4` |

### Checklist

- [x] GFM 0.29 blocks & inlines
- [x] Generic Directives (`:::`, `::`, `:`)
  - Nested container fences
  - Attribute blocks `{#id .cls k="v"}`
- [ ] Streaming incremental delta parser

```clef
let rc = mdParseBytes src srcLen nodes attrs textPool edges meta
```

$$
T(n) = O(n + |E|)
$$

[spec]: https://clef.dev/spec "Clef Language Specification"
[phg]: https://clef.dev/phg "Program Hypergraph"
[^fn1]: Cross-reference hyperedges resolve in a single linear pass over the settled arena.
