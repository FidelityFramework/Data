# Fidelity.Data — Agent Rules Redirect

All normative architecture rules, language specifications, and mechanized Rocq proofs are governed centrally by:

- **Workspace Agent Rules:** [`../AGENTS.md`](../AGENTS.md)
- **Primary Specification:** [`../clef-lang-spec/spec/Catalog.json`](../clef-lang-spec/spec/Catalog.json)
- **Backing ClefSpec Proofs:** `ClefSpec.SpecAudit`
- **Central Verification & Fuzzing:** `& C:\wk\ClefWorkspace\clef-lang-spec\build.ps1 ci` and `build.ps1 runners run`

> Self-hosting RFC data-format parsers (TOML, XML, JSON, CSV, YAML).
> Do **not** add competing architectural specs here or invoke ocq/coqc/coqdep/ocqchk directly; transpose proofs into clef-lang-spec per the clef-spec-proofs skill.