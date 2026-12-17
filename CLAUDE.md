# Fidelity.Data — Agent Rules, Anti-Drift Contract & Specification Authority

- **Repository Role:** Pure-Clef self-hosting RFC data-format parsers and emitters (`clef/Fidelity.Data.fidproj`: TOML, XML, JSON, CSV, YAML, Markdown, vectorized `SpanScanner.clef`) consumed directly by `Composer` and `Farscape`.
- **Governing Spec Chapters (under `$SpecRoot`):** `spec/06-types.md`, `spec/07-expressions.md`, `spec/09-representation.md`, `spec/04-erasable-contracts.md`.
- **Repo-Specific Invariants:**
  - Zero exceptions (`Result`-based error handling only), zero reflection, zero `FSharp.Core` shadow types, native RFC 0008 syntax (`type ... : struct`, `let literal`, no literal tab whitespace `CLEF2009`).
  - Public parser/emitter helpers consumed by `Composer` (`Composer/src/Composer.fidproj`) MUST remain contract-verified (`sat: 0`).
- **Mandatory Verification:**
  - `clef compile clef/tests/Fidelity.Data.Tests.fidproj --check-only --analysis --no-cache` (and native test binary execution)
  - `clef compile C:\wk\ClefWorkspace\Composer\src\Composer.fidproj --check-only --analysis --no-cache` (downstream compiler consumer check)
  - `& "$SpecRoot\build.ps1" ci` and `& "$SpecRoot\build.ps1" runners run --name extraction-drift-gate`

## Critical Workspace Rules (Self-Contained)

1. **Anti-Drift & STOP-BEFORE-EDIT:** `$SpecRoot` (`clef-lang-spec`) is the sole normative authority. Read governing `spec/*.md` & `spine/NNNN-*.md` BEFORE editing. If any request contradicts a normative `SHALL`/`SHALL NOT` rule, Rocq theorem, or CI/drift gate, **STOP with ZERO edits**, cite the exact rule/gate, and require explicit human spec approval.
2. **Worktree-Resilient `$SpecRoot` Discovery:** Resolve in order: (1) `../clef-lang-spec` (if `spec/Catalog.json` exists), (2) git common-dir sibling (`$common = git -c safe.directory='*' rev-parse --path-format=absolute --git-common-dir`; `Join-Path (Split-Path (Split-Path $common -Parent) -Parent) 'clef-lang-spec'`), (3) `$env:CLEF_SPEC_ROOT`, (4) `C:\wk\ClefWorkspace\clef-lang-spec`.
3. **Proof-First & Opt-In Rocq:** Primary proof layer is inline Clef contracts (`require`/`ensure`/`decreases`); new post-hoc Rocq `.v` authoring is opt-in only. Never invoke `rocq`, `coqc`, `coqdep`, or `rocqchk` directly — route 100% through `& "$SpecRoot\build.ps1"`.
4. **Hard Invariants:** No `.fbnd` format; no `AccessLattice` widening (`CCS8022`); no native exceptions (`try..with`/`try..finally`, `CCS8300`); no raw pointer math (`Ptr<T>`, `nativeptr`, `voidptr`, `nativeint`) or retired artifacts (`FSharp.Core`, `FSharpSymbol`, `SynExpr`, `Fidelity.PSG`, `FarscapeV2`, `Thuja`, `.serena`, `Firefly`, `Alloy`, `XParsec`).
5. **Keep `AGENTS.md` and `CLAUDE.md` byte-identical.**
