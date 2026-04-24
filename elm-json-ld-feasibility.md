# Feasibility Report: Pure Elm JSON-LD Package with Canonicalization

## 1. Goal

Build a pure-Elm package that supports JSON-LD parsing, N-Quads serialization, and RDFC-1.0 canonicalization — with no JavaScript ports.

## 2. Existing Elm Ecosystem

| Package | What it provides | Relevance |
|---|---|---|
| [`elm/json`](https://package.elm-lang.org/packages/elm/json/latest/) | Standard JSON encoding/decoding | Foundation for parsing JSON-LD documents |
| [`hereon-mb/elm-rdf`](https://discourse.elm-lang.org/t/new-package-for-working-with-rdf-data/10577) | RDF with Turtle and N-Triples parsers | Partial overlap; no JSON-LD, no canonicalization, no dataset support |
| [`folkertdev/elm-sha2`](https://github.com/folkertdev/elm-sha2) | Pure Elm SHA-256 and SHA-512 | Required for RDFC-1.0 hashing step |

There is **no existing Elm package for JSON-LD**. The package would be built from scratch.

## 3. Architecture: Three Phases

### Phase 1 — JSON-LD Parsing and Expansion

**Scope**: Parse a JSON-LD document and expand it into its canonical expanded form, resolving `@context` mappings to full IRIs.

**Key constraint**: Limit to **inline and pre-resolved contexts only** (no remote HTTP fetching of `@context` URLs). This keeps the entire phase pure — no `Cmd`, no side effects.

**What must be implemented**:

- Context processing: term-to-IRI mapping, `@vocab`, `@base`, compact IRI expansion
- Core keyword handling: `@context`, `@id`, `@type`, `@value`, `@language`, `@graph`, `@list`, `@set`, `@reverse`
- The JSON-LD Expansion Algorithm (~40 pages of pseudocode in the W3C spec)
- Conversion from expanded JSON-LD to an internal RDF quad representation

**Elm-specific challenges**:

- **Recursive data structures** — RDF graphs are inherently recursive. Elm disallows direct recursive values, requiring `Json.Decode.lazy` wrappers for decoders and careful type design.
- **No side effects for context resolution** — Remote `@context` URLs would require `Cmd` managed through `update`. By restricting to inline/pre-resolved contexts, this complexity is eliminated entirely.

**Difficulty**: Medium-Hard

### Phase 2 — N-Quads Serialization

**Scope**: Serialize the internal quad representation to the N-Quads text format.

**Why this is simple**: N-Quads is a line-based plain text format. Each line is:

```
<subject> <predicate> <object> <graphLabel?> .
```

The full grammar has only a handful of rules:

| Term | Serialization |
|---|---|
| IRI | Wrap in angle brackets: `<http://example.org/thing>` |
| Blank node | `_:label` |
| String literal | `"text"` |
| Language-tagged literal | `"text"@en` |
| Typed literal | `"123"^^<http://www.w3.org/2001/XMLSchema#integer>` |

Escape rules cover a small set of characters: `\n`, `\t`, `\"`, `\\`, `\uXXXX`, `\UXXXXXXXX`.

**Data model**:

```elm
-- An RDF term — each value represents a node in the graph.
type Term
    = Iri String
    | BlankNode String
    | Literal { value : String, language : Maybe String, datatype : Maybe String }

-- A quad is a single directed edge in the graph:
--   subject --predicate--> object
-- The optional graph label partitions edges into named subgraphs
-- within a dataset (it is a label, not a nested structure).
type alias Quad =
    { subject : Node
    , predicate : String  -- edge label (always an IRI)
    , object : Node       -- target node
    , graph : Maybe String -- named graph this edge belongs to
    }

-- An RDF dataset is just a flat list of edges (quads).
-- The graph structure is implicit: traversal queries like
-- "all neighbors of node X" require scanning or building an index.
type alias Dataset =
    List Quad
```

**Estimated size**: ~50–100 lines of Elm for serialization; an N-Quads parser (needed for Phase 3 test inputs) would add another ~150–200 lines.

**Difficulty**: Easy

### Phase 3 — RDFC-1.0 Canonicalization

**Scope**: Implement the RDFC-1.0 (RDF Dataset Canonicalization) algorithm to produce a deterministic canonical form of an RDF dataset.

**Purpose**: Enable reliable comparison, hashing, and digital signing of JSON-LD data regardless of serialization differences.

**Algorithm overview** — six phases:

1. **Initialization** — Parse the input dataset and build a map of all blank node identifiers to the quads they appear in.
2. **Hash First-Degree Quads (HFDQ)** — For each blank node, serialize its immediate quads (replacing itself with `_:a` and all other blank nodes with `_:z`), then SHA-256 hash the result. This produces a structural fingerprint of each node's direct neighborhood.
3. **Assign unique hashes** — Blank nodes whose first-degree hash is unique receive a canonical identifier immediately (prefixed `_:c14n`, e.g. `_:c14n0`, `_:c14n1`), assigned in Unicode code-point order of their hashes.
4. **Hash N-Degree Quads (HNDQ)** — For blank nodes sharing the same first-degree hash, recursively explore deeper graph structure — traversing connected blank nodes and building "gossip paths" — until they can be distinguished. This is the computationally expensive step.
5. **Assign remaining identifiers** — Issue canonical identifiers to the remaining nodes, ordered by their N-degree hashes.
6. **Serialize** — Output the dataset as canonical N-Quads: one quad per line, components separated by single spaces, lines sorted in Unicode code-point order.

**Key properties**:

| Aspect | Detail |
|---|---|
| Hash algorithm | SHA-256 (default and required), SHA-384 (must also be supported) |
| Output format | N-Quads with canonical blank node labels |
| Canonical blank node prefix | `_:c14n` with incrementing counter |
| Hash in output? | **No** — hashes are intermediate only; output is plain N-Quads |
| Previous algorithm name | URDNA2015 (now a deprecated alias for RDFC-1.0) |

**The full pipeline**:

```
JSON-LD → expand/flatten → RDF Dataset → RDFC-1.0 → Canonical N-Quads → SHA-256 hash
```

**Elm-specific challenges**:

- **Stateful algorithm** — RDFC-1.0 maintains mutable maps (blank-node-to-quads, hash-to-blank-nodes) and an identifier issuer with an incrementing counter. In pure Elm, this state must be threaded through folds explicitly.
- **SHA-256 performance** — `folkertdev/elm-sha2` works but is ~5–10x slower than native JS due to Elm's function call overhead. For typical documents with few blank nodes, this is acceptable. Pathological cases with many ambiguous blank nodes could be slow.
- **The N-degree step is recursive** — requires careful handling to avoid stack issues on deeply connected blank node clusters.

**Difficulty**: Hard

## 4. Comparison with Alternative Structured Data Formats

For context on why JSON-LD over alternatives:

| Dimension | JSON-LD | RDFa | Microdata |
|---|---|---|---|
| Embedding | Separate `<script>` tag | Inline HTML attributes | Inline HTML attributes |
| Separation of concerns | Data fully separated from markup | Interleaved with HTML | Interleaved with HTML |
| Learning curve | Low (JSON familiarity) | Steep (RDF concepts required) | Low–moderate |
| Expressiveness | High (full RDF support) | High (multiple vocabularies) | Limited |
| Google preference | **Recommended** | Supported | Supported but deprioritized |
| Dynamic generation | Trivial (server-side JSON) | Requires template changes | Requires template changes |

## 5. Test Suites

All three phases have extensive official W3C test suites freely available on GitHub.

### 5.1 JSON-LD API Tests

**Repository**: [w3c/json-ld-api/tests](https://github.com/w3c/json-ld-api/tree/main/tests)

| Category | Files | Approx. Tests | Covers |
|---|---|---|---|
| Expand | 687 | ~340 | JSON-LD expansion algorithm |
| Compact | 719 | ~360 | JSON-LD compaction algorithm |
| Flatten | 116 | ~58 | JSON-LD flattening algorithm |
| ToRdf | 837 | ~420 | JSON-LD to N-Quads conversion |
| FromRdf | 104 | ~52 | N-Quads to JSON-LD conversion |

The **ToRdf** tests are particularly valuable: they validate Phase 1 (expansion) and Phase 2 (N-Quads serialization) in a single pass. Tests that don't require remote context fetching can be used directly.

Each test is a pair of files: a JSON-LD input and an expected N-Quads output.

### 5.2 N-Quads Syntax Tests

**Repository**: [w3c/rdf-tests/rdf-n-quads](https://github.com/w3c/rdf-tests/tree/main/rdf/rdf11/rdf-n-quads)

~90 tests covering:

- Positive syntax tests (valid N-Quads files that must parse correctly)
- Negative syntax tests (invalid files that must be rejected)
- Literals, escaping, blank nodes, IRIs, language tags, datatypes
- Edge cases: all control characters, UTF-8 boundaries, minimal whitespace

Useful for validating the N-Quads parser needed to read RDFC-1.0 test inputs.

### 5.3 RDFC-1.0 Canonicalization Tests

**Repository**: [w3c/rdf-canon/tests](https://github.com/w3c/rdf-canon/tree/main/tests)

**86 tests** including:

- **Evaluation tests** (RDFC10EvalTest) — N-Quads input → canonical N-Quads output. Test passes if output matches expected result byte-for-byte.
- **Map tests** (RDFC10MapTest) — N-Quads input → JSON output showing the blank node identifier mapping (`_:original → _:c14n0`).
- **1 negative test** (test074c, RDFC10NegativeEvalTest) — verifies that implementations detect and reject excessive computation from pathological blank node structures.

Test coverage includes: simple identifiers, duplicate properties, blank node embedding, self-links, cycles, diamonds, chains, RDF collections, language-tagged literals, typed literals, multi-graph datasets, named graphs, and varying levels of computational complexity.

### 5.4 Recommended Testing Strategy

1. **Start with the `toRdf` tests** — validates JSON-LD expansion + N-Quads serialization together (Phase 1 + 2). Filter to tests that use only inline contexts.
2. **Run N-Quads parsing tests** — validates the parser needed to read RDFC-1.0 test inputs.
3. **Run the RDFC-1.0 tests** — self-contained N-Quads → N-Quads, so Phase 3 can be developed and tested completely independently of Phase 1.

All test data is plain text files — no special infrastructure required, just download and compare strings.

## 6. Estimated Scope

| Phase | Estimated Lines of Elm | Difficulty |
|---|---|---|
| Phase 1: JSON-LD parsing + expansion (inline contexts) | 1,000–2,000 | Medium-Hard |
| Phase 2: N-Quads serialization + parsing | 200–300 | Easy |
| Phase 3: RDFC-1.0 canonicalization | 800–1,500 | Hard |
| **Total** | **~2,000–4,000** | |

## 7. Key Risks

| Risk | Impact | Mitigation |
|---|---|---|
| JSON-LD expansion algorithm complexity | The W3C spec is ~40 pages of pseudocode; subtle edge cases | Lean on the ~340 expansion tests; implement incrementally |
| Pure-Elm SHA-256 performance | Slow on documents with many ambiguous blank nodes | Acceptable for typical documents; rare pathological case; can optimize later |
| Elm recursive value restrictions | Decoders for nested RDF structures require workarounds | Use `Json.Decode.lazy`; design types carefully upfront |
| Spec surface area for full JSON-LD 1.1 | Many keywords and features beyond core set | Scope Phase 1 to core keywords; expand coverage iteratively |
| Keeping in sync with evolving specs | JSON-LD 1.2 and RDF 1.2 are in development | Build on stable 1.1 Recommendations; 1.2 is backward-compatible |

## 8. References

### Specifications
- [JSON-LD 1.1 — W3C Recommendation](https://www.w3.org/TR/json-ld11/)
- [JSON-LD 1.1 Processing Algorithms and API](https://www.w3.org/TR/json-ld11-api/)
- [JSON-LD 1.1 Framing](https://www.w3.org/TR/json-ld11-framing/)
- [RDF Dataset Canonicalization (RDFC-1.0)](https://w3c.github.io/rdf-canon/spec/)
- [N-Quads — W3C Recommendation](https://www.w3.org/TR/n-quads/)
- [JSON-LD Best Practices](https://w3c.github.io/json-ld-bp/)

### Test Suites
- [JSON-LD API Test Suite](https://w3c.github.io/json-ld-api/tests/)
- [RDFC-1.0 Test Suite](https://w3c.github.io/rdf-canon/tests/)
- [N-Quads Tests](https://w3c.github.io/rdf-tests/rdf/rdf11/rdf-n-quads/)

### Conformance Reports
- [JSON-LD 1.1 Processor Conformance](https://w3c.github.io/json-ld-api/reports/)
- [RDFC-1.0 Processor Conformance](https://w3c.github.io/rdf-canon/reports/)

### Elm Packages
- [elm/json](https://package.elm-lang.org/packages/elm/json/latest/)
- [hereon-mb/elm-rdf](https://discourse.elm-lang.org/t/new-package-for-working-with-rdf-data/10577)
- [folkertdev/elm-sha2](https://github.com/folkertdev/elm-sha2)

### Reference Implementations (Other Languages)
- [digitalbazaar/jsonld.js](https://github.com/digitalbazaar/jsonld.js) — JavaScript JSON-LD processor
- [digitalbazaar/rdf-canonize](https://github.com/digitalbazaar/rdf-canonize) — JavaScript RDFC-1.0 implementation
- [zkp-ld/rdf-canon](https://github.com/zkp-ld/rdf-canon) — Rust RDFC-1.0 implementation
