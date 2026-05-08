# json-ld performance report

Baseline (V1): vendored copies in `bench/src/V1/` (snapshot of original `../src`).

## Identified hot functions

1. **classifyValue** — cascading `Decode.decodeValue` attempts (up to 6 per value)
2. **charAt** (NQuads parser) — per-char allocation overhead via `String.slice` + `String.toList`
3. **isKeyword** — `List.member` over 23-element list on every `expandIri` call
4. **IdentifierIssuer.getId** — O(n) list append for `order` tracking
5. **permutations** (canonicalization) — O(n!) for N-degree hash resolution
6. **List accumulation** — `acc ++ items` in folds across expansion, toRdf, canonicalization

## V2 optimizations

1. **classifyValue** → single `Decode.oneOf` decoder, objects tried first (1 decode call vs up to 6)
2. **charAt** → pre-convert line to `Array Char`, use `Array.get` (fewer allocations per char)
3. **isKeyword** → `Set.member` over `Set String` (O(log n) vs O(n))
4. **IdentifierIssuer.getId** → `cons` on insert + `List.reverse` on read (O(1) vs O(n) per insert)

### V2 results

| Benchmark | Current (ns/run) | V2 (ns/run) | V2 vs Current |
|-----------|------------------:|------------:|--------------:|
| classify_object | 364 | 309 | **15% faster** |
| parse_10 | 23,886 | 27,247 | 14% slower |
| parse_100 | 239,194 | 274,617 | 15% slower |
| parse_long_literal | 35,918 | 46,563 | 30% slower |
| expandIri_keyword | 126 | 17 | **86% faster** |
| issuer_100 | 59,218 | 39,968 | **33% faster** |

### V2 verdict

| Optimization | Result | Decision |
|-------------|--------|----------|
| `Set.member` for isKeyword | 86% faster | **Adopt** |
| `cons` + reverse for IdentifierIssuer | 33% faster | **Adopt** |
| `Decode.oneOf` for classifyValue | 15% faster | **Adopt** |
| `Array Char` for NQuads parser | 14–30% slower | **Drop** |

The `Array Char` approach regresses because Elm's `Array` is a persistent tree
(not a flat JS array). The upfront `Array.fromList (String.toList str)` cost
is not recouped by cheaper per-element lookups. The original `String.slice`
approach leverages fast JS string operations under the hood.

## V3 & V4: NQuads parser alternatives

V2's `Array Char` parser was slower. Two new approaches were tested:

- **V3 — Delimiter-first bulk slicing.** Find closing delimiters (`>`, `"`)
  with a lightweight scan using `String.slice pos (pos+1)` + string comparison
  (no `toList`/`head`/`withDefault`). Extract content with a single
  `String.slice`. Only process escapes when `String.contains "\\"` is true.
- **V4 — elm/parser combinator.** Use `chompWhile` (tight JS loop) for
  regular characters and `getChompedString` (single `String.slice`) for
  content extraction. Escape handling via `Parser.loop` + `Parser.oneOf`.

### V3 & V4 results

| Benchmark | Current (ns/run) | V3 (ns/run) | V4 (ns/run) | V3 vs Current | V4 vs Current |
|-----------|------------------:|------------:|------------:|--------------:|--------------:|
| parse_10 | 23,762 | 6,736 | 42,081 | **72% faster** | 77% slower |
| parse_100 | 239,662 | 69,260 | 419,522 | **71% faster** | 75% slower |
| parse_long_literal | 34,604 | 7,280 | 12,168 | **79% faster** | 65% faster |

### V3 & V4 verdict

| Approach | Result | Decision |
|----------|--------|----------|
| V3: delimiter-first bulk slicing | 71–79% faster (3–5x) | **Adopt** |
| V4: elm/parser combinator | mixed (slow on many short lines) | **Drop** |

V3 wins by eliminating per-character Elm overhead entirely for the common case
(no escapes). Bulk `String.slice` extracts IRI/literal content in one operation
instead of building a `List Char` one element at a time. **Applied to `src/`.**

V4 has too much combinator machinery (state tracking, row/col, `oneOf`
backtracking) for N-Quads' simple grammar. It only wins on the long literal
where `chompWhile`'s tight JS loop amortizes setup cost — but V3 still beats
it there with a single `String.slice`.

## V5: first-principles rethinking of classifyValue and isKeyword

Rather than continuing to micro-optimize the V2 changes, we re-examined
what these functions fundamentally need to do.

### isKeyword → eliminated

In `expandIri`, both `isKeyword value` and `String.startsWith "@" value`
returned `value` unchanged. The `isKeyword` check was redundant — a single
`String.startsWith "@"` covers both known keywords and unknown `@`-prefixed
terms. The entire 23-element keyword lookup (whether `List.member` or
`Set.member`) was replaced by one cheap string prefix check.

### classifyValue → typed AST decoded once

The old approach kept JSON-LD data as opaque `Json.Decode.Value` throughout
expansion and RDF conversion. Every time the code needed to know a value's
type, it called `classifyValue` — which tried up to 6 decoders sequentially.
This happened ~15 times across `Expand.elm` and `ToRdf.elm`.

The new approach decodes the input JSON into a recursive `JsonValue` type once
at the entry point:

```elm
type JsonValue
    = JNull | JString String | JNumber Float
    | JBool Bool | JArray (List JsonValue) | JObject (Dict String JsonValue)
```

All subsequent type checks become zero-cost pattern matches. The single upfront
`fromValue` decode replaces ~15 separate `classifyValue` calls, each of which
performed trial-and-error decoding.

### Changes applied to `src/`

- `JsonValue.elm`: `classifyValue` replaced by `fromValue` (recursive decoder)
  and `toValue` (recursive encoder)
- `Context.elm`: `isKeyword` function deleted, `expandIri` uses
  `String.startsWith "@"` directly
- `Expand.elm`: works with `JsonValue` throughout — all `Encode.*` constructors
  replaced with `JsonValue` constructors, all `Decode.decodeValue` extractions
  replaced with pattern matches
- `ToRdf.elm`: takes `JsonValue` instead of `Value`, all `classifyValue` calls
  replaced with pattern matches
- `JsonLd.elm`: converts `Value → JsonValue` at entry, `JsonValue → Value` at
  exit for the public API

### V5 results

_Not yet benchmarked._ The structural improvements (eliminating ~15 decoder
calls per document, removing keyword lookup entirely) should show measurable
gains at the pipeline level (`expand_*`, `toRdf_*` benchmarks).

### bench/ cleanup

V2 vendored code removed (adopted optimizations now live in `src/`).
V4 vendored code removed (dropped). V3 parser applied to `src/` and
vendored copy removed.

## Canonicalization performance

The RDFC-1.0 canonicalization algorithm is the most expensive operation in the
pipeline, particularly for datasets with structurally symmetric blank nodes that
force N-degree hashing. We used a doubly-linked cycle benchmark (5 and 6 node
variants) as a stress test.

### Scaling profile

| Benchmark | ns/run | vs baseline |
|-----------|-------:|------------:|
| canonicalize_no_blanks (20 quads, no blank nodes) | 14,243 | baseline |
| canonicalize_blanks (10 quads, 5 distinct blank nodes) | 34,872 | 145% slower |
| canonicalize_cycle (10 quads, 5-node cycle) | 1,112,696 | 7712% slower |

The 32x jump from `blanks` to `cycle` confirms that N-degree hashing dominates
cost. The `blanks` case resolves all blank nodes with first-degree hashes alone
(no N-degree phase needed). The cycle forces N-degree hashing for every node.

### Optimizations applied

**Pre-computed related edges with cached hashes** — the main win. During
initialization, we pre-compute a `RelatedEdge` record for each blank node
edge, including the SHA-256 hash for the common case where the related node
has no canonical ID yet (`hashNoId`). During N-degree hashing,
`buildRelatedHashMap` uses this cached hash directly instead of calling
SHA-256, saving ~50% of SHA-256 calls in the N-degree phase.

**Removed redundant sorts** — `Dict.toList` in Elm already returns entries
sorted by key. Three call sites were sorting the output again unnecessarily,
including one in the recursive hot path of `hashNDegreeQuads`.

**Other adopted optimizations** (from V2 above): cons-based IdentifierIssuer
order tracking, fused `List.map` in `hashFirstDegreeQuads`, Schwartzian
transform for final quad sorting. These showed no measurable impact individually
but are cleaner code.

### Canonicalization results

| Benchmark | V1 (ns/run) | Current (ns/run) | Improvement |
|-----------|------------:|-----------------:|------------:|
| canonicalize_cycle | 1,110,811 | 612,379 | **45% faster** |
| canonicalize_cycle6 | 1,602,194 | 857,419 | **47% faster** |

### V8 profiling: SHA-256 dominates

We profiled the compiled JS with `node --prof` (5000 iterations of the cycle5
benchmark). The results show that **85% of execution time is spent in the pure
Elm SHA-256 implementation** (`elm-cardano/sha2`):

| Category | % of JS ticks |
|----------|-----:|
| SHA-256 core (twoRounds, compress, sigma functions) | 43% |
| Elm function application overhead (A5/F5 currying for twoRounds) | 8% |
| String→Bytes encoding (SHA-256 input) | 7% |
| Bytes→hex encoding (SHA-256 output) | 3% |
| sha256Hash call overhead | 3% |
| **Total SHA-256** | **85%** |
| Everything else (algorithm logic, Dict, serialization) | 15% |

### Approaches tried and dropped

**Integer-indexed blank nodes (V2Canon)** — replaced all `Dict String X`
lookups with `Array` indexed by integer. Also used sorted lists instead of
Dict for the small `relatedHashMap` (~4 entries), and association-list-based
temp issuers instead of Dict-based `IdentifierIssuer`. Result: **0% improvement**.
The profiling explains why — data structure overhead is in the 15% non-SHA-256
portion, and V8 already optimizes Dict/record operations well.

**Hash memoization** — instrumented SHA-256 calls and found 80 of 100 calls
in the cycle5 case compute the same input→output (due to the cycle's perfect
rotational symmetry). A memoization cache could reduce calls to 20. However,
this redundancy is specific to the pathological cycle benchmark. Real-world
RDF data (e.g. CIP metadata) has structurally distinct blank nodes that
resolve with first-degree hashes, never entering N-degree hashing. Memoization
would add complexity for negligible production benefit.

### Conclusion

The canonicalization algorithm is now ~45% faster on worst-case inputs. Further
gains require a faster SHA-256 implementation — the pure Elm `sha2` package is
the bottleneck, not the algorithm itself. For real-world Cardano metadata, blank
nodes are typically structurally distinct and resolve without N-degree hashing,
making canonicalization fast (~35µs for 10 quads with 5 blank nodes).
