# json-ld performance report

Baseline (V1): vendored copies in `bench/src/V1/` (identical to current `../src`).
V2–V4: optimized implementations in `bench/src/V{2,3,4}/`.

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
instead of building a `List Char` one element at a time.

V4 has too much combinator machinery (state tracking, row/col, `oneOf`
backtracking) for N-Quads' simple grammar. It only wins on the long literal
where `chompWhile`'s tight JS loop amortizes setup cost — but V3 still beats
it there with a single `String.slice`.
