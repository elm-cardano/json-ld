# json-ld performance report

Baseline (V1): vendored copies in `bench/src/V1/` (identical to current `../src`).
V2: optimized implementations in `bench/src/V2/`.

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

## Results

| Benchmark | Current (ns/run) | V2 (ns/run) | V2 vs Current |
|-----------|------------------:|------------:|--------------:|
| classify_object | 364 | 309 | **15% faster** |
| parse_10 | 23,886 | 27,247 | 14% slower |
| parse_100 | 239,194 | 274,617 | 15% slower |
| parse_long_literal | 35,918 | 46,563 | 30% slower |
| expandIri_keyword | 126 | 17 | **86% faster** |
| issuer_100 | 59,218 | 39,968 | **33% faster** |

## Verdict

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
