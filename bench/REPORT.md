# json-ld performance report

Baseline: V1 vendored copies (pre-optimization).
Current: implementations in `../src`.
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

| Benchmark | V1 (ns/run) | Current (ns/run) | V2 (ns/run) | V2 vs Current |
|-----------|------------:|------------------:|------------:|--------------:|
| classify_null | | | | |
| classify_string | | | | |
| classify_number | | | | |
| classify_bool | | | | |
| classify_array | | | | |
| classify_object | | | | |
| parse_10 | | | | |
| parse_100 | | | | |
| parse_long_literal | | | | |
| expandIri_keyword | | | | |
| expandIri_term | | | | |
| expandIri_compact | | | | |
| expandIri_vocab | | | | |
| issuer_10 | | | | |
| issuer_100 | | | | |
| expand_20 | | | — | — |
| expand_100 | | | — | — |
| toRdf_20 | | | — | — |
| toRdf_100 | | | — | — |
| canonicalize_no_blanks | | | — | — |
| canonicalize_blanks | | | — | — |
| canonicalize_cycle | | | — | — |
