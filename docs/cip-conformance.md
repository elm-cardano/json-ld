# CIP-0100 / CIP-0136 conformance

End-to-end tests against the official CIP-0100 and CIP-0136 test vectors
(JSON-LD in, canonical N-Quads out) revealed three missing JSON-LD features.
This document explains what those features are, why the CIPs need them, and
how each one was fixed.

## Background: how JSON-LD contexts work

A JSON-LD document carries a `@context` object that tells processors how to
interpret the keys in the data. The context maps short, human-friendly names
to full IRIs (Internationalized Resource Identifiers — essentially URLs that
uniquely identify concepts).

For example, this context says that `"name"` really means the FOAF vocabulary
term for a person's name:

```json
{
  "@context": {
    "name": "http://xmlns.com/foaf/0.1/name"
  },
  "name": "Alice"
}
```

When this document is **expanded**, the short key `"name"` is replaced by its
full IRI. When it is then converted to **RDF triples** and serialized as
**N-Quads**, the output uses the full IRI as the predicate:

```
_:c14n0 <http://xmlns.com/foaf/0.1/name> "Alice" .
```

This basic mechanism already worked. The CIP test vectors exercised three
more advanced context features that were not yet implemented.

## What the CIPs do that exposed the gaps

### Nested contexts (scoped contexts)

CIP-0100 and CIP-0136 structure their metadata with nested objects —
a `body` that contains `references`, which in turn contain `label` and `uri`
fields. Each nesting level defines its own set of short names through an
inner `@context`:

```json
{
  "@context": {
    "body": {
      "@id": "https://...CIP-0100...#body",
      "@context": {
        "comment": "https://...CIP-0100...#comment",
        "references": {
          "@id": "https://...CIP-0100...#references",
          "@context": {
            "label": "https://...CIP-0100...#reference-label",
            "uri": "https://...CIP-0100...#reference-uri"
          }
        }
      }
    }
  }
}
```

The key idea: the term `"comment"` is only meaningful inside `"body"`.
The term `"label"` is only meaningful inside `"references"`, which is itself
only inside `"body"`. The JSON-LD spec calls this **scoped context** — a
context attached to a term definition that activates only when processing
that term's value.

### Compact IRI prefixes

CIP-0136 avoids repeating long URL bases by defining short prefixes:

```json
{
  "@context": {
    "CIP100": "https://github.com/.../CIP-0100/README.md#",
    "CIP136": "https://github.com/.../CIP-0136/README.md#",
    "body": { "@id": "CIP136:body", "@context": { ... } },
    "hashAlgorithm": "CIP100:hashAlgorithm"
  }
}
```

`"CIP136:body"` is a compact IRI — the processor splits it at the colon,
looks up `"CIP136"` as a prefix, and joins the result:
`"https://...CIP-0136...#"` + `"body"` = the full IRI.

For this to work, the prefix (`"CIP136"`) must already be known when the
term that uses it (`"body"`) is being processed.

### Default language

Both CIPs set a document-wide default language:

```json
{ "@context": { "@language": "en-us", ... } }
```

This means every plain string value in the document should carry an
`@en-us` language tag in the RDF output — e.g.,
`"This is a test"@en-us` rather than just `"This is a test"`.

### Case-sensitive `@type` expansion

CIP-0100 defines `"other"` (lowercase) in its context, but the data uses
`"@type": "Other"` (uppercase). JSON-LD is case-sensitive, so `"Other"` does
not match the context term `"other"` and cannot be expanded to a full IRI.

CIP-0136 defines `"Other"` (uppercase) in its context — this time it matches,
and `"Other"` expands to `"https://...#OtherReference"`.

When a `@type` value cannot be expanded to a full IRI, the reference
implementation (json-ld.org playground) drops it from the output entirely.

## Fix 1: Scoped contexts

**Files:** `Context.elm`, `Expand.elm`

### The problem

The code had no concept of scoped contexts. When it read a term definition
like:

```json
"body": { "@id": "...#body", "@context": { "comment": "...#comment" } }
```

it stored the `@id` mapping (`"body"` → `"...#body"`) but silently threw
away the inner `@context`. Later, when expanding the value of `"body"`, the
processor did not know what `"comment"` meant — it was not in the active
context. As a result:

- Property names like `"comment"`, `"label"`, `"uri"` were not expanded to
  their full IRIs. They appeared as bare strings in the output.
- The `@language` setting (`"en-us"`) was not applied to string values,
  because without a recognized term definition, `buildValueObject` could
  not tell whether a language tag was appropriate. Strings were wrapped as
  plain `{"@value": "..."}` with no language tag.
- Deeper nesting (contexts inside contexts inside contexts) did not work
  at all.

### The fix

**`Context.elm`**: added a `scopedContext` field to `TermDefinition`. When
`createTermDefinitionFromObject` processes a term definition that contains
an `@context` key, it stores the raw JSON value of that inner context in
the new field.

**`Expand.elm`**: `expandProperty` now checks whether the property's term
definition carries a scoped context. If it does, `processContext` is called
to merge the scoped context into the current active context, producing a new
context that knows about the inner term names. The property's value is then
expanded using this merged context.

Because `processContext` starts from the current active context, all
inherited settings (like `@language` and prefix definitions) carry forward
into the merged context automatically. This means:

- `"comment"` is now recognized inside `"body"` and expands to its full IRI.
- `"label"` is recognized inside `"references"` (which is inside `"body"`).
- The `@en-us` language tag appears on all string literals.
- Nesting works to arbitrary depth.

## Fix 2: Two-pass context processing

**File:** `Context.elm`

### The problem

When the processor reads a `@context` object, it iterates over all the term
entries and processes them one by one. Elm's `Dict.toList` returns entries in
alphabetical order by key. This means terms are processed in alphabetical
order:

```
"CIP100" → processed first   (defines the prefix)
"CIP136" → processed second  (defines the prefix)
"body"   → processed third   (uses "CIP136:body" — CIP136 is already known, works!)
```

This happened to work for CIP-0136 because `"CIP100"` and `"CIP136"` come
before `"body"` alphabetically. But it would break if a prefix happened to
sort after its usage — for example, a prefix named `"xyz"` used by a term
named `"abc"`:

```
"abc"  → processed first  (tries "xyz:something" — xyz not yet known, fails!)
"xyz"  → processed second (too late)
```

### The fix

Context processing now works in two passes:

1. **First pass — simple string definitions.** These are entries like
   `"CIP100": "https://..."` where the value is a plain string. They
   define prefixes and simple term mappings. Processing them first ensures
   all prefixes are available.

2. **Second pass — complex object definitions.** These are entries like
   `"body": { "@id": "CIP136:body", "@context": { ... } }` where the
   value is an object. They can now safely reference any prefix defined in
   the first pass.

This matches the JSON-LD specification's requirement that simple term
definitions (which can serve as compact IRI prefixes) must be available
before they are referenced by other term definitions.

## Fix 3: Drop non-absolute `@type` IRIs

**File:** `ToRdf.elm`

### The problem

When a JSON-LD node has `"@type": "Other"`, the expansion step tries to
expand `"Other"` using the active context:

- If `"Other"` is found as a term (as in CIP-0136), it expands to the full
  IRI `"https://...#OtherReference"` — this is correct and should produce an
  `rdf:type` triple.
- If `"Other"` is not found (as in CIP-0100, which defines lowercase
  `"other"`), it stays as the bare string `"Other"`.

Before the fix, `ToRdf` emitted an `rdf:type` triple in both cases. The
second case produced `<Other>` as the type IRI — a relative IRI that is not
valid in N-Quads. The reference implementation drops such triples entirely.

### The fix

`processTypeProperty` now filters `@type` values through an `isAbsoluteIri`
check before emitting triples. A string is considered an absolute IRI if it
contains `://` (covering `http://`, `https://`, etc.) or starts with `urn:`.
Bare terms that failed to expand are silently dropped, matching the behavior
of the reference implementation.

## Test coverage

Three end-to-end tests verify the full pipeline (JSON-LD → expand → toRdf →
canonicalize → N-Quads) against the official test vectors:

| Test | Source | Features exercised |
|------|--------|--------------------|
| CIP-0100 body | `CIP-0100/example.body.json` | 3-level scoped contexts, `@language`, `@container: @set` |
| CIP-0136 treasury withdrawal body | `CIP-0136/examples/treasury-withdrawal-unconstitutional.body.jsonld` | Compact IRI prefixes, integer-to-`xsd:integer`, case-sensitive `@type`, long URLs |
| CIP-0136 parameter change body | `CIP-0136/examples/parameter-change-abstain.body.jsonld` | `@type` expansion via context, 5 vote count fields |

The expected N-Quads output for each test was taken directly from the `.nq`
files in the CIP repositories, which were generated by the json-ld.org
reference implementation.
