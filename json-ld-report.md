# Report: The JSON-LD Standard

## 1. Introduction

JSON-LD (JavaScript Object Notation for Linked Data) is a W3C standard for encoding Linked Data using JSON. It provides a way to annotate and structure data so that it is both human-readable and machine-interpretable, bridging the gap between the simplicity of JSON and the expressiveness of the Semantic Web. A JSON-LD document is always a valid JSON document, meaning existing JSON tooling works seamlessly with it.

## 2. History and Development

| Milestone | Date |
|---|---|
| Initial development by the JSON for Linking Data Community Group | 2010 |
| Transferred to the W3C RDF Working Group for standardization | ~2012 |
| **JSON-LD 1.0** published as a W3C Recommendation | January 2014 |
| **JSON-LD 1.1** published as a W3C Recommendation (3 specs) | July 2020 |
| JSON-LD Working Group re-chartered (through January 2028) | 2026 |
| **JSON-LD 1.2** and **CBOR-LD** under active development | Ongoing |

**Key authors and editors**: Manu Sporny, Dave Longley, Gregg Kellogg, Markus Lanthaler, Niklas Lindström, and Pierre-Antoine Champin.

## 3. Core Concepts

JSON-LD models data as a **labeled, directed graph** — nodes connected by directed arcs. Nodes can be resources (identified by IRIs) or literal data values. The fundamental mechanism is the **context**, which maps short JSON property names to unambiguous IRIs from ontologies or vocabularies.

### 3.1 Key Keywords

| Keyword | Purpose |
|---|---|
| `@context` | Maps terms to IRIs; the bridge between JSON and Linked Data |
| `@id` | Uniquely identifies a node with an IRI or blank node identifier |
| `@type` | Declares the type of a node or the datatype of a value |
| `@value` | Specifies a literal data value associated with a property |
| `@language` | Sets the language tag for a string value (e.g., `"en"`) |
| `@graph` | Expresses a named graph or an explicit graph container |
| `@list` / `@set` | Ordered sequences and unordered collections |
| `@reverse` | Expresses reverse/inverse properties |
| `@vocab` | Sets a default vocabulary IRI prefix for all terms |
| `@container` | Declares the container type for a term (`@list`, `@set`, `@language`, `@index`, `@id`, `@type`, `@graph`) |

### 3.2 Minimal Example

```json
{
  "@context": "https://schema.org/",
  "@type": "Person",
  "name": "Jane Doe",
  "jobTitle": "Software Engineer",
  "url": "https://janedoe.example.com"
}
```

A developer needs to know only JSON plus two keywords (`@context` and `@id`) to use the basic functionality.

## 4. Specification Family

The JSON-LD 1.1 Recommendation consists of three companion specifications:

1. **JSON-LD 1.1 Syntax** — Defines the serialization format, keywords, and document structure.
2. **JSON-LD 1.1 Processing Algorithms and API** — Specifies algorithms for expansion, compaction, flattening, and RDF conversion.
3. **JSON-LD 1.1 Framing** — Allows developers to query by example and force a specific tree layout onto a JSON-LD document.

## 5. Features Introduced in JSON-LD 1.1

JSON-LD 1.1 is a superset of 1.0, maintaining backward compatibility while adding:

- **Scoped contexts** — Contexts attached to specific types or properties, applied automatically when those terms are encountered.
- **Protected term definitions** — The `@protected` keyword prevents downstream contexts from overriding critical term mappings.
- **Context importing** — `@import` enables composing contexts from multiple sources.
- **Type maps** — `@container: @type` for organizing values by their `@type`.
- **Property-based indexing** — Index data by the value of a specific property rather than `@index`.
- **JSON literals** — The `@json` datatype for embedding raw JSON values.
- **Included blocks** — `@included` for embedding secondary node objects.
- **Base text direction** — `@direction` supports bidirectional text (`ltr`/`rtl`).

## 6. Relationship to RDF

JSON-LD is a concrete serialization of the RDF data model, alongside Turtle, N-Triples, and RDFa. Any JSON-LD document can be algorithmically converted into an RDF dataset and vice versa. However, JSON-LD is deliberately designed so that developers can use it purely as a JSON format without needing to understand RDF — the RDF layer is an opt-in benefit, not a prerequisite.

## 7. Comparison with Alternative Formats

| Dimension | JSON-LD | RDFa | Microdata |
|---|---|---|---|
| **Embedding** | Separate `<script>` tag | Inline HTML attributes | Inline HTML attributes |
| **Separation of concerns** | Data fully separated from markup | Interleaved with HTML | Interleaved with HTML |
| **Learning curve** | Low (JSON familiarity) | Steep (RDF concepts required) | Low–moderate |
| **Expressiveness** | High (full RDF support) | High (multiple vocabularies) | Limited |
| **Maintenance** | Easy (one block to update) | Hard (scattered across HTML) | Moderate |
| **Google preference** | **Recommended** | Supported | Supported but deprioritized |
| **Dynamic generation** | Trivial (server-side JSON) | Requires template changes | Requires template changes |

JSON-LD's main advantage is its **decoupling from HTML**: structured data lives in a single script block, making it easier to generate, test, and maintain independently of presentation markup.

## 8. Adoption and Use Cases

### 8.1 Search Engine Optimization (Schema.org)

The dominant use case. Google, Bing, and other search engines consume JSON-LD markup using the Schema.org vocabulary to power:

- Rich snippets (star ratings, FAQ accordions, recipe cards)
- Knowledge Graph panels
- Product cards in Google Shopping
- Event listings and job postings

Google explicitly recommends JSON-LD as the preferred structured data format.

### 8.2 Federated Social Networking (ActivityPub)

The **ActivityPub** protocol — the foundation of the Fediverse (Mastodon, Pixelfed, Lemmy, etc.) — uses **ActivityStreams 2.0**, which is serialized as JSON-LD. Every post, like, follow, and share in the Fediverse is a JSON-LD document.

### 8.3 Verifiable Credentials

The W3C **Verifiable Credentials Data Model** (v2.1) uses JSON-LD as its primary serialization. Digital diplomas, driver's licenses, and identity proofs are expressed as JSON-LD documents with cryptographic signatures.

### 8.4 Other Applications

- **Web of Things (WoT)** — IoT device descriptions
- **SPDX** — Software Bill of Materials
- **Biomedical informatics** — Annotating research data with standard ontologies
- **Provenance tracking** — Recording data lineage and transformation history

## 9. Ongoing and Future Work

The JSON-LD Working Group (re-chartered through January 2028) is actively developing:

- **JSON-LD 1.2** — Next revision, aligned with RDF 1.2
- **CBOR-LD** — A compact binary serialization of JSON-LD for constrained environments (IoT, QR codes)
- **JSON-LD Best Practices** — A Working Group Note with implementation guidance

The growing role of **AI and LLMs** is also driving renewed interest: structured data helps large language models and AI systems (Google AI Overviews, ChatGPT browsing) better understand and cite web content.

## 10. Canonicalization (RDFC-1.0)

The same logical graph can have many different JSON-LD serializations — different blank node labels, different property ordering, different context compaction. To enable reliable comparison, hashing, and digital signing of JSON-LD data, the W3C standardized **RDFC-1.0** (RDF Dataset Canonicalization 1.0), the successor to the earlier URDNA2015 algorithm.

### 10.1 Purpose

Canonicalization produces a single deterministic representation of an RDF dataset regardless of its original serialization. The primary use cases are:

- **Digital signatures** — Verifiable Credentials sign the canonical hash of a JSON-LD document, making the signature independent of serialization details.
- **Graph comparison** — Determine if two differently-serialized datasets are logically identical (graph isomorphism).
- **Content-addressable identifiers** — Generate stable, reproducible hashes for caching or deduplication.

### 10.2 Algorithm Overview

Canonicalization does not operate on JSON-LD syntax directly. The pipeline is:

**JSON-LD → expand/flatten → RDF Dataset → RDFC-1.0 → Canonical N-Quads → hash**

The algorithm itself runs in six phases:

1. **Initialization** — Parse the input dataset and build a map of all blank node identifiers to the quads they appear in.
2. **Hash First-Degree Quads (HFDQ)** — For each blank node, serialize its immediate quads (replacing itself with `_:a` and all other blank nodes with `_:z`), then SHA-256 hash the result. This produces a "first-degree" hash based on each node's direct neighborhood.
3. **Assign unique hashes** — Blank nodes whose first-degree hash is unique receive a canonical identifier immediately (prefixed `_:c14n`, e.g. `_:c14n0`, `_:c14n1`, ...), assigned in code-point order.
4. **Hash N-Degree Quads (HNDQ)** — For blank nodes that share the same first-degree hash, the algorithm recursively explores deeper graph structure — traversing connected blank nodes and building "gossip paths" — until it can distinguish them.
5. **Assign remaining identifiers** — Issue canonical identifiers to the remaining nodes, ordered by their N-degree hashes.
6. **Serialize** — Output the dataset as canonical N-Quads: one quad per line, components separated by single spaces, lines sorted in Unicode code-point order.

### 10.3 Key Properties

| Aspect | Detail |
|---|---|
| **Hash algorithm** | SHA-256 (required), SHA-384 (must also be supported) |
| **Output format** | N-Quads (not JSON-LD) |
| **Canonical blank node prefix** | `_:c14n` with incrementing counter |
| **Previous name** | URDNA2015 (now a deprecated alias) |
| **W3C status** | Recommendation |

## 11. Strengths and Limitations

**Strengths:**

- Zero friction for JSON developers — valid JSON, familiar syntax
- Clean separation from presentation markup
- Full RDF expressiveness when needed, invisible when not
- Broad industry adoption (Google, W3C, Fediverse, digital identity)
- Rich ecosystem of tooling, validators, and libraries

**Limitations:**

- Context resolution adds an HTTP dependency (mitigated by caching and embedded contexts)
- Manual JSON-LD can drift out of sync with visible page content since it's decoupled from HTML
- The full specification (scoped contexts, framing, named graphs) has significant complexity beneath the simple surface
- Smaller community and fewer academic tools compared to Turtle/SPARQL in traditional Semantic Web research

## 12. Conclusion

JSON-LD has succeeded where earlier Semantic Web technologies struggled: it brought Linked Data to mainstream web development by meeting developers where they already were — in JSON. Its adoption by Google for structured search data, by the Fediverse for social networking, and by the W3C for digital credentials makes it one of the most broadly deployed Linked Data standards. With JSON-LD 1.2 and CBOR-LD on the horizon, the standard continues to evolve to meet the needs of an increasingly interconnected and AI-mediated web.

---

## Sources

- [JSON-LD 1.1 — W3C Recommendation](https://www.w3.org/TR/json-ld11/)
- [JSON-LD Official Site](https://json-ld.org/)
- [JSON-LD — Wikipedia](https://en.wikipedia.org/wiki/JSON-LD)
- [JSON-LD 1.1 Specifications are W3C Recommendations (2020)](https://www.w3.org/news/2020/json-ld-1-1-specifications-are-w3c-recommendations/)
- [JSON-LD Has Been Published as a W3C Recommendation (2014)](https://www.w3.org/blog/2014/json-ld-has-been-published-as-a-w3c-recommendation/)
- [JSON-LD Working Group — W3C](https://www.w3.org/groups/wg/json-ld/)
- [JSON-LD Working Group Charter (2026)](https://www.w3.org/2026/01/json-ld-wg-charter.html)
- [Google Structured Data Documentation](https://developers.google.com/search/docs/appearance/structured-data/intro-structured-data)
- [JSON-LD Structured Data Guide — agentmarkup.dev](https://agentmarkup.dev/blog/json-ld-structured-data-guide/)
- [Microdata vs RDFa vs JSON-LD — structured-context.com](https://www.structured-context.com/foundations/microdata-vs-rdfa-vs-json-ld/)
- [Verifiable Credentials Overview — W3C](https://w3c.github.io/vc-overview/)
- [JSON-LD Best Practices — W3C](https://w3c.github.io/json-ld-bp/)
- [RDF Dataset Canonicalization (RDFC-1.0) — W3C](https://w3c.github.io/rdf-canon/spec/)
- [RDF Dataset Canonicalization — Explainer and Use Cases](https://www.w3.org/TR/rch-explainer/)
