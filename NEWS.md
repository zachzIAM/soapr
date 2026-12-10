# soapr 1.10.5 (2026-12-10)

### Bug Fixes
- eliminate per-node trimws() and simpleType base lookups in deserialization (1ef76a0)

# soapr 1.10.4 (2026-12-09)

### Bug Fixes
- harden WSDL/XSD parser, warn on unsupported constructs, and resolve parser hygiene nits (7f501c0)

# soapr 1.10.3 (2026-12-09)

### Bug Fixes
- harden Factory defaults, finite maxOccurs, lenient deserialization, and runtime type coercion (e5e02b5)

# soapr 1.10.2 (2026-12-09)

### Bug Fixes
- harden package generator against non-enum simpleTypes, multi-line docs, and identifier collisions (5d44e31)

# soapr 1.10.1 (2026-12-04)

### Bug Fixes
- wrap single-argument operation signatures cleanly on narrow consoles (#100) (5da818a)

# soapr (development version)

### Bug Fixes
- `soap_cli_wrap()` now falls back cleanly when single-argument operation signatures exceed the console width — splitting between argument name and type first and breaking after `(` on long identifier signatures so neither `print(<Client>)` nor `describe_operation()` overflows or leaves `Signature:` alone on a line (#99).

# soapr 1.10.0 (2026-12-04)

### Features
- preserve maintainer DESCRIPTION and LICENSE fields on regeneration (#98) (19ee8b5)

# soapr 1.9.2 (2026-12-04)

### Bug Fixes
- populate/preserve generated README, wrap client prints, and unindent detached_docs (#97) (d5a1888)

# soapr (development version)

### Features
- `Generator$generate_package()` and `soap_generate()` now merge into an existing `DESCRIPTION` via `desc` (preserving maintainer-owned fields such as `Version`, `Title`, `Description`, `Authors@R`, `License`, `Suggests`, `VignetteBuilder`, extra `Imports`, and version constraints) and preserve `LICENSE` unless overridden explicitly, record `Config/soapr/version`, accept optional `version`, `title`, `description`, and `authors` (`utils::person()`) arguments, and omit the hard-coded `RoxygenNote` from `DESCRIPTION.mustache` (#93).

### Bug Fixes
- Generated package `README.md` files now populate endpoint URLs, optional HTTP(S) WSDL source URLs, target namespaces, and sorted operations inside `<!-- soapr:start -->` / `<!-- soapr:end -->` markers so regeneration preserves user edits outside the markers (or skips with an info message if markers were removed), and omit `build_vignettes = TRUE` from installation instructions.
- `print(<Client>)`, `describe_operation()`, and `describe_type()` now wrap long lines and operation signatures with hanging indents and keep `"arg: type"` pairs together across line breaks.
- Generated `R/detached_docs.R` now aligns every `@param` roxygen line at column 0 without spurious 4-space indentation.

# soapr 1.9.1 (2026-12-02)

### Bug Fixes
- Dynamic `Factory$create()` and `Factory$from_list()` now return `soap_value`-classed objects (with `soap_type` and `soap_ns`) for simple types and validate enumerated simple types, enum-typed attributes/elements, and required enum fields identically to generated `TypeFactory` constructors. Scripts that previously passed invalid enum values or omitted required enum fields in `Factory$create()` will now raise a `soap_type_error` (#90) (ea3e57c).

### Performance
- Avoid parsing the HTTP response XML twice per operation call by passing `parsed_xml` into `soap_handle_fault()`, and parse directly from raw bytes via `xml2::read_xml(httr2::resp_body_raw(...), encoding = "UTF-8")` in `soap_deserialize_response()` (#90) (ea3e57c).

# soapr 1.9.0 (2026-12-02)

### Features
- Generated simple-type constructors in `TypeFactory` now return values classed as `soap_value` (preserving any existing S3 classes such as `Date`, `POSIXct`, or `integer64`) with a compact `print.soap_value()` cli method. Dynamic `soap_deserialize()` leaf values remain plain R vectors, except schema-less leaves instantiated via `static_instantiate_leaf()`, which call the generated constructor and pick up `soap_value` automatically (#87) (9dfe37b).

### Performance
- Memoised `soap_parse_qname()` with a 4,096-entry cache and cached static factory constructor resolution per `deserialize()` call in generated packages (#87) (9dfe37b).

# soapr 1.8.2 (2026-12-02)

### Bug Fixes
- index QName schema registry and eliminate O(n) deserialization lookups (#84) (5e4796c)

# soapr 1.8.1 (2026-12-02)

### Bug Fixes
- preserve HTTP session cookies and upgrade SOAP faults / static verbose parity (#80, #81) (#82) (9be139b)

# soapr 1.8.0 (2026-12-02)

### Features
- adopt cli for structured errors and console output (#78) (#79) (9f1ff95)

# soapr 1.7.0 (2026-12-01)

### Features
- add list_namespaces() helper to Service, Factory, and TypeFactory (#75) (747c1f0)

# soapr 1.6.0 (2026-12-01)

### Features
- add namespace-qualified QName schema registry, output_element matching, and multi-namespace docs (#73) (f1f1650)

# soapr 1.5.1 (2026-12-01)

### Bug Fixes
- index new exports in _pkgdown.yml and remove tag trigger from pkgdown.yaml (#70) (8b65ec5)

# soapr 1.5.0 (2026-12-01)

### Features
- polish public API entrypoints, DRY generated client.R with identifier sanitization, and harden dynamic Client validation (#67) (6c6cbdb)

# soapr 1.4.2 (2026-12-01)

### Bug Fixes
- avoid <<- assignment and inspect soap_type attribute in vignette (07a2987)

# soapr 1.4.1 (2026-12-01)

### Bug Fixes
- unload temporary pkgload namespace after Generator() (28f7d33)

# soapr 1.4.0 (2026-11-30)

### Features
- add cache_dir = TRUE default path, cache_ttl, and force_refresh (34ac98b)

# soapr 1.3.0 (2026-11-30)

### Features
- support per-type namespaces, xsi:nil, xsi:type polymorphism, and xsd:base64Binary (df71254)

# soapr 1.2.0 (2026-11-30)

### Features
- extend WSSecurity with PasswordDigest, Nonce, Created, and Timestamp (07d6e7d)

### Bug Fixes
- respect ISO-8601 offsets and preserve created timestamp in wsu:Timestamp (c0b3b82)

# soapr 1.1.0 (2026-11-28)

### Features
- support authenticated WSDL/XSD fetching and optional disk caching (7bf9125)

# soapr 1.0.0 (2026-11-28)

### Breaking Changes
- Custom transport callbacks now receive a single httr2_request object and must return an httr2_response object across both dynamic Client and generated static Client. (ff6a8ff)

### Bug Fixes
- validate config hook and avoid redacted Authorization header in unit test (3e7c026)

# soapr 0.7.0 (2026-11-28)

### Features
- add interactive print() and describe_*() inspection methods (074e6bf)

# soapr 0.6.0 (2026-11-28)

### Features
- add last_request, last_response, and clear_headers() to Client (10b92d9)

# soapr 0.5.0 (2026-11-28)

### Features
- raise structured soap_fault S3 error conditions (624782f)

# soapr 0.4.1 (2026-11-28)

### Bug Fixes
- reuse cached type definitions in Client$call_operation() (c3d1092)

# soapr 0.4.0 (2026-11-27)

### Features
- end-to-end SOAP 1.2 protocol support (9458efd)

# soapr 0.3.0 (2026-11-27)

### Features
- support XSD inheritance, choice/all compositors, simpleContent, and anonymous nested types (0c9b2a2)

# soapr 0.2.0 (2026-11-27)

### Features
- support multiple schemas and xsd import/include resolution (aa5ac9a)

# soapr 0.1.3 (2026-11-27)

### Bug Fixes
- use op$input_element, guard simple-enum defaults, and align date/dateTime parsing (e1ce56a)

# soapr 0.1.2 (2026-11-27)

### Bug Fixes
- guard empty Content-Type and expand empty-body/fault test coverage (a7f87eb)
- harden NA booleans, empty SOAP bodies, and Content-Type casing (89ed546)

# soapr 0.1.1 (2026-11-27)

### Bug Fixes
- guard namespace and attribute helpers against NA and NULL elements (2974f16)
- align qualified element/attribute namespaces and dynamic/static parity (fa4e056)
