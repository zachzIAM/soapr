
<!-- README.md is generated from README.Rmd. Please edit that file -->

# soapr

<!-- badges: start -->

[![R-CMD-check](https://github.com/zachzIAM/soapr/actions/workflows/check.yaml/badge.svg)](https://github.com/zachzIAM/soapr/actions/workflows/check.yaml)
[![GitHub
release](https://img.shields.io/github/v/release/zachzIAM/soapr)](https://github.com/zachzIAM/soapr/releases)
[![pkgdown](https://img.shields.io/badge/docs-pkgdown-blue.svg)](https://zachziam.github.io/soapr/)
<!-- badges: end -->

**soapr** is a modern SOAP client and R package generator driven by WSDL
definitions. Use it either to **generate standalone, type-safe R
packages** from a WSDL file/URL or to **interact dynamically** with SOAP
1.1 and SOAP 1.2 web services at runtime.

## Features

- **Static Client Generation (`soap_generate()` / `Generator`)**:
  Generates standalone R packages (`httr2`, `xml2`, `R6`, `bit64` only)
  with `Client` and `TypeFactory` R6 classes, Roxygen documentation,
  `NAMESPACE`, and `LICENSE`.
- **Dynamic Runtime Client (`soap_client()` / `Service`)**: Connects to
  services directly from a WSDL path or URL for ad-hoc exploration and
  scripting.
- **Comprehensive WSDL & XSD Support (`WSDLParser`)**: Parses
  multi-schema `<wsdl:types>` into a namespace-qualified QName registry
  (`{namespace}localName`) with separated `types` and global `elements`,
  resolves local and remote `<xsd:import>` / `<xsd:include>` chains with
  cycle protection, and supports `<xsd:complexContent>` inheritance,
  `<xsd:simpleContent>`, `<xsd:sequence>` / `<xsd:choice>` /
  `<xsd:all>`, and inline anonymous nested types.
- **SOAP 1.1 & SOAP 1.2 Protocol Parity**: Automatically selects SOAP
  1.1 (`http://schemas.xmlsoap.org/soap/envelope/`,
  `text/xml; charset=utf-8`, `SOAPAction`) or SOAP 1.2
  (`http://www.w3.org/2003/05/soap-envelope`,
  `application/soap+xml; charset=utf-8; action="..."`) per port binding
  and parses SOAP 1.1 / 1.2 faults uniformly across dynamic and static
  clients.
- **Type Safety & XSD Conversion**: Typed constructors,
  `soap_validate_enum()` validation for enums, `xsd:date` (`Date`), UTC
  `xsd:dateTime` (`POSIXct` with timezone offset normalization), `xsd:long`
  (`bit64::integer64`), `xsd:boolean`, and namespace-compliant
  `elementFormDefault` / `attributeFormDefault` serialization.
- **WS-Security & Mockable `httr2` Transports**: Built-in
  `wsse_username_token()` / `wsse_timestamp()` helpers (`WSSecurity`),
  `config` request modifiers (timeouts, retries, TLS, auth), and
  injectable `httr2` transport hooks for offline unit testing.
- **Lean Dependency Footprint**: Base-R and minimal XML/HTTP
  dependencies (`soapr` avoids data-frame/tabular tidyverse packages;
  generated packages require only `httr2`, `xml2`, `R6`, and `bit64`).

## Installation

Install the development version of `soapr` from
[GitHub](https://github.com/zachzIAM/soapr) with:

``` r
# install.packages("devtools")
devtools::install_github("zachzIAM/soapr", build_vignettes = TRUE)
```

> **Note**: Pass `build_vignettes = TRUE` (with `pandoc` available) if
> you want to build and view vignettes locally.

## Quick Start

### 1. Static Client Package (Recommended)

Generate a dedicated, standalone R package for your SOAP service with
`soap_generate()`:

``` r
library(soapr)

wsdl_url <- "http://www.dneonline.com/calculator.asmx?WSDL"
soap_generate(
  wsdl = wsdl_url,
  path = ".",
  package_name = "calculator",
  author = "Package Maintainer",
  email = "maintainer@example.com",
  license_holder = "Example Org"
)
```

(Or use `WSDLParser$new()` + `Generator$new(wsdl)$generate_package(...)`
directly if you want to inspect the parsed WSDL before generating.)

Install or load the generated package and call operations directly:

``` r
devtools::install("calculator")
library(calculator)

client <- calculator::new_client()
result <- client$Add(intA = 5L, intB = 10L)
result$AddResult
#> [1] 15
```

### 2. Dynamic Runtime Client

Use `soap_client()` (which wraps `Service$new()`) when you want to
inspect and call a service without generating a package on disk:

``` r
library(soapr)

svc <- soap_client("service.wsdl")

# Create a typed input object from the schema (or pass a plain nested list)
req <- svc$factory$create("OrderRequest", Id = bit64::as.integer64("9007199254740993"))

# Invoke an operation
res <- svc$client$SubmitOrder(Payload = req)
```

For lower-level control, `Service$new()` and
`Client$new(wsdl, port_def = ..., factory = ..., transport = ...)`
remain exported for direct R6 usage.

## Protocol, Schema & Type Features

### Multiple Services, Ports & SOAP 1.1 / 1.2

WSDLs that expose multiple services or both SOAP 1.1 and SOAP 1.2 ports
can be targeted explicitly in both dynamic and static clients:

``` r
# Inspect discovered services, ports, and SOAP versions (1.1 vs 1.2)
parser <- WSDLParser$new("multiport.wsdl")
names(parser$get_services())

# Dynamic client selecting service and port
svc12 <- Service$new(
  "multiport.wsdl",
  service_name = "CountryInfoService",
  port_name = "CountryInfoServiceSoap12"
)

# Generated static client selecting service and port
client12 <- mypkg::new_client(
  service = "CountryInfoService",
  port = "CountryInfoServiceSoap12"
)
```

When using a SOAP 1.2 port, `soapr` automatically wraps payloads in the
SOAP 1.2 envelope (`http://www.w3.org/2003/05/soap-envelope`) and sets
`Content-Type: application/soap+xml; charset=utf-8; action="..."`.

### Complex Types, Enums, `simpleContent`, Dates & Qualified Schemas

- **Complex types (`client$types` / `svc$factory$create`)**: Create
  nested structures and XML attributes cleanly; generated constructors
  track `soap_type`, `soap_attrs`, and (for `<xsd:simpleContent>`)
  `soap_simple_content` (`value` text plus attributes).
- **Enumerations**: Simple type restrictions generate
  `soap_validate_enum()` checks in both generated `TypeFactory` and
  dynamic `Factory` constructors, and runtime validation in `Client`.
- **Dates & DateTimes**: `xsd:date` values parse to `Date`;
  `xsd:dateTime` values (including `Z` and numeric offsets such as
  `+02:00`) normalize to UTC `POSIXct`.
- **Qualified Namespaces & Attributes**: Serializers respect per-WSDL
  `elementFormDefault` (`qualified` vs `unqualified`) and
  `attributeFormDefault` (`tns:` attribute qualification vs unqualified
  attributes).

``` r
# Static TypeFactory usage with attributes, enums, and dates
amount <- client$types$MoneyAmount(currency = "EUR", value = 42.50)
order <- client$types$Order(
  Priority = "HIGH",
  OrderDate = as.Date("2025-03-10"),
  Amount = amount
)
client$CreateOrder(Order = order)
```

### Multi-Namespace WSDLs & Colliding Type Disambiguation

When imported schemas define identically named types in different
namespaces (such as `billing:Header` vs. `shipping:Header`), unambiguous
types keep bare names (`"Order"`) while colliding names can be
discovered with `list_namespaces()`, inspected via `print()` /
`describe_type()`, and targeted explicitly:

``` r
# Programmatically inspect discovered namespaces (named prefix -> URI pairs)
svc$list_namespaces()
svc$factory$list_namespaces()

# Dynamic client: disambiguate via ns =, "{ns}local", or "prefix:local"
bill_hdr <- svc$factory$create("Header", ns = "urn:example:billing", InvoiceId = "INV-1")
ship_hdr <- svc$factory$create("{urn:example:shipping}Header", Carrier = "DHL")

# Static generated client: discover namespaces & call deterministic constructors
client$types$list_namespaces()
s_order <- client$types$Order(Billing = client$types$bill_Header(InvoiceId = "INV-1"))
```

See `vignette("multi-namespace", package = "soapr")` for a complete
walkthrough including `parser$get_schema_registry()`, element-vs-type
separation, `output_element` response matching, and cross-namespace
`xsi:type` polymorphism.

### Authentication (WS-Security)

Attach a `UsernameToken` (`PasswordText` or OASIS `PasswordDigest` with
`Nonce`, `Created`, and optional `wsu:Timestamp`) SOAP header to either
a dynamic client or a generated static client using `wsse_provider()`
(recommended for `PasswordDigest` and timestamps so every request gets a
fresh `Nonce`, `Created`, and `Expires`) or static
`wsse_username_token()` / `wsse_timestamp()` nodes (suitable for
`PasswordText` without a timestamp):

``` r
# Plaintext UsernameToken (static node is fine without a timestamp)
sec_header <- wsse_username_token(
  username = "myuser",
  password = "mypassword",
  password_type = "PasswordText"
)

# Per-request PasswordDigest provider (fresh Nonce, Created, and wsu:Timestamp per call)
digest_provider <- wsse_provider(
  username = "myuser",
  password = "mypassword",
  password_type = "PasswordDigest",
  include_timestamp = TRUE,
  ttl = 300
)
client$add_header(digest_provider)
```

### Authenticated WSDL / XSD Fetching & Disk Caching

Remote WSDLs and imported `<xsd:import>` / `<xsd:include>` schemas
behind auth headers, corporate proxies, or custom TLS settings accept
`httr2` `config`, `fetcher`/`transport`, and optional disk caching
(`cache_dir`, `cache_ttl`, `force_refresh`; off by default):

``` r
wsdl <- WSDLParser$new(
  "https://corp.example.com/service?wsdl",
  config = function(req) {
    req |>
      httr2::req_auth_basic("myuser", "mypassword") |>
      httr2::req_proxy("http://proxy.corp", port = 8080L)
  },
  cache_dir = TRUE,
  cache_ttl = 3600
)

# Or pass directly through soap_client()
svc <- soap_client(
  "https://corp.example.com/service?wsdl",
  config = list(headers = list(Authorization = "Bearer token")),
  cache_dir = TRUE,
  force_refresh = FALSE
)
```

### Mock Transport Testing

Inject custom transports in unit tests to inspect outgoing XML
envelopes/headers and return mocked HTTP responses offline:

``` r
mock_response <- function(url, xml_body, ct = "text/xml; charset=utf-8") {
  httr2::response(
    status_code = 200L,
    url = url,
    headers = list(`Content-Type` = ct),
    body = charToRaw(enc2utf8(xml_body))
  )
}

# Static client mock transport
stat_client <- mypkg::new_client(
  transport = function(req) {
    mock_response(req$url, "<soap:Envelope ...>...</soap:Envelope>")
  }
)

# Dynamic client mock transport
svc <- Service$new("service.wsdl")
svc$client$transport <- function(req) {
  mock_response(req$url, "<soap:Envelope ...>...</soap:Envelope>")
}
```

## Documentation & Contributing

- **Package documentation site**: <https://zachziam.github.io/soapr/>
- **Getting Started vignette**: [Online
  article](https://zachziam.github.io/soapr/articles/getting-started.html)
  \| [vignettes/getting-started.Rmd](vignettes/getting-started.Rmd)
- **Multi-Namespace WSDLs vignette**: [Online
  article](https://zachziam.github.io/soapr/articles/multi-namespace.html)
  \| [vignettes/multi-namespace.Rmd](vignettes/multi-namespace.Rmd)
- **Release notes**: [NEWS.md](NEWS.md)
- **Development workflow**: See [AGENTS.md](https://github.com/zachzIAM/soapr/blob/main/AGENTS.md) for branch
  naming, Conventional Commits, dynamic/static parity rules, and pre-PR
  checks (`roxygen2::roxygenise()`, `testthat::test_local()`,
  `lintr::lint_package()`, and `rcmdcheck::rcmdcheck()`).

## License

MIT ([LICENSE](LICENSE))
