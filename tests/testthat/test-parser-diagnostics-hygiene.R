test_that("#120: WSDLParser preserves prefixes, warns on failed imports, respects :4430, and detects http:binding", {
  wsdl_xml <- paste(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"',
      '  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
      '  xmlns:http="http://schemas.xmlsoap.org/wsdl/http/"',
      '  xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
      '  xmlns:tns="urn:p120"',
      '  xmlns:custom1="urn:custom1"',
      '  targetNamespace="urn:p120">',
      "  <wsdl:types>",
      '    <xsd:schema targetNamespace="urn:p120">',
      '      <xsd:import namespace="urn:missing" schemaLocation="http://127.0.0.1:1/missing.xsd"/>',
      '      <xsd:element name="Ping"><xsd:complexType><xsd:sequence/></xsd:complexType></xsd:element>',
      '      <xsd:element name="PingResponse"><xsd:complexType><xsd:sequence/></xsd:complexType></xsd:element>',
      "    </xsd:schema>",
      "  </wsdl:types>",
      '  <wsdl:message name="PingIn"><part name="parameters" element="tns:Ping"/></wsdl:message>',
      '  <wsdl:message name="PingOut"><part name="parameters" element="tns:PingResponse"/></wsdl:message>',
      '  <wsdl:portType name="P120PortType">',
      '    <wsdl:operation name="Ping">',
      '      <wsdl:input message="tns:PingIn"/><wsdl:output message="tns:PingOut"/>',
      "    </wsdl:operation>",
      "  </wsdl:portType>",
      '  <wsdl:binding name="P120HttpBinding" type="tns:P120PortType">',
      '    <http:binding verb="POST"/>',
      '    <wsdl:operation name="Ping"><http:operation location="/Ping"/></wsdl:operation>',
      "  </wsdl:binding>",
      '  <wsdl:binding name="P120SoapBinding" type="tns:P120PortType">',
      '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
      '    <wsdl:operation name="Ping"><soap:operation soapAction="urn:p120/Ping"/>',
      '      <wsdl:input><soap:body use="literal"/></wsdl:input><wsdl:output><soap:body use="literal"/></wsdl:output>',
      "    </wsdl:operation>",
      "  </wsdl:binding>",
      '  <wsdl:service name="P120Service">',
      '    <wsdl:port name="HttpPort" binding="tns:P120HttpBinding">',
      '      <http:address location="http://internal-host:4430/http"/>',
      "    </wsdl:port>",
      '    <wsdl:port name="Soap4430Port" binding="tns:P120SoapBinding">',
      '      <soap:address location="http://internal-host:4430/soap"/>',
      "    </wsdl:port>",
      '    <wsdl:port name="Soap443Port" binding="tns:P120SoapBinding">',
      '      <soap:address location="http://host:443/soap"/>',
      "    </wsdl:port>",
      "  </wsdl:service>",
      "</wsdl:definitions>"
    ),
    collapse = "\n"
  )
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(wsdl_xml, wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  expect_warning(
    svc <- Service$new(
      wsdl,
      wsdl_fetcher = function(req) stop("connection refused"),
      transport = function(req) stop("unused")
    ),
    class = "soapr_schema_fetch_warning"
  )

  # Custom prefixes preserved alongside std_ns
  expect_identical(unname(svc$wsdl$ns[["tns"]]), "urn:p120")
  expect_identical(unname(svc$wsdl$ns[["custom1"]]), "urn:custom1")

  svcs <- svc$wsdl$get_services()
  ports <- svcs$P120Service$ports
  expect_identical(ports$HttpPort$soap_version, "http")
  expect_identical(ports$Soap4430Port$soap_version, "1.1")
  expect_identical(ports$Soap4430Port$location, "http://internal-host:4430/soap")
  expect_identical(ports$Soap443Port$location, "https://host:443/soap")

  # Default port skips http:binding and selects Soap4430Port in both dynamic and static clients
  expect_identical(svc$port_name, "Soap4430Port")
  pkg_root <- tempfile("soapr_p120_")
  dir.create(pkg_root)
  on.exit(unlink(pkg_root, recursive = TRUE), add = TRUE)
  suppressWarnings(soap_generate(
    wsdl,
    package_name = "P120Pkg",
    path = pkg_root,
    quiet = TRUE
  ))
  pkgload::load_all(file.path(pkg_root, "P120Pkg"), quiet = TRUE)
  on.exit(pkgload::unload("P120Pkg"), add = TRUE)
  stat_cli <- P120Pkg::new_client(transport = function(req) stop("unused"))
  expect_identical(stat_cli$port_name, "Soap4430Port")
})

test_that("#108: rpc/encoded operations abort with soap_wsdl_error before HTTP and Service print shows unsupported", {
  rpc_wsdl <- paste(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"',
      '  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
      '  xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
      '  xmlns:tns="urn:rpc108"',
      '  targetNamespace="urn:rpc108">',
      "  <wsdl:types>",
      '    <xsd:schema targetNamespace="urn:rpc108"/>',
      "  </wsdl:types>",
      '  <wsdl:message name="EchoIn"><wsdl:part name="x" type="xsd:string"/></wsdl:message>',
      '  <wsdl:message name="EchoOut"><wsdl:part name="y" type="xsd:string"/></wsdl:message>',
      '  <wsdl:portType name="RpcPortType">',
      '    <wsdl:operation name="Echo">',
      '      <wsdl:input message="tns:EchoIn"/><wsdl:output message="tns:EchoOut"/>',
      "    </wsdl:operation>",
      "  </wsdl:portType>",
      '  <wsdl:binding name="RpcBinding" type="tns:RpcPortType">',
      '    <soap:binding style="rpc" transport="http://schemas.xmlsoap.org/soap/http"/>',
      '    <wsdl:operation name="Echo">',
      '      <soap:operation soapAction="urn:rpc108/Echo"/>',
      '      <wsdl:input><soap:body use="encoded" namespace="urn:rpc108"/></wsdl:input>',
      '      <wsdl:output><soap:body use="encoded" namespace="urn:rpc108"/></wsdl:output>',
      "    </wsdl:operation>",
      "  </wsdl:binding>",
      '  <wsdl:service name="RpcService">',
      '    <wsdl:port name="RpcPort" binding="tns:RpcBinding">',
      '      <soap:address location="http://example.org/rpc"/>',
      "    </wsdl:port>",
      "  </wsdl:service>",
      "</wsdl:definitions>"
    ),
    collapse = "\n"
  )
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(rpc_wsdl, wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  called_http <- FALSE
  tx <- function(req) {
    called_http <<- TRUE
    stop("should not reach transport")
  }

  expect_warning(
    svc <- Service$new(wsdl, transport = tx),
    class = "soapr_unsupported_warning"
  )
  expect_gt(length(svc$wsdl$unsupported), 0L)
  svc_print <- paste(utils::capture.output(print(svc)), collapse = "\n")
  expect_match(svc_print, "Unsupported:")

  expect_error(svc$client$Echo(x = "hi"), class = "soap_wsdl_error")
  expect_false(called_http)

  # Static client also aborts before HTTP
  pkg_root <- tempfile("soapr_rpc108_")
  dir.create(pkg_root)
  on.exit(unlink(pkg_root, recursive = TRUE), add = TRUE)
  suppressWarnings(soap_generate(wsdl, package_name = "Rpc108Pkg", path = pkg_root, quiet = TRUE))
  pkgload::load_all(file.path(pkg_root, "Rpc108Pkg"), quiet = TRUE)
  on.exit(pkgload::unload("Rpc108Pkg"), add = TRUE)
  stat_cli <- Rpc108Pkg::new_client(transport = tx)
  expect_error(stat_cli$Echo(x = "hi"), class = "soap_wsdl_error")
  expect_false(called_http)
})

test_that("#109: XPath quoting, multi-port op conflict warning, cache error warning, and base64 property test", {
  # 1. Single-quote names in WSDL + multi-port operation conflict warning
  quoted_wsdl <- paste(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"',
      '  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
      '  xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
      '  xmlns:tns="urn:q109"',
      '  targetNamespace="urn:q109">',
      "  <wsdl:types>",
      '    <xsd:schema targetNamespace="urn:q109">',
      '      <xsd:element name="A"><xsd:complexType><xsd:sequence/></xsd:complexType></xsd:element>',
      '      <xsd:element name="B"><xsd:complexType><xsd:sequence/></xsd:complexType></xsd:element>',
      '      <xsd:element name="R"><xsd:complexType><xsd:sequence/></xsd:complexType></xsd:element>',
      "    </xsd:schema>",
      "  </wsdl:types>",
      '  <wsdl:message name="Msg\'A"><wsdl:part name="parameters" element="tns:A"/></wsdl:message>',
      '  <wsdl:message name="Msg\'B"><wsdl:part name="parameters" element="tns:B"/></wsdl:message>',
      '  <wsdl:message name="Msg\'R"><wsdl:part name="parameters" element="tns:R"/></wsdl:message>',
      '  <wsdl:portType name="PT\'1">',
      '    <wsdl:operation name="DoIt">',
      '      <wsdl:input message="tns:Msg\'A"/><wsdl:output message="tns:Msg\'R"/>',
      "    </wsdl:operation>",
      "  </wsdl:portType>",
      '  <wsdl:portType name="PT\'2">',
      '    <wsdl:operation name="DoIt">',
      '      <wsdl:input message="tns:Msg\'B"/><wsdl:output message="tns:Msg\'R"/>',
      "    </wsdl:operation>",
      "  </wsdl:portType>",
      '  <wsdl:binding name="Bind\'1" type="tns:PT\'1">',
      '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
      '    <wsdl:operation name="DoIt"><soap:operation soapAction="urn:a"/>',
      '      <wsdl:input><soap:body use="literal"/></wsdl:input><wsdl:output><soap:body use="literal"/></wsdl:output>',
      "    </wsdl:operation>",
      "  </wsdl:binding>",
      '  <wsdl:binding name="Bind\'2" type="tns:PT\'2">',
      '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
      '    <wsdl:operation name="DoIt"><soap:operation soapAction="urn:b"/>',
      '      <wsdl:input><soap:body use="literal"/></wsdl:input><wsdl:output><soap:body use="literal"/></wsdl:output>',
      "    </wsdl:operation>",
      "  </wsdl:binding>",
      '  <wsdl:service name="Q109Service">',
      '    <wsdl:port name="P1" binding="tns:Bind\'1"><soap:address location="http://example.org/1"/></wsdl:port>',
      '    <wsdl:port name="P2" binding="tns:Bind\'2"><soap:address location="http://example.org/2"/></wsdl:port>',
      "  </wsdl:service>",
      "</wsdl:definitions>"
    ),
    collapse = "\n"
  )
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(quoted_wsdl, wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  parser <- WSDLParser$new(wsdl)
  ops1 <- parser$get_operations("Bind'1")
  expect_identical(ops1$DoIt$input_element, "A")
  expect_warning(
    all_ops <- soapr:::gen_collect_all_operations(parser),
    regexp = "conflicting definitions across ports"
  )
  expect_identical(all_ops$DoIt$input_element, "A")

  # 2. Cache write failure emits single classed warning without raw file.rename warning
  cache_target <- tempfile("soapr_cache_fail_")
  on.exit(unlink(cache_target), add = TRUE)
  warns <- character(0)
  testthat::with_mocked_bindings(
    file.rename = function(...) {
      warning("simulated rename failure")
      FALSE
    },
    file.copy = function(...) FALSE,
    .package = "base",
    withCallingHandlers(
      soapr:::wsdl_write_cached_bytes(cache_target, charToRaw("<a/>")),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        expect_s3_class(w, "soapr_cache_write_warning")
        invokeRestart("muffleWarning")
      }
    )
  )
  expect_length(warns, 1L)

  # 3. soap_base64_encode/decode round-trip property test against openssl::base64_encode()
  set.seed(109)
  lengths <- c(0L, 1L, 2L, 3L, 4L, 5L, sample(6L:1024L, 25L))
  for (len in lengths) {
    raw_bytes <- as.raw(sample(0L:255L, len, replace = TRUE))
    enc <- soapr:::soap_base64_encode(raw_bytes)
    expect_identical(enc, openssl::base64_encode(raw_bytes))
    expect_identical(soapr:::soap_base64_decode(enc), raw_bytes)
  }
})
