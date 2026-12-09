library(testthat)
library(xml2)

test_that("SOAP Fault Handling", {
  # Mock WSDL (minimal)
  wsdl <- list(
    get_target_namespace = function() "http://example.com/",
    get_operations = function(binding) {
      list(
        list(
          name = "TestOperation",
          input = "TestInput",
          output = "TestOutput",
          soap_action = "http://example.com/TestOperation"
        )
      )
    },
    get_type_definitions = function() list()
  )

  # Mock Port
  port <- list(
    location = "http://example.com/service",
    binding = "TestBinding"
  )

  # Mock Factory
  factory <- list(
    create = function(...) list()
  )

  # Mock Transport for SOAP 1.1 Fault
  mock_transport_fault11 <- function(req) {
    response_xml <- '
    <soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">
      <soap:Body>
        <soap:Fault>
          <faultcode>soap:Client</faultcode>
          <faultstring>Invalid parameters</faultstring>
          <detail>
            <error>Parameter X is missing</error>
          </detail>
        </soap:Fault>
      </soap:Body>
    </soap:Envelope>'

    httr2::response(
      status_code = 500L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml"),
      body = charToRaw(response_xml)
    )
  }

  client <- Client$new(
    wsdl,
    port,
    factory,
    transport = mock_transport_fault11
  )

  # Expect error with fault details
  expect_error(
    client$TestOperation(),
    "SOAP Fault: \\[soap:Client\\] Invalid parameters"
  )

  # Mock Transport for SOAP 1.2 Fault
  mock_transport_fault12 <- function(req) {
    response_xml <- '
    <env:Envelope xmlns:env="http://www.w3.org/2003/05/soap-envelope">
      <env:Body>
        <env:Fault>
          <env:Code>
            <env:Value>env:Sender</env:Value>
          </env:Code>
          <env:Reason>
            <env:Text xml:lang="en">Sender Timeout</env:Text>
          </env:Reason>
          <env:Detail>
            <MaxTime>1000</MaxTime>
          </env:Detail>
        </env:Fault>
      </env:Body>
    </env:Envelope>'

    httr2::response(
      status_code = 500L,
      url = req$url,
      headers = list(`Content-Type` = "application/soap+xml"),
      body = charToRaw(response_xml)
    )
  }

  client12 <- Client$new(
    wsdl,
    port,
    factory,
    transport = mock_transport_fault12
  )

  # Expect error with fault details
  expect_error(
    client12$TestOperation(),
    "SOAP Fault: \\[env:Sender\\] Sender Timeout"
  )
})

test_that("SOAP Faults raise structured soap_fault S3 conditions", {
  wsdl <- list(
    get_target_namespace = function() "http://example.com/",
    get_operations = function(binding) {
      list(
        list(
          name = "TestOperation",
          input = "TestInput",
          output = "TestOutput",
          soap_action = "http://example.com/TestOperation"
        )
      )
    },
    get_type_definitions = function() list()
  )
  port <- list(location = "http://example.com/service", binding = "TestBinding")
  factory <- list(create = function(...) list(), types = list())

  make_resp <- function(xml, ct = "text/xml") {
    httr2::response(
      status_code = 500L,
      url = "http://example.com/service",
      headers = list(`Content-Type` = ct),
      body = charToRaw(xml)
    )
  }

  # SOAP 1.1 fault with detail
  fault11_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body><soap:Fault>",
    "<faultcode>soap:Client</faultcode>",
    "<faultstring>Invalid parameters</faultstring>",
    "<detail><error>Parameter X is missing</error></detail>",
    "</soap:Fault></soap:Body></soap:Envelope>"
  )
  client11 <- Client$new(
    wsdl,
    port,
    factory,
    transport = function(req) make_resp(fault11_xml)
  )
  cond11 <- tryCatch(client11$TestOperation(), soap_fault = function(e) e)
  expect_s3_class(cond11, c("soap_fault", "soapr_error", "rlang_error", "error", "condition"))
  expect_identical(cond11$code, "soap:Client")
  expect_null(cond11$subcode)
  expect_identical(cond11$reason, "Invalid parameters")
  expect_identical(cond11$detail, "Parameter X is missing")
  expect_identical(cond11$soap_version, "1.1")
  expect_identical(unname(cond11$message), "SOAP Fault: [soap:Client] Invalid parameters")
  expect_match(conditionMessage(cond11), "Detail: Parameter X is missing")
  expect_match(conditionMessage(cond11), "SOAP version: 1\\.1")

  # SOAP 1.1 fault without detail
  fault11_nodetail_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body><soap:Fault>",
    "<faultcode>soap:Server</faultcode>",
    "<faultstring>Internal failure</faultstring>",
    "</soap:Fault></soap:Body></soap:Envelope>"
  )
  client11_nd <- Client$new(
    wsdl,
    port,
    factory,
    transport = function(req) make_resp(fault11_nodetail_xml)
  )
  cond11_nd <- tryCatch(client11_nd$TestOperation(), soap_fault = function(e) e)
  expect_s3_class(cond11_nd, c("soap_fault", "soapr_error"))
  expect_identical(cond11_nd$code, "soap:Server")
  expect_null(cond11_nd$detail)
  expect_identical(cond11_nd$soap_version, "1.1")
  expect_identical(unname(cond11_nd$message), "SOAP Fault: [soap:Server] Internal failure")

  # SOAP 1.2 fault with Subcode and localized Reason texts
  fault12_xml <- paste0(
    '<env:Envelope xmlns:env="http://www.w3.org/2003/05/soap-envelope">',
    "<env:Body><env:Fault>",
    "<env:Code>",
    "<env:Value>env:Sender</env:Value>",
    "<env:Subcode><env:Value>rpc:BadArguments</env:Value></env:Subcode>",
    "</env:Code>",
    "<env:Reason>",
    '<env:Text xml:lang="fr">Delai depasse</env:Text>',
    '<env:Text xml:lang="en">Sender Timeout</env:Text>',
    "</env:Reason>",
    "<env:Detail><MaxTime>1000</MaxTime></env:Detail>",
    "</env:Fault></env:Body></env:Envelope>"
  )
  client12 <- Client$new(
    wsdl,
    port,
    factory,
    transport = function(req) make_resp(fault12_xml, ct = "application/soap+xml")
  )
  cond12 <- tryCatch(client12$TestOperation(), soap_fault = function(e) e)
  expect_s3_class(cond12, c("soap_fault", "soapr_error", "rlang_error", "error", "condition"))
  expect_identical(cond12$code, "env:Sender")
  expect_identical(cond12$subcode, "rpc:BadArguments")
  expect_identical(cond12$reason, "Sender Timeout")
  expect_identical(cond12$detail, "1000")
  expect_identical(cond12$soap_version, "1.2")
  expect_identical(unname(cond12$message), "SOAP Fault: [env:Sender] Sender Timeout")
  expect_match(conditionMessage(cond12), "Detail: 1000")
  expect_match(conditionMessage(cond12), "Subcode: rpc:BadArguments")
  expect_match(conditionMessage(cond12), "SOAP version: 1\\.2")
})

test_that("soap_deserialize_response parses raw bytes once per call and handles encodings/BOM", {
  # 1. Whitespace-only & empty bodies return NULL
  ws_resp <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/xml"),
    body = charToRaw("  \n\t \r ")
  )
  expect_null(soap_deserialize_response(ws_resp))

  empty_resp <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/xml"),
    body = raw(0)
  )
  expect_null(soap_deserialize_response(empty_resp))

  # 2. UTF-8 BOM parses cleanly
  bom_raw <- c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(enc2utf8("<root>ok</root>")))
  bom_resp <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/xml; charset=utf-8"),
    body = bom_raw
  )
  bom_doc <- soap_deserialize_response(bom_resp)
  expect_s3_class(bom_doc, "xml_document")
  expect_identical(xml2::xml_text(bom_doc), "ok")

  # 3. UTF-8 non-ASCII content parses cleanly
  utf8_raw <- charToRaw(enc2utf8('<?xml version="1.0" encoding="UTF-8"?><root>caf\u00e9 \u20ac</root>'))
  utf8_resp <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/xml; charset=utf-8"),
    body = utf8_raw
  )
  expect_identical(xml2::xml_text(soap_deserialize_response(utf8_resp)), "caf\u00e9 \u20ac")

  # 4. ISO-8859-1 prolog honors declared encoding via libxml2 auto-detection (#118)
  iso_raw <- c(
    charToRaw('<?xml version="1.0" encoding="ISO-8859-1"?><root>caf'),
    as.raw(0xe9),
    charToRaw("</root>")
  )
  iso_resp <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/xml; charset=ISO-8859-1"),
    body = iso_raw
  )
  expect_identical(xml2::xml_text(soap_deserialize_response(iso_resp)), "caf\u00e9")

  bad_utf8_raw <- c(
    charToRaw('<?xml version="1.0" encoding="UTF-8"?><root>'),
    as.raw(0xff),
    charToRaw("</root>")
  )
  bad_utf8_resp <- httr2::response(
    status_code = 200L,
    headers = list("Content-Type" = "text/xml; charset=UTF-8"),
    body = bad_utf8_raw
  )
  expect_error(soap_deserialize_response(bad_utf8_resp), "Failed to parse HTTP response body as XML\\.")

  # 5. HTTP 200 and HTTP 200/500 fault calls parse response body exactly once in both dynamic and static clients
  skip_if_not_installed("pkgload")
  tmp_dir <- tempfile("soapr_single_parse_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'xmlns:tns="urn:test:single" targetNamespace="urn:test:single">',
    '<types><xsd:schema targetNamespace="urn:test:single">',
    '<xsd:element name="Ping"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Msg" type="xsd:string"/></xsd:sequence></xsd:complexType></xsd:element>',
    '<xsd:element name="PingResponse"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Reply" type="xsd:string"/></xsd:sequence></xsd:complexType></xsd:element>',
    "</xsd:schema></types>",
    '<message name="In"><part name="parameters" element="tns:Ping"/></message>',
    '<message name="Out"><part name="parameters" element="tns:PingResponse"/></message>',
    '<portType name="PT"><operation name="Ping">',
    '<input message="tns:In"/><output message="tns:Out"/></operation></portType>',
    '<binding name="B" type="tns:PT">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<operation name="Ping"><soap:operation soapAction="urn:Ping"/></operation></binding>',
    '<service name="S"><port name="P" binding="tns:B">',
    '<soap:address location="http://example.com/single"/></port></service></definitions>'
  )
  wsdl_path <- file.path(tmp_dir, "single.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  ok_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><PingResponse xmlns="urn:test:single"><Reply>pong</Reply></PingResponse>',
    "</soap:Body></soap:Envelope>"
  )
  fault_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body><soap:Fault><faultcode>soap:Server</faultcode><faultstring>Boom</faultstring>",
    "</soap:Fault></soap:Body></soap:Envelope>"
  )
  resp_cfg <- new.env(parent = emptyenv())
  resp_cfg$status <- 200L
  resp_cfg$body <- ok_xml
  mock_tx <- function(req) {
    httr2::response(
      status_code = resp_cfg$status,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(resp_cfg$body)
    )
  }

  dyn_svc <- soap_client(wsdl_path, transport = mock_tx)
  suppressMessages(Generator$new(WSDLParser$new(wsdl_path))$generate_package(tmp_dir, "singleparse89"))
  pkgload::load_all(file.path(tmp_dir, "singleparse89"), quiet = TRUE)
  on.exit(try(pkgload::unload("singleparse89"), silent = TRUE), add = TRUE, after = FALSE)
  stat_cli <- asNamespace("singleparse89")$new_client(transport = mock_tx)

  ns_xml2 <- asNamespace("xml2")
  parse_counter <- new.env(parent = emptyenv())
  parse_counter$n <- 0L
  inc_p <- local({
    e <- parse_counter
    function() e$n <- e$n + 1L
  })

  trace("read_xml", tracer = bquote(.(inc_p)()), print = FALSE, where = ns_xml2)
  on.exit(try(untrace("read_xml", where = ns_xml2), silent = TRUE), add = TRUE)

  expect_identical(dyn_svc$client$Ping(Msg = "hi")$Reply, "pong")
  expect_equal(parse_counter$n, 1L)

  parse_counter$n <- 0L
  expect_identical(stat_cli$Ping(Msg = "hi")$Reply, "pong")
  expect_equal(parse_counter$n, 1L)

  # HTTP 200 and HTTP 500 SOAP Faults parse once and still throw soap_fault
  parse_counter$n <- 0L
  resp_cfg$status <- 200L
  resp_cfg$body <- fault_xml
  expect_error(dyn_svc$client$Ping(Msg = "hi"), class = "soap_fault")
  expect_equal(parse_counter$n, 1L)

  parse_counter$n <- 0L
  expect_error(stat_cli$Ping(Msg = "hi"), class = "soap_fault")
  expect_equal(parse_counter$n, 1L)

  parse_counter$n <- 0L
  resp_cfg$status <- 500L
  expect_error(dyn_svc$client$Ping(Msg = "hi"), class = "soap_fault")
  expect_equal(parse_counter$n, 1L)

  parse_counter$n <- 0L
  expect_error(stat_cli$Ping(Msg = "hi"), class = "soap_fault")
  expect_equal(parse_counter$n, 1L)
})
