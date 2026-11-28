test_that("Client sends requests and parses responses correctly", {
  wsdl_path <- testthat::test_path("testdata/valid_wsdls/BDTInteractive.xml")
  wsdl <- WSDLParser$new(wsdl_path)
  factory <- Factory$new(wsdl)

  # Mock Transport
  mock_transport <- function(url, handle, body, ...) {
    # Verify URL
    expect_match(url, "https://www.barraone.com:443/bdti/BDTInteractive")

    # Verify Body (Request XML)
    doc <- xml2::read_xml(body)
    ns <- xml2::xml_ns(doc)

    # Check Envelope
    expect_equal(xml2::xml_name(xml2::xml_root(doc)), "Envelope")

    # Check Body
    body_node <- xml2::xml_find_first(doc, ".//soap:Body", ns)
    expect_false(inherits(body_node, "xml_missing"))

    # Check Operation
    op_node <- xml2::xml_children(body_node)[[1]]
    expect_equal(xml2::xml_name(op_node), "Login")
    expect_equal(
      xml2::xml_attr(op_node, "xmlns"),
      "http://barra.com/cp/bdti"
    )

    # Check Arguments
    # Use local-name() to avoid namespace issues in test
    user_node <- xml2::xml_find_first(op_node, "./*[local-name()='User']")
    expect_false(inherits(user_node, "xml_missing"))
    expect_equal(xml2::xml_text(user_node), "testuser")

    # Return Mock Response
    # LoginResponse is empty in WSDL, so we return empty body
    response_xml <- paste0(
      '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/" ',
      'xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" ',
      'xmlns:xsd="http://www.w3.org/2001/XMLSchema">',
      "<soap:Body>",
      '<LoginResponse xmlns="http://barra.com/cp/bdti" />',
      "</soap:Body>",
      "</soap:Envelope>"
    )

    # Mock httr response object
    structure(
      list(
        url = url,
        status_code = 200,
        headers = list(`Content-Type` = "text/xml; charset=utf-8"),
        content = charToRaw(response_xml)
      ),
      class = "response"
    )
  }

  # Initialize Client with mock transport
  # We need to manually pick the port def as Service does
  services <- wsdl$get_services()
  port_def <- services[[1]]$ports[[1]]

  client <- Client$new(wsdl, port_def, factory, transport = mock_transport)

  # Call Operation
  result <- client$Login(
    User = "testuser",
    Password = "password",
    Client = "client"
  )

  # Verify Result
  expect_s3_class(result, "soap_object")
  expect_equal(attr(result, "soap_type"), "LoginResponse")
  # LoginResponse is empty, so result should be empty list (but with attributes)
  expect_length(result, 0)
})

test_that("Client handles SOAP Faults correctly", {
  wsdl_path <- testthat::test_path("testdata/valid_wsdls/BDTInteractive.xml")
  wsdl <- WSDLParser$new(wsdl_path)
  factory <- Factory$new(wsdl)
  services <- wsdl$get_services()
  port_def <- services[[1]]$ports[[1]]

  mock_fault_transport <- function(url, handle, body, ...) {
    response_xml <- '
    <soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">
      <soap:Body>
        <soap:Fault>
          <faultcode>soap:Server</faultcode>
          <faultstring>Invalid credentials</faultstring>
        </soap:Fault>
      </soap:Body>
    </soap:Envelope>
    '

    structure(
      list(
        url = url,
        status_code = 500,
        headers = list(`Content-Type` = "text/xml; charset=utf-8"),
        content = charToRaw(response_xml)
      ),
      class = "response"
    )
  }

  client <- Client$new(
    wsdl,
    port_def,
    factory,
    transport = mock_fault_transport
  )

  expect_error(
    client$Login(User = "bad", Password = "bad", Client = "bad"),
    "SOAP Fault: \\[soap:Server\\] Invalid credentials"
  )
})

test_that("Client$call_operation() does not call wsdl$get_type_definitions()", {
  wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<wsdl:definitions xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:tns="http://example.org/test" ',
    'xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'targetNamespace="http://example.org/test">',
    "<wsdl:types>",
    '<xsd:schema targetNamespace="http://example.org/test" elementFormDefault="qualified">',
    '<xsd:simpleType name="ModeEnum">',
    '<xsd:restriction base="xsd:string">',
    '<xsd:enumeration value="FAST"/>',
    '<xsd:enumeration value="SAFE"/>',
    "</xsd:restriction>",
    "</xsd:simpleType>",
    '<xsd:element name="RunTask">',
    "<xsd:complexType><xsd:sequence>",
    '<xsd:element name="TaskId" type="xsd:string"/>',
    '<xsd:element name="Mode" type="tns:ModeEnum"/>',
    "</xsd:sequence></xsd:complexType>",
    "</xsd:element>",
    '<xsd:element name="RunTaskResponse">',
    "<xsd:complexType><xsd:sequence>",
    '<xsd:element name="Status" type="xsd:string"/>',
    "</xsd:sequence></xsd:complexType>",
    "</xsd:element>",
    "</xsd:schema>",
    "</wsdl:types>",
    '<wsdl:message name="RunTaskIn"><wsdl:part name="parameters" element="tns:RunTask"/></wsdl:message>',
    '<wsdl:message name="RunTaskOut"><wsdl:part name="parameters" element="tns:RunTaskResponse"/></wsdl:message>',
    '<wsdl:portType name="TestPortType">',
    '<wsdl:operation name="RunTask">',
    '<wsdl:input message="tns:RunTaskIn"/>',
    '<wsdl:output message="tns:RunTaskOut"/>',
    "</wsdl:operation>",
    "</wsdl:portType>",
    '<wsdl:binding name="TestBinding" type="tns:TestPortType">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<wsdl:operation name="RunTask">',
    '<soap:operation soapAction="http://example.org/test/RunTask" style="document"/>',
    '<wsdl:input><soap:body use="literal"/></wsdl:input>',
    '<wsdl:output><soap:body use="literal"/></wsdl:output>',
    "</wsdl:operation>",
    "</wsdl:binding>",
    '<wsdl:service name="TestService">',
    '<wsdl:port name="TestPort" binding="tns:TestBinding">',
    '<soap:address location="http://example.org/test"/>',
    "</wsdl:port>",
    "</wsdl:service>",
    "</wsdl:definitions>"
  )
  wsdl_file <- tempfile(fileext = ".wsdl")
  writeLines(wsdl_xml, wsdl_file)
  on.exit(unlink(wsdl_file), add = TRUE)

  SpyWSDLParser <- R6::R6Class(
    "SpyWSDLParser",
    inherit = WSDLParser,
    public = list(
      get_type_defs_calls = 0L,
      get_type_definitions = function() {
        self$get_type_defs_calls <- self$get_type_defs_calls + 1L
        super$get_type_definitions()
      }
    )
  )

  wsdl <- SpyWSDLParser$new(wsdl_file)
  factory <- Factory$new(wsdl)
  expect_equal(wsdl$get_type_defs_calls, 1L)

  mock_transport <- function(url, handle, body, ...) {
    response_xml <- paste0(
      '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
      "<soap:Body>",
      '<RunTaskResponse xmlns="http://example.org/test"><Status>OK</Status></RunTaskResponse>',
      "</soap:Body>",
      "</soap:Envelope>"
    )
    structure(
      list(
        url = url,
        status_code = 200,
        headers = list(`Content-Type` = "text/xml; charset=utf-8"),
        content = charToRaw(response_xml)
      ),
      class = "response"
    )
  }

  port_def <- wsdl$get_services()[[1]]$ports[[1]]
  client <- Client$new(wsdl, port_def, factory, transport = mock_transport)

  wsdl$get_type_defs_calls <- 0L
  result <- client$RunTask(TaskId = "T-1", Mode = "FAST")
  expect_equal(result$Status, "OK")
  expect_equal(wsdl$get_type_defs_calls, 0L)

  expect_error(
    client$RunTask(TaskId = "T-1", Mode = "INVALID"),
    "Invalid value 'INVALID' for argument 'Mode'"
  )
  expect_equal(wsdl$get_type_defs_calls, 0L)
})

test_that("Client records last_request/last_response and clear_headers() resets headers", {
  wsdl_path <- testthat::test_path("testdata/valid_wsdls/BDTInteractive.xml")
  wsdl <- WSDLParser$new(wsdl_path)
  factory <- Factory$new(wsdl)
  port_def <- wsdl$get_services()[[1]]$ports[[1]]

  state <- new.env(parent = emptyenv())
  state$mode <- "ok"

  mock_transport <- function(url, handle, body, ...) {
    if (identical(state$mode, "error")) {
      stop("Transport failure")
    }
    resp_xml <- if (identical(state$mode, "fault")) {
      paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        "<soap:Body><soap:Fault>",
        "<faultcode>soap:Server</faultcode>",
        "<faultstring>Invalid credentials</faultstring>",
        "</soap:Fault></soap:Body></soap:Envelope>"
      )
    } else {
      paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><LoginResponse xmlns="http://barra.com/cp/bdti" /></soap:Body>',
        "</soap:Envelope>"
      )
    }
    structure(
      list(
        url = url,
        status_code = if (identical(state$mode, "fault")) 500L else 200L,
        headers = list(`Content-Type` = "text/xml; charset=utf-8"),
        content = charToRaw(resp_xml)
      ),
      class = "response"
    )
  }

  client <- Client$new(wsdl, port_def, factory, transport = mock_transport)
  expect_null(client$last_request)
  expect_null(client$last_response)

  hdr <- xml2::xml_new_root("tns:AuthToken", "xmlns:tns" = "http://barra.com/cp/bdti")
  xml2::xml_text(hdr) <- "tok-1"
  expect_identical(client$add_header(hdr), client)
  expect_length(client$headers, 1L)

  client$Login(User = "u", Password = "p", Client = "c")
  expect_identical(client$last_request$url, port_def$location)
  expect_identical(client$last_request$soap_version, "1.1")
  expect_identical(client$last_request$headers[["Content-Type"]], "text/xml; charset=utf-8")
  expect_true("SOAPAction" %in% names(client$last_request$headers))
  expect_match(client$last_request$body, "<soap:Header>.*AuthToken.*tok-1.*</soap:Header>")
  expect_s3_class(client$last_response$response, "response")
  expect_s3_class(client$last_response$xml, "xml_document")

  expect_identical(client$clear_headers(), client)
  expect_length(client$headers, 0L)

  state$mode <- "fault"
  expect_error(
    client$Login(User = "bad", Password = "bad", Client = "c"),
    class = "soap_fault"
  )
  expect_false(grepl("<soap:Header>", client$last_request$body))
  expect_s3_class(client$last_response$response, "response")
  expect_equal(client$last_response$response$status_code, 500L)
  expect_s3_class(client$last_response$xml, "xml_document")
  expect_false(inherits(xml2::xml_find_first(client$last_response$xml, ".//*[local-name()='Fault']"), "xml_missing"))

  state$mode <- "error"
  expect_error(client$Login(User = "u2", Password = "p2", Client = "c2"), "Transport failure")
  expect_match(client$last_request$body, "<User>u2</User>")
  expect_null(client$last_response)
})
