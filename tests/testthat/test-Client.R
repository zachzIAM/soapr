test_that("Client sends requests and parses responses correctly", {
  wsdl_path <- testthat::test_path("testdata/valid_wsdls/BDTInteractive.xml")
  wsdl <- WSDLParser$new(wsdl_path)
  factory <- Factory$new(wsdl)

  # Mock Transport
  mock_transport <- function(req) {
    url <- req$url
    body <- req$body$data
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

    # Mock httr2 response object
    httr2::response(
      status_code = 200L,
      url = url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(response_xml)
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

  mock_fault_transport <- function(req) {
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

    httr2::response(
      status_code = 500L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(response_xml)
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

  mock_transport <- function(req) {
    response_xml <- paste0(
      '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
      "<soap:Body>",
      '<RunTaskResponse xmlns="http://example.org/test"><Status>OK</Status></RunTaskResponse>',
      "</soap:Body>",
      "</soap:Envelope>"
    )
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(response_xml)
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

  mock_transport <- function(req) {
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
    httr2::response(
      status_code = if (identical(state$mode, "fault")) 500L else 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(resp_xml)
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
  expect_s3_class(client$last_response$response, "httr2_response")
  expect_s3_class(client$last_response$xml, "xml_document")

  expect_identical(client$clear_headers(), client)
  expect_length(client$headers, 0L)

  state$mode <- "fault"
  expect_error(
    client$Login(User = "bad", Password = "bad", Client = "c"),
    class = "soap_fault"
  )
  expect_false(grepl("<soap:Header>", client$last_request$body))
  expect_s3_class(client$last_response$response, "httr2_response")
  expect_equal(httr2::resp_status(client$last_response$response), 500L)
  expect_s3_class(client$last_response$xml, "xml_document")
  expect_false(inherits(xml2::xml_find_first(client$last_response$xml, ".//*[local-name()='Fault']"), "xml_missing"))

  state$mode <- "error"
  expect_error(client$Login(User = "u2", Password = "p2", Client = "c2"), "Transport failure")
  expect_match(client$last_request$body, "<User>u2</User>")
  expect_null(client$last_response)
})

test_that("Client supports httr2 config hooks (function and list) and with_mocked_responses()", {
  wsdl_path <- testthat::test_path("testdata/valid_wsdls/BDTInteractive.xml")
  wsdl <- WSDLParser$new(wsdl_path)
  factory <- Factory$new(wsdl)
  port_def <- wsdl$get_services()[[1]]$ports[[1]]

  captured_req <- NULL
  mock_transport <- function(req) {
    captured_req <<- req
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><LoginResponse xmlns="http://barra.com/cp/bdti" /></soap:Body>',
        "</soap:Envelope>"
      ))
    )
  }

  # 1. Function-based httr2 request modifier
  client_fn <- Client$new(
    wsdl,
    port_def,
    factory,
    transport = mock_transport,
    config = function(req) {
      req |>
        httr2::req_timeout(12) |>
        httr2::req_headers(`X-Custom-Header` = "custom-val")
    }
  )
  client_fn$Login(User = "u", Password = "p", Client = "c")
  expect_s3_class(captured_req, "httr2_request")
  expect_identical(captured_req$options$timeout_ms, 12000)
  expect_identical(captured_req$headers[["X-Custom-Header"]], "custom-val")
  expect_identical(client_fn$last_request$headers[["X-Custom-Header"]], "custom-val")

  # 2. List-based declarative config
  client_list <- Client$new(
    wsdl,
    port_def,
    factory,
    transport = mock_transport,
    config = list(
      timeout = 8,
      headers = list(`X-Trace-Id` = "abc-123"),
      options = list(ssl_verifypeer = 0L),
      proxy = list(url = "http://proxy.local", port = 8080L),
      retry = list(max_tries = 2L)
    )
  )
  client_list$Login(User = "u", Password = "p", Client = "c")
  expect_identical(captured_req$options$timeout_ms, 8000)
  expect_identical(captured_req$options$ssl_verifypeer, 0L)
  expect_identical(captured_req$options$proxy, "http://proxy.local")
  expect_identical(captured_req$options$proxyport, 8080L)
  expect_identical(captured_req$headers[["X-Trace-Id"]], "abc-123")
  expect_identical(captured_req$policies$retry_max_tries, 2L)

  # 3. Invalid config value or modifier return errors cleanly
  client_bad_type <- Client$new(
    wsdl,
    port_def,
    factory,
    transport = mock_transport,
    config = "invalid-config"
  )
  expect_error(
    client_bad_type$Login(User = "u", Password = "p", Client = "c"),
    "`config` must be `NULL`, a function, or a list",
    class = "soapr_error"
  )

  client_bad_cfg <- Client$new(
    wsdl,
    port_def,
    factory,
    transport = mock_transport,
    config = function(req) "not-a-request"
  )
  expect_error(
    client_bad_cfg$Login(User = "u", Password = "p", Client = "c"),
    "`config` modifier function must return an .*httr2_request.* object",
    class = "soapr_error"
  )

  # 4. httr2::with_mocked_responses() works with default req_perform transport
  client_default <- Client$new(wsdl, port_def, factory)
  httr2::with_mocked_responses(
    function(req) {
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list(`Content-Type` = "text/xml; charset=utf-8"),
        body = charToRaw(paste0(
          '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
          '<soap:Body><LoginResponse xmlns="http://barra.com/cp/bdti" /></soap:Body>',
          "</soap:Envelope>"
        ))
      )
    },
    {
      res <- client_default$Login(User = "u", Password = "p", Client = "c")
      expect_s3_class(res, "soap_object")
      expect_identical(attr(res, "soap_type"), "LoginResponse")
    }
  )
})

test_that("Client coerces plain-list arguments via arg_elem_def$type and rejects unknown arguments", {
  wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<wsdl:definitions xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:tns="http://example.org/coercion" ',
    'xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'targetNamespace="http://example.org/coercion">',
    "<wsdl:types>",
    '<xsd:schema targetNamespace="http://example.org/coercion" elementFormDefault="qualified">',
    '<xsd:complexType name="LineItem">',
    "<xsd:sequence>",
    '<xsd:element name="Sku" type="xsd:string"/>',
    '<xsd:element name="Qty" type="xsd:int"/>',
    "</xsd:sequence>",
    '<xsd:attribute name="promo" type="xsd:boolean"/>',
    "</xsd:complexType>",
    '<xsd:complexType name="OrderPayload">',
    "<xsd:sequence>",
    '<xsd:element name="OrderId" type="xsd:string"/>',
    '<xsd:element name="Items" type="tns:LineItem" minOccurs="0" maxOccurs="unbounded"/>',
    "</xsd:sequence>",
    '<xsd:attribute name="version" type="xsd:int" use="required"/>',
    "</xsd:complexType>",
    '<xsd:element name="CreateOrder">',
    "<xsd:complexType><xsd:sequence>",
    '<xsd:element name="Payload" type="tns:OrderPayload"/>',
    '<xsd:element name="DryRun" type="xsd:boolean" minOccurs="0"/>',
    "</xsd:sequence></xsd:complexType>",
    "</xsd:element>",
    '<xsd:element name="CreateOrderResponse">',
    "<xsd:complexType><xsd:sequence>",
    '<xsd:element name="Ok" type="xsd:boolean"/>',
    "</xsd:sequence></xsd:complexType>",
    "</xsd:element>",
    "</xsd:schema>",
    "</wsdl:types>",
    '<wsdl:message name="CreateOrderIn"><part name="parameters" element="tns:CreateOrder"/></wsdl:message>',
    '<wsdl:message name="CreateOrderOut"><part name="parameters" element="tns:CreateOrderResponse"/></wsdl:message>',
    '<wsdl:portType name="CoercionPortType">',
    '<wsdl:operation name="CreateOrder">',
    '<wsdl:input message="tns:CreateOrderIn"/>',
    '<wsdl:output message="tns:CreateOrderOut"/>',
    "</wsdl:operation>",
    "</wsdl:portType>",
    '<wsdl:binding name="CoercionBinding" type="tns:CoercionPortType">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<wsdl:operation name="CreateOrder">',
    '<soap:operation soapAction="http://example.org/coercion/CreateOrder" style="document"/>',
    '<wsdl:input><soap:body use="literal"/></wsdl:input>',
    '<wsdl:output><soap:body use="literal"/></wsdl:output>',
    "</wsdl:operation>",
    "</wsdl:binding>",
    '<wsdl:service name="CoercionService">',
    '<wsdl:port name="CoercionPort" binding="tns:CoercionBinding">',
    '<soap:address location="http://example.org/coercion"/>',
    "</wsdl:port>",
    "</wsdl:service>",
    "</wsdl:definitions>"
  )
  wsdl_file <- tempfile(fileext = ".wsdl")
  writeLines(wsdl_xml, wsdl_file)
  on.exit(unlink(wsdl_file), add = TRUE)

  captured_body <- NULL
  svc <- soap_client(
    wsdl_file,
    transport = function(req) {
      captured_body <<- req$body$data
      resp_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><CreateOrderResponse xmlns="http://example.org/coercion">',
        "<Ok>true</Ok></CreateOrderResponse></soap:Body></soap:Envelope>"
      )
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list(`Content-Type` = "text/xml; charset=utf-8"),
        body = charToRaw(resp_xml)
      )
    }
  )

  # Plain nested lists coerced via arg_elem_def$type ("OrderPayload") even though arg name is "Payload"
  res <- svc$client$CreateOrder(
    Payload = list(
      version = 2L,
      OrderId = "ORD-99",
      Items = list(
        list(promo = TRUE, Sku = "SKU-1", Qty = 3L),
        list(promo = FALSE, Sku = "SKU-2", Qty = 1L)
      )
    ),
    DryRun = TRUE
  )
  expect_true(res$Ok)

  doc <- xml2::read_xml(captured_body)
  payload_node <- xml2::xml_find_first(doc, ".//*[local-name()='Payload']")
  expect_identical(xml2::xml_attr(payload_node, "version"), "2")
  expect_identical(xml2::xml_text(xml2::xml_find_first(payload_node, "./*[local-name()='OrderId']")), "ORD-99")
  item_nodes <- xml2::xml_find_all(payload_node, "./*[local-name()='Items']")
  expect_length(item_nodes, 2L)
  expect_identical(xml2::xml_attr(item_nodes[[1]], "promo"), "true")
  expect_identical(xml2::xml_text(xml2::xml_find_first(item_nodes[[1]], "./*[local-name()='Sku']")), "SKU-1")

  # Unknown/misspelled argument names fail fast and list valid arguments
  expect_error(
    svc$client$CreateOrder(Paylaod = list(version = 1L)),
    "Unknown argument\\(s\\) 'Paylaod' for operation 'CreateOrder'.*Valid arguments: Payload, DryRun",
    class = "soap_type_error"
  )

  # Unnamed arguments fail fast on complex input wrappers
  expect_error(
    svc$client$CreateOrder(list(version = 1L)),
    "All arguments to 'CreateOrder' must be named.*Valid arguments: Payload, DryRun",
    class = "soap_type_error"
  )
})

test_that("Client enum validation handles NULL optional values and multi-element vectors safely", {
  wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<wsdl:definitions xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:tns="http://example.org/enumguard" ',
    'xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'targetNamespace="http://example.org/enumguard">',
    "<wsdl:types>",
    '<xsd:schema targetNamespace="http://example.org/enumguard" elementFormDefault="qualified">',
    '<xsd:simpleType name="PriorityEnum">',
    '<xsd:restriction base="xsd:string">',
    '<xsd:enumeration value="LOW"/>',
    '<xsd:enumeration value="HIGH"/>',
    "</xsd:restriction>",
    "</xsd:simpleType>",
    '<xsd:element name="CheckEnum">',
    "<xsd:complexType><xsd:sequence>",
    '<xsd:element name="Priority" type="tns:PriorityEnum" minOccurs="0" maxOccurs="unbounded"/>',
    "</xsd:sequence></xsd:complexType>",
    "</xsd:element>",
    '<xsd:element name="CheckEnumResponse">',
    "<xsd:complexType><xsd:sequence>",
    '<xsd:element name="Ok" type="xsd:boolean"/>',
    "</xsd:sequence></xsd:complexType>",
    "</xsd:element>",
    "</xsd:schema>",
    "</wsdl:types>",
    '<wsdl:message name="CheckEnumIn"><part name="parameters" element="tns:CheckEnum"/></wsdl:message>',
    '<wsdl:message name="CheckEnumOut"><part name="parameters" element="tns:CheckEnumResponse"/></wsdl:message>',
    '<wsdl:portType name="EnumGuardPortType">',
    '<wsdl:operation name="CheckEnum">',
    '<wsdl:input message="tns:CheckEnumIn"/>',
    '<wsdl:output message="tns:CheckEnumOut"/>',
    "</wsdl:operation>",
    "</wsdl:portType>",
    '<wsdl:binding name="EnumGuardBinding" type="tns:EnumGuardPortType">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<wsdl:operation name="CheckEnum">',
    '<soap:operation soapAction="http://example.org/enumguard/CheckEnum" style="document"/>',
    '<wsdl:input><soap:body use="literal"/></wsdl:input>',
    '<wsdl:output><soap:body use="literal"/></wsdl:output>',
    "</wsdl:operation>",
    "</wsdl:binding>",
    '<wsdl:service name="EnumGuardService">',
    '<wsdl:port name="EnumGuardPort" binding="tns:EnumGuardBinding">',
    '<soap:address location="http://example.org/enumguard"/>',
    "</wsdl:port>",
    "</wsdl:service>",
    "</wsdl:definitions>"
  )
  wsdl_file <- tempfile(fileext = ".wsdl")
  writeLines(wsdl_xml, wsdl_file)
  on.exit(unlink(wsdl_file), add = TRUE)

  svc <- soap_client(
    wsdl_file,
    transport = function(req) {
      resp_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><CheckEnumResponse xmlns="http://example.org/enumguard">',
        "<Ok>true</Ok></CheckEnumResponse></soap:Body></soap:Envelope>"
      )
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list(`Content-Type` = "text/xml; charset=utf-8"),
        body = charToRaw(resp_xml)
      )
    }
  )

  expect_true(svc$client$CheckEnum(Priority = NULL)$Ok)
  expect_true(svc$client$CheckEnum(Priority = character(0))$Ok)
  expect_true(svc$client$CheckEnum(Priority = list("LOW", "HIGH"))$Ok)
  expect_error(
    svc$client$CheckEnum(Priority = c("LOW", "BAD")),
    "Invalid value 'BAD' for argument 'Priority'"
  )
})
