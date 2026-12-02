test_that("soapr condition hierarchy covers type, wsdl, response, validation, and fault errors", {
  tmp_dir <- tempfile("soapr_cli_err_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # Missing / ambiguous QName lookups carry soap_type_error + soapr_error + fields + hints
  wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'xmlns:tns="urn:orders" xmlns:bill="urn:billing" xmlns:ship="urn:shipping" ',
    'targetNamespace="urn:orders">',
    "<types>",
    '<xsd:schema targetNamespace="urn:billing">',
    '<xsd:complexType name="Header"><xsd:sequence>',
    '<xsd:element name="InvoiceId" type="xsd:string"/></xsd:sequence></xsd:complexType>',
    "</xsd:schema>",
    '<xsd:schema targetNamespace="urn:shipping">',
    '<xsd:complexType name="Header"><xsd:sequence>',
    '<xsd:element name="Carrier" type="xsd:string"/></xsd:sequence></xsd:complexType>',
    "</xsd:schema>",
    '<xsd:schema targetNamespace="urn:orders">',
    '<xsd:simpleType name="Mode"><xsd:restriction base="xsd:string">',
    '<xsd:enumeration value="FAST"/><xsd:enumeration value="SAFE"/>',
    "</xsd:restriction></xsd:simpleType>",
    '<xsd:element name="Submit"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Bill" type="bill:Header"/>',
    '<xsd:element name="Mode" type="tns:Mode"/>',
    "</xsd:sequence></xsd:complexType></xsd:element>",
    '<xsd:element name="SubmitResponse"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Ok" type="xsd:boolean"/></xsd:sequence></xsd:complexType></xsd:element>',
    "</xsd:schema>",
    "</types>",
    '<message name="SubmitIn"><part name="parameters" element="tns:Submit"/></message>',
    '<message name="SubmitOut"><part name="parameters" element="tns:SubmitResponse"/></message>',
    '<portType name="OrdersPT"><operation name="Submit">',
    '<input message="tns:SubmitIn"/><output message="tns:SubmitOut"/></operation></portType>',
    '<binding name="OrdersB" type="tns:OrdersPT">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<operation name="Submit"><soap:operation soapAction="urn:orders/Submit"/>',
    "<input><soap:body use=\"literal\"/></input><output><soap:body use=\"literal\"/></output></operation>",
    "</binding>",
    '<service name="OrdersSvc"><port name="OrdersPort" binding="tns:OrdersB">',
    '<soap:address location="https://example.invalid/orders"/>',
    "</port></service></definitions>"
  )
  wsdl_path <- file.path(tmp_dir, "orders.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  resp_mode <- new.env(parent = emptyenv())
  resp_mode$kind <- "ok"
  tx <- function(req) {
    if (identical(resp_mode$kind, "non_xml")) {
      return(httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "text/plain"),
        body = charToRaw("not xml")
      ))
    }
    if (identical(resp_mode$kind, "bad_xml")) {
      return(httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "text/xml; charset=utf-8"),
        body = charToRaw("<unclosed")
      ))
    }
    if (identical(resp_mode$kind, "fault")) {
      return(httr2::response(
        status_code = 500L,
        url = req$url,
        headers = list("Content-Type" = "text/xml; charset=utf-8"),
        body = charToRaw(paste0(
          '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
          "<soap:Body><soap:Fault><faultcode>soap:Client</faultcode>",
          "<faultstring>Bad order</faultstring></soap:Fault></soap:Body></soap:Envelope>"
        ))
      ))
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><SubmitResponse xmlns="urn:orders"><Ok>true</Ok>',
        "</SubmitResponse></soap:Body></soap:Envelope>"
      ))
    )
  }

  svc <- soap_client(wsdl_path, transport = tx)

  # Ambiguous QName -> soap_type_error + soapr_error + fields + hints + caller attribution
  ambig_err <- tryCatch(svc$factory$create("Header"), error = function(e) e)
  expect_s3_class(ambig_err, c("soap_type_error", "soapr_error", "error", "condition"))
  expect_identical(ambig_err$type_name, "Header")
  expect_setequal(ambig_err$namespaces, c("urn:billing", "urn:shipping"))
  expect_match(conditionMessage(ambig_err), 'ns = "urn:billing"')
  expect_match(conditionMessage(ambig_err), "\\{urn:billing\\}Header")

  # Wrong namespace lookup -> soap_type_error + namespaces field
  miss_ns_err <- tryCatch(svc$describe_type("Header", ns = "urn:missing"), error = function(e) e)
  expect_s3_class(miss_ns_err, c("soap_type_error", "soapr_error"))
  expect_setequal(miss_ns_err$namespaces, c("urn:billing", "urn:shipping"))
  expect_match(deparse(miss_ns_err$call), "describe_type")

  # Client operation argument and enum validation -> soap_type_error
  unk_err <- tryCatch(svc$client$Submit(Bogus = 1), error = function(e) e)
  expect_s3_class(unk_err, c("soap_type_error", "soapr_error"))
  expect_match(deparse(unk_err$call), "Submit")

  enum_err <- tryCatch(svc$client$Submit(Mode = "SLOW"), error = function(e) e)
  expect_s3_class(enum_err, c("soap_type_error", "soapr_error"))
  expect_match(conditionMessage(enum_err), "FAST, SAFE")
  expect_match(deparse(enum_err$call), "Submit")

  # Unescaped braces in invalid enum value should not crash cli glue interpolation
  brace_err <- tryCatch(svc$client$Submit(Mode = "{bad}"), error = function(e) e)
  expect_s3_class(brace_err, c("soap_type_error", "soapr_error"))
  expect_match(conditionMessage(brace_err), "\\{bad\\}")

  # Missing operation / NULL schema edge cases in describe_*
  op_err <- tryCatch(svc$describe_operation("DoesNotExist"), error = function(e) e)
  expect_s3_class(op_err, c("soap_type_error", "soapr_error"))
  expect_error(soapr:::soap_describe_type(NULL, schema = NULL), class = "soap_type_error")
  expect_error(soapr:::soap_describe_operation(NULL, op_def = NULL, schema = NULL), class = "soap_type_error")

  # soap_response_error on non-XML and malformed XML responses
  resp_mode$kind <- "non_xml"
  non_xml_err <- tryCatch(svc$client$Submit(Mode = "FAST"), error = function(e) e)
  expect_s3_class(non_xml_err, c("soap_response_error", "soapr_error"))
  expect_match(conditionMessage(non_xml_err), "text/plain")
  expect_match(deparse(non_xml_err$call), "Submit")

  resp_mode$kind <- "bad_xml"
  bad_xml_err <- tryCatch(svc$client$Submit(Mode = "FAST"), error = function(e) e)
  expect_s3_class(bad_xml_err, c("soap_response_error", "soapr_error"))
  expect_false(is.null(bad_xml_err$parent))

  # soap_fault inherits from soapr_error while staying 100% backward compatible
  resp_mode$kind <- "fault"
  fault_err <- tryCatch(svc$client$Submit(Mode = "FAST"), error = function(e) e)
  expect_s3_class(fault_err, c("soap_fault", "soapr_error", "error", "condition"))
  expect_identical(fault_err$code, "soap:Client")
  expect_identical(fault_err$reason, "Bad order")
  expect_identical(fault_err$soap_version, "1.1")

  # soap_wsdl_error on malformed WSDL and missing bindings/services
  bad_wsdl <- file.path(tmp_dir, "bad.wsdl")
  writeLines("<definitions", bad_wsdl)
  wsdl_parse_err <- tryCatch(WSDLParser$new(bad_wsdl), error = function(e) e)
  expect_s3_class(wsdl_parse_err, c("soap_wsdl_error", "soapr_error"))
  expect_false(is.null(wsdl_parse_err$parent))

  # Base64 & WSSecurity validation errors inherit soapr_error with caller attribution
  expect_error(soapr:::soap_base64_encode(123), class = "soapr_error")
  expect_error(soapr:::soap_base64_decode("abc"), class = "soapr_error")

  wsse <- WSSecurity$new()
  wsse_ts_err <- tryCatch(wsse$timestamp(created = "not-a-timestamp"), error = function(e) e)
  expect_s3_class(wsse_ts_err, "soapr_error")
  expect_false(is.null(wsse_ts_err$call))
  expect_match(paste(deparse(wsse_ts_err$call), collapse = ""), "timestamp")

  wsse_nonce_err <- tryCatch(
    wsse$username_token("u", "p", password_type = "PasswordDigest", nonce = raw(0)),
    error = function(e) e
  )
  expect_s3_class(wsse_nonce_err, "soapr_error")
  expect_false(is.null(wsse_nonce_err$call))
  expect_match(paste(deparse(wsse_nonce_err$call), collapse = ""), "username_token")

  # Static package parity for soap_type_error and soap_response_error
  skip_if_not_installed("pkgload")
  pkg_dir <- file.path(tmp_dir, "pkg")
  dir.create(pkg_dir)
  expect_silent(soap_generate(wsdl_path, pkg_dir, "CliTestPkg", quiet = TRUE))
  pkgload::load_all(file.path(pkg_dir, "CliTestPkg"), quiet = TRUE)
  on.exit(try(pkgload::unload("CliTestPkg"), silent = TRUE), add = TRUE, after = FALSE)
  ns_env <- asNamespace("CliTestPkg")

  sc <- ns_env$new_client(transport = tx)
  resp_mode$kind <- "ok"
  ship_hdr <- sc$types$ship_Header(Carrier = "UPS")
  static_type_err <- tryCatch(sc$Submit(Bill = ship_hdr, Mode = "FAST"), error = function(e) e)
  expect_s3_class(static_type_err, c("soap_type_error", "soapr_error"))

  static_enum_err <- tryCatch(sc$Submit(Mode = "{BOGUS}"), error = function(e) e)
  expect_s3_class(static_enum_err, c("soap_type_error", "soapr_error"))
  expect_match(conditionMessage(static_enum_err), "\\{BOGUS\\}")
  expect_match(conditionMessage(static_enum_err), "FAST, SAFE")

  resp_mode$kind <- "non_xml"
  static_resp_err <- tryCatch(sc$Submit(Mode = "FAST"), error = function(e) e)
  expect_s3_class(static_resp_err, c("soap_response_error", "soapr_error"))

  # SOAP faults with {braces} and caller attribution in dynamic & static clients
  brace_fault_tx <- function(req) {
    httr2::response(
      status_code = 500L,
      url = req$url,
      headers = list("Content-Type" = "application/soap+xml; charset=utf-8"),
      body = charToRaw(paste0(
        '<env:Envelope xmlns:env="http://www.w3.org/2003/05/soap-envelope">',
        "<env:Body><env:Fault>",
        "<env:Code><env:Value>{env:Sender}</env:Value>",
        "<env:Subcode><env:Value>{rpc:Bad}</env:Value></env:Subcode></env:Code>",
        '<env:Reason><env:Text xml:lang="en">Invalid {payload}</env:Text></env:Reason>',
        "<env:Detail>Field {OrderId} missing</env:Detail>",
        "</env:Fault></env:Body></env:Envelope>"
      ))
    )
  }
  svc_bf <- soap_client(wsdl_path, transport = brace_fault_tx)
  dyn_bf <- tryCatch(svc_bf$client$Submit(Mode = "FAST"), error = function(e) e)
  expect_s3_class(dyn_bf, c("soap_fault", "soapr_error", "rlang_error", "error", "condition"))
  expect_match(conditionMessage(dyn_bf), "\\{env:Sender\\}")
  expect_match(conditionMessage(dyn_bf), "\\{payload\\}")
  expect_match(conditionMessage(dyn_bf), "Subcode: \\{rpc:Bad\\}")
  expect_match(conditionMessage(dyn_bf), "Detail: Field \\{OrderId\\} missing")
  expect_match(paste(deparse(dyn_bf$call), collapse = ""), "Submit")

  sc_bf <- ns_env$new_client(transport = brace_fault_tx)
  stat_bf <- tryCatch(sc_bf$Submit(Mode = "FAST"), error = function(e) e)
  expect_s3_class(stat_bf, c("soap_fault", "soapr_error", "rlang_error", "error", "condition"))
  expect_match(conditionMessage(stat_bf), "\\{payload\\}")
  expect_match(conditionMessage(stat_bf), "Detail: Field \\{OrderId\\} missing")
  expect_match(paste(deparse(stat_bf$call), collapse = ""), "Submit")
})

test_that("Runtime verbose logging, WSDL cache logging, and Generator messages use suppressible cli output", {
  tmp_dir <- tempfile("soapr_cli_msg_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'xmlns:tns="urn:ping" targetNamespace="urn:ping">',
    '<types><xsd:schema targetNamespace="urn:ping">',
    '<xsd:element name="Ping"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Msg" type="xsd:string"/></xsd:sequence></xsd:complexType></xsd:element>',
    '<xsd:element name="PingResponse"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Reply" type="xsd:string"/></xsd:sequence></xsd:complexType></xsd:element>',
    "</xsd:schema></types>",
    '<message name="PingIn"><part name="parameters" element="tns:Ping"/></message>',
    '<message name="PingOut"><part name="parameters" element="tns:PingResponse"/></message>',
    '<portType name="PingPT"><operation name="Ping">',
    '<input message="tns:PingIn"/><output message="tns:PingOut"/></operation></portType>',
    '<binding name="PingB" type="tns:PingPT">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<operation name="Ping"><soap:operation soapAction="urn:ping/Ping"/>',
    "<input><soap:body use=\"literal\"/></input><output><soap:body use=\"literal\"/></output></operation>",
    "</binding>",
    '<service name="PingSvc"><port name="PingPort" binding="tns:PingB">',
    '<soap:address location="https://example.invalid/ping"/>',
    "</port></service></definitions>"
  )
  wsdl_path <- file.path(tmp_dir, "ping.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  tx <- function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><PingResponse xmlns="urn:ping"><Reply>pong</Reply>',
        "</PingResponse></soap:Body></soap:Envelope>"
      ))
    )
  }

  # Quiet by default for SOAP calls; suppressible cli_inform when verbose = TRUE
  svc_quiet <- soap_client(wsdl_path, transport = tx)
  expect_silent(res_q <- svc_quiet$client$Ping(Msg = "hi"))
  expect_identical(res_q$Reply, "pong")

  svc_verbose <- soap_client(wsdl_path, transport = tx, verbose = TRUE)
  msgs <- testthat::capture_messages(res_v <- svc_verbose$client$Ping(Msg = "hi"))
  expect_identical(res_v$Reply, "pong")
  combined_msgs <- paste(msgs, collapse = "\n")
  expect_match(combined_msgs, "SOAP 1\\.1 request")
  expect_match(combined_msgs, "Request XML:")
  expect_match(combined_msgs, "SOAP 1\\.1 response")
  expect_match(combined_msgs, "Response XML:")
  expect_silent(suppressMessages(svc_verbose$client$Ping(Msg = "hi")))

  # WSDL cache hit vs fresh fetch logging when verbose = TRUE + cache_dir set
  cache_dir <- file.path(tmp_dir, "cache")
  fetcher <- function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(wsdl_xml)
    )
  }
  fetch_msgs <- testthat::capture_messages(
    WSDLParser$new("https://example.invalid/ping.wsdl", fetcher = fetcher, cache_dir = cache_dir, verbose = TRUE)
  )
  expect_match(paste(fetch_msgs, collapse = "\n"), "Fetched fresh WSDL/schema")

  hit_msgs <- testthat::capture_messages(
    WSDLParser$new("https://example.invalid/ping.wsdl", fetcher = fetcher, cache_dir = cache_dir, verbose = TRUE)
  )
  expect_match(paste(hit_msgs, collapse = "\n"), "WSDL cache hit")
  expect_silent(
    WSDLParser$new("https://example.invalid/ping.wsdl", fetcher = fetcher, cache_dir = cache_dir, verbose = FALSE)
  )

  # Generator messages when quiet = FALSE vs silent when quiet = TRUE / suppressMessages()
  pkg_dir <- file.path(tmp_dir, "gen")
  dir.create(pkg_dir)
  gen <- Generator$new(svc_quiet$wsdl)
  gen_msgs <- testthat::capture_messages(gen$generate_package(pkg_dir, "LoudPkg", quiet = FALSE))
  gen_txt <- paste(gen_msgs, collapse = "\n")
  expect_match(gen_txt, "Generating.*LoudPkg")
  expect_match(gen_txt, "Generated.*LoudPkg")
  expect_silent(suppressMessages(gen$generate_package(pkg_dir, "SuppressedPkg", quiet = FALSE)))
  expect_silent(gen$generate_package(pkg_dir, "QuietPkg", quiet = TRUE))

  # Generated static client verbose = TRUE / FALSE parity
  skip_if_not_installed("pkgload")
  pkgload::load_all(file.path(pkg_dir, "QuietPkg"), quiet = TRUE)
  on.exit(try(pkgload::unload("QuietPkg"), silent = TRUE), add = TRUE, after = FALSE)
  stat_ns <- asNamespace("QuietPkg")

  stat_quiet <- stat_ns$new_client(transport = tx)
  expect_false(stat_quiet$verbose)
  expect_silent(stat_res_q <- stat_quiet$Ping(Msg = "hi"))
  expect_identical(stat_res_q$Reply, "pong")

  stat_verbose <- stat_ns$new_client(transport = tx, verbose = TRUE)
  expect_true(stat_verbose$verbose)
  stat_msgs <- testthat::capture_messages(stat_res_v <- stat_verbose$Ping(Msg = "hi"))
  expect_identical(stat_res_v$Reply, "pong")
  stat_combined <- paste(stat_msgs, collapse = "\n")
  expect_match(stat_combined, "SOAP 1\\.1 request")
  expect_match(stat_combined, "Request XML:")
  expect_match(stat_combined, "SOAP 1\\.1 response")
  expect_match(stat_combined, "Response XML:")
  expect_silent(suppressMessages(stat_verbose$Ping(Msg = "hi")))
  expect_error(stat_ns$new_client(transport = tx, verbose = NA), class = "soapr_error")
  expect_error(Client$new(svc_quiet$wsdl, transport = tx, verbose = NA), class = "soapr_error")
})
