make_invoke_test_wsdl <- function(soap_action = "urn:inv/Ping") {
  paste(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"',
      '  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
      '  xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
      '  xmlns:tns="urn:inv"',
      '  targetNamespace="urn:inv">',
      "  <wsdl:types>",
      '    <xsd:schema targetNamespace="urn:inv" elementFormDefault="qualified">',
      '      <xsd:complexType name="ReplyType">',
      "        <xsd:sequence>",
      '          <xsd:element name="Fault" type="xsd:string"/>',
      "        </xsd:sequence>",
      "      </xsd:complexType>",
      '      <xsd:element name="Ping">',
      "        <xsd:complexType>",
      "          <xsd:sequence>",
      '            <xsd:element name="Msg" type="xsd:string"/>',
      "          </xsd:sequence>",
      "        </xsd:complexType>",
      "      </xsd:element>",
      '      <xsd:element name="PingResponse">',
      "        <xsd:complexType>",
      "          <xsd:sequence>",
      '            <xsd:element name="Reply" type="tns:ReplyType" minOccurs="0"/>',
      '            <xsd:element name="Text" type="xsd:string" minOccurs="0"/>',
      "          </xsd:sequence>",
      "        </xsd:complexType>",
      "      </xsd:element>",
      "    </xsd:schema>",
      "  </wsdl:types>",
      '  <wsdl:message name="PingIn"><part name="parameters" element="tns:Ping"/></wsdl:message>',
      '  <wsdl:message name="PingOut"><part name="parameters" element="tns:PingResponse"/></wsdl:message>',
      '  <wsdl:portType name="InvPortType">',
      '    <wsdl:operation name="Ping">',
      '      <wsdl:input message="tns:PingIn"/>',
      '      <wsdl:output message="tns:PingOut"/>',
      "    </wsdl:operation>",
      "  </wsdl:portType>",
      '  <wsdl:binding name="InvBinding" type="tns:InvPortType">',
      '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
      '    <wsdl:operation name="Ping">',
      sprintf('      <soap:operation soapAction="%s" style="document"/>', soap_action),
      '      <wsdl:input><soap:body use="literal"/></wsdl:input>',
      '      <wsdl:output><soap:body use="literal"/></wsdl:output>',
      "    </wsdl:operation>",
      "  </wsdl:binding>",
      '  <wsdl:service name="InvService">',
      '    <wsdl:port name="InvPort" binding="tns:InvBinding">',
      '      <soap:address location="http://example.org/inv"/>',
      "    </wsdl:port>",
      "  </wsdl:service>",
      "</wsdl:definitions>"
    ),
    collapse = "\n"
  )
}

test_that("#111: last_request and last_response are recorded on transport errors and SOAP faults", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_invoke_test_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  pkg_root <- tempfile("soapr_inv_")
  dir.create(pkg_root)
  on.exit(unlink(pkg_root, recursive = TRUE), add = TRUE)
  pkg_dir <- file.path(pkg_root, "InvPkg")
  soap_generate(wsdl, package_name = "InvPkg", path = pkg_root, quiet = TRUE)
  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(pkgload::unload("InvPkg"), add = TRUE)

  # Transport error still records last_request and clears last_response
  tx_err <- function(req) stop("network down")
  dyn_err <- soap_client(wsdl, transport = tx_err)
  stat_err <- InvPkg::new_client(transport = tx_err)
  expect_error(dyn_err$client$Ping(Msg = "hi"), "network down")
  expect_error(stat_err$Ping(Msg = "hi"), "network down")
  expect_false(is.null(dyn_err$client$last_request))
  expect_null(dyn_err$client$last_response)
  expect_false(is.null(stat_err$last_request))
  expect_null(stat_err$last_response)

  # SOAP fault records both last_request and last_response
  fault_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body><soap:Fault><faultcode>soap:Server</faultcode>",
    "<faultstring>boom</faultstring><detail><Info>x</Info></detail>",
    "</soap:Fault></soap:Body></soap:Envelope>"
  )
  tx_fault <- function(req) {
    httr2::response(
      status_code = 500L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(fault_xml)
    )
  }
  dyn_flt <- soap_client(wsdl, transport = tx_fault)
  stat_flt <- InvPkg::new_client(transport = tx_fault)
  expect_error(dyn_flt$client$Ping(Msg = "hi"), class = "soap_fault")
  expect_error(stat_flt$Ping(Msg = "hi"), class = "soap_fault")
  expect_false(is.null(dyn_flt$client$last_request))
  expect_false(is.null(dyn_flt$client$last_response$xml))
  expect_false(is.null(stat_flt$last_request))
  expect_false(is.null(stat_flt$last_response$xml))
})

test_that("#104: fault detection only matches Envelope/Body/Fault in SOAP envelope namespaces", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_invoke_test_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  pkg_root <- tempfile("soapr_flt_")
  dir.create(pkg_root)
  on.exit(unlink(pkg_root, recursive = TRUE), add = TRUE)
  pkg_dir <- file.path(pkg_root, "FltPkg")
  soap_generate(wsdl, package_name = "FltPkg", path = pkg_root, quiet = TRUE)
  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(pkgload::unload("FltPkg"), add = TRUE)

  # Business element named Fault inside Reply is NOT a SOAP fault
  biz_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><PingResponse xmlns="urn:inv">',
    "<Reply><Fault>none</Fault></Reply>",
    "</PingResponse></soap:Body></soap:Envelope>"
  )
  tx_biz <- function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(biz_xml)
    )
  }
  dyn_svc <- soap_client(wsdl, transport = tx_biz)
  stat_cli <- FltPkg::new_client(transport = tx_biz)
  expect_identical(dyn_svc$client$Ping(Msg = "x")$Reply$Fault, "none")
  expect_identical(stat_cli$Ping(Msg = "x")$Reply$Fault, "none")

  # Fault directly under Body in a non-envelope namespace is NOT a SOAP fault
  non_env_fault <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><Fault xmlns="urn:custom">ok</Fault></soap:Body></soap:Envelope>'
  )
  resp_non_env <- httr2::response(
    status_code = 200L,
    url = "http://example.org/inv",
    headers = list(`Content-Type` = "text/xml; charset=utf-8"),
    body = charToRaw(non_env_fault)
  )
  expect_null(soapr:::soap_handle_fault(resp_non_env))

  # Default-namespaced SOAP 1.2 Fault IS raised and includes detail_xml
  s12_fault <- paste0(
    '<Envelope xmlns="http://www.w3.org/2003/05/soap-envelope">',
    "<Body><Fault>",
    "<Code><Value>Sender</Value><Subcode><Value>BadArg</Value></Subcode></Code>",
    '<Reason><Text xml:lang="en">Invalid input</Text></Reason>',
    "<Detail><ErrCode>42</ErrCode></Detail>",
    "</Fault></Body></Envelope>"
  )
  resp_s12 <- httr2::response(
    status_code = 500L,
    url = "http://example.org/inv",
    headers = list(`Content-Type` = "application/soap+xml"),
    body = charToRaw(s12_fault)
  )
  err <- tryCatch(soapr:::soap_handle_fault(resp_s12), error = function(e) e)
  expect_s3_class(err, "soap_fault")
  expect_identical(err$code, "Sender")
  expect_identical(err$subcode, "BadArg")
  expect_identical(err$reason, "Invalid input")
  expect_s3_class(err$detail_xml, "xml_node")
})

test_that("#105: wsse_provider generates fresh Nonce, Created, and Expires per request", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_invoke_test_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  bodies <- character(0)
  tx <- function(req) {
    bodies <<- c(bodies, as.character(req$body$data))
    resp <- paste0(
      '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
      '<soap:Body><PingResponse xmlns="urn:inv"><Text>ok</Text></PingResponse></soap:Body>',
      "</soap:Envelope>"
    )
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(resp)
    )
  }

  svc <- soap_client(wsdl, transport = tx)
  expect_error(svc$client$add_header("not-a-node"), class = "soapr_error")

  svc$client$add_header(wsse_provider(
    username = "u",
    password = "p",
    password_type = "PasswordDigest",
    include_timestamp = TRUE,
    ttl = 300
  ))
  svc$client$Ping(Msg = "1")
  Sys.sleep(0.02)
  svc$client$Ping(Msg = "2")

  expect_length(bodies, 2L)
  d1 <- xml2::read_xml(bodies[[1L]])
  d2 <- xml2::read_xml(bodies[[2L]])
  n1 <- xml2::xml_text(xml2::xml_find_first(d1, ".//*[local-name()='Nonce']"))
  n2 <- xml2::xml_text(xml2::xml_find_first(d2, ".//*[local-name()='Nonce']"))
  expect_false(identical(n1, n2))
  expect_false(is.na(xml2::xml_text(xml2::xml_find_first(d1, ".//*[local-name()='Expires']"))))
})

test_that("#118: SOAPAction is quoted in SOAP 1.1 and XML encoding is auto-detected", {
  # Quoted SOAPAction checks (non-empty, empty, already-quoted)
  r1 <- soapr:::soap_build_request(
    "http://example.org",
    action = "urn:MyAction",
    soap_version = "1.1",
    body_xml = "<a/>"
  )
  expect_identical(r1$headers[["SOAPAction"]], '"urn:MyAction"')

  r2 <- soapr:::soap_build_request("http://example.org", action = "", soap_version = "1.1", body_xml = "<a/>")
  expect_identical(r2$headers[["SOAPAction"]], '""')

  r3 <- soapr:::soap_build_request(
    "http://example.org",
    action = '"urn:AlreadyQuoted"',
    soap_version = "1.1",
    body_xml = "<a/>"
  )
  expect_identical(r3$headers[["SOAPAction"]], '"urn:AlreadyQuoted"')

  # Encoding auto-detection: ISO-8859-1, UTF-8 with BOM, UTF-16LE
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_invoke_test_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  iso_str <- paste0(
    '<?xml version="1.0" encoding="ISO-8859-1"?>',
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><PingResponse xmlns="urn:inv"><Text>caf\xe9</Text></PingResponse></soap:Body>',
    "</soap:Envelope>"
  )
  iso_raw <- charToRaw(iso_str)
  # Replace literal \xe9? No, iconv from UTF-8 ensures exact ISO-8859-1 bytes
  iso_utf8 <- paste0(
    '<?xml version="1.0" encoding="ISO-8859-1"?>',
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><PingResponse xmlns="urn:inv"><Text>caf\u00e9</Text></PingResponse></soap:Body>',
    "</soap:Envelope>"
  )
  iso_raw <- iconv(iso_utf8, from = "UTF-8", to = "ISO-8859-1", toRaw = TRUE)[[1L]]

  svc_iso <- soap_client(wsdl, transport = function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=ISO-8859-1"),
      body = iso_raw
    )
  })
  expect_identical(svc_iso$client$Ping(Msg = "hi")$Text, "caf\u00e9")

  # UTF-8 with BOM
  utf8_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><PingResponse xmlns="urn:inv"><Text>na\u00efve</Text></PingResponse></soap:Body>',
    "</soap:Envelope>"
  )
  bom_raw <- c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(enc2utf8(utf8_xml)))
  svc_bom <- soap_client(wsdl, transport = function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = bom_raw
    )
  })
  expect_identical(svc_bom$client$Ping(Msg = "hi")$Text, "na\u00efve")

  # UTF-16LE with BOM
  utf16_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-16"?>',
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><PingResponse xmlns="urn:inv"><Text>r\u00e9sum\u00e9</Text></PingResponse></soap:Body>',
    "</soap:Envelope>"
  )
  utf16_raw <- c(as.raw(c(0xff, 0xfe)), iconv(utf16_xml, from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1L]])
  svc_u16 <- soap_client(wsdl, transport = function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml"),
      body = utf16_raw
    )
  })
  expect_identical(svc_u16$client$Ping(Msg = "hi")$Text, "r\u00e9sum\u00e9")
})
