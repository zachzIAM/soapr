build_parity_response <- function(
  url,
  body_text,
  status = 200L,
  headers = list(`content-type` = "text/xml; charset=utf-8")
) {
  httr2::response(
    status_code = as.integer(status),
    url = url,
    headers = headers,
    body = charToRaw(enc2utf8(body_text))
  )
}

write_parity_wsdl <- function(
  path,
  element_form_default = "qualified",
  attribute_form_default = "unqualified"
) {
  wsdl_xml <- sprintf(
    '<?xml version="1.0" encoding="UTF-8"?>
<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"
             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"
             xmlns:tns="http://example.com/parity"
             xmlns:xsd="http://www.w3.org/2001/XMLSchema"
             targetNamespace="http://example.com/parity"
             name="ParityService">
  <types>
    <xsd:schema targetNamespace="http://example.com/parity"
                elementFormDefault="%s"
                attributeFormDefault="%s">
      <xsd:simpleType name="PriorityEnum">
        <xsd:restriction base="xsd:string">
          <xsd:enumeration value="LOW"/>
          <xsd:enumeration value="HIGH"/>
        </xsd:restriction>
      </xsd:simpleType>

      <xsd:element name="ScalarTag" type="xsd:int"/>

      <xsd:complexType name="TagItem">
        <xsd:sequence>
          <xsd:element name="Key" type="xsd:string"/>
          <xsd:element name="Score" type="xsd:double"/>
        </xsd:sequence>
        <xsd:attribute name="active" type="xsd:boolean"/>
      </xsd:complexType>

      <xsd:complexType name="ParityRequest">
        <xsd:sequence>
          <xsd:element name="Id" type="xsd:long"/>
          <xsd:element name="Priority" type="tns:PriorityEnum" minOccurs="1"/>
          <xsd:element name="Enabled" type="xsd:boolean"/>
          <xsd:element name="CreatedDate" type="xsd:date"/>
          <xsd:element name="Tags" type="tns:TagItem" minOccurs="0" maxOccurs="unbounded"/>
          <xsd:element name="Labels" type="xsd:string" minOccurs="0" maxOccurs="unbounded"/>
        </xsd:sequence>
        <xsd:attribute name="version" type="xsd:int" use="required"/>
      </xsd:complexType>

      <xsd:element name="SubmitItem">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="Payload" type="tns:ParityRequest" minOccurs="1"/>
            <xsd:element name="Mode" type="tns:PriorityEnum" minOccurs="0"/>
          </xsd:sequence>
        </xsd:complexType>
      </xsd:element>

      <xsd:element name="SubmitItemResponse">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="Accepted" type="xsd:boolean"/>
            <xsd:element name="SequenceId" type="xsd:long"/>
            <xsd:element name="ProcessedDate" type="xsd:date"/>
            <xsd:element name="ProcessedAt" type="xsd:dateTime"/>
            <xsd:element name="ModeUsed" type="tns:PriorityEnum"/>
            <xsd:element name="TagValue" type="tns:ScalarTag"/>
            <xsd:element name="EchoTags" type="tns:TagItem" minOccurs="0" maxOccurs="unbounded"/>
            <xsd:element name="EchoLabels" type="xsd:string" minOccurs="0" maxOccurs="unbounded"/>
          </xsd:sequence>
          <xsd:attribute name="statusCode" type="xsd:int"/>
          <xsd:attribute name="cached" type="xsd:boolean"/>
        </xsd:complexType>
      </xsd:element>
    </xsd:schema>
  </types>

  <message name="SubmitItemSoapIn">
    <part name="parameters" element="tns:SubmitItem"/>
  </message>
  <message name="SubmitItemSoapOut">
    <part name="parameters" element="tns:SubmitItemResponse"/>
  </message>

  <portType name="ParityPortType">
    <operation name="SubmitItem">
      <input message="tns:SubmitItemSoapIn"/>
      <output message="tns:SubmitItemSoapOut"/>
    </operation>
  </portType>

  <binding name="ParitySoapBinding" type="tns:ParityPortType">
    <soap:binding transport="http://schemas.xmlsoap.org/soap/http" style="document"/>
    <operation name="SubmitItem">
      <soap:operation soapAction="http://example.com/parity/SubmitItem" style="document"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
  </binding>

  <service name="ParityService">
    <port name="ParityPort" binding="tns:ParitySoapBinding">
      <soap:address location="http://example.com/parity/endpoint"/>
    </port>
  </service>
</definitions>',
    element_form_default,
    attribute_form_default
  )
  writeLines(wsdl_xml, path)
}

test_that("dynamic and static clients achieve full request, deserialization, and fault parity", {
  skip_if_not_installed("pkgload")

  configs <- list(
    list(
      pkg = "ParityQualifiedPkg",
      elem_form = "qualified",
      attr_form = "qualified"
    ),
    list(
      pkg = "ParityUnqualifiedPkg",
      elem_form = "unqualified",
      attr_form = "unqualified"
    )
  )

  for (cfg in configs) {
    local({
      tmp_dir <- tempfile("soapr_parity_")
      dir.create(tmp_dir, recursive = TRUE)
      on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

      wsdl_path <- file.path(tmp_dir, "parity.wsdl")
      write_parity_wsdl(wsdl_path, cfg$elem_form, cfg$attr_form)

      pkg_dir <- file.path(tmp_dir, cfg$pkg)
      gen <- Generator$new(WSDLParser$new(wsdl_path))
      gen$generate_package(tmp_dir, cfg$pkg)
      pkgload::load_all(pkg_dir, quiet = TRUE)
      on.exit(try(pkgload::unload(cfg$pkg), silent = TRUE), add = TRUE, after = FALSE)
      ns_env <- asNamespace(cfg$pkg)

      state <- new.env(parent = emptyenv())
      state$dyn_calls <- list()
      state$stat_calls <- list()
      state$next_response <- NULL

      svc <- Service$new(wsdl_path)
      svc$client$transport <- function(req) {
        hdrs <- unclass(req$headers)
        attr(hdrs, "redact") <- NULL
        state$dyn_calls[[length(state$dyn_calls) + 1L]] <- list(
          url = req$url,
          soap_action = unname(hdrs[["SOAPAction"]]),
          body = req$body$data
        )
        state$next_response
      }

      stat_client <- ns_env$new_client(
        transport = function(req) {
          hdrs <- unclass(req$headers)
          attr(hdrs, "redact") <- NULL
          state$stat_calls[[length(state$stat_calls) + 1L]] <- list(
            url = req$url,
            soap_action = unname(hdrs[["SOAPAction"]]),
            body = req$body$data
          )
          state$next_response
        }
      )

      # Custom SOAP Header parity
      auth_header <- xml2::xml_new_root("tns:AuthToken", "xmlns:tns" = "http://example.com/parity")
      xml2::xml_text(auth_header) <- "secret-token"
      svc$client$add_header(auth_header)
      stat_client$add_header(auth_header)

      # Helper to construct matching request inputs cleanly
      make_inputs <- function(factory_create, tag_ctor, req_ctor, n_tags = 2L, n_labels = 2L) {
        tags <- if (n_tags == 0L) {
          list()
        } else {
          lapply(seq_len(n_tags), function(i) {
            tag_ctor(active = (i %% 2L == 1L), Key = paste0("k", i), Score = i * 1.5)
          })
        }
        labels <- if (n_labels == 0L) list() else as.list(paste0("lbl", seq_len(n_labels)))
        req_ctor(
          version = 7L,
          Id = bit64::as.integer64("9007199254740993"),
          Priority = "HIGH",
          Enabled = TRUE,
          CreatedDate = as.Date("2025-03-10"),
          Tags = tags,
          Labels = labels
        )
      }

      dyn_payload <- make_inputs(
        svc$factory$create,
        function(...) svc$factory$create("TagItem", ...),
        function(...) svc$factory$create("ParityRequest", ...)
      )
      stat_payload <- make_inputs(
        NULL,
        function(...) stat_client$types$TagItem(...),
        function(...) stat_client$types$ParityRequest(...)
      )

      # 1. Complex nested request + multi-item unbounded response + all primitive types
      response_multi_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/"',
        ' xmlns:tns="http://example.com/parity">',
        "<soap:Body>",
        '<tns:SubmitItemResponse statusCode="201" cached="true">',
        "<Accepted>1</Accepted>",
        "<SequenceId>9007199254740995</SequenceId>",
        "<ProcessedDate>2025-03-11+02:00</ProcessedDate>",
        "<ProcessedAt>2025-03-11T10:30:00+02:00</ProcessedAt>",
        "<ModeUsed>LOW</ModeUsed>",
        "<TagValue>42</TagValue>",
        '<EchoTags active="true"><Key>a</Key><Score>1.25</Score></EchoTags>',
        '<EchoTags active="false"><Key>b</Key><Score>2.5</Score></EchoTags>',
        "<EchoLabels>alpha</EchoLabels>",
        "<EchoLabels>beta</EchoLabels>",
        "</tns:SubmitItemResponse>",
        "</soap:Body></soap:Envelope>"
      )
      state$next_response <- build_parity_response(
        "http://example.com/parity/endpoint",
        response_multi_xml,
        headers = list(`CONTENT-TYPE` = "application/soap+xml; charset=utf-8")
      )

      dyn_res <- svc$client$SubmitItem(Payload = dyn_payload, Mode = "HIGH")
      stat_res <- stat_client$SubmitItem(Payload = stat_payload, Mode = "HIGH")

      expect_equal(length(state$dyn_calls), 1L)
      expect_equal(length(state$stat_calls), 1L)
      expect_identical(state$dyn_calls[[1]]$url, state$stat_calls[[1]]$url)
      expect_identical(state$dyn_calls[[1]]$soap_action, state$stat_calls[[1]]$soap_action)
      expect_identical(
        as.character(xml2::read_xml(state$dyn_calls[[1]]$body)),
        as.character(xml2::read_xml(state$stat_calls[[1]]$body))
      )

      expect_identical(class(dyn_res), class(stat_res))
      expect_identical(attr(dyn_res, "soap_type"), attr(stat_res, "soap_type"))
      expect_identical(attr(dyn_res, "soap_attrs"), attr(stat_res, "soap_attrs"))
      expect_equal(dyn_res, stat_res)
      expect_identical(svc$client$last_request, stat_client$last_request)
      expect_identical(svc$client$last_response$response, stat_client$last_response$response)
      expect_s3_class(svc$client$last_response$xml, "xml_document")
      expect_s3_class(stat_client$last_response$xml, "xml_document")
      expect_identical(
        as.character(svc$client$last_response$xml),
        as.character(stat_client$last_response$xml)
      )
      expect_true(bit64::is.integer64(stat_res$SequenceId))
      expect_s3_class(stat_res$ProcessedDate, "Date")
      expect_s3_class(stat_res$ProcessedAt, "POSIXct")
      expect_identical(stat_res$TagValue, 42L)
      expect_length(stat_res$EchoTags, 2L)
      expect_length(stat_res$EchoLabels, 2L)

      # 2. Zero and single unbounded occurrences parity + missing optional fields
      dyn_empty_payload <- make_inputs(
        svc$factory$create,
        function(...) svc$factory$create("TagItem", ...),
        function(...) svc$factory$create("ParityRequest", ...),
        n_tags = 0L,
        n_labels = 0L
      )
      stat_empty_payload <- make_inputs(
        NULL,
        function(...) stat_client$types$TagItem(...),
        function(...) stat_client$types$ParityRequest(...),
        n_tags = 0L,
        n_labels = 0L
      )

      response_single_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        "<soap:Body>",
        '<SubmitItemResponse statusCode="200" cached="0">',
        "<Accepted>false</Accepted>",
        "<SequenceId>1</SequenceId>",
        "<ProcessedDate>2025-01-01Z</ProcessedDate>",
        "<ProcessedAt>2025-01-01T00:00:00Z</ProcessedAt>",
        "<ModeUsed>HIGH</ModeUsed>",
        "<TagValue>7</TagValue>",
        '<EchoTags active="0"><Key>only</Key><Score>3.5</Score></EchoTags>',
        "</SubmitItemResponse>",
        "</soap:Body></soap:Envelope>"
      )
      state$next_response <- build_parity_response(
        "http://example.com/parity/endpoint",
        response_single_xml
      )

      dyn_single <- svc$client$SubmitItem(Payload = dyn_empty_payload)
      stat_single <- stat_client$SubmitItem(Payload = stat_empty_payload)
      expect_identical(
        as.character(xml2::read_xml(state$dyn_calls[[2]]$body)),
        as.character(xml2::read_xml(state$stat_calls[[2]]$body))
      )
      expect_equal(dyn_single, stat_single)
      expect_length(stat_single$EchoTags, 1L)
      expect_identical(stat_single$EchoLabels, list())

      # 3. Empty Body -> NULL parity
      state$next_response <- build_parity_response(
        "http://example.com/parity/endpoint",
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/"><soap:Body/></soap:Envelope>'
      )
      expect_null(svc$client$SubmitItem(Payload = dyn_empty_payload))
      expect_null(stat_client$SubmitItem(Payload = stat_empty_payload))

      # 4. Unknown wrapper element fallback -> xml_document parity
      unknown_resp_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        "<soap:Body><UnknownResp><A>1</A></UnknownResp></soap:Body>",
        "</soap:Envelope>"
      )
      state$next_response <- build_parity_response("http://example.com/parity/endpoint", unknown_resp_xml)
      dyn_unk <- svc$client$SubmitItem(Payload = dyn_empty_payload)
      stat_unk <- stat_client$SubmitItem(Payload = stat_empty_payload)
      expect_s3_class(dyn_unk, "xml_document")
      expect_s3_class(stat_unk, "xml_document")

      # 5. SOAP 1.1 & SOAP 1.2 Fault parity (including structured soap_fault condition)
      fault11_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        "<soap:Body><soap:Fault>",
        "<faultcode>soap:Client</faultcode>",
        "<faultstring>Invalid request</faultstring>",
        "<detail>Field version missing</detail>",
        "</soap:Fault></soap:Body></soap:Envelope>"
      )
      state$next_response <- build_parity_response(
        "http://example.com/parity/endpoint",
        fault11_xml,
        status = 500L
      )
      dyn_cond11 <- tryCatch(svc$client$SubmitItem(Payload = dyn_empty_payload), soap_fault = function(e) e)
      stat_cond11 <- tryCatch(stat_client$SubmitItem(Payload = stat_empty_payload), soap_fault = function(e) e)
      expect_s3_class(dyn_cond11, c("soap_fault", "soapr_error", "rlang_error", "error", "condition"))
      expect_s3_class(stat_cond11, c("soap_fault", "soapr_error", "rlang_error", "error", "condition"))
      expect_identical(dyn_cond11$code, "soap:Client")
      expect_identical(dyn_cond11$reason, "Invalid request")
      expect_identical(dyn_cond11$detail, "Field version missing")
      expect_identical(dyn_cond11$soap_version, "1.1")
      expect_null(dyn_cond11$subcode)
      for (fld in c("code", "subcode", "reason", "detail", "soap_version", "message")) {
        expect_identical(dyn_cond11[[fld]], stat_cond11[[fld]])
      }
      expect_match(stat_cond11$message, "SOAP Fault: \\[soap:Client\\] Invalid request")
      expect_match(conditionMessage(stat_cond11), "Detail: Field version missing")

      fault12_xml <- paste0(
        '<env:Envelope xmlns:env="http://www.w3.org/2003/05/soap-envelope">',
        "<env:Body><env:Fault>",
        "<env:Code><env:Value>env:Sender</env:Value>",
        "<env:Subcode><env:Value>tns:InvalidPayload</env:Value></env:Subcode></env:Code>",
        "<env:Reason><env:Text xml:lang=\"en\">Bad payload</env:Text></env:Reason>",
        "<env:Detail>Bad TagItem</env:Detail>",
        "</env:Fault></env:Body></env:Envelope>"
      )
      state$next_response <- build_parity_response(
        "http://example.com/parity/endpoint",
        fault12_xml,
        status = 500L
      )
      dyn_cond12 <- tryCatch(svc$client$SubmitItem(Payload = dyn_empty_payload), soap_fault = function(e) e)
      stat_cond12 <- tryCatch(stat_client$SubmitItem(Payload = stat_empty_payload), soap_fault = function(e) e)
      expect_s3_class(dyn_cond12, c("soap_fault", "soapr_error", "rlang_error", "error", "condition"))
      expect_s3_class(stat_cond12, c("soap_fault", "soapr_error", "rlang_error", "error", "condition"))
      expect_identical(dyn_cond12$code, "env:Sender")
      expect_identical(dyn_cond12$subcode, "tns:InvalidPayload")
      expect_identical(dyn_cond12$reason, "Bad payload")
      expect_identical(dyn_cond12$detail, "Bad TagItem")
      expect_identical(dyn_cond12$soap_version, "1.2")
      for (fld in c("code", "subcode", "reason", "detail", "soap_version", "message")) {
        expect_identical(dyn_cond12[[fld]], stat_cond12[[fld]])
      }
      expect_identical(svc$client$last_request, stat_client$last_request)
      expect_identical(svc$client$last_response$response, stat_client$last_response$response)
      expect_s3_class(svc$client$last_response$xml, "xml_document")
      expect_identical(
        as.character(svc$client$last_response$xml),
        as.character(stat_client$last_response$xml)
      )

      # 5b. clear_headers() parity
      expect_identical(svc$client$clear_headers(), svc$client)
      expect_identical(stat_client$clear_headers(), stat_client)
      expect_length(svc$client$headers, 0L)
      expect_length(stat_client$headers, 0L)
      state$next_response <- build_parity_response("http://example.com/parity/endpoint", response_single_xml)
      svc$client$SubmitItem(Payload = dyn_empty_payload)
      stat_client$SubmitItem(Payload = stat_empty_payload)
      expect_false(grepl("<soap:Header>", svc$client$last_request$body))
      expect_identical(svc$client$last_request, stat_client$last_request)

      # 6. Non-XML HTTP 500 error parity (no stray warning or debug log)
      state$next_response <- build_parity_response(
        "http://example.com/parity/endpoint",
        "<html><body>Server Error</body></html>",
        status = 502L,
        headers = list(`content-type` = "text/html")
      )
      expect_no_warning({
        dyn_http_err <- tryCatch(svc$client$SubmitItem(Payload = dyn_empty_payload), error = function(e) e$message)
        stat_http_err <- tryCatch(stat_client$SubmitItem(Payload = stat_empty_payload), error = function(e) e$message)
        expect_identical(dyn_http_err, stat_http_err)
      })

      # 7. convert_builtin_type list unlisting parity
      expect_identical(
        svc$factory$convert_builtin_type(list("42"), "xsd:int"),
        ns_env$convert_builtin_type(list("42"), "xsd:int")
      )
      expect_identical(
        svc$factory$convert_builtin_type(list("2025-03-10"), "xsd:date"),
        ns_env$convert_builtin_type(list("2025-03-10"), "xsd:date")
      )

      # 8. deserialize_dynamic parity on nested anonymous nodes
      anon_node <- xml2::read_xml(
        '<Wrapper flag="yes"><Item>10</Item><Item>20</Item><Nested><Name>Zed</Name></Nested></Wrapper>'
      )
      dyn_anon <- svc$factory$deserialize_dynamic(anon_node, "UnknownType")
      stat_anon <- ns_env$deserialize_dynamic(anon_node, "UnknownType", ns_env$get_schema(), stat_client$types)
      expect_equal(dyn_anon, stat_anon)

      # 9. httr2 config hook parity (dynamic Service + static new_client)
      cfg_fn <- function(req) {
        req |>
          httr2::req_timeout(9) |>
          httr2::req_headers("X-Client-Mode" = "parity")
      }
      dyn_cfg_req <- NULL
      stat_cfg_req <- NULL
      svc_cfg <- Service$new(
        wsdl_path,
        config = cfg_fn,
        transport = function(req) {
          dyn_cfg_req <<- req
          build_parity_response(req$url, response_single_xml)
        }
      )
      stat_cfg <- ns_env$new_client(
        config = cfg_fn,
        transport = function(req) {
          stat_cfg_req <<- req
          build_parity_response(req$url, response_single_xml)
        }
      )
      svc_cfg$client$SubmitItem(Payload = dyn_empty_payload)
      stat_cfg$SubmitItem(Payload = stat_empty_payload)
      expect_identical(dyn_cfg_req$options$cookiejar, svc_cfg$client$cookie_file)
      expect_identical(stat_cfg_req$options$cookiejar, stat_cfg$cookie_file)
      expect_false(identical(dyn_cfg_req$options$cookiejar, stat_cfg_req$options$cookiejar))
      dyn_opts <- dyn_cfg_req$options
      stat_opts <- stat_cfg_req$options
      dyn_opts[c("cookiejar", "cookiefile")] <- NULL
      stat_opts[c("cookiejar", "cookiefile")] <- NULL
      expect_identical(dyn_opts, stat_opts)
      expect_identical(svc_cfg$client$last_request$headers, stat_cfg$last_request$headers)
      expect_identical(stat_cfg$last_request$headers[["X-Client-Mode"]], "parity")
    })
  }
})

test_that("R/runtime-*.R and inst/templates/runtime/runtime-*.R canonical functions stay in sync", {
  runtime_dir <- system.file("templates", "runtime", package = "soapr")
  expect_true(nzchar(runtime_dir) && dir.exists(runtime_dir))

  expected_modules <- c(
    "runtime-xml.R",
    "runtime-http.R",
    "runtime-faults.R",
    "runtime-types.R",
    "runtime-deserialize.R",
    "runtime-print.R",
    "runtime-invoke.R"
  )
  runtime_files <- sort(list.files(runtime_dir, pattern = "\\.R$", full.names = TRUE))
  expect_setequal(basename(runtime_files), expected_modules)

  runtime_env <- new.env(parent = baseenv())
  for (rt_file in runtime_files) {
    sys.source(rt_file, envir = runtime_env)
  }
  pkg_ns <- asNamespace("soapr")

  fn_names <- ls(runtime_env)
  # Public soapr entrypoints (soap_client, soap_generate) are not static-client runtime helpers.
  ns_soap_fns <- setdiff(
    ls(pkg_ns, pattern = "^(soap_|is_xml_missing$)"),
    c("soap_client", "soap_generate")
  )
  expect_gt(length(fn_names), 10L)
  expect_setequal(fn_names, ns_soap_fns)

  for (fn_name in fn_names) {
    expect_true(
      exists(fn_name, envir = pkg_ns, inherits = FALSE),
      info = sprintf("Missing canonical runtime function '%s' in soapr namespace", fn_name)
    )
    rt_fn <- get(fn_name, envir = runtime_env)
    ns_fn <- get(fn_name, envir = pkg_ns)
    expect_identical(formals(ns_fn), formals(rt_fn), info = fn_name)
    expect_identical(deparse(body(ns_fn)), deparse(body(rt_fn)), info = fn_name)
  }

  # When running from the source checkout, verify 1:1 byte-for-byte parity with R/runtime-*.R
  src_r_dir <- test_path("..", "..", "R")
  if (dir.exists(src_r_dir)) {
    src_runtime_files <- sort(list.files(src_r_dir, pattern = "^runtime-.*\\.R$", full.names = TRUE))
    if (length(src_runtime_files) > 0L) {
      expect_setequal(basename(src_runtime_files), expected_modules)
      for (mod in expected_modules) {
        expect_identical(
          readLines(file.path(src_r_dir, mod), warn = FALSE),
          readLines(file.path(runtime_dir, mod), warn = FALSE),
          info = sprintf("Byte-for-byte parity mismatch for %s", mod)
        )
      }
    }
  }
})

test_that("dynamic and generated clients produce identical bodies for schema-driven serialization", {
  wsdl_xml <- paste(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"',
      '  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
      '  xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
      '  xmlns:tns="urn:ser-parity"',
      '  targetNamespace="urn:ser-parity">',
      "  <wsdl:types>",
      '    <xsd:schema targetNamespace="urn:ser-parity" elementFormDefault="qualified">',
      '      <xsd:complexType name="Line">',
      "        <xsd:sequence>",
      '          <xsd:element name="Sku" type="xsd:string"/>',
      '          <xsd:element name="Qty" type="xsd:int"/>',
      "        </xsd:sequence>",
      "      </xsd:complexType>",
      '      <xsd:element name="Ping">',
      "        <xsd:complexType>",
      "          <xsd:sequence>",
      '            <xsd:element name="A" type="xsd:string"/>',
      '            <xsd:element name="Amount" type="xsd:int"/>',
      '            <xsd:element name="Ids" type="xsd:int" minOccurs="0" maxOccurs="unbounded"/>',
      '            <xsd:element name="Opt" type="xsd:string" minOccurs="0"/>',
      '            <xsd:element name="L" type="tns:Line" minOccurs="0"/>',
      "          </xsd:sequence>",
      "        </xsd:complexType>",
      "      </xsd:element>",
      '      <xsd:element name="PingResponse">',
      "        <xsd:complexType>",
      "          <xsd:sequence>",
      '            <xsd:element name="Ok" type="xsd:boolean"/>',
      "          </xsd:sequence>",
      "        </xsd:complexType>",
      "      </xsd:element>",
      "    </xsd:schema>",
      "  </wsdl:types>",
      '  <wsdl:message name="PingIn"><part name="parameters" element="tns:Ping"/></wsdl:message>',
      '  <wsdl:message name="PingOut"><part name="parameters" element="tns:PingResponse"/></wsdl:message>',
      '  <wsdl:portType name="SerParityPortType">',
      '    <wsdl:operation name="Ping">',
      '      <wsdl:input message="tns:PingIn"/>',
      '      <wsdl:output message="tns:PingOut"/>',
      "    </wsdl:operation>",
      "  </wsdl:portType>",
      '  <wsdl:binding name="SerParityBinding" type="tns:SerParityPortType">',
      '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
      '    <wsdl:operation name="Ping">',
      '      <soap:operation soapAction="urn:ser-parity/Ping" style="document"/>',
      '      <wsdl:input><soap:body use="literal"/></wsdl:input>',
      '      <wsdl:output><soap:body use="literal"/></wsdl:output>',
      "    </wsdl:operation>",
      "  </wsdl:binding>",
      '  <wsdl:service name="SerParityService">',
      '    <wsdl:port name="SerParityPort" binding="tns:SerParityBinding">',
      '      <soap:address location="http://example.org/ser-parity"/>',
      "    </wsdl:port>",
      "  </wsdl:service>",
      "</wsdl:definitions>"
    ),
    collapse = "\n"
  )

  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(wsdl_xml, wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  pkg_root <- tempfile("soapr_ser_parity_")
  dir.create(pkg_root)
  on.exit(unlink(pkg_root, recursive = TRUE), add = TRUE)
  pkg_dir <- file.path(pkg_root, "SerParityPkg")
  soap_generate(wsdl, package_name = "SerParityPkg", path = pkg_root, quiet = TRUE)
  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(pkgload::unload("SerParityPkg"), add = TRUE)

  tx <- function(req) {
    resp <- paste0(
      '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
      '<soap:Body><PingResponse xmlns="urn:ser-parity"><Ok>true</Ok></PingResponse></soap:Body>',
      "</soap:Envelope>"
    )
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(resp)
    )
  }

  dyn_svc <- soap_client(wsdl, transport = tx)
  stat_cli <- SerParityPkg::new_client(transport = tx)

  stat_line <- SerParityPkg::TypeFactory$new()$Line(Sku = "x", Qty = 3)
  stat_line$Sku <- NULL
  stat_line$Sku <- "x"

  dyn_svc$client$Ping(
    L = list(Qty = 3, Sku = "x"),
    Opt = character(0),
    Ids = c(1, 2, 3),
    Amount = 100000,
    A = "a"
  )
  stat_cli$Ping(
    A = "a",
    Amount = 100000,
    Ids = c(1, 2, 3),
    Opt = character(0),
    L = stat_line
  )

  expect_identical(dyn_svc$client$last_request$body, stat_cli$last_request$body)

  # #105: per-request header provider parity
  call_idx <- 0L
  provider <- function(op_name) {
    call_idx <<- call_idx + 1L
    xml2::read_xml(sprintf('<tns:Trace xmlns:tns="urn:ser-parity">%s-%d</tns:Trace>', op_name, call_idx))
  }
  dyn_svc$client$add_header(provider)
  stat_cli$add_header(provider)
  dyn_svc$client$Ping(A = "a", Amount = 1L)
  stat_cli$Ping(A = "a", Amount = 1L)
  expect_true(grepl("<tns:Trace[^>]*>Ping-1</tns:Trace>", dyn_svc$client$last_request$body))
  expect_true(grepl("<tns:Trace[^>]*>Ping-2</tns:Trace>", stat_cli$last_request$body))
})
