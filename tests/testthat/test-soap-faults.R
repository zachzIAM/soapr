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
  mock_transport_fault11 <- function(url, handle, body, ...) {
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

    structure(
      list(
        url = url,
        status_code = 500,
        headers = list(`Content-Type` = "text/xml"),
        content = charToRaw(response_xml)
      ),
      class = "response"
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
  mock_transport_fault12 <- function(url, handle, body, ...) {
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

    structure(
      list(
        url = url,
        status_code = 500,
        headers = list(`Content-Type` = "application/soap+xml"),
        content = charToRaw(response_xml)
      ),
      class = "response"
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
    structure(
      list(
        url = "http://example.com/service",
        status_code = 500L,
        headers = list(`Content-Type` = ct),
        content = charToRaw(xml)
      ),
      class = "response"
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
    transport = function(url, handle, body, ...) make_resp(fault11_xml)
  )
  cond11 <- tryCatch(client11$TestOperation(), soap_fault = function(e) e)
  expect_s3_class(cond11, c("soap_fault", "error", "condition"))
  expect_identical(cond11$code, "soap:Client")
  expect_null(cond11$subcode)
  expect_identical(cond11$reason, "Invalid parameters")
  expect_identical(cond11$detail, "Parameter X is missing")
  expect_identical(cond11$soap_version, "1.1")
  expect_identical(
    cond11$message,
    "SOAP Fault: [soap:Client] Invalid parameters\nDetail: Parameter X is missing"
  )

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
    transport = function(url, handle, body, ...) make_resp(fault11_nodetail_xml)
  )
  cond11_nd <- tryCatch(client11_nd$TestOperation(), soap_fault = function(e) e)
  expect_s3_class(cond11_nd, "soap_fault")
  expect_identical(cond11_nd$code, "soap:Server")
  expect_null(cond11_nd$detail)
  expect_identical(cond11_nd$soap_version, "1.1")
  expect_identical(cond11_nd$message, "SOAP Fault: [soap:Server] Internal failure")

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
    transport = function(url, handle, body, ...) make_resp(fault12_xml, ct = "application/soap+xml")
  )
  cond12 <- tryCatch(client12$TestOperation(), soap_fault = function(e) e)
  expect_s3_class(cond12, c("soap_fault", "error", "condition"))
  expect_identical(cond12$code, "env:Sender")
  expect_identical(cond12$subcode, "rpc:BadArguments")
  expect_identical(cond12$reason, "Sender Timeout")
  expect_identical(cond12$detail, "1000")
  expect_identical(cond12$soap_version, "1.2")
  expect_identical(cond12$message, "SOAP Fault: [env:Sender] Sender Timeout\nDetail: 1000")
})
