test_that("Service lists services and ports as type-safe character vectors", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  svc <- Service$new(wsdl_path)

  services <- svc$list_services()
  expect_identical(services, c("ServiceA", "ServiceB"))
  expect_true(is.character(services))
  expect_null(names(services))

  ports_a <- svc$list_ports()
  expect_identical(ports_a, "PortA")
  expect_true(is.character(ports_a))
  expect_null(names(ports_a))

  svc_b <- Service$new(wsdl_path, service_name = "ServiceB", port_name = "PortB")
  expect_identical(svc_b$list_ports(), "PortB")

  # Empty services / unmatched service should return character(0), never list()
  svc$wsdl <- list(get_services = function() list())
  expect_identical(svc$list_services(), character(0))
  expect_identical(svc$list_ports(), character(0))

  svc$wsdl <- list(get_services = function() list(list(name = "ServiceA", ports = list())))
  expect_identical(svc$list_ports(), character(0))
})

test_that("Service forwards auth config, transport/wsdl_fetcher, and cache_dir to WSDLParser", {
  wsdl_url <- "https://auth.example.com/calc.wsdl"
  endpoint_url <- "https://auth.example.com/calc.asmx"
  wsdl_xml <- '<?xml version="1.0" encoding="UTF-8"?>
<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"
             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"
             xmlns:tns="http://example.com/calc"
             xmlns:xsd="http://www.w3.org/2001/XMLSchema"
             targetNamespace="http://example.com/calc">
  <types>
    <xsd:schema targetNamespace="http://example.com/calc" elementFormDefault="qualified">
      <xsd:element name="Ping">
        <xsd:complexType>
          <xsd:sequence><xsd:element name="Msg" type="xsd:string"/></xsd:sequence>
        </xsd:complexType>
      </xsd:element>
      <xsd:element name="PingResponse">
        <xsd:complexType>
          <xsd:sequence><xsd:element name="Reply" type="xsd:string"/></xsd:sequence>
        </xsd:complexType>
      </xsd:element>
    </xsd:schema>
  </types>
  <message name="PingIn"><part name="parameters" element="tns:Ping"/></message>
  <message name="PingOut"><part name="parameters" element="tns:PingResponse"/></message>
  <portType name="CalcPortType">
    <operation name="Ping">
      <input message="tns:PingIn"/>
      <output message="tns:PingOut"/>
    </operation>
  </portType>
  <binding name="CalcBinding" type="tns:CalcPortType">
    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>
    <operation name="Ping">
      <soap:operation soapAction="http://example.com/calc/Ping"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
  </binding>
  <service name="CalcService">
    <port name="CalcPort" binding="tns:CalcBinding">
      <soap:address location="https://auth.example.com/calc.asmx"/>
    </port>
  </service>
</definitions>'

  seen <- list()
  unified_transport <- function(req) {
    seen[[length(seen) + 1L]] <<- req
    if (identical(req$url, wsdl_url)) {
      return(httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "text/xml; charset=utf-8"),
        body = charToRaw(enc2utf8(wsdl_xml))
      ))
    }
    if (identical(req$url, endpoint_url)) {
      resp_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        "<soap:Body><PingResponse xmlns=\"http://example.com/calc\">",
        "<Reply>pong</Reply></PingResponse></soap:Body></soap:Envelope>"
      )
      return(httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "text/xml; charset=utf-8"),
        body = charToRaw(resp_xml)
      ))
    }
    httr2::response(status_code = 404L, url = req$url)
  }

  cache_dir <- tempfile("soapr_svc_cache_")
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)

  svc <- Service$new(
    wsdl_url,
    config = list(headers = list("X-Auth-Token" = "svc-secret")),
    transport = unified_transport,
    cache_dir = cache_dir
  )
  res <- svc$client$Ping(Msg = "hello")

  expect_identical(res$Reply, "pong")
  expect_length(seen, 2L)
  expect_identical(seen[[1]]$url, wsdl_url)
  expect_identical(seen[[1]]$headers[["X-Auth-Token"]], "svc-secret")
  expect_identical(seen[[2]]$url, endpoint_url)
  expect_identical(seen[[2]]$headers[["X-Auth-Token"]], "svc-secret")

  # Second Service initialization hits disk cache for WSDL while still allowing SOAP calls
  seen_soap <- list()
  svc2 <- Service$new(
    wsdl_url,
    config = list(headers = list("X-Soap-Only" = "soap-val")),
    wsdl_config = list(headers = list("X-Wsdl-Only" = "wsdl-val")),
    wsdl_fetcher = function(req) stop("WSDL should load from cache"),
    transport = function(req) {
      seen_soap[[length(seen_soap) + 1L]] <<- req
      unified_transport(req)
    },
    cache_dir = cache_dir
  )
  expect_identical(svc2$client$Ping(Msg = "again")$Reply, "pong")
  expect_length(seen_soap, 1L)
  expect_identical(seen_soap[[1]]$headers[["X-Soap-Only"]], "soap-val")

  # Service$new() forwards cache_ttl and force_refresh to WSDLParser$new()
  updated_wsdl <- sub("CalcService", "CalcServiceRefreshed", wsdl_xml, fixed = TRUE)
  svc3 <- Service$new(
    wsdl_url,
    transport = function(req) {
      if (identical(req$url, wsdl_url)) {
        return(httr2::response(
          status_code = 200L,
          url = req$url,
          headers = list("Content-Type" = "text/xml; charset=utf-8"),
          body = charToRaw(enc2utf8(updated_wsdl))
        ))
      }
      unified_transport(req)
    },
    cache_dir = cache_dir,
    cache_ttl = 3600,
    force_refresh = TRUE
  )
  expect_identical(svc3$service_name, "CalcServiceRefreshed")
  expect_identical(svc3$wsdl$cache_ttl, 3600)
  expect_true(svc3$wsdl$force_refresh)

  # Subsequent Service load sees refreshed cache without fetching WSDL
  svc4 <- Service$new(
    wsdl_url,
    wsdl_fetcher = function(req) stop("Refreshed WSDL should load from disk cache"),
    transport = unified_transport,
    cache_dir = cache_dir,
    cache_ttl = 3600
  )
  expect_identical(svc4$service_name, "CalcServiceRefreshed")
})

test_that("soap_client() wraps Service$new() with service/port selection and transport", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  svc <- soap_client(
    wsdl_path,
    service = "ServiceB",
    port = "PortB",
    transport = function(req) {
      resp_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><OpBResponse xmlns="http://example.com/multi">',
        "<Result>ok</Result></OpBResponse></soap:Body></soap:Envelope>"
      )
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "text/xml; charset=utf-8"),
        body = charToRaw(resp_xml)
      )
    }
  )

  expect_s3_class(svc, "Service")
  expect_identical(svc$service_name, "ServiceB")
  expect_identical(svc$port_name, "PortB")
  res <- svc$client$OpB()
  expect_s3_class(res, "xml_document")
})
