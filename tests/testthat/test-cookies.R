test_that("Dynamic and static clients preserve HTTP session cookies per client and clean up jars", {
  tmp_dir <- tempfile("soapr_cookie_test_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'xmlns:tns="urn:session" targetNamespace="urn:session">',
    '<types><xsd:schema targetNamespace="urn:session">',
    '<xsd:element name="Ping"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Msg" type="xsd:string"/></xsd:sequence></xsd:complexType></xsd:element>',
    '<xsd:element name="PingResponse"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Reply" type="xsd:string"/></xsd:sequence></xsd:complexType></xsd:element>',
    "</xsd:schema></types>",
    '<message name="PingIn"><part name="parameters" element="tns:Ping"/></message>',
    '<message name="PingOut"><part name="parameters" element="tns:PingResponse"/></message>',
    '<portType name="SessionPT"><operation name="Ping">',
    '<input message="tns:PingIn"/><output message="tns:PingOut"/></operation></portType>',
    '<binding name="SessionB" type="tns:SessionPT">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<operation name="Ping"><soap:operation soapAction="urn:session/Ping"/>',
    "<input><soap:body use=\"literal\"/></input><output><soap:body use=\"literal\"/></output></operation>",
    "</binding>",
    '<service name="SessionSvc"><port name="SessionPort" binding="tns:SessionB">',
    '<soap:address location="https://example.invalid/session"/>',
    "</port></service></definitions>"
  )
  wsdl_path <- file.path(tmp_dir, "session.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  captured <- new.env(parent = emptyenv())
  captured$reqs <- list()
  tx <- function(req) {
    captured$reqs[[length(captured$reqs) + 1L]] <- req
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><PingResponse xmlns="urn:session"><Reply>ok</Reply>',
        "</PingResponse></soap:Body></soap:Envelope>"
      ))
    )
  }

  # 1. Dynamic client defaults: persist_cookies = TRUE, isolated per-client cookie jars
  svc1 <- soap_client(wsdl_path, transport = tx)
  svc2 <- soap_client(wsdl_path, transport = tx)
  expect_true(svc1$client$persist_cookies)
  expect_true(is.character(svc1$client$cookie_file) && nzchar(svc1$client$cookie_file))
  expect_false(identical(svc1$client$cookie_file, svc2$client$cookie_file))

  svc1$client$Ping(Msg = "one")
  svc2$client$Ping(Msg = "two")
  req1 <- captured$reqs[[1]]
  req2 <- captured$reqs[[2]]
  expect_identical(req1$options$cookiejar, svc1$client$cookie_file)
  expect_identical(req1$options$cookiefile, svc1$client$cookie_file)
  expect_identical(req2$options$cookiejar, svc2$client$cookie_file)
  expect_identical(req2$options$cookiefile, svc2$client$cookie_file)

  # 2. clear_cookies() resets stored cookie file on disk
  writeLines("example.invalid\tFALSE\t/\tFALSE\t0\tJSESSIONID\tabc123", svc1$client$cookie_file)
  expect_true(file.exists(svc1$client$cookie_file))
  expect_identical(svc1$client$clear_cookies(), svc1$client)
  expect_false(file.exists(svc1$client$cookie_file))

  # 3. persist_cookies = FALSE disables cookie_preserve options
  captured$reqs <- list()
  svc_no_ck <- soap_client(wsdl_path, transport = tx, persist_cookies = FALSE)
  expect_false(svc_no_ck$client$persist_cookies)
  expect_null(svc_no_ck$client$cookie_file)
  svc_no_ck$client$Ping(Msg = "nocookie")
  expect_null(captured$reqs[[1]]$options$cookiejar)
  expect_null(captured$reqs[[1]]$options$cookiefile)

  # 4. User config runs AFTER req_cookie_preserve() so config can override cookie path
  captured$reqs <- list()
  override_jar <- file.path(tmp_dir, "override_cookies.txt")
  svc_override <- soap_client(
    wsdl_path,
    transport = tx,
    config = function(req) httr2::req_cookie_preserve(req, override_jar)
  )
  svc_override$client$Ping(Msg = "override")
  expect_identical(captured$reqs[[1]]$options$cookiejar, override_jar)
  expect_identical(captured$reqs[[1]]$options$cookiefile, override_jar)

  # 5. Explicit cookie_file is NOT deleted by R6 finalize(), while auto temp file IS deleted
  explicit_jar <- file.path(tmp_dir, "user_jar.txt")
  writeLines("# user jar", explicit_jar)
  svc_explicit <- soap_client(wsdl_path, transport = tx, cookie_file = explicit_jar)
  expect_identical(svc_explicit$client$cookie_file, explicit_jar)
  rm(svc_explicit)
  gc()
  expect_true(file.exists(explicit_jar))

  auto_svc <- soap_client(wsdl_path, transport = tx)
  auto_jar <- auto_svc$client$cookie_file
  writeLines("# auto jar", auto_jar)
  expect_true(file.exists(auto_jar))
  rm(auto_svc)
  gc()
  expect_false(file.exists(auto_jar))

  # 6. Validation errors raise soapr_error
  expect_error(soap_client(wsdl_path, persist_cookies = NA), class = "soapr_error")
  expect_error(soap_client(wsdl_path, cookie_file = ""), class = "soapr_error")

  # 7. Generated static client parity for cookie jars, clear_cookies(), and persist_cookies = FALSE
  skip_if_not_installed("pkgload")
  pkg_dir <- file.path(tmp_dir, "gen")
  dir.create(pkg_dir)
  soap_generate(wsdl_path, pkg_dir, "CookieStaticPkg", quiet = TRUE)
  pkgload::load_all(file.path(pkg_dir, "CookieStaticPkg"), quiet = TRUE)
  on.exit(try(pkgload::unload("CookieStaticPkg"), silent = TRUE), add = TRUE, after = FALSE)
  ns_env <- asNamespace("CookieStaticPkg")

  captured$reqs <- list()
  sc1 <- ns_env$new_client(transport = tx)
  sc2 <- ns_env$new_client(transport = tx)
  expect_true(sc1$persist_cookies)
  expect_true(is.character(sc1$cookie_file) && nzchar(sc1$cookie_file))
  expect_false(identical(sc1$cookie_file, sc2$cookie_file))

  sc1$Ping(Msg = "s1")
  expect_identical(captured$reqs[[1]]$options$cookiejar, sc1$cookie_file)
  expect_identical(captured$reqs[[1]]$options$cookiefile, sc1$cookie_file)

  writeLines("example.invalid\tFALSE\t/\tFALSE\t0\tJSESSIONID\tstat123", sc1$cookie_file)
  expect_identical(sc1$clear_cookies(), sc1)
  expect_false(file.exists(sc1$cookie_file))

  captured$reqs <- list()
  sc_no_ck <- ns_env$new_client(transport = tx, persist_cookies = FALSE)
  expect_false(sc_no_ck$persist_cookies)
  expect_null(sc_no_ck$cookie_file)
  sc_no_ck$Ping(Msg = "snocookie")
  expect_null(captured$reqs[[1]]$options$cookiejar)
  expect_null(captured$reqs[[1]]$options$cookiefile)

  sc_auto_jar <- sc2$cookie_file
  writeLines("# static auto jar", sc_auto_jar)
  rm(sc2)
  gc()
  expect_false(file.exists(sc_auto_jar))
})
