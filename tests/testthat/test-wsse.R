library(testthat)
library(soapr)
library(xml2)

test_that("WS-Security Header Generation", {
  # Use a simple WSDL for testing
  wsdl_file <- "testdata/valid_wsdls/CountryInfoService.xml"

  # Mock transport to capture request
  captured_request <- NULL
  mock_transport <- function(req) {
    captured_request <<- req$body$data
    # Return a dummy response
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml"),
      body = charToRaw(req$body$data)
    )
  }

  # Create Client
  # We need to parse the WSDL first
  # Adjust path if running from test directory
  if (!file.exists(wsdl_file)) {
    wsdl_file <- file.path(
      "..",
      "testdata",
      "valid_wsdls",
      "CountryInfoService.xml"
    )
  }
  # If still not found (e.g. running from package root), try full path or relative
  if (!file.exists(wsdl_file)) {
    wsdl_file <- "tests/testthat/testdata/valid_wsdls/CountryInfoService.xml"
  }

  wsdl <- WSDLParser$new(wsdl_file)
  service <- wsdl$get_services()[[1]]
  port <- service$ports[[1]]

  # We need a factory too
  factory <- Factory$new(wsdl)

  client <- Client$new(wsdl, port, factory, transport = mock_transport)

  # Add WSSE Header
  wsse <- WSSecurity$new()$username_token("testuser", "secret123")
  client$add_header(wsse)

  # Call an operation
  # CountryInfoService has 'ListOfContinentsByName'
  res <- client$ListOfContinentsByName()

  # Inspect the captured request XML
  expect_false(is.null(captured_request))
  doc <- read_xml(captured_request)

  # Check for Header
  header <- xml_find_first(doc, "//soap:Header")
  expect_false(inherits(header, "xml_missing"))

  # Check for Security
  security <- xml_find_first(header, ".//*[local-name()='Security']")
  expect_false(inherits(security, "xml_missing"))

  # Check Username
  username <- xml_find_first(security, ".//*[local-name()='Username']")
  expect_equal(xml_text(username), "testuser")

  # Check Password
  password <- xml_find_first(security, ".//*[local-name()='Password']")
  expect_equal(xml_text(password), "secret123")
  expect_match(xml_attr(password, "Type"), "PasswordText")

  # Backward compatibility: default PasswordText does not emit Nonce, Created, or Timestamp
  expect_true(inherits(xml_find_first(security, ".//*[local-name()='Nonce']"), "xml_missing"))
  expect_true(inherits(xml_find_first(security, ".//*[local-name()='Created']"), "xml_missing"))
  expect_true(inherits(xml_find_first(security, ".//*[local-name()='Timestamp']"), "xml_missing"))
})

test_that("WSSecurity computes OASIS PasswordDigest with Nonce and Created", {
  nonce_b64 <- "juVKtZ22NkCZfPadWjVAs2UAAAAAAA=="
  nonce_raw <- openssl::base64_decode(nonce_b64)
  created_str <- "2016-03-24T06:16:28.732Z"

  sec <- WSSecurity$new()$username_token(
    username = "user1",
    password = "1234",
    password_type = "PasswordDigest",
    nonce = nonce_raw,
    created = created_str
  )

  expect_identical(xml_name(sec), "wsse:Security")
  expect_identical(xml_name(read_xml(as.character(sec))), "Security")
  ns <- xml_ns(sec)
  expect_identical(
    unname(ns["wsse"]),
    "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-secext-1.0.xsd"
  )
  expect_identical(
    unname(ns["wsu"]),
    "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-utility-1.0.xsd"
  )

  pw <- xml_find_first(sec, ".//wsse:Password", ns)
  expect_identical(xml_text(pw), "oXq1ma7BR1vYdHBW01Hn1Aa1ppQ=")
  expect_identical(
    xml_attr(pw, "Type"),
    "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-username-token-profile-1.0#PasswordDigest"
  )

  nonce_node <- xml_find_first(sec, ".//wsse:Nonce", ns)
  expect_identical(xml_text(nonce_node), nonce_b64)
  expect_identical(
    xml_attr(nonce_node, "EncodingType"),
    "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-soap-message-security-1.0#Base64Binary"
  )

  created_node <- xml_find_first(sec, ".//wsu:Created", ns)
  expect_identical(xml_text(created_node), created_str)
})

test_that("WSSecurity auto-generates random nonces, UTC Created, and embeds into Client requests", {
  wsdl_file <- test_path("testdata/valid_wsdls/CountryInfoService.xml")
  svc <- Service$new(wsdl_file)
  captured <- NULL
  svc$client$transport <- function(req) {
    captured <<- req$body$data
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><ListOfContinentsByNameResponse xmlns="http://www.oorsprong.org/websamples.countryinfo"/>',
        "</soap:Body></soap:Envelope>"
      ))
    )
  }

  wsse <- WSSecurity$new()
  sec1 <- wsse$username_token("alice", "s3cr3t", password_type = "PasswordDigest", include_timestamp = TRUE, ttl = 120)
  sec2 <- wsse$username_token("alice", "s3cr3t", password_type = "PasswordDigest")

  ns1 <- xml_ns(sec1)
  n1 <- xml_text(xml_find_first(sec1, ".//wsse:Nonce", ns1))
  n2 <- xml_text(xml_find_first(sec2, ".//wsse:Nonce", xml_ns(sec2)))
  expect_false(identical(n1, n2))
  expect_length(openssl::base64_decode(n1), 16L)

  created_val <- xml_text(xml_find_first(sec1, ".//wsse:UsernameToken/wsu:Created", ns1))
  expect_match(created_val, "^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}Z$")

  # Recompute digest from emitted header fields
  expected_digest <- openssl::base64_encode(as.raw(openssl::sha1(c(
    openssl::base64_decode(n1),
    charToRaw(enc2utf8(created_val)),
    charToRaw(enc2utf8("s3cr3t"))
  ))))
  expect_identical(xml_text(xml_find_first(sec1, ".//wsse:Password", ns1)), expected_digest)

  # Included timestamp sits inside wsse:Security alongside UsernameToken
  ts_created <- xml_text(xml_find_first(sec1, ".//wsu:Timestamp/wsu:Created", ns1))
  ts_expires <- xml_text(xml_find_first(sec1, ".//wsu:Timestamp/wsu:Expires", ns1))
  expect_identical(ts_created, created_val)
  expect_identical(
    as.numeric(as.POSIXct(ts_expires, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")) -
      as.numeric(as.POSIXct(ts_created, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
    120
  )

  # Embed into SOAP call
  svc$client$add_header(sec1)
  svc$client$ListOfContinentsByName()
  req_doc <- read_xml(captured)
  expect_identical(
    xml_text(xml_find_first(req_doc, "//soap:Header//*[local-name()='Password']")),
    expected_digest
  )
  expect_identical(
    xml_text(xml_find_first(req_doc, "//soap:Header//*[local-name()='Timestamp']/*[local-name()='Expires']")),
    ts_expires
  )
})

test_that("WSSecurity timestamp() emits UTC Created/Expires and supports character nonces/POSIXt", {
  wsse <- WSSecurity$new()
  base_time <- as.POSIXct("2026-01-15 12:30:00", tz = "UTC")

  ts_node <- wsse$timestamp(ttl = 300, created = base_time)
  expect_identical(xml_name(ts_node), "wsu:Timestamp")
  expect_identical(xml_name(read_xml(as.character(ts_node))), "Timestamp")
  ns <- xml_ns(ts_node)
  expect_identical(
    unname(ns["wsu"]),
    "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-utility-1.0.xsd"
  )
  expect_identical(xml_text(xml_find_first(ts_node, "./wsu:Created", ns)), "2026-01-15T12:30:00Z")
  expect_identical(xml_text(xml_find_first(ts_node, "./wsu:Expires", ns)), "2026-01-15T12:35:00Z")

  wrapped <- wsse$timestamp(created = "2026-01-15T12:30:00Z", ttl = 60, wrap_security = TRUE)
  expect_identical(xml_name(wrapped), "wsse:Security")
  expect_identical(xml_name(read_xml(as.character(wrapped))), "Security")
  expect_identical(
    xml_text(xml_find_first(wrapped, ".//*[local-name()='Expires']")),
    "2026-01-15T12:31:00Z"
  )

  # Non-UTC ISO-8601 offset strings compute Expires accurately in UTC
  offset_ts <- wsse$timestamp(created = "2026-01-15T12:30:00-05:00", ttl = 300)
  expect_identical(
    xml_text(xml_find_first(offset_ts, "./*[local-name()='Created']")),
    "2026-01-15T12:30:00-05:00"
  )
  expect_identical(
    xml_text(xml_find_first(offset_ts, "./*[local-name()='Expires']")),
    "2026-01-15T17:35:00Z"
  )

  # include_timestamp preserves fractional created text consistently in both elements
  frac_sec <- wsse$username_token(
    "user1",
    "1234",
    password_type = "PasswordDigest",
    nonce = openssl::base64_decode("juVKtZ22NkCZfPadWjVAs2UAAAAAAA=="),
    created = "2016-03-24T06:16:28.732Z",
    include_timestamp = TRUE,
    ttl = 300
  )
  expect_identical(
    xml_text(xml_find_first(frac_sec, ".//*[local-name()='Timestamp']/*[local-name()='Created']")),
    "2016-03-24T06:16:28.732Z"
  )
  expect_identical(
    xml_text(xml_find_first(frac_sec, ".//*[local-name()='UsernameToken']/*[local-name()='Created']")),
    "2016-03-24T06:16:28.732Z"
  )

  explicit <- wsse$timestamp(created = "custom-created", expires = "custom-expires")
  expect_identical(xml_text(xml_find_first(explicit, "./*[local-name()='Created']")), "custom-created")
  expect_identical(xml_text(xml_find_first(explicit, "./*[local-name()='Expires']")), "custom-expires")

  # Character nonce + optional Nonce/Created on PasswordText
  sec_pt <- wsse$username_token(
    "bob",
    "pw",
    password_type = "PasswordText",
    nonce = "abc",
    created = base_time,
    include_nonce = TRUE,
    include_created = TRUE
  )
  expect_identical(
    xml_text(xml_find_first(sec_pt, ".//*[local-name()='Nonce']")),
    openssl::base64_encode(charToRaw("abc"))
  )
  expect_identical(
    xml_text(xml_find_first(sec_pt, ".//*[local-name()='Created']")),
    "2026-01-15T12:30:00Z"
  )
})

test_that("WSSecurity validates invalid inputs", {
  wsse <- WSSecurity$new()

  expect_error(wsse$username_token("", "pw"), "username")
  expect_error(wsse$username_token("user", NA_character_), "password")
  expect_error(wsse$username_token("user", "pw", password_type = "Invalid"), "should be one of")
  expect_error(
    wsse$username_token("user", "pw", password_type = "PasswordDigest", include_nonce = FALSE),
    "PasswordDigest.*requires"
  )
  expect_error(
    wsse$username_token("user", "pw", password_type = "PasswordDigest", nonce = raw(0)),
    "nonce"
  )
  expect_error(
    wsse$username_token("user", "pw", password_type = "PasswordDigest", nonce = 123),
    "nonce"
  )
  expect_error(wsse$timestamp(ttl = -1), "ttl")
  expect_error(wsse$timestamp(ttl = NA_real_), "ttl")
  expect_error(wsse$timestamp(created = "not-a-timestamp"), "unparseable `created` string")
  expect_error(
    wsse$username_token("user", "pw", created = "not-a-timestamp", include_timestamp = TRUE),
    "unparseable `created` string"
  )
  expect_error(wsse$timestamp(wrap_security = NA), "wrap_security")
})

test_that("wsse_username_token() and wsse_timestamp() provide stateless functional wrappers", {
  nonce_raw <- openssl::base64_decode("juVKtZ22NkCZfPadWjVAs2UAAAAAAA==")
  created_str <- "2016-03-24T06:16:28.732Z"

  sec <- wsse_username_token(
    username = "user1",
    password = "1234",
    password_type = "PasswordDigest",
    nonce = nonce_raw,
    created = created_str,
    include_timestamp = TRUE,
    ttl = 300
  )
  expect_identical(xml_name(sec), "wsse:Security")
  ns <- xml_ns(sec)
  expect_identical(xml_text(xml_find_first(sec, ".//wsse:Password", ns)), "oXq1ma7BR1vYdHBW01Hn1Aa1ppQ=")
  expect_identical(xml_text(xml_find_first(sec, ".//wsu:Timestamp/wsu:Created", ns)), created_str)

  ts <- wsse_timestamp(ttl = 120, created = as.POSIXct("2026-01-15 12:30:00", tz = "UTC"))
  expect_identical(xml_name(ts), "wsu:Timestamp")
  expect_identical(xml_text(xml_find_first(ts, "./*[local-name()='Expires']")), "2026-01-15T12:32:00Z")

  wrapped <- wsse_timestamp(ttl = 60, created = "2026-01-15T12:30:00Z", wrap_security = TRUE)
  expect_identical(xml_name(wrapped), "wsse:Security")
})
