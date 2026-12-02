test_that("Dynamic Factory and static TypeFactory achieve enum validation, required checks, and soap_value parity", {
  skip_if_not_installed("pkgload")

  # 1. BDTI fixture parity
  bdti_path <- test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  skip_if_not(file.exists(bdti_path), "BDTInteractive.xml fixture missing")

  tmp_root <- tempfile("soapr_fac_parity_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE), add = TRUE)

  tx_state <- new.env(parent = emptyenv())
  tx_state$called <- FALSE
  mock_tx <- function(req) {
    tx_state$called <- TRUE
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        '<soap:Body><SetAdHocPortfolioResponse xmlns="http://barra.com/cp/bdti">',
        "<SetAdHocPortfolioResult>OK</SetAdHocPortfolioResult>",
        "</SetAdHocPortfolioResponse></soap:Body></soap:Envelope>"
      ))
    )
  }

  svc <- soap_client(bdti_path, transport = mock_tx)
  suppressMessages(Generator$new(WSDLParser$new(bdti_path))$generate_package(tmp_root, "bdti88pkg"))
  pkgload::load_all(file.path(tmp_root, "bdti88pkg"), quiet = TRUE)
  on.exit(try(pkgload::unload("bdti88pkg"), silent = TRUE), add = TRUE, after = FALSE)
  tf <- asNamespace("bdti88pkg")$TypeFactory$new()

  dyn_pt <- svc$factory$create("PortfolioType", "WEIGHT")
  stat_pt <- tf$PortfolioType("WEIGHT")
  expect_identical(dyn_pt, stat_pt)
  expect_identical(class(dyn_pt), "soap_value")
  expect_identical(attr(dyn_pt, "soap_type"), "PortfolioType")
  expect_identical(attr(dyn_pt, "soap_ns"), "http://barra.com/cp/bdti")

  expect_identical(svc$factory$from_list("WEIGHT", "PortfolioType"), stat_pt)
  expect_error(svc$factory$from_list("WIEGHT", "PortfolioType"), class = "soap_type_error")

  expect_error(svc$factory$create("PortfolioType", "WIEGHT"), "Allowed values:", class = "soap_type_error")
  expect_error(tf$PortfolioType("WIEGHT"), "Allowed values:", class = "soap_type_error")

  expect_error(svc$factory$create("Portfolio", Type = "WIEGHT"), "Allowed values:", class = "soap_type_error")
  expect_error(tf$Portfolio(Type = "WIEGHT"), "Allowed values:", class = "soap_type_error")

  expect_error(svc$factory$create("Portfolio"), "Required argument `Type` is missing", class = "soap_type_error")
  expect_error(tf$Portfolio())

  # Sending an invalid nested enum through Client errors before transport is invoked
  tx_state$called <- FALSE
  expect_error(
    svc$client$SetAdHocPortfolio(
      Portfolio = svc$factory$create("Portfolio", Type = "WIEGHT")
    ),
    class = "soap_type_error"
  )
  expect_false(tx_state$called)

  tx_state$called <- FALSE
  expect_error(
    svc$client$SetAdHocPortfolio(Portfolio = list(Type = "WIEGHT")),
    class = "soap_type_error"
  )
  expect_false(tx_state$called)

  # 2. Inline WSDL covering enum simpleType, element-kind enum, req/opt attr, req/opt element, & deserialization
  inline_wsdl <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'xmlns:tns="urn:test:enums" targetNamespace="urn:test:enums">',
    '<types><xsd:schema targetNamespace="urn:test:enums" elementFormDefault="qualified">',
    '<xsd:simpleType name="ColorEnum"><xsd:restriction base="xsd:string">',
    '<xsd:enumeration value="RED"/><xsd:enumeration value="GREEN"/>',
    "</xsd:restriction></xsd:simpleType>",
    '<xsd:element name="ColorElem" type="tns:ColorEnum"/>',
    '<xsd:complexType name="ItemSpec"><xsd:sequence>',
    '<xsd:element name="ReqElem" type="tns:ColorEnum" minOccurs="1"/>',
    '<xsd:element name="OptElem" type="tns:ColorEnum" minOccurs="0"/>',
    "</xsd:sequence>",
    '<xsd:attribute name="ReqAttr" type="tns:ColorEnum" use="required"/>',
    '<xsd:attribute name="OptAttr" type="tns:ColorEnum" use="optional"/>',
    "</xsd:complexType>",
    '<xsd:element name="EchoItem"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Spec" type="tns:ItemSpec"/>',
    "</xsd:sequence></xsd:complexType></xsd:element>",
    '<xsd:element name="EchoItemResponse"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Spec" type="tns:ItemSpec"/>',
    "</xsd:sequence></xsd:complexType></xsd:element>",
    "</xsd:schema></types>",
    '<message name="In"><part name="parameters" element="tns:EchoItem"/></message>',
    '<message name="Out"><part name="parameters" element="tns:EchoItemResponse"/></message>',
    '<portType name="PT"><operation name="EchoItem">',
    '<input message="tns:In"/><output message="tns:Out"/></operation></portType>',
    '<binding name="B" type="tns:PT">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<operation name="EchoItem"><soap:operation soapAction="urn:EchoItem"/></operation>',
    "</binding>",
    '<service name="S"><port name="P" binding="tns:B">',
    '<soap:address location="http://example.com/enums"/>',
    "</port></service></definitions>"
  )
  inline_path <- file.path(tmp_root, "enums.wsdl")
  writeLines(inline_wsdl, inline_path)

  resp_xml <- new.env(parent = emptyenv())
  inline_tx <- function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(resp_xml$body)
    )
  }

  dyn_svc <- soap_client(inline_path, transport = inline_tx)
  suppressMessages(Generator$new(WSDLParser$new(inline_path))$generate_package(tmp_root, "enum88pkg"))
  pkgload::load_all(file.path(tmp_root, "enum88pkg"), quiet = TRUE)
  on.exit(try(pkgload::unload("enum88pkg"), silent = TRUE), add = TRUE, after = FALSE)
  ns_stat <- asNamespace("enum88pkg")
  stat_cli <- ns_stat$new_client(transport = inline_tx)

  expect_identical(dyn_svc$factory$create("ColorEnum", "RED"), stat_cli$types$ColorEnum("RED"))
  dyn_elem_color <- dyn_svc$factory$create("ColorElem", "GREEN")
  expect_s3_class(dyn_elem_color, "soap_value")
  expect_identical(as.character(dyn_elem_color), "GREEN")
  expect_identical(attr(dyn_elem_color, "soap_type"), "ColorEnum")

  expect_error(dyn_svc$factory$create("ColorElem", "BLUE"), "Allowed values: RED, GREEN", class = "soap_type_error")
  expect_error(
    dyn_svc$factory$create("ItemSpec", ReqAttr = "RED", ReqElem = "BLUE"),
    "Invalid value 'BLUE' for argument 'ReqElem'",
    class = "soap_type_error"
  )
  expect_error(
    stat_cli$types$ItemSpec(ReqAttr = "RED", ReqElem = "BLUE"),
    "Invalid value 'BLUE' for argument 'ReqElem'",
    class = "soap_type_error"
  )
  expect_error(
    dyn_svc$factory$create("ItemSpec", ReqElem = "RED"),
    "Required argument `ReqAttr` is missing",
    class = "soap_type_error"
  )
  expect_error(stat_cli$types$ItemSpec(ReqElem = "RED"))
  expect_error(
    dyn_svc$factory$create("ItemSpec", ReqAttr = "RED"),
    "Required argument `ReqElem` is missing",
    class = "soap_type_error"
  )
  expect_error(stat_cli$types$ItemSpec(ReqAttr = "RED"))

  dyn_opt <- dyn_svc$factory$create("ItemSpec", ReqAttr = "RED", ReqElem = "GREEN")
  stat_opt <- stat_cli$types$ItemSpec(ReqAttr = "RED", ReqElem = "GREEN")
  expect_true(is.na(dyn_opt$OptAttr) && is.na(stat_opt$OptAttr))
  expect_true(is.na(dyn_opt$OptElem) && is.na(stat_opt$OptElem))

  dyn_opt_na <- dyn_svc$factory$create(
    "ItemSpec",
    ReqAttr = "RED",
    ReqElem = "GREEN",
    OptAttr = NA,
    OptElem = NA
  )
  expect_equal(dyn_opt_na, stat_opt)

  # Deserialization: valid response parity & out-of-enum graceful fallback parity
  resp_xml$body <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><EchoItemResponse xmlns="urn:test:enums">',
    '<Spec ReqAttr="RED"><ReqElem>GREEN</ReqElem></Spec>',
    "</EchoItemResponse></soap:Body></soap:Envelope>"
  )
  d_valid <- dyn_svc$client$EchoItem(Spec = dyn_opt)
  s_valid <- stat_cli$EchoItem(Spec = stat_opt)
  expect_equal(d_valid, s_valid)

  resp_xml$body <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    '<soap:Body><EchoItemResponse xmlns="urn:test:enums">',
    '<Spec ReqAttr="SERVER_ONLY"><ReqElem>FUTURE_COLOR</ReqElem></Spec>',
    "</EchoItemResponse></soap:Body></soap:Envelope>"
  )
  d_bad <- dyn_svc$client$EchoItem(Spec = dyn_opt)
  s_bad <- stat_cli$EchoItem(Spec = stat_opt)
  expect_equal(d_bad, s_bad)
  expect_identical(d_bad$Spec$ReqAttr, "SERVER_ONLY")
  expect_identical(d_bad$Spec$ReqElem, "FUTURE_COLOR")
})
