test_that("soap_base64_encode and soap_base64_decode round-trip binary and edge-case payloads", {
  # Standard RFC 4648 vectors
  expect_equal(soap_base64_encode(raw(0)), "")
  expect_equal(soap_base64_decode(""), raw(0))
  expect_null(soap_base64_decode(NA_character_))
  expect_null(soap_base64_decode(NULL))

  expect_equal(soap_base64_encode(charToRaw("f")), "Zg==")
  expect_equal(soap_base64_encode(charToRaw("fo")), "Zm8=")
  expect_equal(soap_base64_encode(charToRaw("foo")), "Zm9v")
  expect_equal(soap_base64_encode(charToRaw("foobar")), "Zm9vYmFy")

  expect_equal(soap_base64_decode("Zg=="), charToRaw("f"))
  expect_equal(soap_base64_decode("Zm8="), charToRaw("fo"))
  expect_equal(soap_base64_decode("Zm9v"), charToRaw("foo"))
  expect_equal(soap_base64_decode("Zm9v\n  YmFy\r\n"), charToRaw("foobar"))

  # Arbitrary binary bytes including 0x00 and 0xff
  bin <- as.raw(c(0x00, 0x01, 0x7f, 0x80, 0xfe, 0xff, 0x2a))
  encoded <- soap_base64_encode(bin)
  expect_equal(soap_base64_decode(encoded), bin)
})

test_that("soap_convert_builtin_type handles base64Binary and unsigned/non-negative integer types", {
  expect_equal(soap_convert_builtin_type("SGVsbG8=", "xsd:base64Binary"), charToRaw("Hello"))
  expect_null(soap_convert_builtin_type(NA_character_, "xsd:base64Binary"))
  expect_equal(soap_convert_builtin_type(charToRaw("Hi"), "xsd:base64Binary"), charToRaw("Hi"))

  expect_identical(soap_convert_builtin_type("255", "xsd:unsignedByte"), 255L)
  expect_identical(soap_convert_builtin_type("65535", "xsd:unsignedShort"), 65535L)

  u32 <- soap_convert_builtin_type("4294967295", "xsd:unsignedInt")
  expect_s3_class(u32, "integer64")
  expect_equal(as.character(u32), "4294967295")

  u64 <- soap_convert_builtin_type("9000000000000", "xsd:unsignedLong")
  expect_s3_class(u64, "integer64")
  expect_equal(as.character(u64), "9000000000000")

  expect_identical(soap_convert_builtin_type("0", "xsd:nonNegativeInteger"), 0L)
  expect_identical(soap_convert_builtin_type("42", "xsd:positiveInteger"), 42L)

  big_pos <- soap_convert_builtin_type("9007199254740993", "xsd:positiveInteger")
  expect_s3_class(big_pos, "integer64")
  expect_equal(as.character(big_pos), "9007199254740993")
})

test_that("dynamic and static clients support multi-namespace types, xsi:nil, xsi:type, and base64Binary", {
  tmp_dir <- tempfile("soapr_issue43_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  common_xsd <- '<?xml version="1.0" encoding="UTF-8"?>
<xsd:schema xmlns:xsd="http://www.w3.org/2001/XMLSchema"
            xmlns:cmn="urn:example:common"
            targetNamespace="urn:example:common"
            elementFormDefault="qualified"
            attributeFormDefault="qualified">
  <xsd:element name="Tag" type="xsd:string"/>
  <xsd:complexType name="AddressType">
    <xsd:sequence>
      <xsd:element name="City" type="xsd:string"/>
    </xsd:sequence>
    <xsd:attribute name="country" type="xsd:string"/>
  </xsd:complexType>
</xsd:schema>'
  writeLines(common_xsd, file.path(tmp_dir, "common.xsd"))

  wsdl_xml <- '<?xml version="1.0" encoding="UTF-8"?>
<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"
                  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"
                  xmlns:xsd="http://www.w3.org/2001/XMLSchema"
                  xmlns:tns="urn:example:orders"
                  xmlns:cmn="urn:example:common"
                  targetNamespace="urn:example:orders">
  <wsdl:types>
    <xsd:schema targetNamespace="urn:example:orders"
                elementFormDefault="qualified"
                attributeFormDefault="unqualified">
      <xsd:import namespace="urn:example:common" schemaLocation="common.xsd"/>

      <xsd:simpleType name="PriorityEnum">
        <xsd:restriction base="xsd:string">
          <xsd:enumeration value="LOW"/>
          <xsd:enumeration value="HIGH"/>
        </xsd:restriction>
      </xsd:simpleType>

      <xsd:complexType name="PaymentMethod">
        <xsd:sequence>
          <xsd:element name="Id" type="xsd:string"/>
        </xsd:sequence>
      </xsd:complexType>

      <xsd:complexType name="CardPayment">
        <xsd:complexContent>
          <xsd:extension base="tns:PaymentMethod">
            <xsd:sequence>
              <xsd:element name="Last4" type="xsd:string"/>
              <xsd:element name="Brand" type="xsd:string"/>
            </xsd:sequence>
          </xsd:extension>
        </xsd:complexContent>
      </xsd:complexType>

      <xsd:element name="ProcessOrder">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="Address" type="cmn:AddressType" minOccurs="0"/>
            <xsd:element name="ShippingAddress" type="cmn:AddressType" minOccurs="0"/>
            <xsd:element ref="cmn:Tag" minOccurs="0"/>
            <xsd:element name="Priority" type="tns:PriorityEnum" minOccurs="1" nillable="true"/>
            <xsd:element name="Note" type="xsd:string" minOccurs="1" nillable="true"/>
            <xsd:element name="OptionalNote" type="xsd:string" minOccurs="0" nillable="true"/>
            <xsd:element name="Payment" type="tns:PaymentMethod" minOccurs="0" nillable="true"/>
            <xsd:element name="Attachment" type="xsd:base64Binary" minOccurs="0" nillable="true"/>
          </xsd:sequence>
        </xsd:complexType>
      </xsd:element>

      <xsd:element name="ProcessOrderResponse">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="Message" type="xsd:string" nillable="true"/>
            <xsd:element name="Count" type="xsd:unsignedInt" nillable="true"/>
            <xsd:element name="SmallCount" type="xsd:unsignedShort"/>
            <xsd:element name="FlagByte" type="xsd:unsignedByte"/>
            <xsd:element name="Total" type="xsd:unsignedLong"/>
            <xsd:element name="Seq" type="xsd:positiveInteger"/>
            <xsd:element name="Payment" type="tns:PaymentMethod" nillable="true"/>
            <xsd:element name="EchoAddress" type="cmn:AddressType" nillable="true"/>
            <xsd:element name="NullAddress" type="cmn:AddressType" nillable="true"/>
            <xsd:element name="Payload" type="xsd:base64Binary" nillable="true"/>
            <xsd:element name="NullPayload" type="xsd:base64Binary" nillable="true"/>
          </xsd:sequence>
        </xsd:complexType>
      </xsd:element>
    </xsd:schema>
  </wsdl:types>

  <wsdl:message name="ProcessOrderInput">
    <wsdl:part name="parameters" element="tns:ProcessOrder"/>
  </wsdl:message>
  <wsdl:message name="ProcessOrderOutput">
    <wsdl:part name="parameters" element="tns:ProcessOrderResponse"/>
  </wsdl:message>

  <wsdl:portType name="OrderPortType">
    <wsdl:operation name="ProcessOrder">
      <wsdl:input message="tns:ProcessOrderInput"/>
      <wsdl:output message="tns:ProcessOrderOutput"/>
    </wsdl:operation>
  </wsdl:portType>

  <wsdl:binding name="OrderBinding" type="tns:OrderPortType">
    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>
    <wsdl:operation name="ProcessOrder">
      <soap:operation soapAction="urn:example:orders/ProcessOrder"/>
      <wsdl:input><soap:body use="literal"/></wsdl:input>
      <wsdl:output><soap:body use="literal"/></wsdl:output>
    </wsdl:operation>
  </wsdl:binding>

  <wsdl:service name="OrderService">
    <wsdl:port name="OrderPort" binding="tns:OrderBinding">
      <soap:address location="https://example.org/orders"/>
    </wsdl:port>
  </wsdl:service>
</wsdl:definitions>'
  wsdl_path <- file.path(tmp_dir, "orders.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  response_xml <- '<?xml version="1.0" encoding="UTF-8"?>
<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/"
               xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"
               xmlns:tns="urn:example:orders">
  <soap:Body>
    <ProcessOrderResponse xmlns="urn:example:orders">
      <Message xsi:nil="true"/>
      <Count>4294967295</Count>
      <SmallCount>65535</SmallCount>
      <FlagByte>255</FlagByte>
      <Total>9000000000000</Total>
      <Seq>7</Seq>
      <Payment xsi:type="tns:CardPayment">
        <Id>pay-1</Id>
        <Last4>4242</Last4>
        <Brand>VISA</Brand>
      </Payment>
      <EchoAddress xmlns:cmn="urn:example:common" cmn:country="GB">
        <City xmlns="urn:example:common">London</City>
      </EchoAddress>
      <NullAddress xsi:nil="true"/>
      <Payload>SGVsbG8h</Payload>
      <NullPayload xsi:nil="1"/>
    </ProcessOrderResponse>
  </soap:Body>
</soap:Envelope>'

  make_transport <- function(capture_env) {
    function(req) {
      capture_env$body <- if (is.raw(req$body$data)) {
        rawToChar(req$body$data)
      } else {
        as.character(req$body$data)
      }
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "text/xml; charset=utf-8"),
        body = charToRaw(enc2utf8(response_xml))
      )
    }
  }

  raw_attachment <- as.raw(c(0x01, 0x02, 0xfe, 0xff))

  # --- Dynamic client ---
  dyn_cap <- new.env(parent = emptyenv())
  svc <- Service$new(wsdl_path)
  svc$client$transport <- make_transport(dyn_cap)

  dyn_addr <- svc$factory$create("AddressType", country = "GB", City = "London")
  dyn_ship <- svc$factory$create("AddressType", country = "US", City = "New York")
  dyn_pay <- svc$factory$create("CardPayment", Id = "pay-9", Last4 = "1111", Brand = "MC")
  dyn_res <- svc$client$ProcessOrder(
    Address = dyn_addr,
    ShippingAddress = dyn_ship,
    Tag = "priority",
    Priority = soap_nil(),
    Note = NA_character_,
    OptionalNote = soap_nil(),
    Payment = dyn_pay,
    Attachment = raw_attachment
  )

  # --- Static generated client ---
  pkg_name <- "Issue43Pkg"
  pkg_root <- file.path(tmp_dir, "pkg")
  dir.create(pkg_root)
  gen <- Generator$new(WSDLParser$new(wsdl_path))
  gen$generate_package(pkg_root, pkg_name)
  pkgload::load_all(file.path(pkg_root, pkg_name), quiet = TRUE)
  on.exit(pkgload::unload(pkg_name), add = TRUE)

  stat_cap <- new.env(parent = emptyenv())
  stat_client <- getExportedValue(pkg_name, "new_client")(transport = make_transport(stat_cap))
  stat_nil <- getExportedValue(pkg_name, "soap_nil")()

  stat_addr <- stat_client$types$AddressType(country = "GB", City = "London")
  stat_ship <- stat_client$types$AddressType(country = "US", City = "New York")
  stat_pay <- stat_client$types$CardPayment(Id = "pay-9", Last4 = "1111", Brand = "MC")
  expect_s3_class(stat_client$types$PriorityEnum(stat_nil), "soap_nil")
  stat_res <- stat_client$ProcessOrder(
    Address = stat_addr,
    ShippingAddress = stat_ship,
    Tag = "priority",
    Priority = stat_nil,
    Note = NA_character_,
    OptionalNote = stat_nil,
    Payment = stat_pay,
    Attachment = raw_attachment
  )

  # Verify outgoing XML for BOTH dynamic and static clients
  for (label in c("dynamic", "static")) {
    xml_txt <- if (label == "dynamic") dyn_cap$body else stat_cap$body
    doc <- xml2::read_xml(xml_txt)

    # 1. Per-type namespaces on sibling AddressType elements + qualified attributes + ref Tag
    addr_node <- xml2::xml_find_first(doc, ".//*[local-name()='Address']")
    ship_node <- xml2::xml_find_first(doc, ".//*[local-name()='ShippingAddress']")
    city_node <- xml2::xml_find_first(addr_node, "./*[local-name()='City']")
    ship_city_node <- xml2::xml_find_first(ship_node, "./*[local-name()='City']")
    tag_node <- xml2::xml_find_first(doc, ".//*[local-name()='Tag']")

    expect_equal(xml2::xml_attr(city_node, "xmlns"), "urn:example:common", info = label)
    expect_equal(xml2::xml_text(city_node), "London", info = label)
    expect_equal(
      xml2::xml_attr(addr_node, "cmn:country", ns = c(cmn = "urn:example:common")),
      "GB",
      info = label
    )
    expect_equal(xml2::xml_attr(ship_city_node, "xmlns"), "urn:example:common", info = label)
    expect_equal(xml2::xml_text(ship_city_node), "New York", info = label)
    expect_equal(
      xml2::xml_attr(ship_node, "cmn:country", ns = c(cmn = "urn:example:common")),
      "US",
      info = label
    )
    expect_equal(xml2::xml_attr(tag_node, "xmlns"), "urn:example:common", info = label)
    expect_equal(xml2::xml_text(tag_node), "priority", info = label)

    # 2. Required nillable enum + required nillable NA + explicit soap_nil() emit xsi:nil="true"
    prio_node <- xml2::xml_find_first(doc, ".//*[local-name()='Priority']")
    note_node <- xml2::xml_find_first(doc, ".//*[local-name()='Note']")
    opt_note_node <- xml2::xml_find_first(doc, ".//*[local-name()='OptionalNote']")
    expect_equal(
      xml2::xml_attr(prio_node, "xsi:nil", ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")),
      "true",
      info = label
    )
    expect_equal(
      xml2::xml_attr(note_node, "xsi:nil", ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")),
      "true",
      info = label
    )
    expect_equal(
      xml2::xml_attr(opt_note_node, "xsi:nil", ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")),
      "true",
      info = label
    )

    # 3. Polymorphic request emits xsi:type="tns:CardPayment"
    pay_node <- xml2::xml_find_first(doc, ".//*[local-name()='Payment']")
    expect_match(
      xml2::xml_attr(pay_node, "xsi:type", ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")),
      "CardPayment$",
      info = label
    )

    # 4. xsd:base64Binary serializes raw vector to base64
    att_node <- xml2::xml_find_first(doc, ".//*[local-name()='Attachment']")
    expect_equal(xml2::xml_text(att_node), soap_base64_encode(raw_attachment), info = label)
  }

  # Verify deserialized responses for BOTH dynamic and static clients
  for (res in list(dyn_res, stat_res)) {
    # xsi:nil on string -> NA_character_ (not "")
    expect_true(is.na(res$Message))
    expect_true(is.character(res$Message))

    # Unsigned & positive integers
    expect_s3_class(res$Count, "integer64")
    expect_equal(as.character(res$Count), "4294967295")
    expect_identical(res$SmallCount, 65535L)
    expect_identical(res$FlagByte, 255L)
    expect_s3_class(res$Total, "integer64")
    expect_equal(as.character(res$Total), "9000000000000")
    expect_identical(res$Seq, 7L)

    # xsi:type polymorphism -> concrete CardPayment soap_object
    expect_s3_class(res$Payment, "soap_object")
    expect_equal(attr(res$Payment, "soap_type"), "CardPayment")
    expect_equal(res$Payment$Id, "pay-1")
    expect_equal(res$Payment$Last4, "4242")
    expect_equal(res$Payment$Brand, "VISA")

    # Qualified attribute deserialization on imported AddressType
    expect_s3_class(res$EchoAddress, "soap_object")
    expect_equal(res$EchoAddress$country, "GB")
    expect_equal(res$EchoAddress$City, "London")

    # xsi:nil on complex type -> NULL (key preserved)
    expect_true("NullAddress" %in% names(res))
    expect_null(res$NullAddress)

    # base64Binary -> raw vector; xsi:nil="1" -> NULL
    expect_equal(res$Payload, charToRaw("Hello!"))
    expect_true("NullPayload" %in% names(res))
    expect_null(res$NullPayload)
  }
})
