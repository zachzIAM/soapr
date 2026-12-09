make_schema_serialization_wsdl <- function() {
  paste(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"',
      '  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
      '  xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
      '  xmlns:tns="urn:schema-ser"',
      '  targetNamespace="urn:schema-ser">',
      "  <wsdl:types>",
      '    <xsd:schema targetNamespace="urn:schema-ser" elementFormDefault="qualified">',
      '      <xsd:simpleType name="PositiveIntRestriction">',
      '        <xsd:restriction base="xsd:int">',
      '          <xsd:minInclusive value="1"/>',
      "        </xsd:restriction>",
      "      </xsd:simpleType>",
      '      <xsd:simpleType name="TagList">',
      '        <xsd:list itemType="xsd:string"/>',
      "      </xsd:simpleType>",
      '      <xsd:simpleType name="ColorEnum">',
      '        <xsd:restriction base="xsd:string">',
      '          <xsd:enumeration value="RED"/>',
      '          <xsd:enumeration value="BLUE"/>',
      "        </xsd:restriction>",
      "      </xsd:simpleType>",
      '      <xsd:complexType name="Line">',
      "        <xsd:sequence>",
      '          <xsd:element name="Sku" type="xsd:string"/>',
      '          <xsd:element name="Qty" type="xsd:int"/>',
      '          <xsd:element name="Color" type="tns:ColorEnum" minOccurs="0"/>',
      "        </xsd:sequence>",
      '        <xsd:attribute name="tags" type="tns:TagList" use="optional"/>',
      '        <xsd:attribute name="rank" type="xsd:int" use="optional"/>',
      "      </xsd:complexType>",
      '      <xsd:complexType name="MoneyAmount">',
      "        <xsd:simpleContent>",
      '          <xsd:extension base="xsd:decimal">',
      '            <xsd:attribute name="currency" type="xsd:string" use="required"/>',
      '            <xsd:attribute name="scale" type="xsd:int" use="optional"/>',
      "          </xsd:extension>",
      "        </xsd:simpleContent>",
      "      </xsd:complexType>",
      '      <xsd:complexType name="BaseItem">',
      "        <xsd:sequence>",
      '          <xsd:element name="BaseId" type="xsd:int"/>',
      '          <xsd:element name="BaseName" type="xsd:string"/>',
      "        </xsd:sequence>",
      "      </xsd:complexType>",
      '      <xsd:complexType name="DerivedItem">',
      "        <xsd:complexContent>",
      '          <xsd:extension base="tns:BaseItem">',
      "            <xsd:sequence>",
      '              <xsd:element name="ExtraCode" type="xsd:string"/>',
      '              <xsd:element name="ExtraFlag" type="xsd:boolean"/>',
      "            </xsd:sequence>",
      "          </xsd:extension>",
      "        </xsd:complexContent>",
      "      </xsd:complexType>",
      '      <xsd:element name="Ping">',
      "        <xsd:complexType>",
      "          <xsd:sequence>",
      '            <xsd:element name="A" type="xsd:string"/>',
      '            <xsd:element name="Amount" type="xsd:int"/>',
      '            <xsd:element name="Ids" type="xsd:int" minOccurs="0" maxOccurs="unbounded"/>',
      '            <xsd:element name="LimitedIds" type="xsd:int" minOccurs="0" maxOccurs="5"/>',
      '            <xsd:element name="NilIds" type="xsd:int" minOccurs="1" maxOccurs="unbounded" nillable="true"/>',
      '            <xsd:element name="L" type="tns:Line" minOccurs="0"/>',
      '            <xsd:element name="Price" type="tns:MoneyAmount" minOccurs="0"/>',
      '            <xsd:element name="Item" type="tns:BaseItem" minOccurs="0"/>',
      '            <xsd:element name="Payload" type="xsd:base64Binary" minOccurs="0"/>',
      '            <xsd:element name="Restricted" type="tns:PositiveIntRestriction" minOccurs="0"/>',
      '            <xsd:element name="DecVal" type="xsd:decimal" minOccurs="0"/>',
      '            <xsd:element name="DblVal" type="xsd:double" minOccurs="0"/>',
      '            <xsd:element name="When" type="xsd:dateTime" minOccurs="0"/>',
      '            <xsd:element name="AnyBag" type="xsd:anyType" minOccurs="0"/>',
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
      '  <wsdl:portType name="SchemaSerPortType">',
      '    <wsdl:operation name="Ping">',
      '      <wsdl:input message="tns:PingIn"/>',
      '      <wsdl:output message="tns:PingOut"/>',
      "    </wsdl:operation>",
      "  </wsdl:portType>",
      '  <wsdl:binding name="SchemaSerBinding" type="tns:SchemaSerPortType">',
      '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
      '    <wsdl:operation name="Ping">',
      '      <soap:operation soapAction="urn:schema-ser/Ping" style="document"/>',
      '      <wsdl:input><soap:body use="literal"/></wsdl:input>',
      '      <wsdl:output><soap:body use="literal"/></wsdl:output>',
      "    </wsdl:operation>",
      "  </wsdl:binding>",
      '  <wsdl:service name="SchemaSerService">',
      '    <wsdl:port name="SchemaSerPort" binding="tns:SchemaSerBinding">',
      '      <soap:address location="http://example.org/schema-ser"/>',
      "    </wsdl:port>",
      "  </wsdl:service>",
      "</wsdl:definitions>"
    ),
    collapse = "\n"
  )
}

make_schema_ser_transport <- function() {
  function(req) {
    resp <- paste0(
      '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
      '<soap:Body><PingResponse xmlns="urn:schema-ser"><Ok>true</Ok></PingResponse></soap:Body>',
      "</soap:Envelope>"
    )
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(resp)
    )
  }
}

test_that("#101: dynamic client, from_list, soap_object, and inheritance serialize in xs:sequence order", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_schema_serialization_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  svc <- soap_client(wsdl, transport = make_schema_ser_transport())
  svc$client$Ping(
    L = list(Qty = 3L, Sku = "x"),
    Amount = 1L,
    NilIds = 10L,
    A = "a"
  )
  doc <- xml2::read_xml(svc$client$last_request$body)
  ns <- c(soap = "http://schemas.xmlsoap.org/soap/envelope/", tns = "urn:schema-ser")
  ping_node <- xml2::xml_find_first(doc, ".//tns:Ping", ns)
  expect_equal(xml2::xml_name(xml2::xml_children(ping_node)), c("A", "Amount", "NilIds", "L"))

  l_node <- xml2::xml_find_first(ping_node, "./tns:L", ns)
  expect_equal(xml2::xml_name(xml2::xml_children(l_node)), c("Sku", "Qty"))

  # Out-of-order soap_object after field mutation still serializes in schema order
  line_obj <- svc$factory$create("Line", Qty = 2L, Sku = "y")
  line_obj$Color <- NULL
  # Append Sku at end after removing to force out-of-order names
  line_obj$Sku <- NULL
  line_obj$Sku <- "z"
  expect_equal(names(line_obj)[length(line_obj)], "Sku")

  svc$client$Ping(A = "a", Amount = 1L, NilIds = 1L, L = line_obj)
  doc2 <- xml2::read_xml(svc$client$last_request$body)
  l_node2 <- xml2::xml_find_first(doc2, ".//tns:L", ns)
  expect_equal(xml2::xml_name(xml2::xml_children(l_node2)), c("Sku", "Qty"))

  # Factory$from_list() builds fields in schema order
  from_l <- svc$factory$from_list(list(Qty = 5L, Sku = "k"), "Line")
  expect_equal(names(from_l), c("tags", "rank", "Sku", "Qty", "Color"))

  # Inherited complexContent/extension: base elements first, then derived
  derived_obj <- svc$factory$from_list(
    list(ExtraFlag = TRUE, BaseName = "bn", ExtraCode = "ec", BaseId = 7L),
    "DerivedItem"
  )
  expect_equal(names(derived_obj), c("BaseId", "BaseName", "ExtraCode", "ExtraFlag"))
  svc$client$Ping(A = "a", Amount = 1L, NilIds = 1L, Item = derived_obj)
  doc3 <- xml2::read_xml(svc$client$last_request$body)
  item_node <- xml2::xml_find_first(doc3, ".//tns:Item", ns)
  expect_equal(xml2::xml_attr(item_node, "type"), "tns:DerivedItem")
  expect_equal(xml2::xml_name(xml2::xml_children(item_node)), c("BaseId", "BaseName", "ExtraCode", "ExtraFlag"))
})

test_that("#102: type-aware scalar formatting handles integers, decimals, doubles, and POSIXct", {
  # Direct unit checks on soap_format_scalar
  expect_equal(soapr:::soap_format_scalar(100000, "xsd:int"), "100000")
  expect_equal(soapr:::soap_format_scalar(100000, "xsd:decimal"), "100000")
  expect_equal(soapr:::soap_format_scalar(100000, NULL), "100000")
  expect_equal(soapr:::soap_format_scalar(Inf, "xsd:double"), "INF")
  expect_equal(soapr:::soap_format_scalar(-Inf, "xsd:float"), "-INF")
  expect_equal(soapr:::soap_format_scalar(NaN, "xsd:double"), "NaN")

  dbl_str <- soapr:::soap_format_scalar(0.1 + 0.2, "xsd:double")
  expect_identical(as.numeric(dbl_str), 0.1 + 0.2)
  expect_equal(soapr:::soap_format_scalar(0.1 + 0.2, "xsd:decimal"), "0.3")

  expect_error(
    soapr:::soap_format_scalar(1.5, "xsd:int", field_name = "Amount"),
    class = "soap_type_error",
    regexp = "Amount.*int"
  )
  expect_error(
    soapr:::soap_format_scalar(Inf, "xsd:decimal", field_name = "DecVal"),
    class = "soap_type_error"
  )

  t_ms <- as.POSIXct("2025-01-01 12:00:05.123", tz = "UTC")
  expect_equal(soapr:::soap_format_scalar(t_ms, "xsd:dateTime"), "2025-01-01T12:00:05.123Z")
  t_exact <- as.POSIXct("2025-01-01 12:00:05", tz = "UTC")
  expect_equal(soapr:::soap_format_scalar(t_exact, "xsd:dateTime"), "2025-01-01T12:00:05Z")

  # End-to-end through dynamic client (including simpleType restriction to xsd:int)
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_schema_serialization_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  svc <- soap_client(wsdl, transport = make_schema_ser_transport())
  svc$client$Ping(
    A = "a",
    Amount = 100000,
    NilIds = 1L,
    Restricted = 100000,
    DecVal = 100000,
    DblVal = Inf,
    When = t_ms
  )
  doc <- xml2::read_xml(svc$client$last_request$body)
  ns <- c(tns = "urn:schema-ser")
  expect_equal(xml2::xml_text(xml2::xml_find_first(doc, ".//tns:Amount", ns)), "100000")
  expect_equal(xml2::xml_text(xml2::xml_find_first(doc, ".//tns:Restricted", ns)), "100000")
  expect_equal(xml2::xml_text(xml2::xml_find_first(doc, ".//tns:DecVal", ns)), "100000")
  expect_equal(xml2::xml_text(xml2::xml_find_first(doc, ".//tns:DblVal", ns)), "INF")
  expect_equal(xml2::xml_text(xml2::xml_find_first(doc, ".//tns:When", ns)), "2025-01-01T12:00:05.123Z")

  expect_error(
    svc$client$Ping(A = "a", Amount = 1.5, NilIds = 1L),
    class = "soap_type_error",
    regexp = "Amount.*int"
  )
  expect_error(
    svc$client$Ping(A = "a", Amount = 1L, NilIds = 1L, Restricted = 2.5),
    class = "soap_type_error",
    regexp = "Restricted.*int"
  )
})

test_that("#103: atomic vectors, length-0 vectors, finite maxOccurs, raw, and attributes", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_schema_serialization_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  svc <- soap_client(wsdl, transport = make_schema_ser_transport())

  # Repeated atomic vector + finite maxOccurs > 1 + NA in nillable vs non-nillable
  svc$client$Ping(
    A = "a",
    Amount = 1L,
    Ids = c(1, NA, 3),
    LimitedIds = c(10, 20),
    NilIds = c(7, NA, 9),
    Payload = charToRaw("hi")
  )
  doc <- xml2::read_xml(svc$client$last_request$body)
  ns <- c(tns = "urn:schema-ser")
  expect_equal(xml2::xml_text(xml2::xml_find_all(doc, ".//tns:Ids", ns)), c("1", "3"))
  expect_equal(xml2::xml_text(xml2::xml_find_all(doc, ".//tns:LimitedIds", ns)), c("10", "20"))
  nil_nodes <- xml2::xml_find_all(doc, ".//tns:NilIds", ns)
  expect_length(nil_nodes, 3L)
  expect_equal(xml2::xml_text(nil_nodes[c(1L, 3L)]), c("7", "9"))
  expect_equal(xml2::xml_attr(nil_nodes[[2L]], "nil"), "true")
  expect_equal(
    xml2::xml_text(xml2::xml_find_first(doc, ".//tns:Payload", ns)),
    soapr:::soap_base64_encode(charToRaw("hi"))
  )

  # Length-0 atomic vectors are omitted (no empty <Ids/> or <A/>)
  svc$client$Ping(
    A = "a",
    Amount = 1L,
    Ids = integer(0),
    NilIds = 1L,
    Payload = raw(0)
  )
  doc_empty <- xml2::read_xml(svc$client$last_request$body)
  expect_length(xml2::xml_find_all(doc_empty, ".//tns:Ids", ns), 0L)
  # raw(0) is still serialized as empty base64Binary element
  expect_length(xml2::xml_find_all(doc_empty, ".//tns:Payload", ns), 1L)

  # Cardinality error when maxOccurs = 1 receives vector or unnamed list > 1
  expect_error(
    svc$client$Ping(A = c("a", "b"), Amount = 1L, NilIds = 1L),
    class = "soap_type_error",
    regexp = "Field 'A' accepts a single value"
  )
  expect_error(
    svc$client$Ping(A = "a", Amount = list(1L, 2L), NilIds = 1L),
    class = "soap_type_error",
    regexp = "Field 'Amount' accepts a single value"
  )

  # Attributes: xsd:list space-joins, scalar attribute rejects length > 1
  svc$client$Ping(
    A = "a",
    Amount = 1L,
    NilIds = 1L,
    L = list(Sku = "x", Qty = 1L, tags = c("fast", "sale"), rank = 100000)
  )
  doc_attr <- xml2::read_xml(svc$client$last_request$body)
  l_node <- xml2::xml_find_first(doc_attr, ".//tns:L", ns)
  expect_equal(xml2::xml_attr(l_node, "tags"), "fast sale")
  expect_equal(xml2::xml_attr(l_node, "rank"), "100000")

  expect_error(
    svc$client$Ping(
      A = "a",
      Amount = 1L,
      NilIds = 1L,
      L = list(Sku = "x", Qty = 1L, rank = c(1L, 2L))
    ),
    class = "soap_type_error",
    regexp = "Attribute 'rank' accepts a single value"
  )
})

test_that("#110: simpleContent plain lists, unknown fields, strict opt-out, and anyType fallback", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_schema_serialization_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  svc <- soap_client(wsdl, transport = make_schema_ser_transport())

  # Plain list for simpleContent complexType
  svc$client$Ping(
    A = "a",
    Amount = 1L,
    NilIds = 1L,
    Price = list(currency = "USD", scale = 100000, value = 12.5)
  )
  doc <- xml2::read_xml(svc$client$last_request$body)
  ns <- c(tns = "urn:schema-ser")
  price_node <- xml2::xml_find_first(doc, ".//tns:Price", ns)
  expect_equal(xml2::xml_text(price_node), "12.5")
  expect_equal(xml2::xml_attr(price_node, "currency"), "USD")
  expect_equal(xml2::xml_attr(price_node, "scale"), "100000")

  # Nested enum validation on plain list
  expect_error(
    svc$client$Ping(A = "a", Amount = 1L, NilIds = 1L, L = list(Sku = "x", Qty = 1L, Color = "GREEN")),
    class = "soap_type_error",
    regexp = "Invalid value 'GREEN'"
  )

  # Unknown fields in nested plain list & from_list() raise soap_type_error
  expect_error(
    svc$client$Ping(A = "a", Amount = 1L, NilIds = 1L, L = list(Sku = "x", Qty = 1L, Bogus = 1)),
    class = "soap_type_error",
    regexp = "Unknown field\\(s\\) 'Bogus'"
  )
  expect_error(
    svc$factory$from_list(list(Sku = "x", Qty = 1L, Bogus = 1), "Line"),
    class = "soap_type_error",
    regexp = "Unknown field\\(s\\) 'Bogus'"
  )

  # Opt-out via soapr.strict_fields = FALSE
  old_opt <- options(soapr.strict_fields = FALSE)
  on.exit(options(old_opt), add = TRUE)
  svc$client$Ping(A = "a", Amount = 1L, NilIds = 1L, L = list(Qty = 1L, Bogus = "extra", Sku = "x"))
  doc_lenient <- xml2::read_xml(svc$client$last_request$body)
  l_node <- xml2::xml_find_first(doc_lenient, ".//tns:L", ns)
  expect_equal(xml2::xml_name(xml2::xml_children(l_node)), c("Sku", "Qty", "Bogus"))

  # anyType fallback preserves caller field names
  svc$client$Ping(
    A = "a",
    Amount = 1L,
    NilIds = 1L,
    AnyBag = list(Z = "last", A = 100000)
  )
  doc_any <- xml2::read_xml(svc$client$last_request$body)
  any_node <- xml2::xml_find_first(doc_any, ".//tns:AnyBag", ns)
  expect_equal(xml2::xml_name(xml2::xml_children(any_node)), c("Z", "A"))
  expect_equal(xml2::xml_text(xml2::xml_find_first(any_node, "./tns:A", ns)), "100000")
})
