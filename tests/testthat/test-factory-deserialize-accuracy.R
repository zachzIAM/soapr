make_accuracy_wsdl <- function() {
  paste(
    c(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"',
      '  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
      '  xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
      '  xmlns:tns="urn:acc"',
      '  targetNamespace="urn:acc">',
      "  <wsdl:types>",
      '    <xsd:schema targetNamespace="urn:acc" elementFormDefault="qualified">',
      '      <xsd:simpleType name="CurrencyAmount">',
      '        <xsd:restriction base="xsd:decimal">',
      '          <xsd:fractionDigits value="2"/>',
      "        </xsd:restriction>",
      "      </xsd:simpleType>",
      '      <xsd:simpleType name="PositiveAmount">',
      '        <xsd:restriction base="tns:CurrencyAmount">',
      '          <xsd:minInclusive value="0"/>',
      "        </xsd:restriction>",
      "      </xsd:simpleType>",
      '      <xsd:simpleType name="StatusEnum">',
      '        <xsd:restriction base="xsd:string">',
      '          <xsd:enumeration value="OPEN"/>',
      '          <xsd:enumeration value="CLOSED"/>',
      "        </xsd:restriction>",
      "      </xsd:simpleType>",
      '      <xsd:simpleType name="AttrCount">',
      '        <xsd:restriction base="xsd:int"/>',
      "      </xsd:simpleType>",
      '      <xsd:complexType name="Item">',
      "        <xsd:sequence>",
      '          <xsd:element name="Sku" type="xsd:string"/>',
      '          <xsd:element name="Qty" type="xsd:int" default="1"/>',
      "        </xsd:sequence>",
      "      </xsd:complexType>",
      '      <xsd:complexType name="Order">',
      "        <xsd:sequence>",
      '          <xsd:element name="Items" type="tns:Item" minOccurs="0" maxOccurs="unbounded"/>',
      '          <xsd:element name="Phone" type="xsd:string" minOccurs="0" maxOccurs="5"/>',
      '          <xsd:element name="Blob" type="xsd:base64Binary" minOccurs="0"/>',
      '          <xsd:element name="Amount" type="tns:PositiveAmount" minOccurs="0"/>',
      '          <xsd:element name="Status" type="tns:StatusEnum" minOccurs="0"/>',
      '          <xsd:element name="BigInt" type="xsd:integer" minOccurs="0"/>',
      '          <xsd:element name="Flag" type="xsd:boolean" minOccurs="0"/>',
      '          <xsd:element name="SingleItem" type="tns:Item" minOccurs="0"/>',
      "        </xsd:sequence>",
      '        <xsd:attribute name="ver" type="xsd:int" default="2"/>',
      '        <xsd:attribute name="count" type="tns:AttrCount" use="optional"/>',
      "      </xsd:complexType>",
      '      <xsd:element name="GetOrder">',
      "        <xsd:complexType>",
      "          <xsd:sequence>",
      '            <xsd:element name="Id" type="xsd:string"/>',
      '            <xsd:element name="Filter" type="tns:Item" minOccurs="0"/>',
      "          </xsd:sequence>",
      "        </xsd:complexType>",
      "      </xsd:element>",
      '      <xsd:element name="GetOrderResponse">',
      "        <xsd:complexType>",
      "          <xsd:sequence>",
      '            <xsd:element name="Order" type="tns:Order"/>',
      "          </xsd:sequence>",
      "        </xsd:complexType>",
      "      </xsd:element>",
      "    </xsd:schema>",
      "  </wsdl:types>",
      '  <wsdl:message name="GetOrderIn"><part name="parameters" element="tns:GetOrder"/></wsdl:message>',
      '  <wsdl:message name="GetOrderOut"><part name="parameters" element="tns:GetOrderResponse"/></wsdl:message>',
      '  <wsdl:portType name="AccPortType">',
      '    <wsdl:operation name="GetOrder">',
      '      <wsdl:input message="tns:GetOrderIn"/>',
      '      <wsdl:output message="tns:GetOrderOut"/>',
      "    </wsdl:operation>",
      "  </wsdl:portType>",
      '  <wsdl:binding name="AccBinding" type="tns:AccPortType">',
      '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
      '    <wsdl:operation name="GetOrder">',
      '      <soap:operation soapAction="urn:acc/GetOrder"/>',
      '      <wsdl:input><soap:body use="literal"/></wsdl:input>',
      '      <wsdl:output><soap:body use="literal"/></wsdl:output>',
      "    </wsdl:operation>",
      "  </wsdl:binding>",
      '  <wsdl:service name="AccService">',
      '    <wsdl:port name="AccPort" binding="tns:AccBinding">',
      '      <soap:address location="http://example.org/acc"/>',
      "    </wsdl:port>",
      "  </wsdl:service>",
      "</wsdl:definitions>"
    ),
    collapse = "\n"
  )
}

test_that("#117: Factory$create() and from_list() guard NA_character_ defaults", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_accuracy_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  svc <- soap_client(wsdl, transport = function(req) stop("unused"))
  ord <- svc$factory$create("Order")
  expect_identical(ord$Items, list())
  expect_identical(ord$Phone, list())
  expect_true("Blob" %in% names(ord))
  expect_true(is.na(ord$Blob))
  expect_identical(ord$ver, 2L)

  ord2 <- svc$factory$from_list(list(), "Order")
  expect_identical(ord2$Items, list())
  expect_identical(ord2$Phone, list())
  expect_true("Blob" %in% names(ord2))
  expect_true(is.na(ord2$Blob))
  expect_identical(ord2$ver, 2L)

  item <- svc$factory$create("Item", Sku = "A")
  expect_identical(item$Qty, 1L)
})

test_that("#119, #107, #121: finite maxOccurs, lenient deserialization, type accuracy, and print fixes", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_accuracy_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  resp_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/" ',
    'xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">',
    '<soap:Body><GetOrderResponse xmlns="urn:acc">',
    '<Order ver="3" count="7">',
    "<Phone>111</Phone><Phone>222</Phone><Phone>333</Phone>",
    "<Amount>12.34</Amount>",
    "<Status>OUT_OF_SCHEMA_ENUM</Status>",
    "<BigInt>3000000000</BigInt>",
    "<Flag>yes</Flag>",
    "</Order></GetOrderResponse></soap:Body></soap:Envelope>"
  )
  tx <- function(req) {
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(resp_xml)
    )
  }

  pkg_root <- tempfile("soapr_acc_")
  dir.create(pkg_root)
  on.exit(unlink(pkg_root, recursive = TRUE), add = TRUE)
  soap_generate(wsdl, package_name = "AccPkg", path = pkg_root, quiet = TRUE)
  pkgload::load_all(file.path(pkg_root, "AccPkg"), quiet = TRUE)
  on.exit(pkgload::unload("AccPkg"), add = TRUE)

  dyn_svc <- soap_client(wsdl, transport = tx)
  stat_cli <- AccPkg::new_client(transport = tx)

  # Plain named list accepted by static client; empty list() rejected for scalar complex arg
  expect_error(stat_cli$GetOrder(Id = "1", Filter = list()), class = "soap_type_error")
  dyn_res <- dyn_svc$client$GetOrder(Id = "1", Filter = list(Sku = "x", Qty = 2L))
  stat_res <- stat_cli$GetOrder(Id = "1", Filter = list(Sku = "x", Qty = 2L))

  for (res in list(dyn_res, stat_res)) {
    ord <- res$Order
    expect_identical(ord$Phone, list("111", "222", "333"))
    expect_identical(ord$Items, list())
    expect_identical(ord$Amount, 12.34)
    expect_identical(ord$count, 7L)
    expect_identical(ord$ver, 3L)
    expect_identical(ord$Status, "OUT_OF_SCHEMA_ENUM")
    expect_true(inherits(ord$BigInt, "integer64"))
    expect_identical(as.character(ord$BigInt), "3000000000")
    expect_identical(ord$Flag, NA)
  }

  # print() / describe_type() / describe_operation() indicate finite maxOccurs > 1
  desc_out <- paste(utils::capture.output(dyn_svc$factory$describe_type("Order")), collapse = "\n")
  expect_match(desc_out, "\\[max 5\\]")
  expect_true(soapr:::soap_item_is_required(list(name = "X", minOccurs = NA_character_)))
  expect_false(soapr:::soap_item_is_required(list(name = "X", minOccurs = "0")))
  expect_false(soapr:::soap_item_is_required(list(name = "a", use = "optional")))

  # xsd:boolean edge cases
  expect_identical(soapr:::soap_convert_builtin_type(c("true", "1", "false", "0", "", "yes"), "xsd:boolean"),
                   c(TRUE, TRUE, FALSE, FALSE, NA, NA))

  # #107: unexpected constructor errors propagate with type context
  boom_hook <- function(t_name, obj, cand = NULL, validate = FALSE) stop("boom")
  node <- xml2::xml_find_first(xml2::read_xml(resp_xml), ".//*[local-name()='Order']")
  expect_error(
    soapr:::soap_deserialize(node, "Order", dyn_svc$factory$types, instantiate_complex = boom_hook),
    regexp = "Order"
  )

  # Issue 107 + 127: soap_type_error falls back per node with optional lenient warning
  type_err_hook <- function(t_name, obj, cand = NULL, validate = FALSE) {
    soapr:::soap_abort_type("simulated type mismatch", type_name = t_name)
  }
  old_opt <- getOption("soapr.warn_lenient")
  options(soapr.warn_lenient = TRUE)
  on.exit(options(soapr.warn_lenient = old_opt), add = TRUE)
  expect_warning(
    lenient_obj <- soapr:::soap_deserialize(
      node,
      "Order",
      dyn_svc$factory$types,
      instantiate_complex = type_err_hook
    ),
    regexp = "Lenient deserialization fallback for type 'Order'"
  )
  expect_s3_class(lenient_obj, "soap_object")
  expect_identical(attr(lenient_obj, "soap_type"), "Order")

  # Issue 121: dynamic deserialization of repeated plain lists and NULL xsi:nil retention
  dyn_xml <- paste0(
    '<Root xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="urn:acc">',
    "<Row><A>1</A></Row><Row><A>2</A></Row>",
    '<NilObj xsi:type="tns:Item" xsi:nil="true"/>',
    "</Root>"
  )
  dyn_doc <- xml2::read_xml(dyn_xml)
  dyn_obj <- soapr:::soap_deserialize_dynamic(dyn_doc, "Root", dyn_svc$factory$types)
  expect_length(dyn_obj$Row, 2L)
  expect_identical(dyn_obj$Row[[1L]]$A, "1")
  expect_identical(dyn_obj$Row[[2L]]$A, "2")
  expect_true("NilObj" %in% names(dyn_obj))
  expect_null(dyn_obj$NilObj)

  # Issue 121: print formatting for single UTC timezone and soap_nil
  sample_obj <- structure(
    list(
      Ts = as.POSIXct("2025-01-15 12:34:56", tz = "UTC"),
      Nil = soap_nil()
    ),
    class = c("soap_object", "list"),
    soap_type = "Order"
  )
  printed <- paste(utils::capture.output(print(sample_obj)), collapse = "\n")
  expect_false(grepl("UTC UTC", printed, fixed = TRUE))
  expect_match(printed, "UTC")
  expect_match(printed, "<soap_nil>")
})
