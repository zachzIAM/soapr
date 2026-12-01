test_that("WSDLParser QName registry separates elements/types, resolves prefixes, and extracts output_element", {
  tmp_dir <- tempfile("soapr_qname_reg_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  billing_xsd <- '<?xml version="1.0" encoding="UTF-8"?>
<xsd:schema xmlns:xsd="http://www.w3.org/2001/XMLSchema"
            xmlns:tns="urn:example:billing"
            targetNamespace="urn:example:billing"
            elementFormDefault="qualified"
            attributeFormDefault="unqualified">
  <xsd:simpleType name="Status">
    <xsd:restriction base="xsd:string">
      <xsd:enumeration value="PENDING"/>
      <xsd:enumeration value="PAID"/>
    </xsd:restriction>
  </xsd:simpleType>

  <xsd:complexType name="BaseDoc">
    <xsd:sequence>
      <xsd:element name="DocId" type="xsd:string"/>
    </xsd:sequence>
  </xsd:complexType>

  <xsd:complexType name="Header">
    <xsd:sequence>
      <xsd:element name="InvoiceId" type="xsd:string"/>
      <xsd:element name="TaxRate" type="xsd:double"/>
    </xsd:sequence>
    <xsd:attribute name="region" type="xsd:string"/>
  </xsd:complexType>

  <xsd:element name="BillingReq" type="tns:Header"/>

  <xsd:element name="OperationOut">
    <xsd:complexType>
      <xsd:sequence>
        <xsd:element name="BillingRef" type="xsd:string"/>
        <xsd:element name="Doc" type="tns:BaseDoc" nillable="true"/>
      </xsd:sequence>
    </xsd:complexType>
  </xsd:element>
</xsd:schema>'

  shipping_xsd <- '<?xml version="1.0" encoding="UTF-8"?>
<xsd:schema xmlns:xsd="http://www.w3.org/2001/XMLSchema"
            xmlns:tns="urn:example:shipping"
            targetNamespace="urn:example:shipping"
            elementFormDefault="unqualified"
            attributeFormDefault="qualified">
  <xsd:complexType name="Status">
    <xsd:sequence>
      <xsd:element name="Code" type="xsd:int"/>
      <xsd:element name="Message" type="xsd:string"/>
    </xsd:sequence>
  </xsd:complexType>

  <xsd:complexType name="Header">
    <xsd:sequence>
      <xsd:element name="Carrier" type="xsd:string"/>
      <xsd:element name="TrackingNo" type="xsd:int"/>
    </xsd:sequence>
    <xsd:attribute name="priority" type="xsd:boolean"/>
  </xsd:complexType>

  <xsd:element name="ShippingReq" type="tns:Header"/>

  <xsd:element name="OperationOut">
    <xsd:complexType>
      <xsd:sequence>
        <xsd:element name="TrackingCode" type="xsd:int"/>
        <xsd:element name="Status" type="tns:Status"/>
      </xsd:sequence>
    </xsd:complexType>
  </xsd:element>
</xsd:schema>'

  writeLines(billing_xsd, file.path(tmp_dir, "billing.xsd"))
  writeLines(shipping_xsd, file.path(tmp_dir, "shipping.xsd"))

  wsdl_xml <- '<?xml version="1.0" encoding="UTF-8"?>
<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"
             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"
             xmlns:xsd="http://www.w3.org/2001/XMLSchema"
             xmlns:tns="urn:example:orders"
             xmlns:bill="urn:example:billing"
             xmlns:ship="urn:example:shipping"
             targetNamespace="urn:example:orders">
  <types>
    <xsd:schema targetNamespace="urn:example:orders"
                elementFormDefault="qualified">
      <xsd:import namespace="urn:example:billing" schemaLocation="billing.xsd"/>
      <xsd:import namespace="urn:example:shipping" schemaLocation="shipping.xsd"/>

      <!-- Global element sharing exact name with complexType in same namespace -->
      <xsd:element name="Order" type="tns:Order"/>
      <xsd:complexType name="Order">
        <xsd:sequence>
          <xsd:element name="OrderId" type="xsd:string"/>
          <xsd:element name="Billing" type="bill:Header"/>
          <xsd:element name="Shipping" type="ship:Header"/>
          <xsd:element name="PayStatus" type="bill:Status"/>
          <xsd:element name="ShipStatus" type="ship:Status"/>
        </xsd:sequence>
      </xsd:complexType>

      <xsd:complexType name="SpecialDoc">
        <xsd:complexContent>
          <xsd:extension base="bill:BaseDoc">
            <xsd:sequence>
              <xsd:element name="SignedBy" type="xsd:string"/>
            </xsd:sequence>
          </xsd:extension>
        </xsd:complexContent>
      </xsd:complexType>

      <xsd:element name="SubmitOrder">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="Order" type="tns:Order"/>
            <xsd:element name="Doc" type="bill:BaseDoc" minOccurs="0" nillable="true"/>
          </xsd:sequence>
        </xsd:complexType>
      </xsd:element>

      <xsd:element name="SubmitOrderResponse">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="Accepted" type="xsd:boolean"/>
            <xsd:element name="Doc" type="bill:BaseDoc" nillable="true"/>
          </xsd:sequence>
        </xsd:complexType>
      </xsd:element>
    </xsd:schema>
  </types>

  <message name="SubmitOrderIn"><part name="parameters" element="tns:SubmitOrder"/></message>
  <message name="SubmitOrderOut"><part name="parameters" element="tns:SubmitOrderResponse"/></message>
  <message name="BillingIn"><part name="parameters" element="bill:BillingReq"/></message>
  <message name="BillingOut"><part name="parameters" element="bill:OperationOut"/></message>
  <message name="ShippingIn"><part name="parameters" element="ship:ShippingReq"/></message>
  <message name="ShippingOut"><part name="parameters" element="ship:OperationOut"/></message>

  <portType name="OrdersPortType">
    <operation name="SubmitOrder">
      <input message="tns:SubmitOrderIn"/>
      <output message="tns:SubmitOrderOut"/>
    </operation>
    <operation name="RunBilling">
      <input message="tns:BillingIn"/>
      <output message="tns:BillingOut"/>
    </operation>
    <operation name="RunShipping">
      <input message="tns:ShippingIn"/>
      <output message="tns:ShippingOut"/>
    </operation>
  </portType>

  <binding name="OrdersBinding" type="tns:OrdersPortType">
    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>
    <operation name="SubmitOrder">
      <soap:operation soapAction="urn:example:orders/SubmitOrder"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
    <operation name="RunBilling">
      <soap:operation soapAction="urn:example:orders/RunBilling"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
    <operation name="RunShipping">
      <soap:operation soapAction="urn:example:orders/RunShipping"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
  </binding>

  <service name="OrdersService">
    <port name="OrdersPort" binding="tns:OrdersBinding">
      <soap:address location="https://api.example.com/orders"/>
    </port>
  </service>
</definitions>'

  wsdl_path <- file.path(tmp_dir, "orders.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  parser <- WSDLParser$new(wsdl_path)
  reg <- parser$get_schema_registry()

  # Separated types vs elements & expanded QNames
  expect_true("{urn:example:billing}Header" %in% names(reg$types))
  expect_true("{urn:example:shipping}Header" %in% names(reg$types))
  expect_true("{urn:example:billing}Status" %in% names(reg$types))
  expect_true("{urn:example:shipping}Status" %in% names(reg$types))
  expect_identical(reg$types[["{urn:example:billing}Status"]]$kind, "simple")
  expect_identical(reg$types[["{urn:example:shipping}Status"]]$kind, "complex")

  # Order element and complexType coexist without clobbering complexType
  expect_true("{urn:example:orders}Order" %in% names(reg$types))
  expect_true("{urn:example:orders}Order" %in% names(reg$elements))
  expect_identical(reg$types[["{urn:example:orders}Order"]]$kind, "complex")
  expect_identical(reg$elements[["{urn:example:orders}Order"]]$kind, "element")

  # Operations record both input_element_qname and output_element / output_element_qname
  ops <- parser$get_operations("OrdersBinding")
  expect_identical(ops[["RunBilling"]]$input_element, "BillingReq")
  expect_identical(ops[["RunBilling"]]$input_element_qname, "{urn:example:billing}BillingReq")
  expect_identical(ops[["RunBilling"]]$output_element, "OperationOut")
  expect_identical(ops[["RunBilling"]]$output_element_qname, "{urn:example:billing}OperationOut")
  expect_identical(ops[["RunShipping"]]$output_element_qname, "{urn:example:shipping}OperationOut")

  # Cross-namespace inheritance tracked accurately via base_qname
  expect_identical(reg$types[["{urn:example:orders}SpecialDoc"]]$base_qname, "{urn:example:billing}BaseDoc")

  # Colliding prefix "tns" recorded cleanly while unique "bill"/"ship" resolve unambiguously
  expect_true("tns" %in% names(reg$prefix_collisions))
  expect_identical(reg$namespaces[["bill"]], "urn:example:billing")
  expect_identical(reg$namespaces[["ship"]], "urn:example:shipping")

  # Backward-compatible flat get_type_definitions(): unique bare names, QNames for collisions
  types_flat <- parser$get_type_definitions()
  expect_true("Order" %in% names(types_flat))
  expect_identical(types_flat[["Order"]]$kind, "complex")
  expect_false("Header" %in% names(types_flat))
  expect_true(all(c("{urn:example:billing}Header", "{urn:example:shipping}Header") %in% names(types_flat)))
})

test_that("Dynamic and static clients handle colliding namespaces, disambiguation UX, and output_element parity", {
  skip_if_not_installed("pkgload")

  tmp_dir <- tempfile("soapr_qname_parity_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  billing_xsd <- '<?xml version="1.0" encoding="UTF-8"?>
<xsd:schema xmlns:xsd="http://www.w3.org/2001/XMLSchema"
            xmlns:tns="urn:example:billing"
            targetNamespace="urn:example:billing"
            elementFormDefault="qualified"
            attributeFormDefault="unqualified">
  <xsd:simpleType name="Status">
    <xsd:restriction base="xsd:string">
      <xsd:enumeration value="PENDING"/>
      <xsd:enumeration value="PAID"/>
    </xsd:restriction>
  </xsd:simpleType>

  <xsd:complexType name="BaseDoc">
    <xsd:sequence>
      <xsd:element name="DocId" type="xsd:string"/>
    </xsd:sequence>
  </xsd:complexType>

  <xsd:complexType name="Header">
    <xsd:sequence>
      <xsd:element name="InvoiceId" type="xsd:string"/>
      <xsd:element name="TaxRate" type="xsd:double"/>
    </xsd:sequence>
    <xsd:attribute name="region" type="xsd:string"/>
  </xsd:complexType>

  <xsd:element name="BillingReq" type="tns:Header"/>

  <xsd:element name="OperationOut">
    <xsd:complexType>
      <xsd:sequence>
        <xsd:element name="BillingRef" type="xsd:string"/>
      </xsd:sequence>
    </xsd:complexType>
  </xsd:element>
</xsd:schema>'

  shipping_xsd <- '<?xml version="1.0" encoding="UTF-8"?>
<xsd:schema xmlns:xsd="http://www.w3.org/2001/XMLSchema"
            xmlns:tns="urn:example:shipping"
            targetNamespace="urn:example:shipping"
            elementFormDefault="unqualified"
            attributeFormDefault="qualified">
  <xsd:complexType name="Status">
    <xsd:sequence>
      <xsd:element name="Code" type="xsd:int"/>
      <xsd:element name="Message" type="xsd:string"/>
    </xsd:sequence>
  </xsd:complexType>

  <xsd:complexType name="Header">
    <xsd:sequence>
      <xsd:element name="Carrier" type="xsd:string"/>
      <xsd:element name="TrackingNo" type="xsd:int"/>
    </xsd:sequence>
    <xsd:attribute name="priority" type="xsd:boolean"/>
  </xsd:complexType>

  <xsd:element name="ShippingReq" type="tns:Header"/>

  <xsd:element name="OperationOut">
    <xsd:complexType>
      <xsd:sequence>
        <xsd:element name="TrackingCode" type="xsd:int"/>
        <xsd:element name="Status" type="tns:Status"/>
      </xsd:sequence>
    </xsd:complexType>
  </xsd:element>
</xsd:schema>'

  writeLines(billing_xsd, file.path(tmp_dir, "billing.xsd"))
  writeLines(shipping_xsd, file.path(tmp_dir, "shipping.xsd"))

  wsdl_xml <- '<?xml version="1.0" encoding="UTF-8"?>
<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"
             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"
             xmlns:xsd="http://www.w3.org/2001/XMLSchema"
             xmlns:tns="urn:example:orders"
             xmlns:bill="urn:example:billing"
             xmlns:ship="urn:example:shipping"
             targetNamespace="urn:example:orders">
  <types>
    <xsd:schema targetNamespace="urn:example:orders"
                elementFormDefault="qualified">
      <xsd:import namespace="urn:example:billing" schemaLocation="billing.xsd"/>
      <xsd:import namespace="urn:example:shipping" schemaLocation="shipping.xsd"/>

      <xsd:element name="Order" type="tns:Order"/>
      <xsd:complexType name="Order">
        <xsd:sequence>
          <xsd:element name="OrderId" type="xsd:string"/>
          <xsd:element name="Billing" type="bill:Header"/>
          <xsd:element name="Shipping" type="ship:Header"/>
          <xsd:element name="PayStatus" type="bill:Status"/>
          <xsd:element name="ShipStatus" type="ship:Status"/>
        </xsd:sequence>
      </xsd:complexType>

      <xsd:complexType name="SpecialDoc">
        <xsd:complexContent>
          <xsd:extension base="bill:BaseDoc">
            <xsd:sequence>
              <xsd:element name="SignedBy" type="xsd:string"/>
            </xsd:sequence>
          </xsd:extension>
        </xsd:complexContent>
      </xsd:complexType>

      <xsd:element name="SubmitOrder">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="Order" type="tns:Order"/>
            <xsd:element name="Doc" type="bill:BaseDoc" minOccurs="0" nillable="true"/>
          </xsd:sequence>
        </xsd:complexType>
      </xsd:element>

      <xsd:element name="SubmitOrderResponse">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="Accepted" type="xsd:boolean"/>
            <xsd:element name="Doc" type="bill:BaseDoc" nillable="true"/>
          </xsd:sequence>
        </xsd:complexType>
      </xsd:element>
    </xsd:schema>
  </types>

  <message name="SubmitOrderIn"><part name="parameters" element="tns:SubmitOrder"/></message>
  <message name="SubmitOrderOut"><part name="parameters" element="tns:SubmitOrderResponse"/></message>
  <message name="BillingIn"><part name="parameters" element="bill:BillingReq"/></message>
  <message name="BillingOut"><part name="parameters" element="bill:OperationOut"/></message>
  <message name="ShippingIn"><part name="parameters" element="ship:ShippingReq"/></message>
  <message name="ShippingOut"><part name="parameters" element="ship:OperationOut"/></message>

  <portType name="OrdersPortType">
    <operation name="SubmitOrder">
      <input message="tns:SubmitOrderIn"/>
      <output message="tns:SubmitOrderOut"/>
    </operation>
    <operation name="RunBilling">
      <input message="tns:BillingIn"/>
      <output message="tns:BillingOut"/>
    </operation>
    <operation name="RunShipping">
      <input message="tns:ShippingIn"/>
      <output message="tns:ShippingOut"/>
    </operation>
  </portType>

  <binding name="OrdersBinding" type="tns:OrdersPortType">
    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>
    <operation name="SubmitOrder">
      <soap:operation soapAction="urn:example:orders/SubmitOrder"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
    <operation name="RunBilling">
      <soap:operation soapAction="urn:example:orders/RunBilling"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
    <operation name="RunShipping">
      <soap:operation soapAction="urn:example:orders/RunShipping"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
  </binding>

  <service name="OrdersService">
    <port name="OrdersPort" binding="tns:OrdersBinding">
      <soap:address location="https://api.example.com/orders"/>
    </port>
  </service>
</definitions>'

  wsdl_path <- file.path(tmp_dir, "orders.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  state <- new.env(parent = emptyenv())
  state$requests <- list()
  state$next_xml <- NULL

  mock_transport <- function(req) {
    state$requests[[length(state$requests) + 1L]] <- list(
      action = req$headers[["SOAPAction"]],
      body = req$body$data
    )
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(enc2utf8(state$next_xml))
    )
  }

  svc <- soap_client(wsdl_path, transport = mock_transport)

  # 1. Dynamic Factory unambiguous vs ambiguous UX
  expect_error(
    svc$factory$create("Header"),
    "Type 'Header' is ambiguous across 2 namespaces.*\\{urn:example:billing\\}Header.*\\{urn:example:shipping\\}Header"
  )
  expect_error(
    svc$factory$create("tns:Header"),
    "Type 'Header' is ambiguous across 2 namespaces"
  )
  expect_error(
    svc$describe_type("Status"),
    "Type 'Status' is ambiguous across 2 namespaces"
  )
  expect_error(
    svc$factory$create("Header", ns = "urn:example:unknown"),
    "Available namespace\\(s\\) for 'Header'"
  )

  # All 3 disambiguation syntaxes work
  dyn_bill <- svc$factory$create(
    "Header",
    ns = "urn:example:billing",
    InvoiceId = "INV-1",
    TaxRate = 0.2,
    region = "EU"
  )
  dyn_ship <- svc$factory$create("{urn:example:shipping}Header", Carrier = "UPS", TrackingNo = 77L, priority = TRUE)
  dyn_ship_st <- svc$factory$create("ship:Status", Code = 200L, Message = "Dispatched")
  dyn_order <- svc$factory$create(
    "Order",
    OrderId = "ORD-10",
    Billing = dyn_bill,
    Shipping = dyn_ship,
    PayStatus = "PAID",
    ShipStatus = dyn_ship_st
  )
  dyn_doc <- svc$factory$create("SpecialDoc", DocId = "DOC-1", SignedBy = "Alice")

  expect_identical(attr(dyn_bill, "soap_type"), "Header")
  expect_identical(attr(dyn_bill, "soap_ns"), "urn:example:billing")
  expect_identical(attr(dyn_ship, "soap_type"), "Header")
  expect_identical(attr(dyn_ship, "soap_ns"), "urn:example:shipping")
  expect_identical(attr(dyn_order, "soap_type"), "Order")
  expect_identical(attr(dyn_order, "soap_ns"), "urn:example:orders")

  expect_identical(
    svc$list_namespaces(),
    c(
      tns = "urn:example:orders",
      bill = "urn:example:billing",
      ship = "urn:example:shipping"
    )
  )
  expect_identical(svc$factory$list_namespaces(), svc$list_namespaces())

  # print() and describe_type() surface namespaces clearly
  fac_txt <- paste(capture.output(print(svc$factory)), collapse = "\n")
  expect_match(fac_txt, "Namespaces \\(3\\):")
  expect_match(fac_txt, "\\{urn:example:billing\\}Header")

  desc_bill <- paste(capture.output(svc$describe_type("Header", ns = "urn:example:billing")), collapse = "\n")
  expect_match(desc_bill, "Namespace:\\s+urn:example:billing")
  expect_match(desc_bill, "InvoiceId: string")

  obj_txt <- paste(capture.output(print(dyn_bill)), collapse = "\n")
  expect_match(obj_txt, "<soap_object: Header>\n\\s+Namespace: urn:example:billing")

  # 2. Static Generator: unambiguous bare names + deterministic prefixed colliding names
  pkg_dir <- file.path(tmp_dir, "gen")
  dir.create(pkg_dir)
  soap_generate(wsdl_path, pkg_dir, "OrdersCollisionPkg")
  pkgload::load_all(file.path(pkg_dir, "OrdersCollisionPkg"), quiet = TRUE)
  on.exit(try(pkgload::unload("OrdersCollisionPkg"), silent = TRUE), add = TRUE, after = FALSE)
  ns_env <- asNamespace("OrdersCollisionPkg")

  sc <- ns_env$new_client(transport = mock_transport)
  expect_identical(sc$types$list_namespaces(), svc$list_namespaces())
  expect_true("Order" %in% names(sc$types))
  expect_true(all(c("bill_Header", "ship_Header", "bill_Status", "ship_Status") %in% names(sc$types)))

  stat_bill <- sc$types$bill_Header(InvoiceId = "INV-1", TaxRate = 0.2, region = "EU")
  stat_ship <- sc$types$ship_Header(Carrier = "UPS", TrackingNo = 77L, priority = TRUE)
  stat_ship_st <- sc$types$ship_Status(Code = 200L, Message = "Dispatched")
  stat_order <- sc$types$Order(
    OrderId = "ORD-10",
    Billing = stat_bill,
    Shipping = stat_ship,
    PayStatus = sc$types$bill_Status("PAID"),
    ShipStatus = stat_ship_st
  )
  stat_doc <- sc$types$SpecialDoc(DocId = "DOC-1", SignedBy = "Alice")

  expect_identical(attr(stat_bill, "soap_type"), "Header")
  expect_identical(attr(stat_bill, "soap_ns"), "urn:example:billing")
  expect_identical(attr(stat_ship, "soap_type"), "Header")
  expect_identical(attr(stat_ship, "soap_ns"), "urn:example:shipping")

  # Static TypeFactory inspect supports disambiguated constructor name AND ns/QName
  stat_desc <- paste(capture.output(sc$types$describe_type("bill_Header")), collapse = "\n")
  expect_match(stat_desc, "<Type: Header \\(complex\\)>")
  expect_match(stat_desc, "Namespace:\\s+urn:example:billing")

  state$next_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body><OperationOut><BillingRef>BILL-0</BillingRef></OperationOut></soap:Body>",
    "</soap:Envelope>"
  )
  # Check that operation wrapper resolved global element BillingReq -> complexType Header
  expect_error(
    sc$RunBilling(InvoiceId = "INV-1"),
    NA
  )
  expect_error(
    sc$SubmitOrder(Order = stat_ship),
    "must be of SOAP type '\\{urn:example:orders\\}Order', but got '\\{urn:example:shipping\\}Header'"
  )
  state$requests <- list()

  # 3. Dynamic vs static serialization + response deserialization parity (including xsi:type)
  submit_resp_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/"',
    ' xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance"',
    ' xmlns:ord="urn:example:orders">',
    "<soap:Body>",
    '<SubmitOrderResponse xmlns="urn:example:orders">',
    "<Accepted>true</Accepted>",
    '<Doc xsi:type="ord:SpecialDoc"><DocId>DOC-1</DocId><SignedBy>Alice</SignedBy></Doc>',
    "</SubmitOrderResponse>",
    "</soap:Body></soap:Envelope>"
  )
  state$next_xml <- submit_resp_xml

  dyn_submit <- svc$client$SubmitOrder(Order = dyn_order, Doc = dyn_doc)
  stat_submit <- sc$SubmitOrder(Order = stat_order, Doc = stat_doc)

  expect_identical(
    as.character(xml2::read_xml(state$requests[[1]]$body)),
    as.character(xml2::read_xml(state$requests[[2]]$body))
  )
  expect_identical(attr(dyn_submit$Doc, "soap_type"), "SpecialDoc")
  expect_identical(attr(dyn_submit$Doc, "soap_ns"), "urn:example:orders")
  expect_identical(attr(stat_submit$Doc, "soap_type"), "SpecialDoc")
  expect_identical(attr(stat_submit$Doc, "soap_ns"), "urn:example:orders")
  expect_equal(dyn_submit, stat_submit)

  # Plain nested list coercion disambiguates Header namespaces dynamically via type_qname
  state$requests <- list()
  coerced_res <- svc$client$SubmitOrder(
    Order = list(
      OrderId = "ORD-10",
      Billing = list(InvoiceId = "INV-1", TaxRate = 0.2, region = "EU"),
      Shipping = list(Carrier = "UPS", TrackingNo = 77L, priority = TRUE),
      PayStatus = "PAID",
      ShipStatus = list(Code = 200L, Message = "Dispatched")
    ),
    Doc = dyn_doc
  )
  expect_true(coerced_res$Accepted)
  expect_match(state$requests[[1]]$body, '<InvoiceId xmlns="urn:example:billing">INV-1</InvoiceId>')
  expect_match(state$requests[[1]]$body, 'priority="true"')

  # 4. output_element disambiguates identical body element local name (OperationOut) even without body xmlns
  state$next_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body><OperationOut><BillingRef>BILL-999</BillingRef></OperationOut></soap:Body>",
    "</soap:Envelope>"
  )
  dyn_bill_res <- svc$client$RunBilling(InvoiceId = "INV-1")
  stat_bill_res <- sc$RunBilling(InvoiceId = "INV-1")
  expect_identical(attr(dyn_bill_res, "soap_type"), "OperationOut")
  expect_identical(attr(dyn_bill_res, "soap_ns"), "urn:example:billing")
  expect_identical(dyn_bill_res$BillingRef, "BILL-999")
  expect_equal(dyn_bill_res, stat_bill_res)

  state$next_xml <- paste0(
    '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
    "<soap:Body><OperationOut><TrackingCode>42</TrackingCode>",
    "<Status><Code>1</Code><Message>InTransit</Message></Status>",
    "</OperationOut></soap:Body>",
    "</soap:Envelope>"
  )
  dyn_ship_res <- svc$client$RunShipping(Carrier = "DHL")
  stat_ship_res <- sc$RunShipping(Carrier = "DHL")
  expect_identical(attr(dyn_ship_res, "soap_type"), "OperationOut")
  expect_identical(attr(dyn_ship_res, "soap_ns"), "urn:example:shipping")
  expect_identical(dyn_ship_res$TrackingCode, 42L)
  expect_identical(attr(dyn_ship_res$Status, "soap_type"), "Status")
  expect_identical(attr(dyn_ship_res$Status, "soap_ns"), "urn:example:shipping")
  expect_identical(dyn_ship_res$Status$Code, 1L)
  expect_equal(dyn_ship_res, stat_ship_res)

  # 5. Generated package with disambiguated colliding constructors passes R CMD check
  if (identical(Sys.getenv("NOT_CRAN"), "true") && requireNamespace("rcmdcheck", quietly = TRUE)) {
    pkg_check_dir <- file.path(tmp_dir, "gen", "OrdersCollisionPkg")
    check_out <- tempfile("soapr_qname_rcmdcheck_")
    dir.create(check_out, recursive = TRUE)
    on.exit(unlink(check_out, recursive = TRUE), add = TRUE)
    old_r_tests <- Sys.getenv("R_TESTS", unset = NA_character_)
    if (!is.na(old_r_tests)) {
      Sys.unsetenv("R_TESTS")
      on.exit(Sys.setenv(R_TESTS = old_r_tests), add = TRUE)
    }
    chk <- rcmdcheck::rcmdcheck(
      path = pkg_check_dir,
      args = c("--no-manual"),
      check_dir = check_out,
      quiet = TRUE,
      error_on = "never"
    )
    expect_length(chk$errors, 0L)
    expect_length(chk$warnings, 0L)
    expect_length(chk$notes, 0L)
  }
})

test_that("list_namespaces() handles single-namespace, unbound, and empty schemas cleanly", {
  skip_if_not_installed("pkgload")

  tmp_dir <- tempfile("soapr_list_ns_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # 1. Single-namespace WSDL (specific prefix preferred over generic tns)
  single_wsdl <- test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  svc_single <- soap_client(single_wsdl)
  expect_identical(
    svc_single$list_namespaces(),
    c(bdti = "http://barra.com/cp/bdti")
  )
  expect_identical(svc_single$factory$list_namespaces(), svc_single$list_namespaces())

  # 2. Unbound inline schema namespace (no xmlns:<prefix> bound) -> "" name & deduplication
  unbound_wsdl <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'xmlns:tns="urn:unbound:root" ',
    'targetNamespace="urn:unbound:root">',
    "<types>",
    '<xsd:schema targetNamespace="urn:unbound:alpha">',
    '<xsd:complexType name="A1"><xsd:sequence>',
    '<xsd:element name="x" type="xsd:string"/></xsd:sequence></xsd:complexType>',
    '<xsd:complexType name="A2"><xsd:sequence><xsd:element name="y" type="xsd:int"/></xsd:sequence></xsd:complexType>',
    "</xsd:schema>",
    "</types>",
    '<message name="PingIn"/>',
    '<portType name="PT"><operation name="Ping"><input message="tns:PingIn"/></operation></portType>',
    '<binding name="B" type="tns:PT">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<operation name="Ping"><soap:operation soapAction="urn:Ping"/></operation></binding>',
    '<service name="S"><port name="P" binding="tns:B">',
    '<soap:address location="https://example.com/soap"/></port></service>',
    "</definitions>"
  )
  unbound_path <- file.path(tmp_dir, "unbound.wsdl")
  writeLines(unbound_wsdl, unbound_path)
  svc_unbound <- soap_client(unbound_path)
  expected_unbound <- c("urn:unbound:alpha")
  names(expected_unbound) <- ""
  expect_identical(svc_unbound$list_namespaces(), expected_unbound)

  # Static parity for single/unbound
  pkg_dir <- file.path(tmp_dir, "gen")
  dir.create(pkg_dir)
  soap_generate(unbound_path, pkg_dir, "UnboundNsPkg")
  pkgload::load_all(file.path(pkg_dir, "UnboundNsPkg"), quiet = TRUE)
  on.exit(try(pkgload::unload("UnboundNsPkg"), silent = TRUE), add = TRUE, after = FALSE)
  expect_identical(asNamespace("UnboundNsPkg")$new_client()$types$list_namespaces(), expected_unbound)

  # 3. Minimal schema + empty schema
  multi_svc <- soap_client(test_path("testdata", "valid_wsdls", "MultiService.xml"))
  expect_identical(multi_svc$list_namespaces(), c(tns = "http://example.org/"))
  expect_identical(multi_svc$factory$list_namespaces(), c(tns = "http://example.org/"))
  empty_factory <- Factory$new(list(get_type_definitions = function() list()))
  expect_identical(empty_factory$list_namespaces(), character(0))
})
