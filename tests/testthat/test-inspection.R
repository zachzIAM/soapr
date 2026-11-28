test_that("Service, Client, Factory, and soap_object print() and describe_*() work cleanly", {
  wsdl_path <- testthat::test_path("testdata/valid_wsdls/MultiService.xml")
  svc <- Service$new(wsdl_path)

  svc_out <- paste(capture.output(ret_svc <- print(svc)), collapse = "\n")
  expect_identical(ret_svc, svc)
  expect_match(svc_out, "<soapr::Service>")
  expect_match(svc_out, "Service:\\s+ServiceA \\(available: ServiceA, ServiceB\\)")
  expect_match(svc_out, "Port:\\s+PortA \\(SOAP 1\\.1\\)")
  expect_match(svc_out, "Operations:\\s+1")

  client_out <- paste(capture.output(ret_cli <- print(svc$client)), collapse = "\n")
  expect_identical(ret_cli, svc$client)
  expect_match(client_out, "<soapr::Client>")
  expect_match(client_out, "Operations \\(1\\):")
  expect_match(client_out, "OpA\\(")

  op_out <- paste(capture.output(op_info <- svc$describe_operation("OpA")), collapse = "\n")
  expect_match(op_out, "<Operation: OpA>")
  expect_identical(op_info$name, "OpA")
  expect_error(svc$describe_operation("MissingOp"), "Operation 'MissingOp' not found")

  fac_out <- paste(capture.output(ret_fac <- print(svc$factory)), collapse = "\n")
  expect_identical(ret_fac, svc$factory)
  expect_match(fac_out, "<soapr::Factory>")
  expect_match(fac_out, "Types:")

  expect_error(svc$describe_type("MissingType"), "Type 'MissingType' not found")
})

test_that("Client, Factory, and print.soap_object handle rich schemas, truncation, and empty types", {
  tmp_dir <- tempfile("soapr_inspect_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # Build a WSDL with >20 operations and >10 types plus attributes/enums/arrays
  n_ops <- 22L
  n_types <- 12L
  extra_types <- paste(
    vapply(seq_len(n_types), function(i) {
      sprintf(
        paste0(
          '<xsd:complexType name="Item%d"><xsd:sequence>',
          '<xsd:element name="Val" type="xsd:string"/></xsd:sequence></xsd:complexType>'
        ),
        i
      )
    }, character(1)),
    collapse = "\n"
  )
  op_elems <- paste(
    vapply(seq_len(n_ops), function(i) {
      sprintf(
        paste0(
          '<xsd:element name="Op%d"><xsd:complexType><xsd:sequence>',
          '<xsd:element name="Mode" type="tns:ModeEnum"/>',
          '<xsd:element name="Tags" type="tns:Item1" maxOccurs="unbounded"/>',
          "</xsd:sequence></xsd:complexType></xsd:element>"
        ),
        i
      )
    }, character(1)),
    collapse = "\n"
  )
  msgs <- paste(
    vapply(seq_len(n_ops), function(i) {
      sprintf('<message name="Op%dIn"><part name="parameters" element="tns:Op%d"/></message>', i, i)
    }, character(1)),
    collapse = "\n"
  )
  pt_ops <- paste(
    vapply(seq_len(n_ops), function(i) {
      sprintf('<operation name="Op%d"><input message="tns:Op%dIn"/></operation>', i, i)
    }, character(1)),
    collapse = "\n"
  )
  bd_ops <- paste(
    vapply(seq_len(n_ops), function(i) {
      sprintf(
        paste0(
          '<operation name="Op%d">',
          '<soap:operation soapAction="http://example.org/Op%d" style="document"/>',
          "<input><soap:body use=\"literal\"/></input></operation>"
        ),
        i, i
      )
    }, character(1)),
    collapse = "\n"
  )

  wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:tns="http://example.org/inspect" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'targetNamespace="http://example.org/inspect">',
    "<types><xsd:schema targetNamespace=\"http://example.org/inspect\">",
    '<xsd:simpleType name="ModeEnum"><xsd:restriction base="xsd:string">',
    '<xsd:enumeration value="FAST"/><xsd:enumeration value="SAFE"/>',
    "</xsd:restriction></xsd:simpleType>",
    '<xsd:complexType name="RichType">',
    '<xsd:sequence><xsd:element name="Items" type="tns:Item1" maxOccurs="unbounded"/></xsd:sequence>',
    '<xsd:attribute name="active" type="xsd:boolean"/>',
    "</xsd:complexType>",
    extra_types,
    op_elems,
    "</xsd:schema></types>",
    msgs,
    '<portType name="InspectPortType">', pt_ops, "</portType>",
    '<binding name="InspectBinding" type="tns:InspectPortType">',
    '<soap:binding transport="http://schemas.xmlsoap.org/soap/http" style="document"/>',
    bd_ops,
    "</binding>",
    '<service name="InspectService"><port name="InspectPort" binding="tns:InspectBinding">',
    '<soap:address location="http://example.org/inspect"/>',
    "</port></service></definitions>"
  )
  wsdl_path <- file.path(tmp_dir, "inspect.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  svc <- Service$new(wsdl_path)
  cli_txt <- paste(capture.output(print(svc$client)), collapse = "\n")
  expect_match(cli_txt, "Operations \\(22\\):")
  expect_match(cli_txt, "Op1\\(Mode: ModeEnum, Tags: Item1\\[\\]\\)")
  expect_match(cli_txt, "\\.\\.\\. and 2 more")

  fac_txt <- paste(capture.output(print(svc$factory)), collapse = "\n")
  expect_match(fac_txt, "Complex:.*\\.\\.\\. \\(\\+25 more\\)")
  expect_match(fac_txt, "Simple:\\s+ModeEnum")

  rich_txt <- paste(capture.output(td <- svc$describe_type("RichType")), collapse = "\n")
  expect_match(rich_txt, "<Type: RichType \\(complex\\)>")
  expect_match(rich_txt, "@active: boolean")
  expect_match(rich_txt, "Items: Item1 \\[unbounded\\]")
  expect_identical(td$kind, "complex")

  enum_txt <- paste(capture.output(svc$describe_type("ModeEnum")), collapse = "\n")
  expect_match(enum_txt, "<Type: ModeEnum \\(simple\\)>")
  expect_match(enum_txt, "Values: FAST, SAFE")

  # soap_object formatting
  item <- svc$factory$create("Item1", Val = paste(rep("a", 80), collapse = ""))
  rich <- svc$factory$create("RichType", active = TRUE, Items = list(item))
  obj_txt <- paste(capture.output(ret_obj <- print(rich)), collapse = "\n")
  expect_identical(ret_obj, rich)
  expect_match(obj_txt, "<soap_object: RichType>")
  expect_match(obj_txt, "Attributes:\n\\s+@active: TRUE")
  expect_match(obj_txt, "Fields:\n\\s+Items: <list of 1>")

  empty_obj <- structure(list(), class = c("soap_object", "list"), soap_type = "Empty")
  expect_match(paste(capture.output(print(empty_obj)), collapse = "\n"), "<soap_object: Empty>\n  \\(empty\\)")

  # Static package parity for Client, TypeFactory, and print.soap_object
  skip_if_not_installed("pkgload")
  pkg_name <- "InspectStaticPkg"
  pkg_dir <- file.path(tmp_dir, pkg_name)
  Generator$new(WSDLParser$new(wsdl_path))$generate_package(tmp_dir, pkg_name)
  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(try(pkgload::unload(pkg_name), silent = TRUE), add = TRUE, after = FALSE)
  ns_env <- asNamespace(pkg_name)

  sc <- ns_env$new_client()
  sc_txt <- paste(capture.output(ret_sc <- print(sc)), collapse = "\n")
  expect_identical(ret_sc, sc)
  expect_match(sc_txt, "<Client>")
  expect_match(sc_txt, "Service:\\s+InspectService")
  expect_match(sc_txt, "Port:\\s+InspectPort \\(SOAP 1\\.1\\)")
  expect_match(sc_txt, "Operations \\(22\\):")
  expect_match(sc_txt, "Op1\\(Mode: ModeEnum, Tags: Item1\\[\\]\\)")

  sc_op_txt <- paste(capture.output(sc_op <- sc$describe_operation("Op1")), collapse = "\n")
  expect_match(sc_op_txt, "<Operation: Op1>")
  expect_identical(sc_op$signature, "Op1(Mode: ModeEnum, Tags: Item1[])")

  tf_txt <- paste(capture.output(ret_tf <- print(sc$types)), collapse = "\n")
  expect_identical(ret_tf, sc$types)
  expect_match(tf_txt, "<TypeFactory>")
  expect_match(tf_txt, "Complex:.*\\.\\.\\. \\(\\+25 more\\)")
  expect_match(paste(capture.output(sc$types$describe_type("ModeEnum")), collapse = "\n"), "Values: FAST, SAFE")

  stat_rich <- sc$types$RichType(active = TRUE, Items = list(sc$types$Item1(Val = "hi")))
  stat_obj_txt <- paste(capture.output(print(stat_rich)), collapse = "\n")
  expect_match(stat_obj_txt, "<soap_object: RichType>")
  expect_match(stat_obj_txt, "@active: TRUE")
  expect_match(stat_obj_txt, "Items: <list of 1>")

  # Empty-types WSDL generates valid TypeFactory syntax without trailing comma
  empty_wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:tns="http://example.org/empty" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'targetNamespace="http://example.org/empty">',
    '<message name="PingIn"><part name="msg" type="xsd:string"/></message>',
    '<message name="PingOut"><part name="out" type="xsd:string"/></message>',
    '<portType name="EmptyPT"><operation name="Ping">',
    '<input message="tns:PingIn"/><output message="tns:PingOut"/></operation></portType>',
    '<binding name="EmptyB" type="tns:EmptyPT">',
    '<soap:binding transport="http://schemas.xmlsoap.org/soap/http" style="rpc"/>',
    '<operation name="Ping"><soap:operation soapAction=""/>',
    "<input><soap:body use=\"literal\"/></input><output><soap:body use=\"literal\"/></output></operation>",
    "</binding>",
    '<service name="EmptySvc"><port name="EmptyPort" binding="tns:EmptyB">',
    '<soap:address location="http://example.org/empty"/>',
    "</port></service></definitions>"
  )
  empty_wsdl_path <- file.path(tmp_dir, "empty.wsdl")
  writeLines(empty_wsdl_xml, empty_wsdl_path)
  empty_pkg <- "EmptyTypesPkg"
  Generator$new(WSDLParser$new(empty_wsdl_path))$generate_package(tmp_dir, empty_pkg)
  pkgload::load_all(file.path(tmp_dir, empty_pkg), quiet = TRUE)
  on.exit(try(pkgload::unload(empty_pkg), silent = TRUE), add = TRUE, after = FALSE)
  empty_tf <- asNamespace(empty_pkg)$TypeFactory$new()
  expect_match(paste(capture.output(print(empty_tf)), collapse = "\n"), "Types: 0 \\(0 complex, 0 simple, 0 element\\)")
})
