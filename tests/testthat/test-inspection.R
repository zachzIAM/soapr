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

  # soap_value printing parity and class preservation
  sv_single <- sc$types$ModeEnum("FAST")
  expect_identical(class(sv_single), "soap_value")
  sv_single_txt <- paste(capture.output(ret_sv <- print(sv_single)), collapse = "\n")
  expect_identical(ret_sv, sv_single)
  expect_match(sv_single_txt, '^<soap_value: ModeEnum> "FAST"\n  Namespace: ')

  sv_vec <- sc$types$ModeEnum(c("FAST", "SAFE"))
  sv_vec_txt <- paste(capture.output(print(sv_vec)), collapse = "\n")
  expect_match(sv_vec_txt, "^<soap_value: ModeEnum> \\[FAST, SAFE\\]\n  Namespace: ")

  sv_na <- sc$types$ModeEnum()
  sv_na_txt <- paste(capture.output(print(sv_na)), collapse = "\n")
  expect_match(sv_na_txt, "^<soap_value: ModeEnum> NA\n  Namespace: ")

  sv_no_ns <- structure("plain", class = "soap_value", soap_type = "LocalSimple")
  sv_no_ns_txt <- paste(capture.output(print(sv_no_ns)), collapse = "\n")
  expect_identical(sv_no_ns_txt, '<soap_value: LocalSimple> "plain"')

  sv_unknown <- structure("anon", class = "soap_value")
  expect_identical(paste(capture.output(print(sv_unknown)), collapse = "\n"), '<soap_value: unknown> "anon"')

  date_wsdl_xml <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:tns="http://example.org/dates" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'targetNamespace="http://example.org/dates">',
    '<types><xsd:schema targetNamespace="http://example.org/dates">',
    '<xsd:simpleType name="TradeDate"><xsd:restriction base="xsd:date"/></xsd:simpleType>',
    "</xsd:schema></types>",
    '<message name="DIn"><part name="d" type="tns:TradeDate"/></message>',
    '<message name="DOut"><part name="out" type="tns:TradeDate"/></message>',
    '<portType name="DatePT"><operation name="EchoDate">',
    '<input message="tns:DIn"/><output message="tns:DOut"/></operation></portType>',
    '<binding name="DateB" type="tns:DatePT">',
    '<soap:binding transport="http://schemas.xmlsoap.org/soap/http" style="rpc"/>',
    '<operation name="EchoDate"><soap:operation soapAction=""/>',
    '<input><soap:body use="literal"/></input><output><soap:body use="literal"/></output></operation>',
    "</binding>",
    '<service name="DateSvc"><port name="DatePort" binding="tns:DateB">',
    '<soap:address location="http://example.org/dates"/>',
    "</port></service></definitions>"
  )
  date_wsdl_path <- file.path(tmp_dir, "dates.wsdl")
  writeLines(date_wsdl_xml, date_wsdl_path)
  date_pkg <- "SimpleDatePkg"
  Generator$new(WSDLParser$new(date_wsdl_path))$generate_package(tmp_dir, date_pkg)
  pkgload::load_all(file.path(tmp_dir, date_pkg), quiet = TRUE)
  on.exit(try(pkgload::unload(date_pkg), silent = TRUE), add = TRUE, after = FALSE)
  date_tf <- asNamespace(date_pkg)$TypeFactory$new()
  sv_date <- date_tf$TradeDate(as.Date("2025-03-15"))
  expect_identical(class(sv_date), c("soap_value", "Date"))
  expect_true(inherits(sv_date, "Date"))
  sv_date_txt <- paste(capture.output(print(sv_date)), collapse = "\n")
  expect_match(sv_date_txt, "^<soap_value: TradeDate> 2025-03-15\n  Namespace: http://example\\.org/dates$")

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

test_that("Client print and describe_operation wrap long signatures with hanging indents across width 80 and 200", {
  bdti_path <- test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  skip_if_not(file.exists(bdti_path), "BDTInteractive.xml fixture missing")

  svc <- soap_client(bdti_path)

  # Snapshot at reproducible width = 80
  local({
    local_reproducible_output(width = 80L)
    expect_snapshot(print(svc$client))
    expect_snapshot(svc$client$describe_operation("SubmitStressTestPortfolioReport"))
    expect_snapshot(svc$client$describe_operation("SetCurrentSettingsStoredAnalytics"))
    expect_snapshot(svc$client$describe_operation("SetCurrentSettingsKeyValStoredAnalytics"))

    cli_lines <- capture.output(print(svc$client))
    expect_true(all(cli::ansi_nchar(cli_lines) <= 80L))
    ops_hdr <- grep("^  Operations \\(", cli_lines)
    more_line <- grep("^    \\.\\.\\. and ", cli_lines)
    op_block <- cli_lines[seq.int(ops_hdr + 1L, more_line - 1L)]
    cont_lines <- op_block[!startsWith(op_block, "    - ")]
    expect_gt(length(cont_lines), 0L)
    expect_true(all(grepl("^      [^ ]", cont_lines)))
    expect_false(any(grepl("^\\s+(string|boolean|KeyValue\\[\\]|SortCriteria)\\)?$", op_block)))

    op_lines <- capture.output(svc$client$describe_operation("SubmitStressTestPortfolioReport"))
    sig_idx <- grep("^  Signature:", op_lines)
    act_idx <- grep("^  SOAPAction:", op_lines)
    out_idx <- grep("^  Output:", op_lines)
    arg_idx <- grep("^  Arguments:", op_lines)
    sig_cont <- op_lines[seq.int(sig_idx + 1L, act_idx - 1L)]
    out_cont <- op_lines[seq.int(out_idx + 1L, arg_idx - 1L)]
    expect_true(length(sig_cont) > 0L && all(grepl("^             [^ ]", sig_cont)))
    expect_true(length(out_cont) > 0L && all(grepl("^          [^ ]", out_cont)))

    # Every BDTI operation fits within width 80 (except single unbreakable tokens) and never orphans Signature:
    for (op_nm in names(svc$client$port_def$operations)) {
      all_out <- capture.output(svc$client$describe_operation(op_nm))
      expect_false(any(grepl("^\\s*Signature:\\s*$", all_out)), info = op_nm)
      over <- all_out[cli::ansi_nchar(all_out) > 80L]
      expect_true(all(grepl("^\\s+\\S+$", over)), info = op_nm)
    }

    # Bounded fallback when op name itself is very wide or tail also overflows
    huge_row <- soap_cli_row_wrap(
      "Signature:  ",
      paste0(strrep("A", 65L), "(arg_one:\u00a0string)")
    )
    expect_length(huge_row, 2L)
    expect_match(huge_row[[1L]], paste0("^  Signature: ", strrep("A", 65L), "\\($"))
    expect_identical(huge_row[[2L]], paste0(strrep(" ", 15L), "arg_one: string)"))

    huge_both <- soap_cli_row_wrap(
      "Signature:  ",
      paste0(strrep("B", 65L), "(", strrep("param", 12L), ":\u00a0", strrep("Type", 10L), ")")
    )
    expect_length(huge_both, 3L)
    expect_identical(huge_both[[2L]], paste0(strrep(" ", 15L), strrep("param", 12L), ":"))
    expect_identical(huge_both[[3L]], paste0(strrep(" ", 15L), strrep("Type", 10L), ")"))
  })

  # At width = 200, multi-arg signatures do not wrap onto continuation lines
  local({
    local_reproducible_output(width = 200L)
    cli_200 <- capture.output(print(svc$client))
    ops_hdr <- grep("^  Operations \\(", cli_200)
    more_line <- grep("^    \\.\\.\\. and ", cli_200)
    op_block <- cli_200[seq.int(ops_hdr + 1L, more_line - 1L)]
    expect_true(all(startsWith(op_block, "    - ")))

    op_200 <- capture.output(svc$client$describe_operation("SubmitStressTestPortfolioReport"))
    expect_identical(grep("^  Signature:", op_200) + 1L, grep("^  SOAPAction:", op_200))
    expect_identical(grep("^  Output:", op_200) + 1L, grep("^  Arguments:", op_200))
  })

  # Static generated client prints identically to dynamic client at width = 80
  skip_if_not_installed("pkgload")
  tmp_root <- tempfile("soapr_wrap_static_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE), add = TRUE)

  pkg_dir <- soap_generate(bdti_path, tmp_root, "bdtiWrapPkg", quiet = TRUE)
  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(try(pkgload::unload("bdtiWrapPkg"), silent = TRUE), add = TRUE, after = FALSE)
  stat_cli <- asNamespace("bdtiWrapPkg")$new_client()

  local({
    local_reproducible_output(width = 80L)
    dyn_cli_out <- capture.output(print(svc$client))
    stat_cli_out <- capture.output(print(stat_cli))
    dyn_ops_idx <- grep("^  Operations \\(", dyn_cli_out)[[1L]]
    stat_ops_idx <- grep("^  Operations \\(", stat_cli_out)[[1L]]
    expect_identical(
      dyn_cli_out[seq.int(dyn_ops_idx, length(dyn_cli_out))],
      stat_cli_out[seq.int(stat_ops_idx, length(stat_cli_out))]
    )

    for (op_nm in c(
      "SubmitStressTestPortfolioReport",
      "SetCurrentSettingsStoredAnalytics",
      "SetCurrentSettingsKeyValStoredAnalytics"
    )) {
      dyn_op_out <- capture.output(svc$client$describe_operation(op_nm))
      stat_op_out <- capture.output(stat_cli$describe_operation(op_nm))
      expect_identical(dyn_op_out, stat_op_out)
    }
  })
})
