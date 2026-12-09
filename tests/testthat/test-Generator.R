test_that("Generator parameterizes author, email, and license_holder with sensible defaults", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  temp_dir <- tempfile("gen_meta")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  gen <- Generator$new(WSDLParser$new(wsdl_path))

  # 1. Default metadata
  gen$generate_package(temp_dir, "DefaultMetaPkg")
  default_desc <- readLines(file.path(temp_dir, "DefaultMetaPkg", "DESCRIPTION"))
  default_lic <- readLines(file.path(temp_dir, "DefaultMetaPkg", "LICENSE"))

  expect_true(any(grepl(
    'Authors@R: person\\("Package Author", email = "author@example.com", role = c\\("aut", "cre"\\)\\)',
    default_desc
  )))
  expect_true(any(grepl("COPYRIGHT HOLDER: DefaultMetaPkg authors", default_lic)))

  # 2. Custom metadata
  gen$generate_package(
    temp_dir,
    "CustomMetaPkg",
    author = "Jane Doe",
    email = "jane.doe@example.com",
    license_holder = "Acme Corp"
  )
  custom_desc <- readLines(file.path(temp_dir, "CustomMetaPkg", "DESCRIPTION"))
  custom_lic <- readLines(file.path(temp_dir, "CustomMetaPkg", "LICENSE"))

  expect_true(any(grepl(
    'Authors@R: person\\("Jane Doe", email = "jane.doe@example.com", role = c\\("aut", "cre"\\)\\)',
    custom_desc
  )))
  expect_true(any(grepl("COPYRIGHT HOLDER: Acme Corp", custom_lic)))

  # 3. Fallback handling for NULL, NA, empty, and non-scalar metadata values
  gen$generate_package(
    temp_dir,
    "FallbackMetaPkg",
    author = NA_character_,
    email = "",
    license_holder = NULL
  )
  fallback_desc <- readLines(file.path(temp_dir, "FallbackMetaPkg", "DESCRIPTION"))
  fallback_lic <- readLines(file.path(temp_dir, "FallbackMetaPkg", "LICENSE"))

  expect_true(any(grepl(
    'Authors@R: person\\("Package Author", email = "author@example.com", role = c\\("aut", "cre"\\)\\)',
    fallback_desc
  )))
  expect_true(any(grepl("COPYRIGHT HOLDER: FallbackMetaPkg authors", fallback_lic)))

  gen$write_description(
    file.path(temp_dir, "FallbackMetaPkg"),
    "FallbackMetaPkg",
    author = c("A", "B"),
    email = character(0)
  )
  multi_desc <- readLines(file.path(temp_dir, "FallbackMetaPkg", "DESCRIPTION"))
  expect_true(any(grepl(
    'Authors@R: person\\("Package Author", email = "author@example.com", role = c\\("aut", "cre"\\)\\)',
    multi_desc
  )))
})

test_that("Generator unloads temporary roxygenize namespace and supports immediate same-session install", {
  skip_on_cran()
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  work_dir <- tempfile("soapr_gen_install_")
  lib_dir <- tempfile("soapr_gen_lib_")
  dir.create(work_dir, recursive = TRUE)
  dir.create(lib_dir, recursive = TRUE)

  pkg_name <- "SameSessionInstallPkg"
  old_lib_paths <- .libPaths()
  old_r_tests <- Sys.getenv("R_TESTS", unset = NA_character_)

  on.exit({
    search_name <- paste0("package:", pkg_name)
    if (search_name %in% search()) {
      tryCatch(detach(search_name, character.only = TRUE, unload = TRUE), error = function(e) NULL)
    }
    if (isNamespaceLoaded(pkg_name)) {
      tryCatch(unloadNamespace(pkg_name), error = function(e) NULL)
    }
    .libPaths(old_lib_paths)
    if (is.na(old_r_tests)) {
      Sys.unsetenv("R_TESTS")
    } else {
      Sys.setenv(R_TESTS = old_r_tests)
    }
    unlink(work_dir, recursive = TRUE)
    unlink(lib_dir, recursive = TRUE)
  }, add = TRUE)

  gen <- Generator$new(WSDLParser$new(wsdl_path))
  gen$generate_package(work_dir, pkg_name)

  expect_false(isNamespaceLoaded(pkg_name))
  expect_false(paste0("package:", pkg_name) %in% search())

  ns_lines <- readLines(file.path(work_dir, pkg_name, "NAMESPACE"))
  expect_true("export(new_client)" %in% ns_lines)
  expect_true("export(Client)" %in% ns_lines)
  expect_true("export(TypeFactory)" %in% ns_lines)
  expect_true("export(get_schema)" %in% ns_lines)
  expect_true("export(soap_nil)" %in% ns_lines)
  expect_true("S3method(print,soap_object)" %in% ns_lines)
  expect_true("S3method(print,soap_value)" %in% ns_lines)

  if (!is.na(old_r_tests)) {
    Sys.unsetenv("R_TESTS")
  }
  utils::install.packages(
    file.path(work_dir, pkg_name),
    lib = lib_dir,
    repos = NULL,
    type = "source",
    quiet = TRUE
  )
  .libPaths(c(lib_dir, old_lib_paths))

  exports <- getNamespaceExports(pkg_name)
  expect_true(all(c("new_client", "Client", "TypeFactory", "get_schema", "soap_nil") %in% exports))

  client <- getExportedValue(pkg_name, "new_client")()
  expect_s3_class(client, "Client")

  # Calling write_documentation() while the package is already loaded preserves it;
  # calling when unloaded cleans up after roxygenize()
  expect_true(isNamespaceLoaded(pkg_name))
  gen$write_documentation(file.path(work_dir, pkg_name))
  expect_true(isNamespaceLoaded(pkg_name))

  unloadNamespace(pkg_name)
  expect_false(isNamespaceLoaded(pkg_name))
  gen$write_documentation(file.path(work_dir, pkg_name))
  expect_false(isNamespaceLoaded(pkg_name))
})

test_that("Generated R/client.R routes operations through private$call_operation()", {
  fixture_wsdl <- test_path("testdata", "valid_wsdls", "CountryInfoService.xml")
  skip_if_not(file.exists(fixture_wsdl), "Local CountryInfoService.xml fixture not found")

  work_dir <- tempfile("soapr_dry_client_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  pkg_dir <- soap_generate(fixture_wsdl, work_dir, "DryClientPkg")
  client_code <- readLines(file.path(pkg_dir, "R", "client.R"))
  client_text <- paste(client_code, collapse = "\n")

  expect_true(any(grepl("call_operation = function\\(op_name, input_element, args\\)", client_code)))
  expect_equal(sum(grepl("soap_invoke(", client_code, fixed = TRUE)), 1L)
  utils_code <- readLines(file.path(pkg_dir, "R", "utils.R"))
  expect_equal(sum(grepl("soap:Envelope", utils_code, fixed = TRUE)), 1L)
  expect_gt(sum(grepl("private\\$call_operation\\(", client_code)), 15L)
  expect_lt(length(client_code), 600L)
  expect_match(
    client_text,
    'self\\$\\.\\_\\_enclos_env__\\$private\\$call_operation\\("CapitalCity", "CapitalCity", \\.soapr_args\\)'
  )
})

test_that("Generator sanitizes R reserved words and hyphenated identifiers while preserving XML wire names", {
  skip_if_not_installed("pkgload")

  wsdl_xml <- '<?xml version="1.0" encoding="UTF-8"?>
<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"
             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"
             xmlns:tns="http://example.org/reserved"
             xmlns:xsd="http://www.w3.org/2001/XMLSchema"
             targetNamespace="http://example.org/reserved">
  <types>
    <xsd:schema targetNamespace="http://example.org/reserved"
                elementFormDefault="qualified"
                attributeFormDefault="unqualified">
      <xsd:simpleType name="in-status">
        <xsd:restriction base="xsd:string">
          <xsd:enumeration value="OPEN"/>
          <xsd:enumeration value="CLOSED"/>
        </xsd:restriction>
      </xsd:simpleType>

      <xsd:complexType name="function">
        <xsd:sequence>
          <xsd:element name="order-id" type="xsd:string"/>
          <xsd:element name="repeat" type="tns:in-status"/>
        </xsd:sequence>
        <xsd:attribute name="in" type="xsd:string" use="required"/>
        <xsd:attribute name="next-flag" type="xsd:boolean"/>
      </xsd:complexType>

      <xsd:element name="TRUE" type="xsd:string"/>

      <xsd:element name="get-order">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="order-id" type="xsd:string"/>
            <xsd:element name="function" type="tns:function"/>
            <xsd:element name="in" type="tns:in-status" minOccurs="0"/>
            <xsd:element name="NA" type="xsd:string" minOccurs="0"/>
          </xsd:sequence>
        </xsd:complexType>
      </xsd:element>

      <xsd:element name="get-orderResponse">
        <xsd:complexType>
          <xsd:sequence>
            <xsd:element name="order-id" type="xsd:string"/>
            <xsd:element name="function" type="tns:function"/>
          </xsd:sequence>
          <xsd:attribute name="order-status" type="xsd:string"/>
        </xsd:complexType>
      </xsd:element>
    </xsd:schema>
  </types>

  <message name="GetOrderIn"><part name="parameters" element="tns:get-order"/></message>
  <message name="GetOrderOut"><part name="parameters" element="tns:get-orderResponse"/></message>

  <portType name="ReservedPortType">
    <operation name="get-order">
      <input message="tns:GetOrderIn"/>
      <output message="tns:GetOrderOut"/>
    </operation>
  </portType>

  <binding name="ReservedBinding" type="tns:ReservedPortType">
    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>
    <operation name="get-order">
      <soap:operation soapAction="http://example.org/reserved/get-order" style="document"/>
      <input><soap:body use="literal"/></input>
      <output><soap:body use="literal"/></output>
    </operation>
  </binding>

  <service name="ReservedService">
    <port name="ReservedPort" binding="tns:ReservedBinding">
      <soap:address location="http://example.org/reserved"/>
    </port>
  </service>
</definitions>'

  work_dir <- tempfile("soapr_reserved_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  wsdl_path <- file.path(work_dir, "reserved.wsdl")
  writeLines(wsdl_xml, wsdl_path)

  pkg_name <- "ReservedIdentPkg"
  pkg_dir <- soap_generate(
    wsdl_path,
    work_dir,
    pkg_name,
    author = "Test Author",
    email = "test@example.com"
  )
  expect_identical(pkg_dir, file.path(work_dir, pkg_name))

  # Generated package must parse and pass R CMD check cleanly
  if (identical(Sys.getenv("NOT_CRAN"), "true") && requireNamespace("rcmdcheck", quietly = TRUE)) {
    check_out <- tempfile("soapr_reserved_chk_")
    dir.create(check_out, recursive = TRUE)
    on.exit(unlink(check_out, recursive = TRUE), add = TRUE)

    old_r_tests <- Sys.getenv("R_TESTS", unset = NA_character_)
    if (!is.na(old_r_tests)) {
      Sys.unsetenv("R_TESTS")
      on.exit(Sys.setenv(R_TESTS = old_r_tests), add = TRUE)
    }

    chk <- rcmdcheck::rcmdcheck(
      path = pkg_dir,
      args = c("--no-manual"),
      check_dir = check_out,
      quiet = TRUE,
      error_on = "never"
    )
    expect_length(chk$errors, 0L)
    expect_length(chk$warnings, 0L)
  }

  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(try(pkgload::unload(pkg_name), silent = TRUE), add = TRUE, after = FALSE)
  ns_env <- asNamespace(pkg_name)

  captured_xml <- NULL
  client <- ns_env$new_client(
    transport = function(req) {
      captured_xml <<- req$body$data
      resp_xml <- paste0(
        '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
        "<soap:Body>",
        '<get-orderResponse xmlns="http://example.org/reserved" order-status="DONE">',
        "<order-id>ORD-42</order-id>",
        '<function in="attr-in" next-flag="true">',
        "<order-id>NEST-1</order-id>",
        "<repeat>CLOSED</repeat>",
        "</function>",
        "</get-orderResponse>",
        "</soap:Body></soap:Envelope>"
      )
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list(`Content-Type` = "text/xml; charset=utf-8"),
        body = charToRaw(resp_xml)
      )
    }
  )

  fn_obj <- client$types$`function`(
    `in` = "attr-val",
    `next-flag` = TRUE,
    `order-id` = "NEST-1",
    `repeat` = "OPEN"
  )
  expect_identical(attr(fn_obj, "soap_type"), "function")

  true_elem <- client$types$`TRUE`("yes")
  expect_identical(as.character(true_elem), "yes")
  expect_identical(attr(true_elem, "soap_type"), "TRUE")

  res <- client$`get-order`(
    `order-id` = "ORD-42",
    `function` = fn_obj,
    `in` = "CLOSED",
    `NA` = "extra"
  )

  req_doc <- xml2::read_xml(captured_xml)
  op_node <- xml2::xml_children(xml2::xml_find_first(req_doc, ".//*[local-name()='Body']"))[[1]]
  expect_identical(xml2::xml_name(op_node), "get-order")
  expect_identical(xml2::xml_text(xml2::xml_find_first(op_node, "./*[local-name()='order-id']")), "ORD-42")
  expect_identical(xml2::xml_text(xml2::xml_find_first(op_node, "./*[local-name()='in']")), "CLOSED")
  expect_identical(xml2::xml_text(xml2::xml_find_first(op_node, "./*[local-name()='NA']")), "extra")
  fn_node <- xml2::xml_find_first(op_node, "./*[local-name()='function']")
  expect_identical(xml2::xml_attr(fn_node, "in"), "attr-val")
  expect_identical(xml2::xml_attr(fn_node, "next-flag"), "true")
  expect_identical(xml2::xml_text(xml2::xml_find_first(fn_node, "./*[local-name()='repeat']")), "OPEN")

  expect_identical(res$`order-id`, "ORD-42")
  expect_identical(res$`order-status`, "DONE")
  expect_s3_class(res$`function`, "soap_object")
  expect_identical(attr(res$`function`, "soap_type"), "function")
  expect_identical(res$`function`$`in`, "attr-in")
  expect_true(res$`function`$`next-flag`)
  expect_identical(res$`function`$`repeat`, "CLOSED")
})

test_that("soap_generate() accepts WSDLParser instances and validates optional arguments", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  work_dir <- tempfile("soapr_gen_fn_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  parser <- WSDLParser$new(wsdl_path)
  out_dir <- soap_generate(parser, work_dir, "FromParserPkg", author = "Parser User")
  expect_identical(out_dir, file.path(work_dir, "FromParserPkg"))
  expect_true(file.exists(file.path(out_dir, "DESCRIPTION")))
  expect_true(any(grepl("Parser User", readLines(file.path(out_dir, "DESCRIPTION")))))

  expect_error(
    soap_generate(parser, work_dir, "BadParserOpt", cache_dir = TRUE),
    "Cannot pass .*WSDLParser.* option",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(wsdl_path, work_dir, "BadArg", bogus_arg = 1),
    "Unknown argument",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(wsdl_path, work_dir, "UnnamedArg", "unnamed"),
    "must be named",
    class = "soapr_error"
  )
})

test_that("Generator stores schema and service metadata in R/sysdata.rda without dput() dumps", {
  skip_if_not_installed("pkgload")
  fixture_wsdl <- test_path("testdata", "valid_wsdls", "CountryInfoService.xml")
  skip_if_not(file.exists(fixture_wsdl), "Local CountryInfoService.xml fixture not found")

  work_dir <- tempfile("soapr_sysdata_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  parser <- WSDLParser$new(fixture_wsdl)
  pkg_name <- "SysdataTestPkg"
  pkg_dir <- soap_generate(parser, work_dir, pkg_name)

  sysdata_path <- file.path(pkg_dir, "R", "sysdata.rda")
  expect_true(file.exists(sysdata_path))

  loaded_env <- new.env(parent = emptyenv())
  loaded_names <- load(sysdata_path, envir = loaded_env)
  expect_setequal(loaded_names, c(".soapr_schema", ".soapr_services_meta"))
  expect_identical(loaded_env$.soapr_schema, parser$get_type_definitions())
  expect_identical(loaded_env$.soapr_services_meta, parser$get_services())

  schema_code <- paste(readLines(file.path(pkg_dir, "R", "schema.R"), warn = FALSE), collapse = "\n")
  client_code <- paste(readLines(file.path(pkg_dir, "R", "client.R"), warn = FALSE), collapse = "\n")
  expect_match(schema_code, "\\.soapr_schema")
  expect_false(grepl("structure\\(list\\(", schema_code))
  expect_match(client_code, "services_meta <- \\.soapr_services_meta")
  expect_false(grepl("list\\(CountryInfoService =", client_code))

  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(try(pkgload::unload(pkg_name), silent = TRUE), add = TRUE, after = FALSE)
  ns_env <- asNamespace(pkg_name)

  expect_identical(ns_env$get_schema(), parser$get_type_definitions())
  client <- ns_env$new_client()
  expect_identical(client$service_name, "CountryInfoService")
  expect_true(length(client$port_def$operations) > 15L)
})

test_that("Generated README populates service metadata, respects regeneration markers, and omits build_vignettes", {
  bdti_path <- test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  skip_if_not(file.exists(bdti_path), "BDTInteractive.xml fixture missing")

  work_dir <- tempfile("soapr_readme_94_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  gen <- Generator$new(WSDLParser$new(bdti_path))
  pkg_dir <- file.path(work_dir, "bdtiReadmePkg")
  dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
  gen$write_readme(pkg_dir, "bdtiReadmePkg")

  readme_path <- file.path(pkg_dir, "README.md")
  readme_lines <- readLines(readme_path, warn = FALSE)
  readme_txt <- paste(readme_lines, collapse = "\n")

  expect_match(readme_txt, "https://www\\.barraone\\.com:443/bdti/BDTInteractive")
  expect_match(readme_txt, "http://barra\\.com/cp/bdti")
  expect_false(grepl("(^|[^`])``([^`]|$)", readme_txt))
  expect_false(grepl("{{", readme_txt, fixed = TRUE))
  expect_false(grepl("build_vignettes", readme_txt, fixed = TRUE))
  expect_false(grepl("BDTInteractive\\.xml", readme_txt))
  expect_false(grepl("WSDL Location", readme_txt))

  start_i <- which(readme_lines == "<!-- soapr:start -->")
  end_i <- which(readme_lines == "<!-- soapr:end -->")
  expect_length(start_i, 1L)
  expect_length(end_i, 1L)
  expect_lt(start_i, end_i)

  block_lines <- readme_lines[seq.int(start_i, end_i)]
  op_bullets <- grep("^- `[^`]+`$", block_lines, value = TRUE)
  op_names <- sub("^- `([^`]+)`$", "\\1", op_bullets)
  expect_length(op_names, 52L)
  expect_identical(op_names, sort(op_names))

  # Remote http(s) WSDL URL is included cleanly
  remote_xml <- paste(readLines(bdti_path, warn = FALSE), collapse = "\n")
  remote_parser <- WSDLParser$new(
    "https://example.com/services/bdti.wsdl",
    fetcher = function(req) {
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "text/xml"),
        body = charToRaw(remote_xml)
      )
    }
  )
  remote_dir <- file.path(work_dir, "remotePkg")
  dir.create(remote_dir, recursive = TRUE)
  Generator$new(remote_parser)$write_readme(remote_dir, "remotePkg")
  remote_txt <- paste(readLines(file.path(remote_dir, "README.md"), warn = FALSE), collapse = "\n")
  expect_match(remote_txt, "- \\*\\*WSDL\\*\\*: `https://example\\.com/services/bdti\\.wsdl`")

  # Regeneration with markers preserves outer content byte-for-byte & refreshes block
  custom_before <- c("# Custom Title", "", "User intro stays here.", "")
  custom_after <- c("", "## Custom Install", "Keep this exact footer.", "Line 2.")
  writeLines(c(custom_before, block_lines, custom_after), readme_path)

  # Remove Logout from portType + binding using xml2 cleanly
  doc <- xml2::read_xml(bdti_path)
  for (n in xml2::xml_find_all(doc, ".//*[@name='Logout']")) {
    xml2::xml_remove(n)
  }
  reduced_wsdl <- file.path(work_dir, "bdti_reduced.wsdl")
  xml2::write_xml(doc, reduced_wsdl)
  Generator$new(WSDLParser$new(reduced_wsdl))$write_readme(pkg_dir, "bdtiReadmePkg")

  regen_lines <- readLines(readme_path, warn = FALSE)
  new_start <- which(regen_lines == "<!-- soapr:start -->")
  new_end <- which(regen_lines == "<!-- soapr:end -->")
  expect_identical(regen_lines[seq_len(new_start - 1L)], custom_before)
  expect_identical(regen_lines[seq.int(new_end + 1L, length(regen_lines))], custom_after)
  new_ops <- sub("^- `([^`]+)`$", "\\1", grep("^- `[^`]+`$", regen_lines, value = TRUE))
  expect_false("Logout" %in% new_ops)
  expect_length(new_ops, 51L)

  # Regeneration without markers skips update and emits info alert
  no_marker_lines <- c("# Hand-written README", "", "Do not overwrite.")
  writeLines(no_marker_lines, readme_path)
  expect_message(gen$write_readme(pkg_dir, "bdtiReadmePkg"), "Skipped updating")
  expect_identical(readLines(readme_path, warn = FALSE), no_marker_lines)
})

test_that("Generated detached_docs.R aligns @param lines at column 0 including 0-arg and ... ops", {
  bdti_path <- test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  skip_if_not(file.exists(bdti_path), "BDTInteractive.xml fixture missing")

  work_dir <- tempfile("soapr_dd_96_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  pkg_dir <- soap_generate(bdti_path, work_dir, "bdtiDocsPkg", quiet = TRUE)
  dd_lines <- readLines(file.path(pkg_dir, "R", "detached_docs.R"), warn = FALSE)
  expect_false(any(grepl("^[[:space:]]+#'", dd_lines)))
  expect_true(any(dd_lines == "#' @param Client Client"))
  expect_true(any(dd_lines == "#' @param Password Password"))

  # Zero-arg complex op + untyped (...) op render clean unindented roxygen and valid Rd
  inline_wsdl <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" ',
    'xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" ',
    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" ',
    'xmlns:tns="urn:test:dd" targetNamespace="urn:test:dd">',
    '<types><xsd:schema targetNamespace="urn:test:dd">',
    '<xsd:element name="NoArgs"><xsd:complexType><xsd:sequence/></xsd:complexType></xsd:element>',
    '<xsd:element name="NoArgsResponse"><xsd:complexType><xsd:sequence>',
    '<xsd:element name="Ok" type="xsd:boolean"/></xsd:sequence></xsd:complexType></xsd:element>',
    "</xsd:schema></types>",
    '<message name="NoArgsIn"><part name="parameters" element="tns:NoArgs"/></message>',
    '<message name="NoArgsOut"><part name="parameters" element="tns:NoArgsResponse"/></message>',
    '<message name="RawIn"/>',
    '<message name="RawOut"><part name="out" type="xsd:string"/></message>',
    '<portType name="PT">',
    '<operation name="NoArgs"><input message="tns:NoArgsIn"/><output message="tns:NoArgsOut"/></operation>',
    '<operation name="RawOp"><input message="tns:RawIn"/><output message="tns:RawOut"/></operation>',
    "</portType>",
    '<binding name="B" type="tns:PT">',
    '<soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
    '<operation name="NoArgs"><soap:operation soapAction="urn:NoArgs"/></operation>',
    '<operation name="RawOp"><soap:operation soapAction="urn:RawOp"/></operation>',
    "</binding>",
    '<service name="S"><port name="P" binding="tns:B">',
    '<soap:address location="http://example.com/dd"/></port></service></definitions>'
  )
  inline_wsdl_path <- file.path(work_dir, "dd.wsdl")
  writeLines(inline_wsdl, inline_wsdl_path)

  inline_dir <- soap_generate(inline_wsdl_path, work_dir, "ddEdgePkg", quiet = TRUE)
  inline_dd <- readLines(file.path(inline_dir, "R", "detached_docs.R"), warn = FALSE)
  expect_false(any(grepl("^[[:space:]]+#'", inline_dd)))
  expect_true(any(inline_dd == "#' @param ... Additional arguments."))
  expect_true(file.exists(file.path(inline_dir, "man", "NoArgs.Rd")))
  expect_true(file.exists(file.path(inline_dir, "man", "RawOp.Rd")))
})

test_that("Generator preserves maintainer-owned DESCRIPTION and LICENSE fields on regeneration", {
  bdti_path <- test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  skip_if_not(file.exists(bdti_path), "BDTInteractive.xml fixture missing")

  tmpl_lines <- readLines(system.file("templates", "DESCRIPTION.mustache", package = "soapr"), warn = FALSE)
  expect_false(any(grepl("^RoxygenNote:", tmpl_lines)))

  work_dir <- tempfile("soapr_preserve_93_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  pkg_dir <- soap_generate(
    bdti_path,
    work_dir,
    "bdtidemo",
    author = "Jane Doe",
    email = "jane@example.com",
    license_holder = "Example Corp",
    quiet = TRUE
  )

  desc_path <- file.path(pkg_dir, "DESCRIPTION")
  lic_path <- file.path(pkg_dir, "LICENSE")
  expect_true(file.exists(desc_path))
  expect_true(file.exists(lic_path))

  # Initial DESCRIPTION carries soapr version and roxygen version field
  d_init <- desc::desc(file = desc_path)
  expect_identical(unname(d_init$get_field("Config/soapr/version")), as.character(utils::packageVersion("soapr")))
  expect_true(
    !is.na(d_init$get_field("RoxygenNote", default = NA_character_)) ||
      !is.na(d_init$get_field("Config/roxygen2/version", default = NA_character_))
  )

  # Maintainer customizes DESCRIPTION (including version pin, extra import, Suggests, VignetteBuilder)
  d_init$set(
    Version = "1.0.0",
    Title = "Custom Barra BDTI Client",
    Description = "Maintainer-curated description for BDTI.",
    Suggests = "knitr, testthat",
    VignetteBuilder = "knitr",
    URL = "https://example.com/bdtidemo",
    BugReports = "https://example.com/bdtidemo/issues"
  )
  d_init$set("Config/custom/flag", "keep-me")
  d_init$set_dep("httr2", type = "Imports", version = ">= 1.0.0")
  d_init$set_dep("jsonlite", type = "Imports")
  d_init$del_dep("xml2", type = "Imports")
  d_init$write(file = desc_path)
  writeLines(c("YEAR: 2020", "COPYRIGHT HOLDER: Example Corp (Custom)"), lic_path)

  # Regenerate with no metadata arguments: maintainer fields & LICENSE stay intact
  soap_generate(bdti_path, work_dir, "bdtidemo", quiet = TRUE)

  d_regen <- desc::desc(file = desc_path)
  expect_identical(unname(d_regen$get_field("Version")), "1.0.0")
  expect_identical(unname(d_regen$get_field("Title")), "Custom Barra BDTI Client")
  expect_identical(unname(d_regen$get_field("Description")), "Maintainer-curated description for BDTI.")
  expect_identical(unname(d_regen$get_field("Suggests")), "knitr, testthat")
  expect_identical(unname(d_regen$get_field("VignetteBuilder")), "knitr")
  expect_identical(unname(d_regen$get_field("URL")), "https://example.com/bdtidemo")
  expect_identical(unname(d_regen$get_field("BugReports")), "https://example.com/bdtidemo/issues")
  expect_identical(unname(d_regen$get_field("Config/custom/flag")), "keep-me")
  expect_identical(unname(d_regen$get_field("Config/soapr/version")), as.character(utils::packageVersion("soapr")))
  expect_identical(
    unname(d_regen$get_field("Authors@R")),
    'person("Jane Doe", email = "jane@example.com", role = c("aut", "cre"))'
  )

  deps_regen <- d_regen$get_deps()
  expect_true(all(c("cli", "httr2", "xml2", "R6", "bit64", "jsonlite") %in% deps_regen$package))
  expect_identical(deps_regen$version[deps_regen$package == "httr2"], ">= 1.0.0")

  expect_identical(readLines(lic_path, warn = FALSE), c("YEAR: 2020", "COPYRIGHT HOLDER: Example Corp (Custom)"))

  # Runtime dependency already in Depends is respected and not overwritten in Imports
  d_regen$del_dep("R6", type = "Imports")
  d_regen$set_dep("R6", type = "Depends", version = ">= 2.5.0")
  d_regen$write(file = desc_path)
  soap_generate(bdti_path, work_dir, "bdtidemo", version = "1.1.0", quiet = TRUE)

  d_v2 <- desc::desc(file = desc_path)
  expect_identical(unname(d_v2$get_field("Version")), "1.1.0")
  expect_identical(unname(d_v2$get_field("Title")), "Custom Barra BDTI Client")
  deps_v2 <- d_v2$get_deps()
  expect_equal(sum(deps_v2$package == "R6"), 1L)
  expect_identical(deps_v2$type[deps_v2$package == "R6"], "Depends")
  expect_identical(deps_v2$version[deps_v2$package == "R6"], ">= 2.5.0")

  # Switching licence & removing LICENSE: regenerating without license_holder does not recreate LICENSE
  d_v2$set("License", "GPL-3")
  d_v2$write(file = desc_path)
  unlink(lic_path)
  soap_generate(bdti_path, work_dir, "bdtidemo", quiet = TRUE)
  expect_false(file.exists(lic_path))
  expect_identical(unname(desc::desc_get_field("License", file = desc_path)), "GPL-3")

  # Explicit license_holder recreates/updates LICENSE
  soap_generate(bdti_path, work_dir, "bdtidemo", license_holder = "Updated Holder", quiet = TRUE)
  expect_true(any(grepl("COPYRIGHT HOLDER: Updated Holder", readLines(lic_path, warn = FALSE))))
})

test_that("Generator supports utils::person() authors, legacy Author/Maintainer, and error checks", {
  wsdl_path <- test_path("testdata", "valid_wsdls", "MultiService.xml")
  work_dir <- tempfile("soapr_authors_93_")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  people <- c(
    utils::person(
      "Jane",
      "Doe",
      email = "jane@example.com",
      role = c("aut", "cre"),
      comment = c(ORCID = "0000-0001-2345-6789")
    ),
    utils::person("John", "Roe", role = "ctb")
  )

  pkg_dir <- soap_generate(
    wsdl_path,
    work_dir,
    "AuthorsPkg",
    authors = people,
    version = "2.0.0",
    title = "Explicit Title",
    description = "Explicit description.",
    quiet = TRUE
  )
  desc_path <- file.path(pkg_dir, "DESCRIPTION")
  expect_identical(desc::desc_get_authors(file = desc_path), people)
  expect_identical(unname(desc::desc_get_field("Version", file = desc_path)), "2.0.0")
  expect_identical(unname(desc::desc_get_field("Title", file = desc_path)), "Explicit Title")
  expect_identical(unname(desc::desc_get_field("Description", file = desc_path)), "Explicit description.")

  # Legacy Author/Maintainer fields preserved when untouched, removed when Authors@R is updated
  d_legacy <- desc::desc(file = desc_path)
  d_legacy$del("Authors@R")
  d_legacy$set(Author = "Legacy Author", Maintainer = "Legacy Author <legacy@example.com>")
  d_legacy$write(file = desc_path)

  gen <- Generator$new(WSDLParser$new(wsdl_path))
  gen$write_description(pkg_dir, "AuthorsPkg")
  d_kept <- desc::desc(file = desc_path)
  expect_identical(unname(d_kept$get_field("Author")), "Legacy Author")
  expect_identical(unname(d_kept$get_field("Maintainer")), "Legacy Author <legacy@example.com>")

  gen$write_description(pkg_dir, "AuthorsPkg", authors = people)
  d_replaced <- desc::desc(file = desc_path)
  expect_true(is.na(d_replaced$get_field("Author", default = NA_character_)))
  expect_true(is.na(d_replaced$get_field("Maintainer", default = NA_character_)))
  expect_identical(d_replaced$get_authors(), people)

  # Error handling: Package mismatch, partial author/email on regeneration, invalid authors & conflicts
  expect_error(
    soap_generate(wsdl_path, work_dir, "AuthorsPkg", author = "Only Author", quiet = TRUE),
    "must both be supplied",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(wsdl_path, work_dir, "AuthorsPkg", email = "only@example.com", quiet = TRUE),
    "must both be supplied",
    class = "soapr_error"
  )
  expect_error(
    gen$write_description(pkg_dir, "WrongPkgName"),
    "belongs to package",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(wsdl_path, work_dir, "AuthorsPkg", authors = people, author = "Conflict", quiet = TRUE),
    "Cannot specify",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(wsdl_path, work_dir, "AuthorsPkg", authors = people, email = "conflict@example.com", quiet = TRUE),
    "Cannot specify",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(wsdl_path, work_dir, "AuthorsPkg", authors = "Jane Doe", quiet = TRUE),
    "person",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(
      wsdl_path,
      work_dir,
      "AuthorsPkg",
      authors = utils::person("Jane", "Doe", email = "j@example.com", role = "aut"),
      quiet = TRUE
    ),
    "exactly one",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(
      wsdl_path,
      work_dir,
      "AuthorsPkg",
      authors = c(
        utils::person("A", "One", email = "a@example.com", role = "cre"),
        utils::person("B", "Two", email = "b@example.com", role = "cre")
      ),
      quiet = TRUE
    ),
    "exactly one",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(
      wsdl_path,
      work_dir,
      "AuthorsPkg",
      authors = utils::person("Jane", "Doe", role = "cre"),
      quiet = TRUE
    ),
    "email",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(
      wsdl_path,
      work_dir,
      "AuthorsPkg",
      authors = utils::person("Jane", "Doe", email = "   ", role = "cre"),
      quiet = TRUE
    ),
    "email",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(wsdl_path, work_dir, "AuthorsPkg", title = "   ", quiet = TRUE),
    "non-empty character scalar",
    class = "soapr_error"
  )
  expect_error(
    soap_generate(wsdl_path, work_dir, "AuthorsPkg", description = 123, quiet = TRUE),
    "non-empty character scalar",
    class = "soapr_error"
  )
})
