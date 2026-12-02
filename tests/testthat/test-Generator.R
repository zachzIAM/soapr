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
  expect_equal(sum(grepl("soap:Envelope", client_code, fixed = TRUE)), 1L)
  expect_gt(sum(grepl("private\\$call_operation\\(", client_code)), 15L)
  expect_lt(length(client_code), 600L)
  expect_match(client_text, 'private\\$call_operation\\("CapitalCity", "CapitalCity", args\\)')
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
