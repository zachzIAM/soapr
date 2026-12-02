test_that("soap_parse_qname handles whitespace, expanded QNames, prefixes, and edge inputs", {
  p1 <- soap_parse_qname("  Order  ")
  expect_equal(p1, list(ns = NULL, prefix = NULL, local = "Order", qname = NULL, is_expanded = FALSE))

  p2 <- soap_parse_qname("{urn:orders}Header")
  expect_equal(
    p2,
    list(ns = "urn:orders", prefix = NULL, local = "Header", qname = "{urn:orders}Header", is_expanded = TRUE)
  )

  p3 <- soap_parse_qname("tns:Status")
  expect_equal(p3, list(ns = NULL, prefix = "tns", local = "Status", qname = NULL, is_expanded = FALSE))

  expect_null(soap_parse_qname(""))
  expect_null(soap_parse_qname("   "))
  expect_null(soap_parse_qname(NULL))
  expect_false(isTRUE(soap_parse_qname("{unclosed")$is_expanded))
  expect_false(isTRUE(soap_parse_qname("{}local")$is_expanded))
  expect_false(isTRUE(soap_parse_qname("{urn:a}")$is_expanded))
  expect_null(soap_parse_qname(":local")$prefix)
  expect_null(soap_parse_qname("prefix:")$prefix)
  expect_equal(soap_parse_qname("a:b:c")$prefix, "a")
  expect_equal(soap_parse_qname("a:b:c")$local, "b:c")
})

test_that("indexed soap_resolve_candidate preserves branch parity across QNames, domains, collisions, and misses", {
  reg <- structure(
    list(
      types = list(
        "{urn:a}Dual" = list(name = "Dual", target_namespace = "urn:a", kind = "complex", elements = list()),
        "{urn:a}Alpha" = list(name = "Alpha", target_namespace = "urn:a", kind = "simple", base = "xsd:string"),
        "{urn:b}Header" = list(name = "Header", target_namespace = "urn:b", kind = "complex", elements = list()),
        "{urn:c}Header" = list(name = "Header", target_namespace = "urn:c", kind = "complex", elements = list()),
        "{urn:custom}string" = list(name = "string", target_namespace = "urn:custom", kind = "simple", base = "xsd:int")
      ),
      elements = list(
        "{urn:a}Dual" = list(name = "Dual", target_namespace = "urn:a", kind = "element", type = "xsd:string"),
        "{urn:a}ElemOnly" = list(name = "ElemOnly", target_namespace = "urn:a", kind = "element", type = "xsd:string")
      ),
      namespaces = c(a = "urn:a", xsd = "http://www.w3.org/2001/XMLSchema", cust = "urn:custom"),
      prefix_collisions = list(shared = c("urn:b", "urn:c"), col_a = c("urn:a", "urn:z"))
    ),
    class = "soapr_schema_registry"
  )
  reg <- soap_index_registry(reg)

  # Domain precedence: types_first vs both vs elements_first
  expect_equal(soap_resolve_candidate("Dual", schema = reg, domain = "types_first")$domain, "type")
  expect_equal(soap_resolve_candidate("Dual", schema = reg, domain = "both")$domain, "type")
  expect_equal(soap_resolve_candidate("Dual", schema = reg, domain = "elements_first")$domain, "element")

  # Explicit ns (direct URI and mapped prefix in namespaces) + conflict guard
  expect_equal(soap_resolve_candidate("Header", ns = "urn:b", schema = reg)$key, "{urn:b}Header")
  expect_equal(soap_resolve_candidate("Alpha", ns = "a", schema = reg)$key, "{urn:a}Alpha")
  expect_null(soap_resolve_candidate("Missing", ns = "urn:a", schema = reg))
  expect_error(soap_resolve_candidate("Missing", ns = "urn:a", schema = reg, error_on_missing = TRUE))
  expect_error(soap_resolve_candidate("{urn:a}Alpha", ns = "urn:b", schema = reg))

  # Expanded QName {ns}local
  expect_equal(soap_resolve_candidate("{urn:c}Header", schema = reg)$key, "{urn:c}Header")
  expect_null(soap_resolve_candidate("{urn:missing}Header", schema = reg))
  expect_error(soap_resolve_candidate("{urn:missing}Header", schema = reg, error_on_missing = TRUE))

  # Prefixed QName: single mapping, unique hit under collision, ambiguous collision, unknown prefix
  expect_equal(soap_resolve_candidate("a:Alpha", schema = reg)$key, "{urn:a}Alpha")
  expect_equal(soap_resolve_candidate("col_a:Alpha", schema = reg)$key, "{urn:a}Alpha")
  expect_null(soap_resolve_candidate("shared:Header", schema = reg))
  expect_error(
    soap_resolve_candidate("shared:Header", schema = reg, error_on_ambiguous = TRUE),
    class = "soap_type_error"
  )
  expect_null(soap_resolve_candidate("unknown:Alpha", schema = reg))
  expect_error(soap_resolve_candidate("unknown:Alpha", schema = reg, error_on_missing = TRUE))

  # Bare local name: unique vs missing vs ambiguous
  expect_equal(soap_resolve_candidate("Alpha", schema = reg)$key, "{urn:a}Alpha")
  expect_equal(soap_resolve_candidate("ElemOnly", schema = reg)$key, "{urn:a}ElemOnly")
  expect_null(soap_resolve_candidate("Header", schema = reg))
  expect_error(
    soap_resolve_candidate("Header", schema = reg, error_on_ambiguous = TRUE),
    class = "soap_type_error"
  )
  expect_null(soap_resolve_candidate("DoesNotExist", schema = reg))
  expect_error(soap_resolve_candidate("DoesNotExist", schema = reg, error_on_missing = TRUE))

  # Legacy literal prefixed key on plain list schema
  plain <- list("legacy:Item" = list(name = "Item", kind = "complex", elements = list()))
  expect_equal(soap_resolve_candidate("legacy:Item", schema = plain)$key, "legacy:Item")

  # XSD built-ins short-circuit on non-error path without missing-type scan,
  # while bare "string" still resolves to custom schema types named "string"
  expect_null(soap_resolve_candidate("xsd:string", schema = reg))
  expect_null(soap_resolve_candidate("xs:int", schema = reg))
  expect_null(soap_resolve_candidate("{http://www.w3.org/2001/XMLSchema}boolean", schema = reg))
  expect_null(soap_resolve_candidate("string", ns = soap_xsd_ns_uri(), schema = reg))
  expect_equal(soap_resolve_candidate("string", schema = reg)$key, "{urn:custom}string")
  expect_equal(soap_resolve_candidate("cust:string", schema = reg)$key, "{urn:custom}string")
  expect_error(soap_resolve_candidate("xsd:bogus", schema = reg, error_on_missing = TRUE))
})

build_bdti_tree_xml <- function(n_leaves = 1050L) {
  leaves <- sprintf(
    '<PfNode Type="PORTFOLIO" Name="P%d" Description="d"/>',
    seq_len(n_leaves)
  )
  paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/">',
    "<s:Body>",
    '<GetPortfolioTreeResponse xmlns="http://barra.com/cp/bdti">',
    '<Folder Owner="SYSTEM" Path="/f1">',
    paste(leaves, collapse = ""),
    "</Folder>",
    "</GetPortfolioTreeResponse>",
    "</s:Body>",
    "</s:Envelope>"
  )
}

test_that("deserialization performs zero soap_collect_candidates calls on large dynamic and static payloads", {
  wsdl_path <- testthat::test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  skip_if_not(file.exists(wsdl_path), "BDTInteractive.xml fixture missing")

  doc <- xml2::read_xml(build_bdti_tree_xml(1050L))

  # 1. Dynamic client deserialization (>= 1,000 elements)
  wsdl <- WSDLParser$new(wsdl_path)
  schema <- wsdl$get_type_definitions()
  reg <- attr(schema, "soapr_registry")
  fac <- Factory$new(wsdl)

  expect_false(is.null(reg$indices$types_first$by_qname))
  expect_false(is.null(reg$indices$elements_first$by_qname))

  dyn_counter <- new.env(parent = emptyenv())
  dyn_counter$n <- 0L
  inc_dyn <- local({
    e <- dyn_counter
    function() e$n <- e$n + 1L
  })
  ns_soapr <- asNamespace("soapr")
  trace(
    "soap_collect_candidates",
    tracer = bquote(.(inc_dyn)()),
    print = FALSE,
    where = ns_soapr
  )
  dyn_res <- tryCatch(
    soap_extract_response_object(
      doc,
      schema = schema,
      deserialize_fn = function(node, type_name) fac$deserialize(node, type_name),
      output_element = "GetPortfolioTreeResponse"
    ),
    finally = try(untrace("soap_collect_candidates", where = ns_soapr), silent = TRUE)
  )
  expect_equal(dyn_counter$n, 0L)
  expect_length(dyn_res$Folder[[1L]]$PfNode, 1050L)

  # 2. Generated static client deserialization (>= 1,000 elements)
  skip_if_not_installed("pkgload")
  tmp_root <- tempfile("soapr_perf_static_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE), add = TRUE)

  gen <- Generator$new(wsdl)
  suppressMessages(gen$generate_package(tmp_root, "bdtiperfunit"))
  pkg_dir <- file.path(tmp_root, "bdtiperfunit")
  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(try(pkgload::unload("bdtiperfunit"), silent = TRUE), add = TRUE, after = FALSE)

  ns_stat <- asNamespace("bdtiperfunit")
  stat_counter <- new.env(parent = emptyenv())
  stat_counter$n <- 0L
  inc_stat <- local({
    e <- stat_counter
    function() e$n <- e$n + 1L
  })
  trace(
    "soap_collect_candidates",
    tracer = bquote(.(inc_stat)()),
    print = FALSE,
    where = ns_stat
  )
  stat_factory <- ns_stat$TypeFactory$new()
  stat_res <- tryCatch(
    ns_stat$extract_response_object(
      doc,
      schema = ns_stat$get_schema(),
      factory = stat_factory,
      output_element = "GetPortfolioTreeResponse"
    ),
    finally = try(untrace("soap_collect_candidates", where = ns_stat), silent = TRUE)
  )
  expect_equal(stat_counter$n, 0L)
  expect_identical(stat_res, dyn_res)

  # Static factory constructor lookup with bare local names, atomic ctor_map, and character(0)
  folder_node <- xml2::xml_find_first(doc, ".//*[local-name()='Folder']")
  dyn_folder <- ns_stat$deserialize_dynamic(
    folder_node,
    "Folder",
    schema = ns_stat$get_schema(),
    factory = stat_factory
  )
  expect_s3_class(dyn_folder, "soap_object")
  expect_equal(attr(dyn_folder, "soap_type"), "Folder")
  expect_length(dyn_folder$PfNode, 1050L)

  expect_equal(
    ns_stat$resolve_static_factory_ctor(
      stat_factory,
      "{http://barra.com/cp/bdti}Folder",
      schema = ns_stat$get_schema(),
      ctor_map = character(0)
    ),
    "Folder"
  )
  expect_null(
    ns_stat$resolve_static_factory_ctor(
      stat_factory,
      "NonExistentType",
      schema = ns_stat$get_schema(),
      ctor_map = c("{http://barra.com/cp/bdti}Other" = "Other")
    )
  )

  # 3. Unindexed legacy plain list schema normalizes once across deep recursion
  plain_schema <- list(
    TreeNode = list(
      name = "TreeNode",
      kind = "complex",
      attributes = list(Name = list(type = "xsd:string")),
      elements = list(
        Item = list(type = "xsd:string", maxOccurs = "unbounded")
      )
    )
  )
  plain_doc <- xml2::read_xml(paste0(
    "<TreeNode>",
    paste(sprintf("<Item>v%d</Item>", seq_len(250L)), collapse = ""),
    "</TreeNode>"
  ))
  build_counter <- new.env(parent = emptyenv())
  build_counter$n <- 0L
  inc_build <- local({
    e <- build_counter
    function() e$n <- e$n + 1L
  })
  trace(
    "soap_build_candidates",
    tracer = bquote(.(inc_build)()),
    print = FALSE,
    where = ns_soapr
  )
  plain_res <- tryCatch(
    soap_deserialize(plain_doc, "TreeNode", plain_schema),
    finally = try(untrace("soap_build_candidates", where = ns_soapr), silent = TRUE)
  )
  expect_lte(build_counter$n, 2L)
  expect_length(plain_res$Item, 250L)
})
