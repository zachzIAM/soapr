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

test_that("soap_parse_qname cache returns identical results on hits and enforces its 4096-entry cap", {
  ns_soapr <- asNamespace("soapr")
  cache_env <- ns_soapr$.soap_qname_cache
  rm(list = ls(cache_env, all.names = TRUE), envir = cache_env)

  inputs <- list(
    "  Order  ",
    "{urn:orders}Header",
    "tns:Status",
    "",
    "   ",
    NULL,
    "{unclosed",
    "{}local",
    "{urn:a}",
    ":local",
    "prefix:",
    "a:b:c"
  )
  for (inp in inputs) {
    miss_val <- soap_parse_qname(inp)
    hit_val <- soap_parse_qname(inp)
    expect_identical(hit_val, miss_val)
  }

  cap_ok <- TRUE
  for (i in seq_len(4500L)) {
    res <- soap_parse_qname(sprintf("ns%d:Type%d", i, i))
    if (!identical(res$prefix, sprintf("ns%d", i))) {
      cap_ok <- FALSE
      break
    }
    if (i == 4097L && length(cache_env) > 4096L) {
      cap_ok <- FALSE
      break
    }
  }
  expect_true(cap_ok)
  expect_lte(length(cache_env), 4096L)
})

test_that("BDTI 5223-element static deserialization and negative ctor lookup hit caches cleanly", {
  wsdl_path <- testthat::test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  skip_if_not(file.exists(wsdl_path), "BDTInteractive.xml fixture missing")
  skip_if_not_installed("pkgload")

  make_pf_tree <- function(fi, ni) {
    d1 <- vapply(1:3, function(a) {
      d2 <- sprintf('<PfNode Type="PORTFOLIO" Name="P_%d_%d_%d_%d" Description="d"/>', fi, ni, a, 1:3)
      sprintf(
        '<PfNode Type="PORTFOLIO" Name="P_%d_%d_%d" Description="d">%s</PfNode>',
        fi,
        ni,
        a,
        paste(d2, collapse = "")
      )
    }, character(1))
    sprintf('<PfNode Type="PORTFOLIO" Name="P_%d_%d" Description="d">%s</PfNode>', fi, ni, paste(d1, collapse = ""))
  }
  folders <- vapply(1:20, function(fi) {
    nodes <- paste(vapply(1:20, function(ni) make_pf_tree(fi, ni), character(1)), collapse = "")
    sprintf('<Folder Owner="SYSTEM" Path="/f%d">%s</Folder>', fi, nodes)
  }, character(1))
  xml_str <- paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/"><s:Body>',
    '<GetPortfolioTreeResponse xmlns="http://barra.com/cp/bdti">',
    paste(folders, collapse = ""),
    "</GetPortfolioTreeResponse></s:Body></s:Envelope>"
  )
  doc <- xml2::read_xml(xml_str)

  tmp_root <- tempfile("soapr_perf86_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE), add = TRUE)

  wsdl <- WSDLParser$new(wsdl_path)
  suppressMessages(Generator$new(wsdl)$generate_package(tmp_root, "bdtiperf86"))
  pkg_dir <- file.path(tmp_root, "bdtiperf86")
  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(try(pkgload::unload("bdtiperf86"), silent = TRUE), add = TRUE, after = FALSE)

  ns_stat <- asNamespace("bdtiperf86")
  rm(list = ls(ns_stat$.soap_qname_cache, all.names = TRUE), envir = ns_stat$.soap_qname_cache)

  qname_counter <- new.env(parent = emptyenv())
  qname_counter$n <- 0L
  inc_qname <- local({
    e <- qname_counter
    function() e$n <- e$n + 1L
  })
  ctor_counter <- new.env(parent = emptyenv())
  ctor_counter$n <- 0L
  inc_ctor <- local({
    e <- ctor_counter
    function() e$n <- e$n + 1L
  })

  trace("soap_parse_qname_impl", tracer = bquote(.(inc_qname)()), print = FALSE, where = ns_stat)
  trace("resolve_static_factory_ctor", tracer = bquote(.(inc_ctor)()), print = FALSE, where = ns_stat)
  stat_factory <- ns_stat$TypeFactory$new()
  stat_res <- tryCatch(
    ns_stat$extract_response_object(
      doc,
      schema = ns_stat$get_schema(),
      factory = stat_factory,
      output_element = "GetPortfolioTreeResponse"
    ),
    finally = {
      try(untrace("soap_parse_qname_impl", where = ns_stat), silent = TRUE)
      try(untrace("resolve_static_factory_ctor", where = ns_stat), silent = TRUE)
    }
  )
  expect_length(stat_res$Folder, 20L)
  expect_lte(qname_counter$n, 10L)
  expect_lte(ctor_counter$n, 3L)

  # #127: deterministic trimws and soap_resolve_candidate call-count guards (after warm-up)
  ns_base <- asNamespace("base")
  trimws_stat <- new.env(parent = emptyenv())
  trimws_stat$n <- 0L
  inc_trimws_stat <- local({
    e <- trimws_stat
    function() e$n <- e$n + 1L
  })
  resolve_stat <- new.env(parent = emptyenv())
  resolve_stat$n <- 0L
  inc_resolve_stat <- local({
    e <- resolve_stat
    function() e$n <- e$n + 1L
  })
  trace("trimws", tracer = bquote(.(inc_trimws_stat)()), print = FALSE, where = ns_base)
  trace("soap_resolve_candidate", tracer = bquote(.(inc_resolve_stat)()), print = FALSE, where = ns_stat)
  stat_res2 <- tryCatch(
    ns_stat$extract_response_object(
      doc,
      schema = ns_stat$get_schema(),
      factory = stat_factory,
      output_element = "GetPortfolioTreeResponse"
    ),
    finally = {
      try(untrace("trimws", where = ns_base), silent = TRUE)
      try(untrace("soap_resolve_candidate", where = ns_stat), silent = TRUE)
    }
  )
  expect_identical(stat_res2, stat_res)
  expect_lte(trimws_stat$n, 10L)
  expect_lte(resolve_stat$n, 2000L)

  # Dynamic 5223-element warm-up + deterministic call-count guards
  dyn_schema <- wsdl$get_type_definitions()
  dyn_fac <- Factory$new(wsdl)
  ns_soapr <- asNamespace("soapr")
  dyn_warmup <- soap_extract_response_object(
    doc,
    schema = dyn_schema,
    deserialize_fn = function(node, type_name) dyn_fac$deserialize(node, type_name),
    output_element = "GetPortfolioTreeResponse"
  )
  trimws_dyn <- new.env(parent = emptyenv())
  trimws_dyn$n <- 0L
  inc_trimws_dyn <- local({
    e <- trimws_dyn
    function() e$n <- e$n + 1L
  })
  resolve_dyn <- new.env(parent = emptyenv())
  resolve_dyn$n <- 0L
  inc_resolve_dyn <- local({
    e <- resolve_dyn
    function() e$n <- e$n + 1L
  })
  trace("trimws", tracer = bquote(.(inc_trimws_dyn)()), print = FALSE, where = ns_base)
  trace("soap_resolve_candidate", tracer = bquote(.(inc_resolve_dyn)()), print = FALSE, where = ns_soapr)
  dyn_res2 <- tryCatch(
    soap_extract_response_object(
      doc,
      schema = dyn_schema,
      deserialize_fn = function(node, type_name) dyn_fac$deserialize(node, type_name),
      output_element = "GetPortfolioTreeResponse"
    ),
    finally = {
      try(untrace("trimws", where = ns_base), silent = TRUE)
      try(untrace("soap_resolve_candidate", where = ns_soapr), silent = TRUE)
    }
  )
  expect_identical(dyn_res2, dyn_warmup)
  expect_lte(trimws_dyn$n, 10L)
  expect_lte(resolve_dyn$n, 2000L)

  # Negative-result caching in static instantiator closures when factory lacks constructor
  partial_factory <- list(Unrelated = function(...) NULL)
  schema <- ns_stat$get_schema()
  inst_complex <- ns_stat$static_instantiate_complex(partial_factory, schema)
  inst_leaf <- ns_stat$static_instantiate_leaf(partial_factory, schema)

  neg_counter <- new.env(parent = emptyenv())
  neg_counter$n <- 0L
  inc_neg <- local({
    e <- neg_counter
    function() e$n <- e$n + 1L
  })
  trace("resolve_static_factory_ctor", tracer = bquote(.(inc_neg)()), print = FALSE, where = ns_stat)
  tryCatch({
    for (k in seq_len(4L)) {
      expect_null(inst_complex("Folder", list()))
    }
    expect_equal(neg_counter$n, 1L)

    neg_counter$n <- 0L
    for (k in seq_len(4L)) {
      expect_null(inst_leaf("xsd:string", "abc"))
    }
    expect_equal(neg_counter$n, 1L)
  }, finally = try(untrace("resolve_static_factory_ctor", where = ns_stat), silent = TRUE))
})

test_that("#127: simple_base index matches uncached walk and stays isolated across schemas", {
  wsdl_path <- testthat::test_path("testdata", "valid_wsdls", "BDTInteractive.xml")
  skip_if_not(file.exists(wsdl_path), "BDTInteractive.xml fixture missing")

  wsdl <- WSDLParser$new(wsdl_path)
  schema <- wsdl$get_type_definitions()
  reg <- attr(schema, "soapr_registry")
  expect_false(is.null(reg$indices$simple_base))

  for (cand in reg$indices$types_first$candidates) {
    if (!identical(cand$kind, "simple")) {
      next
    }
    expected_walk <- soapr:::soap_resolve_base_type_walk(cand$key, schema = schema, ns = cand$ns)
    expect_identical(
      soapr:::soap_resolve_simple_base_type(cand$key, schema = schema),
      expected_walk
    )
    expect_identical(
      soapr:::soap_resolve_simple_base_type(paste0("bdti:", cand$local), schema = schema),
      expected_walk
    )
  }

  # Two dynamic clients with identical simple-type QName but different base types stay isolated
  make_wsdl <- function(base_type) {
    tf <- tempfile(fileext = ".wsdl")
    writeLines(
      c(
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/"',
        '  xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
        '  xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
        '  xmlns:tns="urn:shared" targetNamespace="urn:shared">',
        '  <wsdl:types><xsd:schema targetNamespace="urn:shared">',
        '    <xsd:simpleType name="CodeType">',
        sprintf('      <xsd:restriction base="%s"/>', base_type),
        "    </xsd:simpleType>",
        '    <xsd:element name="Echo" type="tns:CodeType"/>',
        "  </xsd:schema></wsdl:types>",
        '  <wsdl:message name="EchoIn"><wsdl:part name="parameters" element="tns:Echo"/></wsdl:message>',
        '  <wsdl:message name="EchoOut"><wsdl:part name="parameters" element="tns:Echo"/></wsdl:message>',
        '  <wsdl:portType name="PT"><wsdl:operation name="Echo">',
        '    <wsdl:input message="tns:EchoIn"/><wsdl:output message="tns:EchoOut"/>',
        "  </wsdl:operation></wsdl:portType>",
        '  <wsdl:binding name="B" type="tns:PT">',
        '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
        '    <wsdl:operation name="Echo"><soap:operation soapAction="Echo"/>',
        '      <wsdl:input><soap:body use="literal"/></wsdl:input>',
        '      <wsdl:output><soap:body use="literal"/></wsdl:output>',
        "    </wsdl:operation></wsdl:binding>",
        '  <wsdl:service name="Svc"><wsdl:port name="Port" binding="tns:B">',
        '    <soap:address location="http://localhost/echo"/>',
        "  </wsdl:port></wsdl:service>",
        "</wsdl:definitions>"
      ),
      tf
    )
    tf
  }

  w_int <- make_wsdl("xsd:int")
  w_str <- make_wsdl("xsd:string")
  on.exit(unlink(c(w_int, w_str)), add = TRUE)

  svc_int <- soap_client(w_int, transport = function(req) stop("unused"))
  svc_str <- soap_client(w_str, transport = function(req) stop("unused"))

  base_int <- soapr:::soap_resolve_simple_base_type("{urn:shared}CodeType", schema = svc_int$factory$types)
  base_str <- soapr:::soap_resolve_simple_base_type("{urn:shared}CodeType", schema = svc_str$factory$types)
  expect_identical(base_int, "{http://www.w3.org/2001/XMLSchema}int")
  expect_identical(base_str, "{http://www.w3.org/2001/XMLSchema}string")
})
