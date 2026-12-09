xsd_non_empty_scalar <- function(x) {
  if (!is.null(x) && length(x) == 1L && !is.na(x) && nzchar(x)) x else NULL
}

wsdl_extend_namespace <- function(ns) {
  std_ns <- c(
    xsd = "http://www.w3.org/2001/XMLSchema",
    wsdl = "http://schemas.xmlsoap.org/wsdl/",
    soap = "http://schemas.xmlsoap.org/wsdl/soap/",
    soap12 = "http://schemas.xmlsoap.org/wsdl/soap12/",
    http = "http://schemas.xmlsoap.org/wsdl/http/"
  )

  current_ns <- if (length(ns) > 0L) {
    stats::setNames(as.character(ns), names(ns))
  } else {
    character(0)
  }
  combined <- c(current_ns, std_ns)
  combined <- combined[!duplicated(names(combined))]
  combined[!is.na(names(combined)) & nzchar(names(combined))]
}

wsdl_strip_ns <- function(str) {
  if (is.null(str)) {
    return(NULL)
  }
  if (is.na(str)) {
    return(NA)
  }

  parts <- strsplit(str, ":")[[1]]
  if (length(parts) > 1) parts[2] else parts[1]
}

wsdl_parse_documentation <- function(node, schema_ns) {
  doc_node <- xml2::xml_find_first(node, "./wsdl:documentation", schema_ns)
  if (is_xml_missing(doc_node)) {
    doc_node <- xml2::xml_find_first(
      node,
      ".//xsd:annotation/xsd:documentation",
      schema_ns
    )
  }

  if (!is_xml_missing(doc_node)) {
    return(trimws(xml2::xml_text(doc_node)))
  }
  NULL
}

xsd_collect_schemas <- function(
  doc,
  ns,
  source = NULL,
  schema_loader = NULL,
  config = NULL,
  fetcher = NULL,
  cache_dir = NULL,
  cache_ttl = Inf,
  force_refresh = FALSE,
  verbose = FALSE
) {
  state <- new.env(parent = emptyenv())
  state$schemas <- list()
  state$visited <- character(0)
  state$loader_opts <- list(
    schema_loader = schema_loader,
    config = config,
    fetcher = fetcher,
    cache_dir = cache_dir,
    cache_ttl = cache_ttl,
    force_refresh = force_refresh,
    verbose = verbose
  )

  if (!is.null(source) && nzchar(trimws(as.character(source)))) {
    state$visited <- wsdl_normalize_schema_key(source)
  }

  inline_nodes <- xml2::xml_find_all(doc, "//xsd:schema", ns)
  for (node in inline_nodes) {
    xsd_process_schema_node(
      schema_node = node,
      schema_ns = ns,
      source_uri = source,
      kind = "inline",
      inherited_tns = NA_character_,
      state = state
    )
  }

  state$schemas
}

xsd_process_schema_node <- function(
  schema_node,
  schema_ns,
  source_uri,
  kind,
  inherited_tns = NA_character_,
  state
) {
  tns <- xml2::xml_attr(schema_node, "targetNamespace")
  if (is.na(tns) || !nzchar(tns)) {
    tns <- inherited_tns
  }
  efd <- xml2::xml_attr(schema_node, "elementFormDefault")
  if (is.na(efd) || !nzchar(efd)) {
    efd <- "unqualified"
  }
  afd <- xml2::xml_attr(schema_node, "attributeFormDefault")
  if (is.na(afd) || !nzchar(afd)) {
    afd <- "unqualified"
  }

  local_ns <- xml2::xml_ns(schema_node)
  effective_ns <- wsdl_extend_namespace(c(local_ns, schema_ns))

  state$schemas[[length(state$schemas) + 1L]] <- list(
    node = schema_node,
    ns = effective_ns,
    target_namespace = tns,
    element_form_default = efd,
    attribute_form_default = afd,
    source = source_uri,
    kind = kind
  )

  imports <- xml2::xml_find_all(schema_node, "./xsd:import", effective_ns)
  for (imp in imports) {
    loc <- xml2::xml_attr(imp, "schemaLocation")
    imp_tns <- xml2::xml_attr(imp, "namespace")
    resolved <- wsdl_resolve_schema_location(loc, source_uri)
    if (!is.null(resolved)) {
      xsd_load_external_schema(resolved, kind = "import", inherited_tns = imp_tns, state = state)
    }
  }

  includes <- xml2::xml_find_all(schema_node, "./xsd:include", effective_ns)
  for (inc in includes) {
    loc <- xml2::xml_attr(inc, "schemaLocation")
    resolved <- wsdl_resolve_schema_location(loc, source_uri)
    if (!is.null(resolved)) {
      xsd_load_external_schema(resolved, kind = "include", inherited_tns = tns, state = state)
    }
  }
}

xsd_load_external_schema <- function(uri, kind, inherited_tns, state) {
  key <- wsdl_normalize_schema_key(uri)
  if (!nzchar(key) || key %in% state$visited) {
    return(invisible(NULL))
  }
  state$visited <- c(state$visited, key)

  opts <- state$loader_opts
  ext_doc <- wsdl_fetch_schema_doc(
    uri,
    schema_loader = opts$schema_loader,
    config = opts$config,
    fetcher = opts$fetcher,
    cache_dir = opts$cache_dir,
    cache_ttl = opts$cache_ttl,
    force_refresh = opts$force_refresh,
    verbose = isTRUE(opts$verbose)
  )
  if (is.null(ext_doc)) {
    return(invisible(NULL))
  }

  ext_ns <- wsdl_extend_namespace(xml2::xml_ns(ext_doc))
  schema_nodes <- xml2::xml_find_all(ext_doc, "//xsd:schema", ext_ns)
  for (s_node in schema_nodes) {
    xsd_process_schema_node(
      schema_node = s_node,
      schema_ns = ext_ns,
      source_uri = uri,
      kind = kind,
      inherited_tns = inherited_tns,
      state = state
    )
  }
  invisible(NULL)
}

xsd_parse_schema_defaults <- function(schemas, wsdl_tns) {
  if (length(schemas) == 0L) {
    return(list(
      element_form_default = "unqualified",
      attribute_form_default = "unqualified"
    ))
  }

  inline_schemas <- Filter(function(s) identical(s$kind, "inline"), schemas)
  primary <- if (length(inline_schemas) > 0L) {
    tns_matches <- Filter(function(s) identical(s$target_namespace, wsdl_tns), inline_schemas)
    if (length(tns_matches) > 0L) tns_matches[[1]] else inline_schemas[[1]]
  } else {
    schemas[[1]]
  }

  list(
    element_form_default = primary$element_form_default,
    attribute_form_default = primary$attribute_form_default
  )
}

xsd_format_schemas_meta <- function(schemas) {
  lapply(schemas, function(s) {
    list(
      target_namespace = s$target_namespace,
      element_form_default = s$element_form_default,
      attribute_form_default = s$attribute_form_default,
      source = s$source,
      kind = s$kind
    )
  })
}

xsd_find_schema_definition <- function(schemas, tag, name, target_ns = NULL) {
  if (!soap_is_nonempty_scalar(name)) {
    return(NULL)
  }
  xpath <- sprintf("./xsd:%s[@name='%s']", tag, name)
  has_tns <- soap_is_nonempty_scalar(target_ns)
  if (has_tns) {
    tns_str <- trimws(as.character(target_ns))
    for (entry in schemas) {
      entry_tns <- xsd_non_empty_scalar(entry$target_namespace)
      if (!identical(entry_tns, tns_str)) {
        next
      }
      node <- xml2::xml_find_first(entry$node, xpath, entry$ns)
      if (!is_xml_missing(node)) {
        return(list(node = node, ns = entry$ns, schema_meta = entry))
      }
    }
    return(NULL)
  }

  for (entry in schemas) {
    node <- xml2::xml_find_first(entry$node, xpath, entry$ns)
    if (!is_xml_missing(node)) {
      return(list(node = node, ns = entry$ns, schema_meta = entry))
    }
  }
  NULL
}

xsd_find_global_element <- function(schemas, elem_name, target_ns = NULL) {
  xsd_find_schema_definition(schemas, "element", elem_name, target_ns = target_ns)
}

xsd_find_complex_type <- function(schemas, type_name, target_ns = NULL) {
  xsd_find_schema_definition(schemas, "complexType", type_name, target_ns = target_ns)
}

xsd_collect_namespace_map <- function(schemas, doc_ns = NULL) {
  boilerplate_uris <- c(
    "http://schemas.xmlsoap.org/wsdl/",
    "http://schemas.xmlsoap.org/wsdl/soap/",
    "http://schemas.xmlsoap.org/wsdl/soap12/",
    "http://schemas.xmlsoap.org/wsdl/http/",
    "http://www.w3.org/2001/XMLSchema",
    "http://www.w3.org/2001/XMLSchema-instance",
    "http://www.w3.org/XML/1998/namespace"
  )
  prefix_to_uris <- list()
  add_bindings <- function(ns_vec) {
    if (is.null(ns_vec) || length(ns_vec) == 0L) {
      return(invisible(NULL))
    }
    nms <- names(ns_vec)
    for (i in seq_along(ns_vec)) {
      pfx <- if (!is.null(nms)) nms[[i]] else ""
      uri <- unname(ns_vec[[i]])
      if (
        soap_is_nonempty_scalar(pfx) &&
          soap_is_nonempty_scalar(uri) &&
          !(uri %in% boilerplate_uris)
      ) {
        prefix_to_uris[[pfx]] <<- unique(c(prefix_to_uris[[pfx]], uri))
      }
    }
  }

  if (!is.null(doc_ns)) {
    add_bindings(doc_ns)
  }
  for (entry in schemas) {
    add_bindings(entry$ns)
    if (!is.null(entry$node) && inherits(entry$node, "xml_node")) {
      node_map <- soap_get_node_ns_map(entry$node)
      add_bindings(node_map$prefixes)
    }
  }

  namespaces <- character(0)
  prefix_collisions <- list()
  for (pfx in names(prefix_to_uris)) {
    uris <- prefix_to_uris[[pfx]]
    if (length(uris) == 1L) {
      namespaces[[pfx]] <- uris[1L]
    } else if (length(uris) > 1L) {
      prefix_collisions[[pfx]] <- uris
    }
  }
  list(namespaces = namespaces, prefix_collisions = prefix_collisions)
}
