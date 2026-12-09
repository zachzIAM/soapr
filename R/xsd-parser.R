xsd_resolve_attr_qname <- function(node, attr_name, schema_ns = NULL, owner_tns = NULL, schemas = NULL) {
  raw_val <- xml2::xml_attr(node, attr_name)
  q <- soap_resolve_xml_qname(raw_val, node = node, schema_ns = schema_ns)
  if (is.null(q)) {
    return(NULL)
  }
  if (
    !isTRUE(q$is_expanded) &&
      is.null(q$prefix) &&
      is.null(q$ns) &&
      soap_is_nonempty_scalar(owner_tns) &&
      !is.null(schemas) &&
      !(q$local %in% soap_builtin_xsd_types())
  ) {
    found <- xsd_find_schema_definition(schemas, "complexType", q$local, target_ns = owner_tns) %||%
      xsd_find_schema_definition(schemas, "simpleType", q$local, target_ns = owner_tns) %||%
      xsd_find_schema_definition(schemas, "element", q$local, target_ns = owner_tns)
    if (!is.null(found)) {
      q$ns <- as.character(owner_tns)
      q$qname <- soap_format_qname(q$local, q$ns)
    }
  }
  q
}

xsd_parse_attribute_list <- function(owner_node, schema_ns, owner_tns = NULL, schemas = NULL) {
  attrs <- xml2::xml_find_all(owner_node, "./xsd:attribute", schema_ns)
  attr_defs <- list()
  for (a in attrs) {
    name <- xml2::xml_attr(a, "name")
    if (!is.na(name)) {
      tq <- xsd_resolve_attr_qname(a, "type", schema_ns = schema_ns, owner_tns = owner_tns, schemas = schemas)
      adef <- list(
        name = name,
        type = if (!is.null(tq)) tq$local else NA_character_,
        use = xml2::xml_attr(a, "use"),
        default = xml2::xml_attr(a, "default"),
        documentation = wsdl_parse_documentation(a, schema_ns = schema_ns)
      )
      if (!is.null(tq) && soap_is_nonempty_scalar(tq$qname)) {
        adef$type_qname <- tq$qname
      }
      if (!is.null(tq) && soap_is_nonempty_scalar(tq$ns)) {
        adef$type_ns <- tq$ns
      }
      attr_defs[[name]] <- adef
    }
  }
  attr_defs
}

xsd_collect_compositor_elems <- function(container, in_choice = FALSE, inherited_max = NULL) {
  items <- list()
  children <- xml2::xml_children(container)
  for (child in children) {
    local_name <- xml2::xml_name(child)
    if (local_name == "element") {
      items[[length(items) + 1L]] <- list(
        node = child,
        in_choice = in_choice,
        inherited_max = inherited_max
      )
    } else if (local_name %in% c("sequence", "all", "choice")) {
      child_in_choice <- in_choice || identical(local_name, "choice")
      comp_max <- xml2::xml_attr(child, "maxOccurs")
      next_max <- if (!is.na(comp_max)) comp_max else inherited_max
      sub_items <- xsd_collect_compositor_elems(
        child,
        in_choice = child_in_choice,
        inherited_max = next_max
      )
      if (length(sub_items) > 0L) {
        items <- c(items, sub_items)
      }
    }
  }
  items
}

xsd_parse_simple_type <- function(node, schema_ns, schema_meta = NULL, schemas = NULL) {
  owner_tns <- xsd_non_empty_scalar(schema_meta$target_namespace)
  list_node <- xml2::xml_find_first(node, "./xsd:list", schema_ns)
  if (!is_xml_missing(list_node)) {
    item_q <- xsd_resolve_attr_qname(
      list_node,
      "itemType",
      schema_ns = schema_ns,
      owner_tns = owner_tns,
      schemas = schemas
    )
    item_type <- if (!is.null(item_q)) item_q$local else NA_character_
    inline_st <- xml2::xml_find_first(list_node, "./xsd:simpleType", schema_ns)
    values <- character(0)
    if (is.na(item_type) && !is_xml_missing(inline_st)) {
      inline_def <- xsd_parse_simple_type(inline_st, schema_ns, schema_meta = schema_meta, schemas = schemas)
      item_type <- inline_def$base
      item_q <- if (!is.null(inline_def$base_qname)) {
        list(local = inline_def$base, qname = inline_def$base_qname, ns = inline_def$base_ns)
      } else {
        NULL
      }
      values <- inline_def$values %||% character(0)
    }
    res <- list(
      kind = "simple",
      base = item_type,
      values = values,
      is_list = TRUE
    )
    if (!is.null(item_q) && soap_is_nonempty_scalar(item_q$qname)) {
      res$base_qname <- item_q$qname
    }
    if (!is.null(item_q) && soap_is_nonempty_scalar(item_q$ns)) {
      res$base_ns <- item_q$ns
    }
    if (!is.null(owner_tns)) {
      res$target_namespace <- owner_tns
    }
    return(res)
  }

  restriction <- xml2::xml_find_first(node, "./xsd:restriction", schema_ns)
  bq <- if (!is_xml_missing(restriction)) {
    xsd_resolve_attr_qname(restriction, "base", schema_ns = schema_ns, owner_tns = owner_tns, schemas = schemas)
  } else {
    NULL
  }
  base <- if (!is.null(bq)) bq$local else NA_character_

  enums <- xml2::xml_find_all(restriction, "./xsd:enumeration", schema_ns)
  values <- xml2::xml_attr(enums, "value")

  res <- list(
    kind = "simple",
    base = base,
    values = values
  )
  if (!is.null(bq) && soap_is_nonempty_scalar(bq$qname)) {
    res$base_qname <- bq$qname
  }
  if (!is.null(bq) && soap_is_nonempty_scalar(bq$ns)) {
    res$base_ns <- bq$ns
  }
  if (!is.null(owner_tns)) {
    res$target_namespace <- owner_tns
  }
  res
}

xsd_parse_complex_type <- function(
  node,
  schemas,
  schema_ns,
  type_name = NULL,
  visited = character(0),
  nested_collector = NULL,
  schema_meta = NULL
) {
  owner_tns <- xsd_non_empty_scalar(schema_meta$target_namespace)
  owner_efd <- xsd_non_empty_scalar(schema_meta$element_form_default)
  owner_afd <- xsd_non_empty_scalar(schema_meta$attribute_form_default)

  effective_name <- xsd_non_empty_scalar(type_name)
  if (is.null(effective_name)) {
    effective_name <- xml2::xml_attr(node, "name")
  }
  if (!is.na(effective_name) && nzchar(effective_name)) {
    visited <- unique(c(visited, soap_format_qname(effective_name, owner_tns)))
  }

  attr_defs <- list()
  elem_defs <- list()
  is_simple_content <- FALSE
  simple_base <- NULL
  simple_base_qname <- NULL
  simple_base_ns <- NULL
  complex_base <- NULL
  complex_base_qname <- NULL
  complex_base_ns <- NULL

  # Check simpleContent (text value + attributes)
  sc_node <- xml2::xml_find_first(node, "./xsd:simpleContent/xsd:extension", schema_ns)
  if (is_xml_missing(sc_node)) {
    sc_node <- xml2::xml_find_first(node, "./xsd:simpleContent/xsd:restriction", schema_ns)
  }

  if (!is_xml_missing(sc_node)) {
    is_simple_content <- TRUE
    bq <- xsd_resolve_attr_qname(sc_node, "base", schema_ns = schema_ns, owner_tns = owner_tns, schemas = schemas)
    simple_base <- if (!is.null(bq) && soap_is_nonempty_scalar(bq$local)) bq$local else "string"
    simple_base_qname <- if (!is.null(bq) && soap_is_nonempty_scalar(bq$qname)) bq$qname else simple_base
    simple_base_ns <- if (!is.null(bq)) bq$ns else NULL

    base_visit_key <- soap_format_qname(simple_base, simple_base_ns)
    if (!base_visit_key %in% visited) {
      base_res <- xsd_find_complex_type(schemas, simple_base, target_ns = simple_base_ns)
      if (!is.null(base_res)) {
        base_def <- xsd_parse_complex_type(
          base_res$node,
          schemas = schemas,
          schema_ns = base_res$ns,
          type_name = simple_base,
          visited = c(visited, base_visit_key),
          nested_collector = nested_collector,
          schema_meta = base_res$schema_meta
        )
        attr_defs <- c(attr_defs, base_def$attributes)
        if (isTRUE(base_def$simple_content) && !is.null(base_def$base)) {
          simple_base <- base_def$base
          simple_base_qname <- base_def$base_qname %||% simple_base
          simple_base_ns <- base_def$base_ns
        }
      }
    }

    own_attrs <- xsd_parse_attribute_list(sc_node, schema_ns, owner_tns = owner_tns, schemas = schemas)
    for (an in names(own_attrs)) {
      attr_defs[[an]] <- own_attrs[[an]]
    }

    doc <- wsdl_parse_documentation(node, schema_ns = schema_ns)
    value_field <- if ("value" %in% names(attr_defs)) ".value" else "value"

    sc_res <- list(
      kind = "complex",
      attributes = attr_defs,
      elements = list(),
      simple_content = TRUE,
      base = simple_base,
      value_field = value_field,
      documentation = doc
    )
    if (soap_is_nonempty_scalar(simple_base_qname)) sc_res$base_qname <- simple_base_qname
    if (soap_is_nonempty_scalar(simple_base_ns)) sc_res$base_ns <- simple_base_ns
    if (!is.null(owner_tns)) sc_res$target_namespace <- owner_tns
    if (!is.null(owner_efd)) sc_res$element_form_default <- owner_efd
    if (!is.null(owner_afd)) sc_res$attribute_form_default <- owner_afd
    return(sc_res)
  }

  # Check complexContent inheritance (extension / restriction)
  cc_node <- xml2::xml_find_first(node, "./xsd:complexContent/xsd:extension", schema_ns)
  if (is_xml_missing(cc_node)) {
    cc_node <- xml2::xml_find_first(node, "./xsd:complexContent/xsd:restriction", schema_ns)
  }

  content_owner <- if (!is_xml_missing(cc_node)) cc_node else node

  if (!is_xml_missing(cc_node)) {
    bq <- xsd_resolve_attr_qname(cc_node, "base", schema_ns = schema_ns, owner_tns = owner_tns, schemas = schemas)
    base_name <- if (!is.null(bq)) bq$local else NULL
    base_ns <- if (!is.null(bq)) bq$ns else NULL
    base_visit_key <- if (!is.null(bq)) bq$qname else NULL
    if (soap_is_nonempty_scalar(base_name)) {
      complex_base <- base_name
      complex_base_qname <- bq$qname
      complex_base_ns <- base_ns
    }
    if (soap_is_nonempty_scalar(base_name) && !base_visit_key %in% visited) {
      base_res <- xsd_find_complex_type(schemas, base_name, target_ns = base_ns)
      if (!is.null(base_res)) {
        base_def <- xsd_parse_complex_type(
          base_res$node,
          schemas = schemas,
          schema_ns = base_res$ns,
          type_name = base_name,
          visited = c(visited, base_visit_key),
          nested_collector = nested_collector,
          schema_meta = base_res$schema_meta
        )
        for (an in names(base_def$attributes)) {
          attr_defs[[an]] <- base_def$attributes[[an]]
        }
        for (en in names(base_def$elements)) {
          elem_defs[[en]] <- base_def$elements[[en]]
        }
        if (isTRUE(base_def$simple_content)) {
          is_simple_content <- TRUE
          simple_base <- base_def$base
          simple_base_qname <- base_def$base_qname
          simple_base_ns <- base_def$base_ns
        }
      }
    }
  }

  # Parse own attributes
  own_attrs <- xsd_parse_attribute_list(content_owner, schema_ns, owner_tns = owner_tns, schemas = schemas)
  for (an in names(own_attrs)) {
    attr_defs[[an]] <- own_attrs[[an]]
  }

  # Parse own elements from sequence / choice / all compositors
  elem_items <- xsd_collect_compositor_elems(content_owner)
  for (item in elem_items) {
    e <- item$node
    name <- xml2::xml_attr(e, "name")
    tq <- xsd_resolve_attr_qname(e, "type", schema_ns = schema_ns, owner_tns = owner_tns, schemas = schemas)
    type <- if (!is.null(tq)) tq$local else NA_character_
    type_qname <- if (!is.null(tq)) tq$qname else NULL
    type_ns <- if (!is.null(tq)) tq$ns else NULL
    ref_qname <- NULL
    elem_is_ref <- FALSE
    elem_tns <- owner_tns
    elem_efd <- owner_efd
    elem_nillable <- tolower(trimws(xml2::xml_attr(e, "nillable"))) %in% c("true", "1")

    if (is.na(name)) {
      rq <- xsd_resolve_attr_qname(e, "ref", schema_ns = schema_ns, owner_tns = owner_tns, schemas = schemas)
      if (!is.null(rq) && soap_is_nonempty_scalar(rq$local)) {
        ref <- rq$local
        name <- ref
        elem_is_ref <- TRUE
        ref_qname <- rq$qname
        if (soap_is_nonempty_scalar(rq$ns)) {
          elem_tns <- rq$ns
        }
        resolved <- xsd_find_global_element(schemas, ref, target_ns = rq$ns)

        if (!is.null(resolved)) {
          global_elem <- resolved$node
          global_ns <- resolved$ns
          res_tns <- xsd_non_empty_scalar(resolved$schema_meta$target_namespace)
          if (!is.null(res_tns)) {
            elem_tns <- res_tns
          }
          if (!elem_nillable) {
            elem_nillable <- tolower(trimws(xml2::xml_attr(global_elem, "nillable"))) %in% c("true", "1")
          }
          rtq <- xsd_resolve_attr_qname(
            global_elem,
            "type",
            schema_ns = global_ns,
            owner_tns = res_tns,
            schemas = schemas
          )
          if (!is.null(rtq) && soap_is_nonempty_scalar(rtq$local)) {
            type <- rtq$local
            type_qname <- rtq$qname
            type_ns <- rtq$ns
          } else if (
            !is_xml_missing(xml2::xml_find_first(global_elem, "./xsd:complexType", global_ns)) ||
              !is_xml_missing(xml2::xml_find_first(global_elem, "./xsd:simpleType", global_ns))
          ) {
            type <- ref
            type_qname <- soap_format_qname(ref, elem_tns)
            type_ns <- elem_tns
          }
        }

        if (is.na(type)) {
          type <- ref
          type_qname <- ref_qname
          type_ns <- elem_tns
        }
      }
    } else if (is.na(type)) {
      nested_prefix <- if (!is.na(effective_name) && nzchar(effective_name)) {
        paste0(effective_name, "_", name)
      } else {
        name
      }
      nested_qname <- soap_format_qname(nested_prefix, owner_tns)
      inline_ct <- xml2::xml_find_first(e, "./xsd:complexType", schema_ns)
      inline_st <- xml2::xml_find_first(e, "./xsd:simpleType", schema_ns)
      if (!is_xml_missing(inline_ct)) {
        type <- nested_prefix
        type_qname <- nested_qname
        type_ns <- owner_tns
        nested_def <- xsd_parse_complex_type(
          inline_ct,
          schemas = schemas,
          schema_ns = schema_ns,
          type_name = nested_prefix,
          visited = visited,
          nested_collector = nested_collector,
          schema_meta = schema_meta
        )
        nested_def$name <- nested_prefix
        nested_def$qname <- nested_qname
        if (!is.null(nested_collector)) {
          nested_collector$types[[nested_qname]] <- nested_def
        }
      } else if (!is_xml_missing(inline_st)) {
        type <- nested_prefix
        type_qname <- nested_qname
        type_ns <- owner_tns
        nested_st <- xsd_parse_simple_type(
          inline_st,
          schema_ns = schema_ns,
          schema_meta = schema_meta,
          schemas = schemas
        )
        nested_st$name <- nested_prefix
        nested_st$qname <- nested_qname
        if (!is.null(nested_collector)) {
          nested_collector$types[[nested_qname]] <- nested_st
        }
      }
    }

    if (!is.na(name)) {
      elem_min <- xml2::xml_attr(e, "minOccurs")
      if (isTRUE(item$in_choice)) {
        elem_min <- "0"
      }
      elem_max <- xml2::xml_attr(e, "maxOccurs")
      if (is.na(elem_max) && !is.null(item$inherited_max) && !is.na(item$inherited_max)) {
        elem_max <- item$inherited_max
      }
      edef <- list(
        name = name,
        type = type,
        minOccurs = elem_min,
        maxOccurs = elem_max,
        default = xml2::xml_attr(e, "default"),
        nillable = elem_nillable,
        documentation = wsdl_parse_documentation(e, schema_ns = schema_ns)
      )
      if (soap_is_nonempty_scalar(type_qname)) {
        edef$type_qname <- type_qname
      }
      if (soap_is_nonempty_scalar(type_ns)) {
        edef$type_ns <- type_ns
      }
      if (soap_is_nonempty_scalar(ref_qname)) {
        edef$ref_qname <- ref_qname
      }
      if (elem_is_ref) {
        edef$is_ref <- TRUE
      }
      if (!is.null(elem_tns)) {
        edef$target_namespace <- elem_tns
      }
      if (!is.null(elem_efd)) {
        edef$element_form_default <- if (elem_is_ref) "qualified" else elem_efd
      }
      elem_defs[[name]] <- edef
    }
  }

  doc <- wsdl_parse_documentation(node, schema_ns = schema_ns)
  res <- list(
    kind = "complex",
    attributes = attr_defs,
    elements = elem_defs,
    documentation = doc
  )
  if (!is.null(complex_base)) res$base <- complex_base
  if (soap_is_nonempty_scalar(complex_base_qname)) res$base_qname <- complex_base_qname
  if (soap_is_nonempty_scalar(complex_base_ns)) res$base_ns <- complex_base_ns
  if (!is.null(owner_tns)) res$target_namespace <- owner_tns
  if (!is.null(owner_efd)) res$element_form_default <- owner_efd
  if (!is.null(owner_afd)) res$attribute_form_default <- owner_afd
  if (is_simple_content) {
    res$simple_content <- TRUE
    res$base <- simple_base
    if (soap_is_nonempty_scalar(simple_base_qname)) res$base_qname <- simple_base_qname
    if (soap_is_nonempty_scalar(simple_base_ns)) res$base_ns <- simple_base_ns
    res$value_field <- if ("value" %in% names(attr_defs)) ".value" else "value"
  }
  res
}

xsd_parse_schema_registry <- function(schemas, doc_ns = NULL) {
  ns_info <- xsd_collect_namespace_map(schemas, doc_ns = doc_ns)
  if (length(schemas) == 0L) {
    return(structure(
      list(
        types = list(),
        elements = list(),
        namespaces = ns_info$namespaces,
        prefix_collisions = ns_info$prefix_collisions
      ),
      class = "soapr_schema_registry"
    ))
  }

  reg_types <- list()
  reg_elements <- list()
  nested_collector <- new.env(parent = emptyenv())
  nested_collector$types <- list()

  for (entry in schemas) {
    schema <- entry$node
    schema_ns <- entry$ns
    owner_tns <- xsd_non_empty_scalar(entry$target_namespace)

    complex_types <- xml2::xml_find_all(schema, "./xsd:complexType", schema_ns)
    for (ct in complex_types) {
      name <- xml2::xml_attr(ct, "name")
      if (!is.na(name)) {
        qname <- soap_format_qname(name, owner_tns)
        def <- xsd_parse_complex_type(
          ct,
          schemas = schemas,
          schema_ns = schema_ns,
          type_name = name,
          nested_collector = nested_collector,
          schema_meta = entry
        )
        def$name <- name
        def$qname <- qname
        reg_types[[qname]] <- def
      }
    }

    simple_types <- xml2::xml_find_all(schema, "./xsd:simpleType", schema_ns)
    for (st in simple_types) {
      name <- xml2::xml_attr(st, "name")
      if (!is.na(name)) {
        qname <- soap_format_qname(name, owner_tns)
        def <- xsd_parse_simple_type(st, schema_ns = schema_ns, schema_meta = entry, schemas = schemas)
        def$name <- name
        def$qname <- qname
        reg_types[[qname]] <- def
      }
    }

    elements <- xml2::xml_find_all(schema, "./xsd:element", schema_ns)
    for (el in elements) {
      name <- xml2::xml_attr(el, "name")
      if (is.na(name)) {
        next
      }
      qname <- soap_format_qname(name, owner_tns)
      ct <- xml2::xml_find_first(el, "./xsd:complexType", schema_ns)
      if (!is_xml_missing(ct)) {
        def <- xsd_parse_complex_type(
          ct,
          schemas = schemas,
          schema_ns = schema_ns,
          type_name = name,
          nested_collector = nested_collector,
          schema_meta = entry
        )
        def$name <- name
        def$qname <- qname
        def$is_element <- TRUE
        reg_elements[[qname]] <- def
      } else {
        st <- xml2::xml_find_first(el, "./xsd:simpleType", schema_ns)
        if (!is_xml_missing(st)) {
          def <- xsd_parse_simple_type(st, schema_ns = schema_ns, schema_meta = entry, schemas = schemas)
          def$name <- name
          def$qname <- qname
          def$is_element <- TRUE
          reg_elements[[qname]] <- def
        } else {
          tq <- xsd_resolve_attr_qname(el, "type", schema_ns = schema_ns, owner_tns = owner_tns, schemas = schemas)
          if (!is.null(tq) && soap_is_nonempty_scalar(tq$local)) {
            el_def <- list(
              kind = "element",
              name = name,
              qname = qname,
              type = tq$local,
              nillable = tolower(trimws(xml2::xml_attr(el, "nillable"))) %in% c("true", "1"),
              documentation = wsdl_parse_documentation(el, schema_ns = schema_ns)
            )
            if (soap_is_nonempty_scalar(tq$qname)) {
              el_def$type_qname <- tq$qname
            }
            if (soap_is_nonempty_scalar(tq$ns)) {
              el_def$type_ns <- tq$ns
            }
            if (!is.null(owner_tns)) {
              el_def$target_namespace <- owner_tns
            }
            reg_elements[[qname]] <- el_def
          }
        }
      }
    }
  }

  for (nested_qname in names(nested_collector$types)) {
    if (is.null(reg_types[[nested_qname]])) {
      reg_types[[nested_qname]] <- nested_collector$types[[nested_qname]]
    }
  }

  soap_index_registry(structure(
    list(
      types = reg_types,
      elements = reg_elements,
      namespaces = ns_info$namespaces,
      prefix_collisions = ns_info$prefix_collisions
    ),
    class = "soapr_schema_registry"
  ))
}

xsd_get_type_definitions <- function(schemas, doc_ns = NULL) {
  if (length(schemas) == 0L) {
    return(list())
  }

  registry <- xsd_parse_schema_registry(schemas, doc_ns = doc_ns)
  cands <- soap_collect_candidates(registry, prefer_elements = FALSE)
  if (length(cands) == 0L) {
    flat <- list()
    attr(flat, "soapr_registry") <- registry
    return(flat)
  }

  # Deduplicate candidates sharing identical key (same QName in both types & elements -> keep type)
  deduped <- list()
  seen_keys <- character(0)
  for (c in cands) {
    if (!c$key %in% seen_keys) {
      seen_keys <- c(seen_keys, c$key)
      deduped[[length(deduped) + 1L]] <- c
    }
  }

  local_names <- vapply(deduped, function(c) c$local, character(1))
  local_counts <- table(local_names)

  flat <- list()
  for (c in deduped) {
    key_out <- if (local_counts[[c$local]] == 1L) c$local else c$key
    flat[[key_out]] <- c$def
  }

  attr(flat, "soapr_registry") <- registry
  flat
}
