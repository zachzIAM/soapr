xsd_parse_attribute_list <- function(owner_node, schema_ns) {
  attrs <- xml2::xml_find_all(owner_node, "./xsd:attribute", schema_ns)
  attr_defs <- list()
  for (a in attrs) {
    name <- xml2::xml_attr(a, "name")
    if (!is.na(name)) {
      attr_defs[[name]] <- list(
        name = name,
        type = wsdl_strip_ns(xml2::xml_attr(a, "type")),
        use = xml2::xml_attr(a, "use"),
        default = xml2::xml_attr(a, "default"),
        documentation = wsdl_parse_documentation(a, schema_ns = schema_ns)
      )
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

xsd_parse_simple_type <- function(node, schema_ns, schema_meta = NULL) {
  restriction <- xml2::xml_find_first(node, "./xsd:restriction", schema_ns)
  base <- wsdl_strip_ns(xml2::xml_attr(restriction, "base"))

  enums <- xml2::xml_find_all(restriction, "./xsd:enumeration", schema_ns)
  values <- xml2::xml_attr(enums, "value")

  res <- list(
    kind = "simple",
    base = base,
    values = values
  )
  owner_tns <- xsd_non_empty_scalar(schema_meta$target_namespace)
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
    visited <- unique(c(visited, effective_name))
  }

  attr_defs <- list()
  elem_defs <- list()
  is_simple_content <- FALSE
  simple_base <- NULL
  complex_base <- NULL

  # Check simpleContent (text value + attributes)
  sc_node <- xml2::xml_find_first(node, "./xsd:simpleContent/xsd:extension", schema_ns)
  if (is_xml_missing(sc_node)) {
    sc_node <- xml2::xml_find_first(node, "./xsd:simpleContent/xsd:restriction", schema_ns)
  }

  if (!is_xml_missing(sc_node)) {
    is_simple_content <- TRUE
    raw_base <- wsdl_strip_ns(xml2::xml_attr(sc_node, "base"))
    simple_base <- if (!is.na(raw_base) && nzchar(raw_base)) raw_base else "string"

    if (!simple_base %in% visited) {
      base_res <- xsd_find_complex_type(schemas, simple_base)
      if (!is.null(base_res)) {
        base_def <- xsd_parse_complex_type(
          base_res$node,
          schemas = schemas,
          schema_ns = base_res$ns,
          type_name = simple_base,
          visited = c(visited, simple_base),
          nested_collector = nested_collector,
          schema_meta = base_res$schema_meta
        )
        attr_defs <- c(attr_defs, base_def$attributes)
        if (isTRUE(base_def$simple_content) && !is.null(base_def$base)) {
          simple_base <- base_def$base
        }
      }
    }

    own_attrs <- xsd_parse_attribute_list(sc_node, schema_ns)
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
    base_name <- wsdl_strip_ns(xml2::xml_attr(cc_node, "base"))
    if (!is.null(base_name) && !is.na(base_name) && nzchar(base_name)) {
      complex_base <- base_name
    }
    if (!is.null(base_name) && !is.na(base_name) && nzchar(base_name) && !base_name %in% visited) {
      base_res <- xsd_find_complex_type(schemas, base_name)
      if (!is.null(base_res)) {
        base_def <- xsd_parse_complex_type(
          base_res$node,
          schemas = schemas,
          schema_ns = base_res$ns,
          type_name = base_name,
          visited = c(visited, base_name),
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
        }
      }
    }
  }

  # Parse own attributes
  own_attrs <- xsd_parse_attribute_list(content_owner, schema_ns)
  for (an in names(own_attrs)) {
    attr_defs[[an]] <- own_attrs[[an]]
  }

  # Parse own elements from sequence / choice / all compositors
  elem_items <- xsd_collect_compositor_elems(content_owner)
  for (item in elem_items) {
    e <- item$node
    name <- xml2::xml_attr(e, "name")
    type <- wsdl_strip_ns(xml2::xml_attr(e, "type"))
    elem_is_ref <- FALSE
    elem_tns <- owner_tns
    elem_nillable <- tolower(trimws(xml2::xml_attr(e, "nillable"))) %in% c("true", "1")

    if (is.na(name)) {
      ref <- wsdl_strip_ns(xml2::xml_attr(e, "ref"))
      if (!is.na(ref)) {
        name <- ref
        elem_is_ref <- TRUE
        resolved <- xsd_find_global_element(schemas, ref)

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
          ref_type <- wsdl_strip_ns(xml2::xml_attr(global_elem, "type"))
          if (!is.na(ref_type)) {
            type <- ref_type
          } else if (
            !is_xml_missing(xml2::xml_find_first(global_elem, "./xsd:complexType", global_ns)) ||
              !is_xml_missing(xml2::xml_find_first(global_elem, "./xsd:simpleType", global_ns))
          ) {
            type <- ref
          }
        }

        if (is.na(type)) {
          type <- ref
        }
      }
    } else if (is.na(type)) {
      nested_prefix <- if (!is.na(effective_name) && nzchar(effective_name)) {
        paste0(effective_name, "_", name)
      } else {
        name
      }
      inline_ct <- xml2::xml_find_first(e, "./xsd:complexType", schema_ns)
      inline_st <- xml2::xml_find_first(e, "./xsd:simpleType", schema_ns)
      if (!is_xml_missing(inline_ct)) {
        type <- nested_prefix
        nested_def <- xsd_parse_complex_type(
          inline_ct,
          schemas = schemas,
          schema_ns = schema_ns,
          type_name = nested_prefix,
          visited = visited,
          nested_collector = nested_collector,
          schema_meta = schema_meta
        )
        if (!is.null(nested_collector)) {
          nested_collector$types[[nested_prefix]] <- nested_def
        }
      } else if (!is_xml_missing(inline_st)) {
        type <- nested_prefix
        nested_st <- xsd_parse_simple_type(inline_st, schema_ns = schema_ns, schema_meta = schema_meta)
        if (!is.null(nested_collector)) {
          nested_collector$types[[nested_prefix]] <- nested_st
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
      if (elem_is_ref) {
        edef$is_ref <- TRUE
      }
      if (!is.null(elem_tns)) {
        edef$target_namespace <- elem_tns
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
  if (!is.null(owner_tns)) res$target_namespace <- owner_tns
  if (!is.null(owner_efd)) res$element_form_default <- owner_efd
  if (!is.null(owner_afd)) res$attribute_form_default <- owner_afd
  if (is_simple_content) {
    res$simple_content <- TRUE
    res$base <- simple_base
    res$value_field <- if ("value" %in% names(attr_defs)) ".value" else "value"
  }
  res
}

xsd_get_type_definitions <- function(schemas) {
  if (length(schemas) == 0L) {
    return(list())
  }

  types <- list()
  nested_collector <- new.env(parent = emptyenv())
  nested_collector$types <- list()

  for (entry in schemas) {
    schema <- entry$node
    schema_ns <- entry$ns

    complex_types <- xml2::xml_find_all(schema, "./xsd:complexType", schema_ns)
    for (ct in complex_types) {
      name <- xml2::xml_attr(ct, "name")
      if (!is.na(name)) {
        types[[name]] <- xsd_parse_complex_type(
          ct,
          schemas = schemas,
          schema_ns = schema_ns,
          type_name = name,
          nested_collector = nested_collector,
          schema_meta = entry
        )
      }
    }

    simple_types <- xml2::xml_find_all(schema, "./xsd:simpleType", schema_ns)
    for (st in simple_types) {
      name <- xml2::xml_attr(st, "name")
      if (!is.na(name)) {
        types[[name]] <- xsd_parse_simple_type(st, schema_ns = schema_ns, schema_meta = entry)
      }
    }

    elements <- xml2::xml_find_all(schema, "./xsd:element", schema_ns)
    for (el in elements) {
      name <- xml2::xml_attr(el, "name")
      if (is.na(name)) {
        next
      }
      ct <- xml2::xml_find_first(el, "./xsd:complexType", schema_ns)
      if (!is_xml_missing(ct)) {
        types[[name]] <- xsd_parse_complex_type(
          ct,
          schemas = schemas,
          schema_ns = schema_ns,
          type_name = name,
          nested_collector = nested_collector,
          schema_meta = entry
        )
      } else {
        st <- xml2::xml_find_first(el, "./xsd:simpleType", schema_ns)
        if (!is_xml_missing(st)) {
          types[[name]] <- xsd_parse_simple_type(st, schema_ns = schema_ns, schema_meta = entry)
        } else {
          type_attr <- wsdl_strip_ns(xml2::xml_attr(el, "type"))
          if (!is.na(type_attr)) {
            el_def <- list(
              kind = "element",
              name = name,
              type = type_attr,
              nillable = tolower(trimws(xml2::xml_attr(el, "nillable"))) %in% c("true", "1"),
              documentation = wsdl_parse_documentation(el, schema_ns = schema_ns)
            )
            owner_tns <- xsd_non_empty_scalar(entry$target_namespace)
            if (!is.null(owner_tns)) {
              el_def$target_namespace <- owner_tns
            }
            types[[name]] <- el_def
          }
        }
      }
    }
  }

  for (nested_name in names(nested_collector$types)) {
    if (is.null(types[[nested_name]])) {
      types[[nested_name]] <- nested_collector$types[[nested_name]]
    }
  }

  types
}
