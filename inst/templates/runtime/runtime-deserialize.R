soap_is_xsi_nil <- function(node) {
  nil_attr <- xml2::xml_attr(
    node,
    "xsi:nil",
    ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")
  )
  if (is.na(nil_attr)) {
    nil_attr <- xml2::xml_attr(node, "xsi:nil")
  }
  !is.na(nil_attr) && tolower(soap_trim_ws(nil_attr)) %in% c("true", "1")
}

soap_invoke_instantiator <- function(fn, type_name, value, cand = NULL, validate = TRUE) {
  args <- list(type_name, value)
  fmls <- names(formals(fn))
  if (!is.null(cand) && "cand" %in% fmls) {
    args$cand <- cand
  }
  if ("validate" %in% fmls) {
    args$validate <- validate
  }
  do.call(fn, args)
}

soap_wrap_instantiator <- function(fn, validate = FALSE) {
  if (is.null(fn)) {
    return(NULL)
  }
  fmls <- names(formals(fn))
  has_cand <- "cand" %in% fmls
  has_validate <- "validate" %in% fmls
  if (has_cand && has_validate) {
    function(type_name, value, cand = NULL) {
      if (is.null(cand)) {
        fn(type_name, value, validate = validate)
      } else {
        fn(type_name, value, cand = cand, validate = validate)
      }
    }
  } else if (has_cand) {
    function(type_name, value, cand = NULL) {
      if (is.null(cand)) fn(type_name, value) else fn(type_name, value, cand = cand)
    }
  } else if (has_validate) {
    function(type_name, value, cand = NULL) {
      fn(type_name, value, validate = validate)
    }
  } else {
    function(type_name, value, cand = NULL) {
      fn(type_name, value)
    }
  }
}

soap_run_deserialize_guarded <- function(err_ctx, fn) {
  tryCatch(
    withCallingHandlers(
      fn(),
      soap_type_error = function(e) {
        r <- findRestart("soap_lenient_fallback")
        if (!is.null(r)) {
          invokeRestart(r, e)
        }
      }
    ),
    error = function(e) {
      if (inherits(e, "soapr_error")) {
        stop(e)
      }
      soap_abort(
        soap_escape_cli_braces(sprintf("Failed to instantiate SOAP type '%s'.", err_ctx$type_label)),
        parent = e
      )
    }
  )
}

soap_call_inst_lenient <- function(fn, type_key, val, cand = NULL, err_ctx = NULL, type_label = type_key) {
  if (!is.null(err_ctx)) {
    err_ctx$type_label <- type_label
  }
  withRestarts(
    fn(type_key, val, cand = cand),
    soap_lenient_fallback = function(e) {
      if (isTRUE(getOption("soapr.warn_lenient", FALSE))) {
        cli::cli_warn(soap_escape_cli_braces(sprintf(
          "Lenient deserialization fallback for type '%s': %s",
          type_label,
          conditionMessage(e)
        )))
      }
      NULL
    }
  )
}

soap_resolve_base_type_walk <- function(type_key, schema = NULL, ns = NULL) {
  cur <- type_key
  cur_ns <- ns
  visited <- character(0)
  while (soap_is_nonempty_scalar(cur) && !cur %in% visited) {
    visited <- c(visited, cur)
    cand <- if (!is.null(schema)) {
      soap_resolve_candidate(cur, ns = cur_ns, schema = schema, domain = "types_first")
    } else {
      NULL
    }
    if (is.null(cand) || !identical(cand$def$kind, "simple")) {
      return(cur)
    }
    next_t <- soap_first_nonempty(cand$def$base_qname, cand$def$base)
    if (!soap_is_nonempty_scalar(next_t)) {
      return("xsd:string")
    }
    cur <- next_t
    cur_ns <- cand$def$base_ns
  }
  if (soap_is_nonempty_scalar(cur)) cur else "xsd:string"
}

soap_resolve_simple_base_type <- function(type_key, schema = NULL, ns = NULL) {
  if (!soap_is_nonempty_scalar(type_key)) {
    return("xsd:string")
  }
  if (
    (is.null(ns) || identical(ns, "http://www.w3.org/2001/XMLSchema")) &&
      (startsWith(type_key, "{http://www.w3.org/2001/XMLSchema}") ||
         startsWith(type_key, "xsd:") ||
         startsWith(type_key, "xs:"))
  ) {
    return(type_key)
  }
  if (is.null(ns) && !is.null(schema)) {
    reg <- if (inherits(schema, "soapr_schema_registry")) schema else attr(schema, "soapr_registry")
    sb <- if (!is.null(reg) && !is.null(reg$indices)) reg$indices$simple_base else NULL
    if (!is.null(sb)) {
      hit <- sb[[type_key]]
      if (!is.null(hit)) {
        return(hit)
      }
    }
  }
  soap_resolve_base_type_walk(type_key, schema = schema, ns = ns)
}

soap_resolve_xsi_type <- function(node, schema = NULL) {
  xsi_type <- xml2::xml_attr(
    node,
    "xsi:type",
    ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")
  )
  if (is.na(xsi_type)) {
    xsi_type <- xml2::xml_attr(node, "xsi:type")
  }
  if (is.na(xsi_type) || !nzchar(soap_trim_ws(xsi_type))) {
    return(NULL)
  }

  q <- soap_resolve_xml_qname(soap_trim_ws(xsi_type), node = node)
  if (is.null(q)) {
    return(NULL)
  }

  if (identical(q$ns, soap_xsd_ns_uri())) {
    if (q$local %in% soap_builtin_xsd_types()) {
      return(q$local)
    }
    return(NULL)
  }

  if (!is.null(schema)) {
    if (soap_is_nonempty_scalar(q$ns)) {
      cand <- soap_resolve_candidate(q$local, ns = q$ns, schema = schema, domain = "types_first")
      if (!is.null(cand)) {
        return(cand$key)
      }
    }
    cand <- soap_resolve_candidate(q$local, schema = schema, domain = "types_first")
    if (!is.null(cand)) {
      return(cand$key)
    }
  }

  if (q$local %in% soap_builtin_xsd_types()) {
    return(q$local)
  }
  NULL
}

soap_deserialize_dynamic <- function(
  node,
  type_name,
  schema,
  instantiate_complex = NULL,
  instantiate_leaf = NULL,
  cand = NULL
) {
  if (!is.null(schema) && (!inherits(schema, "soapr_schema_registry") || is.null(schema$indices))) {
    schema <- soap_as_registry(schema)
  }
  inst_complex <- soap_wrap_instantiator(instantiate_complex, validate = FALSE)
  inst_leaf <- soap_wrap_instantiator(instantiate_leaf, validate = FALSE)
  err_ctx <- new.env(parent = emptyenv())
  err_ctx$type_label <- type_name
  soap_run_deserialize_guarded(err_ctx, function() {
    soap_deserialize_dyn_impl(
      node,
      type_name,
      schema,
      inst_complex = inst_complex,
      inst_leaf = inst_leaf,
      cand = cand,
      err_ctx = err_ctx
    )
  })
}

soap_deserialize_dyn_impl <- function(
  node,
  type_name,
  schema,
  inst_complex = NULL,
  inst_leaf = NULL,
  cand = NULL,
  err_ctx = NULL
) {
  if (!is.null(err_ctx)) {
    err_ctx$type_label <- type_name
  }
  children <- xml2::xml_children(node)

  if (length(children) == 0L) {
    val <- xml2::xml_text(node)
    converted <- soap_convert_builtin_type(val, type_name)
    if (!is.null(inst_leaf)) {
      parsed <- soap_call_inst_lenient(inst_leaf, type_name, converted, cand = cand, err_ctx = err_ctx)
      if (!is.null(parsed)) {
        return(parsed)
      }
    }
    return(converted)
  }

  res <- list()
  repeated_children <- character(0)
  for (child in children) {
    child_name <- xml2::xml_name(child)
    local_child_name <- gsub("^.*:", "", child_name)
    child_ns <- soap_node_ns_uri(child)
    child_target <- local_child_name
    child_cand <- NULL
    if (soap_is_nonempty_scalar(child_ns) && !identical(child_ns, soap_xsd_ns_uri()) && !is.null(schema)) {
      child_cand <- soap_resolve_candidate(local_child_name, ns = child_ns, schema = schema, domain = "types_first")
      if (!is.null(child_cand)) {
        child_target <- child_cand$key
      }
    }

    child_val <- soap_deserialize_internal(
      child,
      child_target,
      schema,
      inst_complex = inst_complex,
      inst_leaf = inst_leaf,
      cand = child_cand,
      err_ctx = err_ctx
    )

    if (!local_child_name %in% names(res)) {
      if (is.null(child_val)) {
        res[local_child_name] <- list(NULL)
      } else {
        res[[local_child_name]] <- child_val
      }
    } else if (!local_child_name %in% repeated_children) {
      repeated_children <- c(repeated_children, local_child_name)
      res[[local_child_name]] <- list(res[[local_child_name]], child_val)
    } else {
      res[[local_child_name]][length(res[[local_child_name]]) + 1L] <- list(child_val)
    }
  }

  attrs <- xml2::xml_attrs(node)
  if (length(attrs) > 0L) {
    attributes(res) <- c(attributes(res), as.list(attrs))
  }

  if (!is.null(inst_complex)) {
    parsed <- soap_call_inst_lenient(inst_complex, type_name, res, cand = cand, err_ctx = err_ctx)
    if (!is.null(parsed) && inherits(parsed, "soap_object")) {
      return(parsed)
    }
  }

  pq <- soap_parse_qname(type_name)
  class(res) <- c("soap_object", "list")
  attr(res, "soap_type") <- if (!is.null(pq)) pq$local else type_name
  if (!is.null(pq) && soap_is_nonempty_scalar(pq$ns)) {
    attr(res, "soap_ns") <- pq$ns
  }
  res
}

soap_deserialize <- function(
  node,
  type_name,
  schema,
  instantiate_complex = NULL,
  instantiate_leaf = NULL,
  cand = NULL
) {
  if (!is.null(schema) && (!inherits(schema, "soapr_schema_registry") || is.null(schema$indices))) {
    schema <- soap_as_registry(schema)
  }
  inst_complex <- soap_wrap_instantiator(instantiate_complex, validate = FALSE)
  inst_leaf <- soap_wrap_instantiator(instantiate_leaf, validate = FALSE)
  err_ctx <- new.env(parent = emptyenv())
  err_ctx$type_label <- type_name
  soap_run_deserialize_guarded(err_ctx, function() {
    soap_deserialize_internal(
      node,
      type_name,
      schema,
      inst_complex = inst_complex,
      inst_leaf = inst_leaf,
      cand = cand,
      err_ctx = err_ctx
    )
  })
}

soap_deserialize_internal <- function(
  node,
  type_name,
  schema,
  inst_complex = NULL,
  inst_leaf = NULL,
  cand = NULL,
  err_ctx = NULL
) {
  if (!is.null(err_ctx)) {
    err_ctx$type_label <- type_name
  }

  xsi_type <- soap_resolve_xsi_type(node, schema)
  if (!is.null(xsi_type) && !identical(xsi_type, type_name)) {
    type_name <- xsi_type
    cand <- NULL
  }

  if (soap_is_xsi_nil(node)) {
    resolved_key <- type_name
    nil_cand <- cand
    nil_unresolved <- FALSE
    visited_nil <- character(0)
    repeat {
      if (!soap_is_nonempty_scalar(resolved_key) || resolved_key %in% visited_nil) {
        break
      }
      visited_nil <- c(visited_nil, resolved_key)
      if (is.null(nil_cand)) {
        nil_cand <- soap_resolve_candidate(resolved_key, schema = schema, domain = "types_first")
      }
      nil_unresolved <- FALSE
      if (is.null(nil_cand) || !identical(nil_cand$def$kind, "element")) {
        break
      }
      next_t <- soap_first_nonempty(nil_cand$def$type_qname, nil_cand$def$type)
      if (!soap_is_nonempty_scalar(next_t)) {
        break
      }
      resolved_key <- next_t
      nil_cand <- NULL
      nil_unresolved <- TRUE
    }
    if (nil_unresolved && is.null(nil_cand) && soap_is_nonempty_scalar(resolved_key)) {
      nil_cand <- soap_resolve_candidate(resolved_key, schema = schema, domain = "types_first")
    }
    nil_def <- if (!is.null(nil_cand)) nil_cand$def else NULL
    if (!is.null(nil_def) && identical(nil_def$kind, "complex")) {
      return(NULL)
    }
    if (!is.null(nil_def) && identical(nil_def$kind, "simple")) {
      base_type <- soap_resolve_simple_base_type(
        soap_first_nonempty(nil_def$base_qname, soap_first_nonempty(nil_def$base, "xsd:string")),
        schema = schema,
        ns = nil_def$base_ns
      )
      return(soap_convert_builtin_type(NA, base_type))
    }
    return(soap_convert_builtin_type(NA, resolved_key))
  }

  if (is.null(cand)) {
    cand <- soap_resolve_candidate(type_name, schema = schema, domain = "types_first")
  }
  if (is.null(cand)) {
    if (length(xml2::xml_children(node)) == 0L) {
      val <- xml2::xml_text(node)
      return(soap_convert_builtin_type(val, type_name))
    }
    return(soap_deserialize_dyn_impl(
      node,
      type_name,
      schema,
      inst_complex = inst_complex,
      inst_leaf = inst_leaf,
      cand = NULL,
      err_ctx = err_ctx
    ))
  }

  type_def <- cand$def

  if (identical(type_def$kind, "simple")) {
    val <- xml2::xml_text(node)
    base_type <- soap_resolve_simple_base_type(
      soap_first_nonempty(type_def$base_qname, soap_first_nonempty(type_def$base, "xsd:string")),
      schema = schema,
      ns = type_def$base_ns
    )
    return(soap_convert_builtin_type(val, base_type))
  }

  if (identical(type_def$kind, "element")) {
    target_t <- soap_first_nonempty(type_def$type_qname, type_def$type)
    if (soap_is_nonempty_scalar(target_t) && !identical(target_t, cand$key) && !identical(target_t, type_name)) {
      return(soap_deserialize_internal(
        node,
        target_t,
        schema,
        inst_complex = inst_complex,
        inst_leaf = inst_leaf,
        err_ctx = err_ctx
      ))
    }
    return(soap_deserialize_dyn_impl(
      node,
      cand$key,
      schema,
      inst_complex = inst_complex,
      inst_leaf = inst_leaf,
      cand = cand,
      err_ctx = err_ctx
    ))
  }

  obj <- list()

  for (attr_name in names(type_def$attributes)) {
    attr_val <- xml2::xml_attr(node, attr_name)
    if (
      is.na(attr_val) &&
        !is.null(type_def$target_namespace) &&
        length(type_def$target_namespace) == 1L &&
        !is.na(type_def$target_namespace) &&
        nzchar(type_def$target_namespace)
    ) {
      attr_val <- xml2::xml_attr(
        node,
        paste0("ns:", attr_name),
        ns = c(ns = type_def$target_namespace)
      )
    }
    if (!is.na(attr_val)) {
      attr_def <- type_def$attributes[[attr_name]]
      attr_type_key <- soap_first_nonempty(attr_def$type_qname, attr_def$type)
      attr_base_type <- soap_resolve_simple_base_type(attr_type_key, schema = schema)
      obj[[attr_name]] <- soap_convert_builtin_type(attr_val, attr_base_type)
    } else {
      obj[[attr_name]] <- NA
    }
  }

  if (isTRUE(type_def$simple_content)) {
    val_field <- if (!is.null(type_def$value_field)) type_def$value_field else "value"
    raw_text <- xml2::xml_text(node)
    base_key <- soap_first_nonempty(type_def$base_qname, soap_first_nonempty(type_def$base, "xsd:string"))
    base_type <- soap_resolve_simple_base_type(base_key, schema = schema, ns = type_def$base_ns)
    base_pq <- soap_parse_qname(base_type)
    base_local <- if (!is.null(base_pq)) base_pq$local else base_type
    if (!nzchar(soap_trim_ws(raw_text)) && !identical(base_local, "string")) {
      raw_text <- NA_character_
    }
    obj[[val_field]] <- soap_convert_builtin_type(raw_text, base_type)
  }

  children <- xml2::xml_children(node)
  child_names <- xml2::xml_name(children)
  null_fields <- character(0)
  for (elem_name in names(type_def$elements)) {
    elem_def <- type_def$elements[[elem_name]]
    matching_children <- children[child_names == elem_name]

    if (length(matching_children) == 0L) {
      if (soap_max_occurs_is_repeated(elem_def$maxOccurs)) {
        obj[[elem_name]] <- list()
      } else {
        obj[[elem_name]] <- NA
      }
      next
    }

    elem_target <- soap_first_nonempty(elem_def$type_qname, elem_def$type)
    elem_cand <- soap_resolve_candidate(elem_target, schema = schema, domain = "types_first")
    child_vals <- lapply(matching_children, function(child) {
      soap_deserialize_internal(
        child,
        elem_target,
        schema,
        inst_complex = inst_complex,
        inst_leaf = inst_leaf,
        cand = elem_cand,
        err_ctx = err_ctx
      )
    })

    if (soap_max_occurs_is_repeated(elem_def$maxOccurs)) {
      obj[[elem_name]] <- child_vals
    } else if (is.null(child_vals[[1]])) {
      obj[elem_name] <- list(NULL)
      null_fields <- c(null_fields, elem_name)
    } else {
      obj[[elem_name]] <- child_vals[[1]]
    }
  }

  if (!is.null(inst_complex)) {
    parsed <- soap_call_inst_lenient(
      inst_complex,
      cand$key,
      obj,
      cand = cand,
      err_ctx = err_ctx,
      type_label = cand$local
    )
    if (!is.null(parsed) && inherits(parsed, "soap_object")) {
      for (nf in null_fields) {
        parsed[nf] <- list(NULL)
      }
      return(parsed)
    }
  }

  class(obj) <- c("soap_object", "list")
  attr(obj, "soap_type") <- cand$local
  if (soap_is_nonempty_scalar(cand$ns)) {
    attr(obj, "soap_ns") <- cand$ns
  }
  attr(obj, "soap_attrs") <- names(type_def$attributes)
  if (isTRUE(type_def$simple_content)) {
    attr(obj, "soap_simple_content") <- if (!is.null(type_def$value_field)) type_def$value_field else "value"
  }
  obj
}

soap_extract_response_object <- function(content, schema, deserialize_fn, output_element = NULL) {
  if (!inherits(content, "xml_node")) {
    return(NULL)
  }

  body_node <- xml2::xml_find_first(content, ".//*[local-name()='Body']")
  if (is_xml_missing(body_node)) {
    return(NULL)
  }

  body_children <- xml2::xml_children(body_node)
  if (length(body_children) == 0L) {
    return(NULL)
  }

  raw_schema <- schema
  reg_schema <- if (!is.null(schema)) soap_as_registry(schema) else NULL

  response_node <- body_children[[1]]
  response_name <- xml2::xml_name(response_node)
  local_name <- gsub("^.*:", "", response_name)
  resp_ns <- soap_node_ns_uri(response_node)

  # Prefer declared WSDL <output> message element when the body wrapper matches it
  if (soap_is_nonempty_scalar(output_element)) {
    out_cand <- soap_resolve_candidate(output_element, schema = reg_schema, domain = "elements_first")
    if (!is.null(out_cand)) {
      ns_matches <- !soap_is_nonempty_scalar(resp_ns) ||
        !soap_is_nonempty_scalar(out_cand$ns) ||
        identical(resp_ns, out_cand$ns)
      if (identical(local_name, out_cand$local) && ns_matches) {
        if (identical(out_cand$def$kind, "element")) {
          target <- soap_first_nonempty(out_cand$def$type_qname, out_cand$def$type)
          if (soap_is_nonempty_scalar(target)) {
            return(deserialize_fn(response_node, target))
          }
        }
        return(deserialize_fn(response_node, out_cand$key))
      }
    }
  }

  # Fallback: match body child element by QName, then local name
  if (soap_is_nonempty_scalar(resp_ns)) {
    resp_cand <- soap_resolve_candidate(local_name, ns = resp_ns, schema = reg_schema, domain = "elements_first")
    if (!is.null(resp_cand)) {
      if (identical(resp_cand$def$kind, "element")) {
        target <- soap_first_nonempty(resp_cand$def$type_qname, resp_cand$def$type)
        if (soap_is_nonempty_scalar(target)) {
          return(deserialize_fn(response_node, target))
        }
      }
      return(deserialize_fn(response_node, resp_cand$key))
    }
  }

  bare_cand <- soap_resolve_candidate(response_name, schema = reg_schema, domain = "elements_first")
  if (is.null(bare_cand) && !identical(local_name, response_name)) {
    bare_cand <- soap_resolve_candidate(local_name, schema = reg_schema, domain = "elements_first")
  }
  if (!is.null(bare_cand)) {
    if (identical(bare_cand$def$kind, "element")) {
      target <- soap_first_nonempty(bare_cand$def$type_qname, bare_cand$def$type)
      if (soap_is_nonempty_scalar(target)) {
        return(deserialize_fn(response_node, target))
      }
    }
    return(deserialize_fn(response_node, bare_cand$key))
  }

  if (!is.null(raw_schema[[response_name]])) {
    return(deserialize_fn(response_node, response_name))
  }
  if (!is.null(raw_schema[[local_name]])) {
    return(deserialize_fn(response_node, local_name))
  }

  content
}
